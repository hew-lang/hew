//! Restart-child role dispatch and nested-supervisor stop handling.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

pub(crate) use super::restart_policy::RestartChildRole;

/// Keep the declaration positions intact until the strategy has chosen
/// its siblings. An empty set is still a position under `rest_for_one`.
pub(super) fn strategy_roles(roster: &SupervisorRoster) -> Vec<restart_policy::Declaration> {
    use restart_policy::Declaration;
    if !roster.declarations.is_empty() {
        return roster
            .declarations
            .iter()
            .map(|entry| {
                let roles = entry.slots.iter().filter_map(|&index| {
                    if entry.spec.role_kind == ROLE_KIND_SUPERVISOR {
                        let spec = roster.child_supervisor_specs[index].as_ref()?;
                        let identity = spec.identity;
                        Some((RestartChildRole::Supervisor { index, identity }, spec.spent))
                    } else {
                        let spec = &roster.child_specs[index];
                        Some((RestartChildRole::Actor(spec.identity), spec.spent))
                    }
                });
                Declaration::new(entry.spec.role_kind == ROLE_KIND_SET, roles)
            })
            .collect();
    }
    // The C registration API declares one role at a time across both kinds.
    let actors = roster
        .child_specs
        .iter()
        .map(|spec| (RestartChildRole::Actor(spec.identity), spec.spent));
    let supervisors =
        roster
            .child_supervisor_specs
            .iter()
            .enumerate()
            .filter_map(|(index, spec)| {
                let spec = spec.as_ref()?;
                let identity = spec.identity;
                Some((RestartChildRole::Supervisor { index, identity }, spec.spent))
            });
    // A spent role leaves an empty declaration, which no strategy selects from.
    let mut roles = actors.chain(supervisors).collect::<Vec<_>>();
    roles.sort_unstable_by_key(|(role, _)| role.identity());
    roles
        .into_iter()
        .map(|role| Declaration::new(false, [role]))
        .collect()
}

/// The declared role at one roster slot: an actor child, or with `nested` a
/// child supervisor.
pub(super) fn strategy_role_at(
    roster: &SupervisorRoster,
    slot: u32,
    nested: bool,
) -> Option<RestartChildRole> {
    let index = slot as usize;
    if nested {
        let spec = roster.child_supervisor_specs.get(index)?.as_ref()?;
        Some(RestartChildRole::Supervisor {
            index,
            identity: spec.identity,
        })
    } else {
        let spec = roster.child_specs.get(index)?;
        Some(RestartChildRole::Actor(spec.identity))
    }
}

unsafe fn restart_roles_for_strategy(
    sup: *mut HewSupervisor,
    strategy: c_int,
    failed: RestartChildRole,
) -> Vec<RestartChildRole> {
    // SAFETY: the caller retains the supervisor through this roster snapshot.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    super::restart_policy::choose_roles(&strategy_roles(&roster), strategy, failed)
}

/// Apply one restart strategy across both child kinds: stop every role the
/// strategy restarts, then restart the group. The roles stop one at a time,
/// the last started first, as the supervisor's own stop takes them. A stopped incarnation finishes its stop hooks and cleanup on
/// its own turn, and those may suspend, so a group with an incarnation still
/// stopping waits in the roster and resumes through
/// [`HewSysMsg::GroupRestart`] to stop the next. A failure while a group waits
/// joins it, and the joined group rules on every record at once.
///
/// # Safety
/// `sup` remains live throughout the restart and its callbacks.
pub(super) unsafe fn restart_children_for_strategy(
    sup: *mut HewSupervisor,
    strategy: c_int,
    failed: RestartChildRole,
    record: FaultRecord,
) -> FaultRuling {
    // SAFETY: the caller keeps `sup` live through this snapshot.
    if unsafe { restart_roles_for_strategy(sup, strategy, failed) }.is_empty() {
        // SAFETY: the caller keeps `sup` live; the guard ends with this block.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        if roster.pending_group_restart.is_none() {
            // No group takes the roles the charge published.
            roster.taking = None;
        }
        drop(roster);
        // SAFETY: no roster reference crosses cancellation/escalation.
        return unsafe { group_restart_ruling(sup, false, record) };
    }
    #[cfg(test)]
    order_hooks::hit(order_hooks::Point::Take, sup as usize);
    let mut group = {
        // The take publishes the roles this failure adds, under the lock a
        // crash ruled meanwhile reads them by (spec 5.3).
        // SAFETY: the caller keeps `sup` live; the guard ends with this block.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let pending = roster.pending_group_restart.take();
        let group = pending.unwrap_or_else(|| match roster.taking.take() {
            Some(shared) => PendingGroupRestart::sharing(sup, shared),
            None => PendingGroupRestart::new(sup),
        });
        if group.construction.is_none() {
            let chosen =
                super::restart_policy::choose_roles(&strategy_roles(&roster), strategy, failed);
            let mut taken = group.shared.roles.lock_or_recover();
            for role in chosen {
                if !taken.contains(&role) {
                    taken.push(role);
                }
            }
            drop(taken);
            roster.taking = Some(Arc::clone(&group.shared));
        }
        group
    };
    group.readiness.clear();
    group.failures.push((failed, record));
    // SAFETY: the caller keeps `sup` live through the stops and spawns.
    let Some((restarted, mut failures)) = (unsafe { advance_group_restart(sup, strategy, group) })
    else {
        return FaultRuling::ArmedForRestart;
    };
    // The caller settles this failure's record with the ruling. A record a
    // delayed restart took out of the group is that restart's to settle.
    let Some(own) = failures.iter().rposition(|&(_, held)| held == record) else {
        // SAFETY: no roster reference crosses cancellation/escalation.
        unsafe { settle_group_restart(sup, restarted, failures) };
        return FaultRuling::ArmedForRestart;
    };
    failures.remove(own);
    // The ruling comes first: a group that escalates hands its subtree over,
    // and the records it joined go with it.
    // SAFETY: no roster reference crosses cancellation/escalation.
    let ruling = unsafe { group_restart_ruling(sup, restarted, record) };
    settle_joined(restarted, failures);
    ruling
}

/// Settle the records that joined a group restart with its outcome.
fn settle_joined(
    restarted: bool,
    failures: impl IntoIterator<Item = (RestartChildRole, FaultRecord)>,
) {
    let joined = if restarted {
        FaultRuling::Handled
    } else {
        FaultRuling::Unrecovered
    };
    for (_, record) in failures {
        crate::exit_status::settle_supervised_fault(record, joined);
    }
}

/// Rule on a finished group restart and settle every record it still holds:
/// the first takes the ruling, the rest join it.
///
/// # Safety
/// `sup` is live; no roster reference is held.
unsafe fn settle_group_restart(
    sup: *mut HewSupervisor,
    restarted: bool,
    failures: Vec<(RestartChildRole, FaultRecord)>,
) {
    let mut failures = failures.into_iter();
    let record = failures
        .next()
        .map_or(FaultRecord::NONE, |(_, record)| record);
    // SAFETY: forwarded from this function's contract.
    let ruling = unsafe { group_restart_ruling(sup, restarted, record) };
    crate::exit_status::settle_supervised_fault(record, ruling);
    settle_joined(restarted, failures);
}

/// Stop the occupied roles the pending group restarts, one at a time in
/// reverse start order, then restart the group once nothing it stopped
/// is still finishing. Returns whether the group came back together with the
/// failures it answered, or `None` after returning the group to the roster to
/// wait for the incarnation still stopping. A role already taken by an earlier
/// pass is empty, so each pass resumes at the next occupied one.
///
/// # Safety
/// `sup` remains live throughout the stops and the spawns.
unsafe fn advance_group_restart(
    sup: *mut HewSupervisor,
    strategy: c_int,
    mut group: PendingGroupRestart,
) -> Option<(bool, Vec<(RestartChildRole, FaultRecord)>)> {
    loop {
        if group.construction.is_none() {
            // SAFETY: forwarded from this function's contract.
            match unsafe { stop_group_roles(sup, strategy, group) } {
                GroupStep::Again(stopped) => group = *stopped,
                GroupStep::Done(outcome) => return outcome,
            }
        }
        // SAFETY: This serialized supervisor dispatch retains the parent and exclusively owns its pending restart transaction.
        match unsafe { advance_native_construction(sup, strategy, group) } {
            // A replacement faulted in its `init`: the group stops and starts
            // the roles that crash restarts.
            GroupStep::Again(retried) => group = *retried,
            GroupStep::Done(outcome) => return outcome,
        }
    }
}

/// One step of a group restart: it goes on with the group, or it is over.
enum GroupStep {
    Again(Box<PendingGroupRestart>),
    /// As [`advance_group_restart`] returns.
    Done(Option<(bool, Vec<(RestartChildRole, FaultRecord)>)>),
}

/// The stop phase of [`advance_group_restart`]: `Again` once every role the
/// group takes has stopped and its construction is ready to start.
///
/// # Safety
/// `sup` remains live throughout the stops and the spawns.
unsafe fn stop_group_roles(
    sup: *mut HewSupervisor,
    strategy: c_int,
    mut group: PendingGroupRestart,
) -> GroupStep {
    let mut roles = Vec::new();
    let mut restartable = true;
    for &(failed, _) in &group.failures {
        // SAFETY: the caller keeps `sup` live through each snapshot.
        let failed_roles = unsafe { restart_roles_for_strategy(sup, strategy, failed) };
        restartable &= !failed_roles.is_empty();
        for role in failed_roles {
            if !roles.contains(&role) {
                roles.push(role);
            }
        }
    }
    if !restartable {
        // A failed role was spent or retired while the group waited, so the
        // supervisor gives up; its own stop takes over the siblings still
        // stopping and finishes them within their bounds.
        let failures = std::mem::take(&mut group.failures);
        let finished = group.advance_stops();
        // SAFETY: the caller keeps `sup` live for this roster update.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        roster.taking = None;
        if !finished {
            roster.pending_group_restart = Some(group);
        }
        return GroupStep::Done(Some((false, failures)));
    }
    roles.sort_unstable_by_key(|role| role.identity());
    let (joined, newly_taken) = {
        // The roles are published to a crash ruled while this dispatch holds
        // the group under the lock that rules it.
        // SAFETY: the caller keeps `sup` live; the guards end with this block.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let newly_taken: Vec<_> = roles
            .iter()
            .filter(|role| !group.passed.contains(role))
            .map(|role| role.identity())
            .collect();
        let joined = group.passed != roles;
        group.passed.clone_from(&roles);
        group.shared.roles.lock_or_recover().clone_from(&roles);
        roster.taking = Some(Arc::clone(&group.shared));
        (joined, newly_taken)
    };
    // The group answers the crash of every role it takes whose restart is
    // waiting out a delay, fired or not: that restart neither brings the
    // role back nor charges the budget, even while the group still stops the
    // siblings before it (spec 5.4). A later crash of a role it took joins
    // the group and arms no delay (`taken_role`), so only a role this pass
    // takes can owe one.
    // SAFETY: the caller keeps `sup` live.
    let timers = unsafe { &(*sup).restart_timers };
    for identity in newly_taken {
        timers.absorb_role(identity);
    }
    if joined {
        // A wait parked before a joined end added its role re-checks it.
        group.shared.wake_waits();
    }
    let mut sequence = roles.clone();
    {
        // SAFETY: the caller keeps `sup` live; the guard ends with this block.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        super::restart_policy::stop_order(&mut sequence, &roster.native_startup_order(), |role| {
            role.identity()
        });
    }
    // A stop that finishes just after a pending poll wakes the next pass.
    // Polling it again here could skip every role the first pass missed.
    let visited_all = sequence.into_iter().all(|role| {
        if !group.advance_stops() {
            return false;
        }
        // SAFETY: the caller keeps `sup` live through each stop.
        let taken = unsafe { stop_group_role(sup, role, &mut group) };
        #[cfg(test)]
        order_hooks::hit(order_hooks::Point::RoleTaken, sup as usize);
        taken
    });
    if visited_all && group.advance_stops() {
        // A role the stops spent stays down: the group starts the rest.
        let eligible: Vec<_> = {
            // SAFETY: the caller keeps `sup` live for this roster snapshot.
            let roster = unsafe { &(*sup).roster }.lock_or_recover();
            strategy_roles(&roster)
                .into_iter()
                .flat_map(|entry| entry.roles)
                .collect()
        };
        roles.retain(|role| eligible.contains(role));
        // Every incarnation the group took has ended, so from here a crash
        // in a role is a replacement's: a new failure, charged.
        let declared = {
            // SAFETY: the caller keeps `sup` live; the guard ends with this block.
            let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
            roster.taking = None;
            !roster.declarations.is_empty()
        };
        #[cfg(test)]
        order_hooks::hit(order_hooks::Point::Rebuild, sup as usize);
        if declared {
            // SAFETY: This serialized supervisor dispatch retains the parent and exclusively owns its pending restart transaction.
            group.construction = Some(unsafe { native::NativeReconstruction::new(sup, &roles) });
            return GroupStep::Again(Box::new(group));
        }
        // SAFETY: the caller keeps `sup` live through the spawns.
        let restarted = unsafe { restart_group(sup, &roles) };
        return GroupStep::Done(Some((restarted, group.failures)));
    }
    // Each completion still stopping was registered before its stop, so its
    // finish signals this supervisor after the group is back in the roster.
    // SAFETY: the caller keeps `sup` live for this roster update.
    unsafe { return_group_restart(sup, group) };
    GroupStep::Done(None)
}

/// Put a pending group restart back in the roster to wait.
///
/// A signal that arrived while this pass held the group found none to
/// resume and was spent. Each take clears the group's readiness and every
/// wake sets it, so a wake since the take, or a stop that can now go
/// further, sends the signal again once the group is back.
///
/// A stop that cancels the supervisor settles the records of the group it
/// finds in the roster. While a dispatch holds the group, that stop finds
/// none, so a dispatch returning the group after the cancellation settles
/// them itself: the group will never run, and an armed restart left open
/// would keep the program from ever finding the stall that ends the stop.
/// The cancellation is published before the stop takes the roster lock, so
/// one of the two always sees the other.
///
/// # Safety
/// `sup` is live.
pub(super) unsafe fn return_group_restart(sup: *mut HewSupervisor, mut group: PendingGroupRestart) {
    stall_note!(
        "{} returns its group: stopping={} stops_can_advance={} ready={}",
        lifecycle::supervisor_label(sup),
        group.stopping.len(),
        group.stops_can_advance(),
        group.readiness.is_ready()
    );
    #[cfg(test)]
    order_hooks::hit(order_hooks::Point::GroupReturning, sup as usize);
    let (abandoned, look_again) = {
        // SAFETY: the caller keeps `sup` live; the guard ends with this block.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: as above.
        let abandoned = if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
            std::mem::take(&mut group.failures)
        } else {
            Vec::new()
        };
        let look_again = group.readiness.is_ready() || group.stops_can_advance();
        roster.pending_group_restart = Some(group);
        (abandoned, look_again)
    };
    for (_, record) in abandoned {
        crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
    }
    if look_again {
        // SAFETY: the caller keeps `sup` live; the direct id is immutable.
        signal_group_restart(unsafe { (*sup).local_pid_id });
    }
}

/// Resume the construction phase of the same pending group transaction.
unsafe fn advance_native_construction(
    sup: *mut HewSupervisor,
    strategy: c_int,
    mut group: PendingGroupRestart,
) -> GroupStep {
    let complete = loop {
        #[cfg(test)]
        order_hooks::hit(order_hooks::Point::Constructing, sup as usize);
        group.readiness.clear();
        let restarting = crate::exit_status::restarting(
            group.failures.iter().map(|(_, record)| *record).collect(),
        );
        // SAFETY: This serialized supervisor dispatch retains the parent and exclusively owns its pending restart transaction.
        let built = unsafe {
            group
                .construction
                .as_mut()
                .expect("construction phase")
                .poll(sup, &group.waker)
        };
        drop(restarting);
        let Some(built) = built else {
            // SAFETY: This serialized supervisor dispatch retains the parent and exclusively owns its pending restart transaction.
            unsafe { return_group_restart(sup, group) };
            return GroupStep::Done(None);
        };
        let native::Built::Faulted(role) = built else {
            break built == native::Built::Complete && group.delayed.is_empty();
        };
        // SAFETY: as above.
        match unsafe { answer_faulted_replacement(sup, strategy, &mut group, role) } {
            FaultedReplacement::Delayed => {}
            FaultedReplacement::Retry => {
                group.construction.take();
                // SAFETY: as above.
                unsafe { flush_construction_events(sup, (*sup).self_actor()) };
                return GroupStep::Again(Box::new(group));
            }
            FaultedReplacement::GiveUp => break false,
        }
    };
    if !group.delayed.is_empty()
        && group
            .construction
            .as_ref()
            .is_some_and(|c| c.unbuilt().is_empty())
        // SAFETY: as above.
        && !unsafe { (*sup).cancelled.load(Ordering::Acquire) }
        && crate::program_end::permits_restart()
    {
        group.construction.take();
        // SAFETY: as above.
        unsafe {
            flush_construction_events(sup, (*sup).self_actor());
            arm_delayed_replacements(sup, group);
        }
        wake_restart_waiters(sup);
        return GroupStep::Done(None);
    }
    #[cfg(test)]
    order_hooks::hit(order_hooks::Point::Built, sup as usize);
    let overtaken = group
        .construction
        .take()
        .is_some_and(|construction| !complete && construction.overtaken_by_program_end());
    // Release deferred notifications only after the complete construction wave.
    // SAFETY: This serialized supervisor dispatch retains the parent and exclusively owns its pending restart transaction.
    unsafe { flush_construction_events(sup, (*sup).self_actor()) };
    if overtaken {
        // The program's end cancelled the replacement in its `init` (spec
        // 5.3): the restart does not run, so the roles it had not brought
        // back stay down, and the supervisor does not give up, since nothing
        // failed.
        let unbuilt: Vec<_> = {
            // SAFETY: the dispatch keeps `sup` live; the guard ends with this block.
            let roster = unsafe { &(*sup).roster }.lock_or_recover();
            // The roster first, as every other place that holds both.
            let roles = group.shared.roles.lock_or_recover();
            roles
                .iter()
                .filter(|role| match **role {
                    RestartChildRole::Actor(identity) => roster
                        .child_specs
                        .iter()
                        .position(|spec| spec.identity == identity)
                        .is_some_and(|index| {
                            roster.children.get(index).is_some_and(|c| c.is_null())
                        }),
                    RestartChildRole::Supervisor { index, .. } => roster
                        .child_supervisors
                        .get(index)
                        .is_some_and(|c| c.is_null()),
                })
                .map(|role| role.identity())
                .collect()
        };
        for identity in unbuilt {
            teardown::mark_child_spec_spent(sup, identity);
        }
        group.abandon();
        wake_restart_waiters(sup);
        return GroupStep::Done(None);
    }
    GroupStep::Done(Some((complete, group.failures)))
}

/// How a supervisor answers a replacement that faulted in its `init`.
enum FaultedReplacement {
    /// The role's backoff delays its return; the construction goes on with
    /// the roles after it.
    Delayed,
    /// The budget took the crash: the group stops and starts its roles again.
    Retry,
    /// The budget is spent: the supervisor gives up.
    GiveUp,
}

/// Answer the crash of `role`, whose replacement faulted in its `init`
/// during `group`'s construction (spec 5.5): its backoff delays its return,
/// and the restart counts against the supervisor's intensity like the one
/// that answers any crash.
///
/// # Safety
/// `sup` is live and this is its own turn.
unsafe fn answer_faulted_replacement(
    sup: *mut HewSupervisor,
    strategy: c_int,
    group: &mut PendingGroupRestart,
    role: RestartChildRole,
) -> FaultedReplacement {
    // SAFETY: these policy scalars are immutable after construction.
    let (max_restarts, window_ns) = unsafe { ((*sup).max_restarts, (*sup).window_ns) };
    let sup_actor_id = supervisor_actor_id(sup);
    let (child, delay_ns) = {
        // SAFETY: the dispatch keeps `sup` live; the guard ends with this block.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        match role {
            RestartChildRole::Actor(identity) => {
                let Some((index, spec)) = roster
                    .child_specs
                    .iter()
                    .enumerate()
                    .find(|(_, spec)| spec.identity == identity)
                else {
                    return FaultedReplacement::GiveUp;
                };
                // The failed publication already advanced the delay.
                let delay = (!restart_delay_allows_restart(spec)).then(|| {
                    spec.backoff
                        .next_restart_time_ns
                        .saturating_sub(monotonic_time_ns())
                });
                (super::lifecycle::GiveupChild::Actor(index), delay)
            }
            RestartChildRole::Supervisor { index, identity } => {
                let Some(spec) = roster
                    .child_supervisor_specs
                    .get_mut(index)
                    .and_then(Option::as_mut)
                    .filter(|spec| spec.identity == identity)
                else {
                    return FaultedReplacement::GiveUp;
                };
                let delay = spec.backoff.selected().then(|| {
                    spec.backoff.advance(monotonic_time_ns(), window_ns);
                    spec.backoff.delay_ns
                });
                (super::lifecycle::GiveupChild::Supervisor(index), delay)
            }
        }
    };
    if let Some(delay_ns) = delay_ns {
        // The delayed restart is charged when it fires, as any is.
        group.delayed.push((role, delay_ns));
        // SAFETY: the dispatch keeps `sup` live for this snapshot.
        if unsafe { restart_roles_for_strategy(sup, strategy, role) } == [role] {
            // The roles after it are not its to restart: they start now.
            if let Some(construction) = group.construction.as_mut() {
                construction.skip();
            }
        } else if let Some(construction) = group.construction.as_mut() {
            // Its delayed restart brings the rest of the group back with it.
            while !construction.unbuilt().is_empty() {
                construction.skip();
            }
        }
        return FaultedReplacement::Delayed;
    }
    let recent = {
        // SAFETY: the dispatch keeps `sup` live; the guard ends with this block.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let recent = restart_within_window(window_ns, &roster.restart_times);
        if recent < max_restarts {
            record_restart(&mut roster.restart_times, max_restarts);
        }
        recent
    };
    if recent >= max_restarts {
        crate::tracing::record_supervisor_event(
            sup_actor_id,
            crate::tracing::SPAN_SUPERVISOR_MAX_RESTARTS,
            i32::try_from(recent).unwrap_or(i32::MAX),
        );
        super::lifecycle::report_giveup(sup, child, recent);
        return FaultedReplacement::GiveUp;
    }
    crate::observe::record_actor_restart();
    crate::tracing::record_supervisor_event(
        sup_actor_id,
        crate::tracing::SPAN_SUPERVISOR_RESTART,
        strategy,
    );
    // The new crash takes over every failure whose role this construction
    // already brought back; a role it had not started still starts.
    let unbuilt = group
        .construction
        .as_ref()
        .map(|construction| construction.unbuilt().to_vec())
        .unwrap_or_default();
    for (failed, _) in &mut group.failures {
        if !unbuilt.contains(failed) {
            *failed = role;
        }
    }
    FaultedReplacement::Retry
}

/// End a group restart whose construction left roles waiting out their
/// backoff: each returns through its own delayed restart, and the first
/// carries every record the group still holds.
///
/// # Safety
/// `sup` is live and this is its own turn.
unsafe fn arm_delayed_replacements(sup: *mut HewSupervisor, mut group: PendingGroupRestart) {
    let mut records = std::mem::take(&mut group.failures)
        .into_iter()
        .map(|(_, record)| record)
        .filter(|record| record.is_some());
    let first = records.next().unwrap_or(FaultRecord::NONE);
    for record in records {
        crate::exit_status::join_supervised_fault(record, first);
    }
    let sup_actor_id = supervisor_actor_id(sup);
    let mut record = first;
    for (role, delay_ns) in std::mem::take(&mut group.delayed) {
        // SAFETY: forwarded from this function's contract.
        let ruling =
            unsafe { arm_backoff_restart(sup, role.identity(), delay_ns, record, sup_actor_id) };
        crate::exit_status::settle_supervised_fault(record, ruling);
        record = FaultRecord::NONE;
    }
}

/// Stop the incarnation occupying one role of a group restart and hand it to
/// the group, so no replacement starts beside it. The stop is the one a
/// supervisor's own stop makes: graceful, so the active turn and the queued
/// requests finish first, within the child's `stop:` bound, and `stop: 0s`
/// terminates at once. Returns false when a queued crash must run first.
///
/// # Safety
/// `sup` remains live throughout the stop.
unsafe fn stop_group_role(
    sup: *mut HewSupervisor,
    role: RestartChildRole,
    group: &mut PendingGroupRestart,
) -> bool {
    match role {
        RestartChildRole::Actor(identity) => {
            let Some((child, stop_ns, taken_over)) = take_child_slot_by_identity(sup, identity)
            else {
                // Resume behind the crash even when its ruling leaves the
                // role down or delays its restart.
                group.waker.wake();
                return false;
            };
            if child.is_null() {
                return true;
            }
            // SAFETY: the extracted slot transfers this live incarnation here.
            let completion = unsafe { (*child).native_completion().cloned() };
            if let Some(completion) = &completion {
                retain_child_completion(sup, Arc::clone(completion));
                completion.wake_on_finish(&group.waker);
            }
            // SAFETY: the caller keeps `sup` live; its identity is immutable.
            let token = unsafe { (*sup).local_pid_id };
            let control =
                crate::lifetime::local_handles::current_supervisor_control_for_raw(token, sup);
            // SAFETY: the extracted slot transferred this live incarnation.
            let stop = unsafe {
                child_stop::ChildStop::begin(
                    child,
                    stop_ns,
                    taken_over,
                    Some(Arc::clone(&group.shared)),
                    control,
                    Some(Arc::clone(&group.waker)),
                )
            };
            group.stopping.push(stop);
        }
        RestartChildRole::Supervisor { index, identity } => {
            // The roster's nested pointer is a cached address, not a lifetime:
            // the stable token is. Detach the pair in one critical section.
            let entry = {
                // SAFETY: the caller keeps the parent alive for this update.
                let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
                let roster = &mut *guard;
                let current = roster
                    .child_supervisor_specs
                    .get(index)
                    .and_then(Option::as_ref)
                    .is_some_and(|spec| spec.identity == identity);
                match roster.child_supervisors.get(index).copied() {
                    Some(child) if current && !child.is_null() => {
                        let token = roster.child_supervisor_tokens[index];
                        // The group restarts this role, unless it is temporary
                        // or its requested stop keeps it down (spec 5.2).
                        let slot =
                            role_book::Slot::nested(u32::try_from(index).unwrap_or(u32::MAX));
                        // SAFETY: the caller keeps the parent alive; roster then book.
                        let book = unsafe { &(*sup).book };
                        let stays_down = roster.child_supervisor_specs[index]
                            .as_ref()
                            .is_some_and(|spec| spec.restart_policy == RESTART_TEMPORARY)
                            || book.read(|roles| {
                                roles.get(slot).is_some_and(role_book::RoleState::declined)
                            });
                        if stays_down {
                            if let Some(spec) = roster.child_supervisor_specs[index].as_mut() {
                                spec.spent = true;
                            }
                            book.write(slot, role_book::Event::Ruled(role_book::Outcome::Declined));
                        } else {
                            book.write(slot, role_book::Event::Ruled(role_book::Outcome::Restart));
                        }
                        if let Some(occupant) = book.nested_occupant(slot, token) {
                            book.write(slot, role_book::Event::Vacated(occupant, None));
                        }
                        roster.child_supervisors[index] = ptr::null_mut();
                        roster.child_supervisor_tokens[index] =
                            crate::lifetime::local_handles::HewLocalPidId::INVALID;
                        let stop_ns = roster.child_supervisor_specs[index]
                            .as_ref()
                            .map_or(-1, |spec| spec.stop_ns);
                        Some((child, token, stop_ns))
                    }
                    _ => None,
                }
            };
            let Some((child, token, stop_ns)) = entry else {
                return true;
            };
            // A crash below that the stopping subtree can no longer rule on
            // joins the record this group answers first, whether the group
            // brings the subtree back or leaves it down.
            if let Some(&(_, record)) = group.failures.first() {
                crate::exit_status::hand_over_subtree(token, record);
            }
            let control =
                crate::lifetime::local_handles::current_supervisor_control_for_raw(token, child);
            if let Some(control) = &control {
                control.record_group_stop(Arc::clone(&group.shared));
            }
            if let Some(completion) =
                crate::lifetime::local_handles::current_supervisor_completion(token)
            {
                retain_child_completion(sup, Arc::clone(&completion));
                completion.wake_on_finish(&group.waker);
                group
                    .stopping
                    .push(child_stop::ChildStop::nested(completion));
            }
            stop_detached_nested_supervisor(sup, child, token, stop_ns);
            // An actor this supervisor's own group restart already stopped
            // now stops for this group too.
            group.shared.wake_waits();
        }
    }
    true
}

/// Stop a nested supervisor that a group restart detached from its parent's
/// roster. The claim makes it an independent root, so a teardown that has to
/// hand it back still reaches canonical cleanup; the stop runs off the
/// parent's turn.
fn stop_detached_nested_supervisor(
    parent: *mut HewSupervisor,
    child: *mut HewSupervisor,
    token: crate::lifetime::local_handles::HewLocalPidId,
    stop_ns: i64,
) {
    // SAFETY: the dispatch owner retains the parent through this handoff.
    let parent_token = unsafe { (*parent).local_pid_id };
    if let (Some(parent), Some(child)) = (
        crate::lifetime::local_handles::current_supervisor_control_for_raw(parent_token, parent),
        crate::lifetime::local_handles::current_supervisor_control_for_raw(token, child),
    ) {
        child.inherit_stop_deadline(parent, stop_ns);
    }
    // Admission closes only once runtime cleanup has joined every worker, so
    // a supervisor turn that reaches here is always admitted.
    let Some(teardown) = crate::lifetime::local_handles::begin_current_supervisor_teardown() else {
        stall_note!("a nested stop found teardown admission closed");
        return;
    };
    // SAFETY: pointer and token are one entry detached under the roster lock.
    let claimed = unsafe { claim_nested_supervisor_for_detach(child, token) };
    stall_note!("a nested stop claimed its supervisor: {claimed}");
    if claimed {
        // The claim makes this path the unique owner, so the allocation stays
        // live until the deferred stop reclaims it.
        request_supervisor_shutdown(child);
        // SAFETY: the claim above is the unique teardown authority.
        unsafe { finish_claimed_supervisor(child, false, teardown) };
    }
    #[cfg(test)]
    order_hooks::hit(order_hooks::Point::NestedStopBegun, parent as usize);
}

/// Spawn every role of a group restart; whether all of them came back.
///
/// # Safety
/// `sup` remains live throughout the spawns.
unsafe fn restart_group(sup: *mut HewSupervisor, roles: &[RestartChildRole]) -> bool {
    let mut complete = true;
    for &role in roles {
        if !crate::program_end::permits_restart() {
            return false;
        }
        complete &= match role {
            RestartChildRole::Actor(identity) => {
                // SAFETY: the stable identity refuses any concurrent retirement.
                !unsafe { restart_child_from_spec_expected(sup, 0, Some(identity)) }.is_null()
            }
            RestartChildRole::Supervisor { index, .. } => {
                // SAFETY: the parent dispatch owns the nested roster throughout restart.
                !unsafe { restart_child_supervisor_from_spec(sup, index) }.is_null()
            }
        };
    }
    complete
}

/// The ruling a group restart reaches once its spawns ran: a restart that left
/// the failed role empty stops this supervisor and escalates.
///
/// # Safety
/// `sup` is live; no roster reference is held.
pub(super) unsafe fn group_restart_ruling(
    sup: *mut HewSupervisor,
    restarted: bool,
    record: FaultRecord,
) -> FaultRuling {
    if !restarted {
        // A supervisor already stopping (a requested stop cancelled the
        // restart, or it gave up before) has no failure of its own to
        // report: it neither escalates nor charges its parent (spec 5.10.3).
        // SAFETY: the caller keeps `sup` live for this scalar read.
        if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
            return FaultRuling::Unrecovered;
        }
        return stop_and_maybe_escalate(sup, record);
    }
    notify_restart(sup);
    FaultRuling::Handled
}

/// Restart children after checking the supervisor restart budget, and report
/// whether the failed child was actually recovered.
///
/// `restart_child_from_spec_expected` is nullable: it refuses when the spec was
/// retired, when the exact template generation it leased no longer publishes,
/// or when the spawn itself fails. A null there means the crashed child is
/// gone and nothing replaced it — the recovery this supervisor attempted did
/// not happen — so it takes the same `stop_and_maybe_escalate` route as the
/// nested-supervisor path's null restart, and reports `Unrecovered`. Ignoring
/// the result (and notifying restart waiters unconditionally) reported a
/// recovery that never occurred.
///
/// # Safety
///
/// `sup` must be valid.
pub(crate) unsafe fn restart_with_budget_and_strategy(
    sup: *mut HewSupervisor,
    failed_identity: u64,
    record: FaultRecord,
) -> FaultRuling {
    // SAFETY: caller keeps the allocation live; these scalar policy fields are
    // immutable after construction.
    let (strategy, max_restarts, window_ns) =
        unsafe { ((*sup).strategy, (*sup).max_restarts, (*sup).window_ns) };
    let sup_actor_id = supervisor_actor_id(sup);
    let (failed_index, recent) = {
        // SAFETY: caller keeps `sup` live; budget bookkeeping and roster
        // snapshot are serialized with dynamic roster mutation.
        let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard serializes this scoped mutable supervisor access.
        let s = &mut *guard;
        let Some(failed_index) = s
            .child_specs
            .iter()
            .position(|spec| spec.identity == failed_identity)
        else {
            // Dynamic removal retired the spec: no entry left to restart.
            return FaultRuling::Unrecovered;
        };
        if let Some(role) = taken_in(s, failed_identity) {
            // The crash joins the group restart that took the role, which
            // charged the budget once already (spec 5.3, 5.4).
            drop(guard);
            // SAFETY: the dispatch retains the supervisor.
            return unsafe { restart_children_for_strategy(sup, strategy, role, record) };
        }
        let recent = restart_within_window(window_ns, &s.restart_times);
        if recent < max_restarts {
            record_restart(&mut s.restart_times, max_restarts);
            publish_charged_roles(sup, s, strategy, RestartChildRole::Actor(failed_identity));
        }
        (failed_index, recent)
    };

    if recent >= max_restarts {
        // Observability (AFTER the max-restart-intensity decision, BEFORE the
        // escalate): record that the budget was exhausted, carrying the
        // within-window restart count, capped at the signed trace field's limit.
        crate::tracing::record_supervisor_event(
            sup_actor_id,
            crate::tracing::SPAN_SUPERVISOR_MAX_RESTARTS,
            i32::try_from(recent).unwrap_or(i32::MAX),
        );
        super::lifecycle::report_giveup(
            sup,
            super::lifecycle::GiveupChild::Actor(failed_index),
            recent,
        );
        // SAFETY: caller keeps `sup` live; no roster reference crosses this
        // cancellation/escalation operation.
        return stop_and_maybe_escalate(sup, record);
    }

    crate::observe::record_actor_restart();
    // Observability (AFTER the restart decision is taken): record the restart,
    // carrying the restart strategy in the discriminator. Read-only side
    // effect; never gates control flow.
    crate::tracing::record_supervisor_event(
        sup_actor_id,
        crate::tracing::SPAN_SUPERVISOR_RESTART,
        strategy,
    );

    // SAFETY: the dispatch retains the supervisor. Carry the identity
    // across the unlock, since the index may be reused after retirement.
    unsafe {
        restart_children_for_strategy(
            sup,
            strategy,
            RestartChildRole::Actor(failed_identity),
            record,
        )
    }
}

/// Restart an exhausted child supervisor subtree after checking the parent's
/// restart budget. Child-supervisor recovery is only available when the child
/// was registered with an init fn.
///
/// This is the PARENT'S RULING on a record its child escalated. A subtree this
/// parent successfully restarts CLEARS that record: nested budget exhaustion
/// followed by a recovery here is not a terminal fault, because the tree did
/// what a tree is for. Failing here escalates the same record further up, or
/// settles it when this is the root.
///
/// # Safety
///
/// `sup` must be valid and `failed_index` must be within `child_supervisors`.
pub(crate) unsafe fn restart_child_supervisor_after_failure(
    sup: *mut HewSupervisor,
    failed_index: usize,
    record: FaultRecord,
) -> FaultRuling {
    let delayed = {
        // SAFETY: dispatch retains the parent; policy evaluation is scalar only.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        roster
            .child_supervisor_specs
            .get_mut(failed_index)
            .and_then(Option::as_mut)
            .filter(|spec| {
                spec.backoff.selected()
                    && restart_policy_restarts(
                        spec.restart_policy,
                        crate::internal::types::ActorEndReason::Crashed,
                    )
            })
            .map(|spec| {
                // SAFETY: restart window is immutable throughout the parent lifetime.
                let window = unsafe { (*sup).window_ns };
                spec.backoff.advance(monotonic_time_ns(), window);
                (spec.identity, spec.backoff.delay_ns)
            })
    };
    if let Some((identity, delay)) = delayed {
        // SAFETY: this dispatch retains the parent through timer admission.
        return unsafe {
            arm_backoff_restart(sup, identity, delay, record, supervisor_actor_id(sup))
        };
    }
    // SAFETY: forwarded from the retained dispatch.
    unsafe { restart_child_supervisor_with_budget(sup, failed_index, record) }
}

/// Retire the failed subtree of a `temporary` nested role: the role stays
/// down, and the supervisor that gave up stops what it still holds and ends,
/// as one a restart replaces does. Whether the role is temporary.
///
/// # Safety
/// `sup` is live; no roster reference is held.
unsafe fn retire_temporary_subtree(sup: *mut HewSupervisor, failed_index: usize) -> bool {
    let detached = {
        // SAFETY: forwarded from this function's contract.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let Some(spec) = roster
            .child_supervisor_specs
            .get_mut(failed_index)
            .and_then(Option::as_mut)
            .filter(|spec| spec.restart_policy == RESTART_TEMPORARY)
        else {
            return false;
        };
        spec.spent = true;
        let stop_ns = spec.stop_ns;
        let child = roster.child_supervisors[failed_index];
        if child.is_null() {
            None
        } else {
            let token = roster.child_supervisor_tokens[failed_index];
            let slot = role_book::Slot::nested(u32::try_from(failed_index).unwrap_or(u32::MAX));
            // SAFETY: the caller keeps the parent alive; roster then book.
            let book = unsafe { &(*sup).book };
            book.write(slot, role_book::Event::Ruled(role_book::Outcome::Declined));
            if let Some(occupant) = book.nested_occupant(slot, token) {
                book.write(slot, role_book::Event::Vacated(occupant, None));
            }
            roster.child_supervisors[failed_index] = ptr::null_mut();
            roster.child_supervisor_tokens[failed_index] =
                crate::lifetime::local_handles::HewLocalPidId::INVALID;
            Some((child, token, stop_ns))
        }
    };
    if let Some((child, token, stop_ns)) = detached {
        retain_nested_completion(sup, token);
        stop_detached_nested_supervisor(sup, child, token, stop_ns);
        notify_restart(sup);
    }
    true
}

/// Apply the existing budget and strategy after any selected delay has elapsed.
pub(crate) unsafe fn restart_child_supervisor_with_budget(
    sup: *mut HewSupervisor,
    failed_index: usize,
    record: FaultRecord,
) -> FaultRuling {
    // SAFETY: these policy scalars are immutable after construction.
    let (max_restarts, window_ns, strategy) =
        unsafe { ((*sup).max_restarts, (*sup).window_ns, (*sup).strategy) };
    let sup_actor_id = supervisor_actor_id(sup);
    // SAFETY: forwarded from this function's contract.
    if unsafe { retire_temporary_subtree(sup, failed_index) } {
        // A temporary subtree is declared never to come back: its failure is
        // ruled as the program asked.
        return FaultRuling::Accepted;
    }
    let (restartable, recent, max_restarts, sup_actor_id, strategy) = {
        // SAFETY: caller keeps `sup` live; nested-roster validation and budget
        // bookkeeping are one synchronized snapshot.
        let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard serializes this scoped mutable supervisor access.
        let s = &mut *guard;
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_tokens.len());
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_specs.len());
        let spec = s
            .child_supervisor_specs
            .get(failed_index)
            .and_then(Option::as_ref);
        let restartable = spec.is_some();
        if let Some(role) = spec.and_then(|spec| taken_in(s, spec.identity)) {
            // The escalation joins the group restart that took the subtree,
            // which charged the budget once already (spec 5.3, 5.4).
            drop(guard);
            // SAFETY: the caller keeps `sup` live through the join.
            return unsafe { restart_children_for_strategy(sup, strategy, role, record) };
        }
        let recent = if restartable {
            restart_within_window(window_ns, &s.restart_times)
        } else {
            0
        };
        if restartable && recent < max_restarts {
            record_restart(&mut s.restart_times, max_restarts);
            if let Some(identity) = spec.map(|spec| spec.identity) {
                let failed = RestartChildRole::Supervisor {
                    index: failed_index,
                    identity,
                };
                publish_charged_roles(sup, s, strategy, failed);
            }
        }
        (restartable, recent, max_restarts, sup_actor_id, strategy)
    };

    if !restartable {
        // SAFETY: no roster reference crosses cancellation/escalation.
        return stop_and_maybe_escalate(sup, record);
    }

    if recent >= max_restarts {
        // Observability (AFTER the max-restart-intensity decision): record
        // budget exhaustion on the child-supervisor recovery path too.
        crate::tracing::record_supervisor_event(
            sup_actor_id,
            crate::tracing::SPAN_SUPERVISOR_MAX_RESTARTS,
            i32::try_from(recent).unwrap_or(i32::MAX),
        );
        super::lifecycle::report_giveup(
            sup,
            super::lifecycle::GiveupChild::Supervisor(failed_index),
            recent,
        );
        // SAFETY: no roster reference crosses cancellation/escalation.
        return stop_and_maybe_escalate(sup, record);
    }

    crate::observe::record_actor_restart();
    // Observability (AFTER the restart decision): record the child-supervisor
    // subtree restart, carrying the strategy discriminator.
    crate::tracing::record_supervisor_event(
        sup_actor_id,
        crate::tracing::SPAN_SUPERVISOR_RESTART,
        strategy,
    );

    // SAFETY: `failed_index` is validated above and `sup` is the live parent
    // supervisor whose child-supervisor slot we are replacing.
    let failed = {
        // SAFETY: this dispatch retains the parent and the roster protects its spec.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let Some(spec) = roster
            .child_supervisor_specs
            .get(failed_index)
            .and_then(Option::as_ref)
        else {
            drop(roster);
            return stop_and_maybe_escalate(sup, record);
        };
        RestartChildRole::Supervisor {
            index: failed_index,
            identity: spec.identity,
        }
    };
    // SAFETY: the parent dispatch retains the live supervisor across this
    // strategy. A restored subtree recovers the escalated record here.
    unsafe { restart_children_for_strategy(sup, strategy, failed, record) }
}

/// Apply the restart strategy after a child failure, then settle that
/// failure's process exit-status record.
///
/// This is the ONE place a supervised crash's disposition becomes final.
/// [`decide_child_failure`] holds the whole decision — every give-up path
/// returns [`FaultRuling::Unrecovered`] through it rather than
/// returning early past the accounting — so "did a supervisor handle this
/// fault?" is answered structurally, at a single point, instead of at each of
/// the eight places the old body could `return`.
///
/// The settle is paired with the `open_supervised_fault` the crash site
/// performed before notifying this supervisor, so it runs exactly when
/// `crashed` is true.
///
/// # Safety
///
/// `sup` must be valid.
unsafe fn apply_restart(
    sup: *mut HewSupervisor,
    failed_identity: u64,
    end_reason: crate::internal::types::ActorEndReason,
    gone: bool,
    crash_code: c_int,
    record: FaultRecord,
    native_action: Option<i32>,
) {
    // SAFETY: forwarded unchanged to the decision funnel.
    let ruling = unsafe {
        decide_child_failure(
            sup,
            failed_identity,
            end_reason,
            gone,
            crash_code,
            record,
            native_action,
        )
    };
    if end_reason == crate::internal::types::ActorEndReason::Crashed {
        // ORDER: the ruling above has already published the slot state — a
        // restarted child, or a spent spec that classifies Dead. Settling
        // clears the role attribution, and only then are waiters released, so a
        // barrier can never be woken into a role whose ruling is still landing.
        crate::exit_status::settle_supervised_fault(record, ruling);
    }
    // A role that is not coming back settles once its slot is vacant, so every
    // end wakes the restart waits, not only a crash.
    wake_restart_waiters(sup);
}

/// Arm a backoff restart for one child and rule on the attempt.
///
/// Arming TRANSFERS `record` to the timer: the restart's effect when it fires
/// is the ruling, so a successful arm reports [`FaultRuling::ArmedForRestart`].
/// A REFUSED arm is terminal. No timer exists to fire, so nothing will ever
/// refill the slot; left unspent it classifies `Transient(Restarting)` — a
/// restart that is not coming — which every caller reads as "wait". Retiring
/// the role is the fail-closed answer.
///
/// # Safety
///
/// `sup` must be valid and stay live across the arm.
unsafe fn arm_backoff_restart(
    sup: *mut HewSupervisor,
    spec_identity: u64,
    delay_ns: u64,
    record: FaultRecord,
    sup_actor_id: u64,
) -> FaultRuling {
    // A role a pending group restart has taken, still live when it crashed,
    // comes back with the group: its crash joins the group, so no delay
    // restarts the role or charges the budget again (spec 5.3, 5.4).
    if let Some(role) = taken_role(sup, spec_identity) {
        rule_spec(
            sup,
            spec_identity,
            role_book::Event::Ruled(role_book::Outcome::Restart),
        );
        // SAFETY: the caller keeps `sup` live through the join.
        return unsafe { restart_children_for_strategy(sup, (*sup).strategy, role, record) };
    }
    crate::tracing::record_supervisor_event(
        sup_actor_id,
        crate::tracing::SPAN_SUPERVISOR_BACKOFF,
        i32::try_from(delay_ns / 1_000_000).unwrap_or(i32::MAX),
    );
    // Scheduling retains its own timer lease and carries the stable child
    // identity, never an index.
    if schedule_delayed_restart(
        sup,
        spec_identity,
        std::time::Duration::from_nanos(delay_ns),
        record,
    ) {
        rule_spec(
            sup,
            spec_identity,
            role_book::Event::Ruled(role_book::Outcome::Delay(ChildSlotReason::BackoffDelay)),
        );
        FaultRuling::ArmedForRestart
    } else {
        mark_child_spec_spent(sup, spec_identity);
        FaultRuling::Unrecovered
    }
}

/// The role with `identity`, if the group restart still stopping its roles
/// has taken it, as the roster's published set says whether or not a dispatch
/// holds the group. A crash of such a role joins the group and charges
/// nothing more (spec 5.3, 5.4). A crash of a replacement
/// the group has started is a new failure, and a crash of a role the group
/// had not taken widens it and is charged.
fn taken_role(sup: *mut HewSupervisor, identity: u64) -> Option<RestartChildRole> {
    // SAFETY: the caller keeps `sup` live; the guard ends with this function.
    taken_in(&unsafe { &(*sup).roster }.lock_or_recover(), identity)
}

/// Publish the roles a charged restart of `failed` takes, under the lock
/// that charged it, so a sibling's crash ruled before the group exists still
/// finds its role taken. A group already pending publishes its own at the
/// take.
fn publish_charged_roles(
    sup: *mut HewSupervisor,
    roster: &mut super::SupervisorRoster,
    strategy: c_int,
    failed: RestartChildRole,
) {
    if roster.pending_group_restart.is_some() || roster.taking.is_some() {
        return;
    }
    let chosen = super::restart_policy::choose_roles(&strategy_roles(roster), strategy, failed);
    if !chosen.is_empty() {
        // SAFETY: the caller keeps `sup` live; its direct id is immutable.
        let supervisor = unsafe { (*sup).local_pid_id };
        roster.taking = Some(super::GroupStop::new(supervisor, chosen));
    }
}

/// [`taken_role`] under a roster guard the caller holds.
pub(super) fn taken_in(
    roster: &super::SupervisorRoster,
    identity: u64,
) -> Option<RestartChildRole> {
    let found = roster
        .taking
        .as_ref()?
        .roles
        .lock_or_recover()
        .iter()
        .copied()
        .find(|role| role.identity() == identity);
    found
}

/// Decide whether this supervisor recovers a child failure.
///
/// Returns [`FaultRuling::Handled`] only when this supervisor owns
/// the outcome — it restarted the child, scheduled a restart, or escalated to a
/// parent that now owns the decision. A policy the program declared, a
/// `temporary` child or a hook answering `GiveUp`, is [`FaultRuling::Accepted`]:
/// the child stays down as asked. A tripped circuit breaker is a recovery that
/// failed and is `Unrecovered`. `Escalate` at a root with no parent fails the
/// whole tree: the root stops and requests the program's shutdown.
///
/// A non-crash exit (a graceful stop) is not a fault at all; the caller does not
/// settle anything for it, so this function's return value is ignored there.
///
/// # Safety
///
/// `sup` must be valid.
unsafe fn decide_child_failure(
    sup: *mut HewSupervisor,
    failed_identity: u64,
    end_reason: crate::internal::types::ActorEndReason,
    gone: bool,
    crash_code: c_int,
    record: FaultRecord,
    native_action: Option<i32>,
) -> FaultRuling {
    let crashed = end_reason == crate::internal::types::ActorEndReason::Crashed;
    let (spec_identity, sup_actor_id) = {
        // SAFETY: caller keeps `sup` live; the roster serializes crash accounting.
        let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard serializes this scoped mutable roster access.
        let s = &mut *guard;
        let sup_actor_id = supervisor_actor_id(sup);
        let Some(spec) = s
            .child_specs
            .iter_mut()
            .find(|candidate| candidate.identity == failed_identity)
        else {
            // The spec was retired (dynamic removal) before this event was
            // dispatched: no roster entry remains to restart, so nothing will
            // recover the crash.
            return FaultRuling::Unrecovered;
        };
        if crashed {
            circuit_breaker_record_crash(spec, crash_code, sup_actor_id);
        }
        (spec.identity, sup_actor_id)
    };

    match native_action {
        // The hook chose to leave the child down. Nothing restarts it, so the
        // slot is spent, and the crash was ruled on as the program asked.
        Some(CRASH_ACTION_GIVE_UP) => {
            mark_child_spec_spent(sup, spec_identity);
            return FaultRuling::Accepted;
        }
        Some(CRASH_ACTION_ESCALATE) => {
            // This supervisor gives the failure up as one whose budget ran
            // out does: it stops and escalates once (spec 5.5, 5.8). The
            // record transfers only if a live parent accepts it. Past the
            // root the tree fails and the program is asked to stop, and the
            // child's role is spent.
            // The tree's end is ruled before the spent role wakes anyone
            // waiting on it, so a waiter finds the whole tree ending.
            let ruling = stop_and_maybe_escalate(sup, record);
            // SAFETY: the caller keeps `sup` live; only non-roster parent state
            // is inspected after the roster guard has been released.
            if unsafe { (*sup).parent().is_null() } {
                mark_child_spec_spent(sup, spec_identity);
            }
            return ruling;
        }
        _ => {}
    }

    let delay_ns = {
        // SAFETY: caller keeps `sup` live; find the stable identity again so a
        // concurrent swap-remove cannot apply policy to a sibling.
        let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard serializes this scoped mutable roster access.
        let s = &mut *guard;
        let Some(spec) = s
            .child_specs
            .iter_mut()
            .find(|candidate| candidate.identity == spec_identity)
        else {
            // Retired between the callback and the policy read; same reasoning
            // as the first lookup above.
            return FaultRuling::Unrecovered;
        };

        if crashed {
            // SAFETY: the restart window is immutable while this parent lives.
            let window_ns = unsafe { (*sup).window_ns };
            spec.backoff.advance(monotonic_time_ns(), window_ns);
        }
        let declared = !gone && !restart_policy_restarts(spec.restart_policy, end_reason);
        if gone || declared || !circuit_breaker_should_restart(spec, sup_actor_id) {
            // Policy declines the restart: the role's book ruled it gone (a
            // requested end its restart kind does not bring back, or the
            // owner's end), a `temporary` child, or a circuit breaker that has
            // tripped. When the child STOPPED gracefully this is not a fault
            // and the caller settles nothing. A `temporary` child's crash was
            // ruled as the program declared; any other crash here is left
            // unrecovered. Either way the slot never refills, so spend it once
            // the guard is released.
            drop(guard);
            mark_child_spec_spent(sup, spec_identity);
            return if declared {
                FaultRuling::Accepted
            } else {
                FaultRuling::Unrecovered
            };
        }
        if restart_delay_allows_restart(spec) {
            None
        } else {
            Some(
                spec.backoff
                    .next_restart_time_ns
                    .saturating_sub(monotonic_time_ns()),
            )
        }
    };

    if let Some(delay_ns) = delay_ns {
        // SAFETY: the caller keeps `sup` live across the arm and its ruling.
        return unsafe { arm_backoff_restart(sup, spec_identity, delay_ns, record, sup_actor_id) };
    }

    rule_spec(
        sup,
        spec_identity,
        role_book::Event::Ruled(role_book::Outcome::Restart),
    );
    // SAFETY: budget/strategy resolves the stable identity under the roster
    // lock and refuses if dynamic removal retired it.
    unsafe { restart_with_budget_and_strategy(sup, spec_identity, record) }
}

/// The supervisor's [`HewSysDispatchFn`] — its SYSTEM entry point.
///
/// Registered as `HewActor.sys_dispatch`, never as `dispatch`, so it is
/// reachable ONLY from nodes dequeued with `Origin::Sys`. A `hew_actor_send`
/// to the supervisor's actor handle lands on the user queue and can never
/// arrive here, which is what makes a forged supervision event — the
/// `take_child_slot` + `hew_actor_free` of a LIVE child — unrepresentable
/// rather than merely gated.
///
/// The dispatch logic lives in `supervisor_sys_dispatch_impl` (which keeps the
/// early-`return` control flow).
pub(crate) unsafe extern "C-unwind" fn supervisor_sys_dispatch(
    ctx: *mut crate::execution_context::HewExecutionContext,
    state: *mut c_void,
    sys_msg: i32,
    data: *mut c_void,
    data_size: usize,
) -> *mut c_void {
    // SAFETY: forwards the caller's invariants unchanged to the impl.
    unsafe { supervisor_sys_dispatch_impl(ctx, state, sys_msg, data, data_size) };
    // Supervision events run to completion.
    ptr::null_mut()
}

/// Handle one `ChildStopped` / `ChildCrashed` system event.
///
/// Split out of `supervisor_sys_dispatch_impl` so the dispatch reads as a
/// routing table and this arm — which owns the crash record's routing to a
/// ruling — reads as one decision.
///
/// # Safety
///
/// `sup` must be the live supervisor backing this dispatch, and `data` must
/// point to at least `data_size` readable bytes.
pub(crate) unsafe fn dispatch_child_lifecycle_event(
    sup: *mut HewSupervisor,
    data: *mut c_void,
    data_size: usize,
) {
    if data.is_null() || data_size < std::mem::size_of::<ChildEvent>() {
        return;
    }
    // SAFETY: data is valid for at least sizeof(ChildEvent).
    let event = unsafe { &*data.cast::<ChildEvent>() };

    // TRACE-CONTEXT COMPLETENESS (S3, crash-recovery seam): a crash is
    // reported from `hew_actor_trap` (signal-handler context), so the
    // sys-message that woke this dispatch may carry an all-zero trace
    // context. Establish a sampled root HERE — in normal
    // supervisor-dispatch context, never in the trap — so the restart /
    // escalate / circuit spans emitted below (S2) parent under a real,
    // sampled trace id instead of an unsampled zero-parent fallback.
    crate::tracing::ensure_supervisor_trace_root();

    let idx = event.child_index as usize;
    // SAFETY: this dispatch keeps the supervisor live.
    let answer = unsafe { take_taken_answer(sup, event.child_id) };
    let Some(TakenChild {
        child,
        identity: spec_identity,
        native_action,
        gone,
    }) = take_child_slot_for_event(sup, idx, event.child_id, event.end_reason, event.crash_code)
    else {
        // The slot no longer names this child. A group restart that took it
        // and brings its role back rules on its crash, which joins the group
        // (spec 5.3). Otherwise (retired, a role that stays down, or a
        // supervisor that is stopping) the record reaches no authority.
        if event.exit_state == HewActorState::Crashed as c_int {
            let record = FaultRecord::from_raw(event.fault_record);
            // SAFETY: this dispatch keeps the supervisor live.
            // A crash hook that answered while a group held the slot rules
            // as it would have with the slot: `GiveUp` left the role down,
            // `Escalate` gives this supervisor up once, and `Restart` joins
            // the group (spec 5.3).
            // SAFETY: this dispatch keeps the supervisor live.
            let cancelled = unsafe { (*sup).cancelled.load(Ordering::Acquire) };
            if answer == Some(CRASH_ACTION_ESCALATE) && !cancelled {
                let ruling = stop_and_maybe_escalate(sup, record);
                crate::exit_status::settle_supervised_fault(record, ruling);
            } else if answer == Some(CRASH_ACTION_GIVE_UP)
                // SAFETY: this dispatch keeps the supervisor live.
                || !unsafe { join_group_restart(sup, idx, record) }
            {
                // A crash the program's policy declared leaves its role down
                // as asked. A group that took the slot and already started
                // the role again answered the crash; any other crash here
                // was not recovered.
                let ruling = if event.declared {
                    FaultRuling::Accepted
                } else if answer.is_none()
                    // SAFETY: this dispatch keeps the supervisor live.
                    && unsafe { role_came_back(sup, idx, event.child_id) }
                {
                    FaultRuling::Handled
                } else {
                    FaultRuling::Unrecovered
                };
                crate::exit_status::settle_supervised_fault(record, ruling);
            }
        }
        return;
    };

    if !child.is_null() {
        // Explicit provenance plus the retiring incarnation's atomic
        // `state_drop_consumed` bit are the typed-drop authority.
        // Crash escrow sets consumed only after actually consuming
        // state; pre-dispatch crashes, normal stops, init-thunk state
        // and clone-produced state retain their final-drop authority,
        // while shallow-template borrowers never acquire it.
        // SAFETY: child is quiescent and no longer referenced by its
        // supervisor slot.
        let _ = unsafe { actor::hew_actor_free(child) };
    }

    // SAFETY: this dispatch keeps the supervisor live through its ruling.
    unsafe {
        apply_restart(
            sup,
            spec_identity,
            event.end_reason,
            gone,
            event.crash_code,
            FaultRecord::from_raw(event.fault_record),
            native_action,
        );
    };
}

/// Record the crash hook's `action` for `actor`, which the event reporting
/// its crash rules by if a group restart takes the slot first. When a group
/// already took it, `GiveUp` spends the role at once, before the incarnation
/// finishes, so the group never rebuilds it (spec 5.3).
///
/// # Safety
/// `actor` is live and still retains its supervisor.
pub(crate) unsafe fn record_taken_crash_answer(actor: &HewActor, action: c_int) {
    let sup = actor.supervisor.cast::<HewSupervisor>();
    let Ok(index) = usize::try_from(actor.supervisor_child_index) else {
        return;
    };
    if sup.is_null() || !matches!(action, CRASH_ACTION_GIVE_UP | CRASH_ACTION_ESCALATE) {
        return;
    }
    let identity = {
        // SAFETY: the actor retains its supervisor.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let held = roster
            .children
            .get(index)
            .is_some_and(|child| ptr::eq(*child, actor));
        roster.taken_answers.push((actor.id, action));
        if held {
            return;
        }
        roster.child_specs.get(index).map(|spec| spec.identity)
    };
    if let (CRASH_ACTION_GIVE_UP, Some(identity)) = (action, identity) {
        mark_child_spec_spent(sup, identity);
    }
}

/// Take the recorded hook answer of the taken incarnation `child_id`.
///
/// # Safety
/// `sup` is live.
unsafe fn take_taken_answer(sup: *mut HewSupervisor, child_id: u64) -> Option<c_int> {
    // SAFETY: forwarded from this function's contract.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    let at = roster
        .taken_answers
        .iter()
        .position(|(id, _)| *id == child_id)?;
    Some(roster.taken_answers.swap_remove(at).1)
}

/// Whether actor role `index`, which `child_id` left, holds a later
/// incarnation of a supervisor still running it.
///
/// # Safety
/// `sup` is the live supervisor backing this dispatch.
unsafe fn role_came_back(sup: *mut HewSupervisor, index: usize, child_id: u64) -> bool {
    // SAFETY: the caller keeps `sup` live; the guard ends with this function.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: as above.
    let (cancelled, running) = unsafe {
        (
            (*sup).cancelled.load(Ordering::Acquire),
            (*sup).running.load(Ordering::Acquire) != 0,
        )
    };
    if cancelled || !running || roster.child_specs.get(index).is_none_or(|spec| spec.spent) {
        return false;
    }
    roster.children.get(index).is_some_and(|child| {
        // SAFETY: a child the roster names stays live while its guard is held.
        !child.is_null() && unsafe { (**child).id } != child_id
    })
}

/// Join the crash `record` of the incarnation that left actor role `index` to
/// the pending group restart that took the role and starts it again. Whether
/// the group took it over.
///
/// # Safety
/// `sup` is the live supervisor backing this dispatch.
unsafe fn join_group_restart(sup: *mut HewSupervisor, index: usize, record: FaultRecord) -> bool {
    if !record.is_some() {
        return false;
    }
    // SAFETY: the caller keeps `sup` live; the guard ends with this function.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    // A stop that cancels the supervisor settles the group's records under
    // this lock after publishing the cancellation, so a record joined here
    // is settled by the group or by that stop.
    // SAFETY: as above.
    if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
        return false;
    }
    let Some(role) = roster
        .child_specs
        .get(index)
        .filter(|spec| !spec.spent)
        .map(|spec| RestartChildRole::Actor(spec.identity))
    else {
        return false;
    };
    let Some(group) = roster.pending_group_restart.as_mut() else {
        return false;
    };
    if !group.shared.roles.lock_or_recover().contains(&role) {
        return false;
    }
    group.failures.push((role, record));
    true
}

/// Resume the pending group restart once every incarnation it stopped has
/// finished, and rule on every record it answers.
///
/// # Safety
///
/// `sup` must be the live supervisor backing this dispatch.
pub(crate) unsafe fn dispatch_group_restart(sup: *mut HewSupervisor) {
    // SAFETY: the dispatch keeps `sup` live; the guard ends with this statement.
    let pending = unsafe { &(*sup).roster }
        .lock_or_recover()
        .pending_group_restart
        .take();
    stall_note!(
        "{} looks at its group: {}",
        lifecycle::supervisor_label(sup),
        pending.as_ref().map_or_else(
            || String::from("none"),
            |group| format!(
                "stopping={} construction={}",
                group.stopping.len(),
                group.construction.is_some()
            )
        )
    );
    let Some(mut group) = pending else {
        return;
    };
    group.readiness.clear();
    if !group.advance_stops() {
        // SAFETY: the dispatch keeps `sup` live for this roster update.
        unsafe { return_group_restart(sup, group) };
        return;
    }
    if !crate::program_end::permits_restart() {
        // A shutdown cut began while the group stopped its siblings or
        // constructed replacements: drain any live constructor invocation
        // before abandoning the restart so failures stay unrecovered.
        if let Some(construction) = group.construction.as_mut() {
            group.readiness.clear();
            // SAFETY: this serialized dispatch keeps `sup` live and owns `group`.
            if !unsafe { construction.drain_cancelled(sup) } {
                // SAFETY: the dispatch keeps `sup` live for this roster update.
                unsafe { return_group_restart(sup, group) };
                return;
            }
            group.construction.take();
        }
        group.abandon();
        wake_restart_waiters(sup);
        return;
    }
    crate::tracing::ensure_supervisor_trace_root();
    // SAFETY: the dispatch keeps `sup` live through the stops and spawns; the
    // strategy is immutable after construction.
    let Some((restarted, failures)) =
        (unsafe { advance_group_restart(sup, (*sup).strategy, group) })
    else {
        return;
    };
    // SAFETY: no roster reference crosses cancellation/escalation.
    unsafe { settle_group_restart(sup, restarted, failures) };
    wake_restart_waiters(sup);
}

/// Retire only the incarnation named by a normal-stop notification.
pub(crate) unsafe fn dispatch_child_supervisor_stopped(
    sup: *mut HewSupervisor,
    event: &ChildSupervisorStopped,
) {
    let index = event.supervisor_index as usize;
    let restart = {
        // SAFETY: dispatch retains the parent throughout this roster transition.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        if roster.child_supervisor_tokens.get(index).copied() != Some(event.child_token) {
            return;
        }
        let Some(spec) = roster
            .child_supervisor_specs
            .get_mut(index)
            .and_then(Option::as_mut)
        else {
            return;
        };
        let restart = restart_policy_restarts(
            spec.restart_policy,
            crate::internal::types::ActorEndReason::Stopped,
        );
        spec.spent = !restart;
        let slot = role_book::Slot::nested(event.supervisor_index);
        // SAFETY: dispatch retains the parent; roster then book.
        let book = unsafe { &(*sup).book };
        book.write(
            slot,
            role_book::Event::Ruled(if restart {
                role_book::Outcome::Restart
            } else {
                role_book::Outcome::Declined
            }),
        );
        // The ended supervisor may already be freed: the book names it by
        // its token.
        if let Some(occupant) = book.nested_occupant(slot, event.child_token) {
            book.write(slot, role_book::Event::Vacated(occupant, None));
        }
        roster.child_supervisors[index] = ptr::null_mut();
        roster.child_supervisor_tokens[index] =
            crate::lifetime::local_handles::HewLocalPidId::INVALID;
        restart
    };
    retain_nested_completion(sup, event.child_token);
    if restart {
        // SAFETY: the notification named this parent's retained declaration.
        unsafe { restart_child_supervisor_with_budget(sup, index, FaultRecord::NONE) };
    } else {
        notify_restart(sup);
    }
}
