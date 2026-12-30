#!/usr/bin/env python3
"""Require a counterexample for one implementation defect per new guarantee."""

from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from queue import SimpleQueue
import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
from run import command

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "proofs"))
import anchors  # noqa: E402

PROOFS = Path(__file__).resolve().parent
# name, feature, source, defect, replacement, optional harness filter
MUTATIONS = [
    (
        "one_shot_custody",
        "one_shot",
        "timer_actor/protocol.rs",
        "self.phase = Phase::Fired;",
        "self.phase = Phase::Scheduled;",
        "one_shot_inductive_custody",
    ),
    (
        "one_shot_duplicate_start",
        "one_shot",
        "timer_actor/protocol.rs",
        "Phase::Scheduled | Phase::Started | Phase::Cancelled | Phase::Overdue => false,",
        "Phase::Started => true, Phase::Scheduled | Phase::Cancelled | Phase::Overdue => false,",
        "one_shot_inductive_custody",
    ),
    (
        "one_shot_reopen",
        "one_shot",
        "timer_actor/protocol.rs",
        "Phase::Fired => Phase::Disarmed,",
        "Phase::Fired | Phase::Started => Phase::Disarmed,",
        "one_shot_inductive_custody",
    ),
    (
        "one_shot_lost_fault",
        "one_shot",
        "timer_actor/protocol.rs",
        "self.0.discarded();",
        "// Deliberately lose the unconsumed delivery claim.",
        "one_shot_firing_cancel",
    ),
    (
        "one_shot_unobligated_loss_open",
        "one_shot",
        "timer_actor/protocol.rs",
        "                    Phase::Cancelled\n                };\n                Some(obligated)",
        "                    Phase::Fired\n                };\n                Some(obligated)",
        "one_shot_inductive_custody",
    ),
    (
        "one_shot_deadline_retires_disarmed",
        "one_shot",
        "timer_actor/protocol.rs",
        "Phase::Disarmed if discarded =>",
        "Phase::Disarmed =>",
        "one_shot_firing_cancel",
    ),
    (
        "one_shot_discarded_disarmed_open",
        "one_shot",
        "timer_actor/protocol.rs",
        "            Phase::Disarmed if discarded => {\n                self.phase = Phase::Cancelled;",
        "            Phase::Disarmed if discarded => {",
        "one_shot_inductive_custody",
    ),
    (
        "one_shot_deadline_ignored",
        "one_shot",
        "timer_actor/protocol.rs",
        "            Phase::Fired if self.deadline.is_some_and(|deadline| now >= deadline) => {",
        "            Phase::Fired if self.deadline.is_some_and(|deadline| now > deadline) => {",
        "one_shot_inductive_custody",
    ),
    (
        "periodic_initial_publish",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "    let wheel_handle = unsafe {\n        timer_wheel_schedule_precise_handle(\n            tw,\n            crate::timer_deadline::Deadline::from_nanos(next_fire_ns),\n            periodic_timer_cb,\n            data,\n        )\n    };",
        "    drop(pending);\n    let wheel_handle = unsafe {\n        timer_wheel_schedule_precise_handle(\n            tw,\n            crate::timer_deadline::Deadline::from_nanos(next_fire_ns),\n            periodic_timer_cb,\n            data,\n        )\n    };\n    pending = ctx.pending.lock().unwrap_or_else(std::sync::PoisonError::into_inner);",
        "initial_fire",
    ),
    (
        "periodic_rearm_cancel",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "if ctx.cancelled.load(Ordering::SeqCst) {\n        drop(pending);",
        "if false && ctx.cancelled.load(Ordering::SeqCst) {\n        drop(pending);",
        "cancel_fire",
    ),
    (
        "periodic_flight_claim",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "ctx.in_flight.store(true, Ordering::SeqCst);",
        "// Deliberately fail to publish callback actor access.",
        "cancel_fire",
    ),
    (
        "periodic_flight_drain",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "while self.in_flight.load(Ordering::SeqCst) {",
        "while false && self.in_flight.load(Ordering::SeqCst) {",
        "cancel_fire",
    ),
    (
        "periodic_cancel_publication",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "self.cancelled.store(true, Ordering::SeqCst);",
        "self.cancelled.store(false, Ordering::SeqCst);",
        "cancel_fire",
    ),
    (
        "periodic_context_release",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "            drop(unsafe { Arc::from_raw(data.cast::<PeriodicCtx>()) });",
        "            let _ = data; // Deliberately retain the wheel reference.",
        "double_cancel",
    ),
    (
        "periodic_skip_slots",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "cursor_ns.saturating_sub(fired_ns) / ctx.interval_ns + 1;",
        "{ let _ = cursor_ns; 1 };",
        "late_phase",
    ),
    (
        "periodic_slot_at_cursor",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "cursor_ns.saturating_sub(fired_ns) /",
        "cursor_ns.saturating_sub(fired_ns + 1) /",
        "late_phase",
    ),
    (
        "periodic_slot_to_come",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "cursor_ns.saturating_sub(fired_ns) / ctx.interval_ns + 1;",
        "cursor_ns.saturating_sub(fired_ns) / ctx.interval_ns + 2;",
        "late_phase",
    ),
    (
        "periodic_phase",
        "periodic_loom",
        "timer_periodic/entry.rs",
        "fired_ns.saturating_add(ctx.interval_ns.saturating_mul(slots));",
        "cursor_ns.saturating_add(ctx.interval_ns.saturating_mul(slots.min(1)));",
        "late_phase",
    ),
    (
        "reactor_wake",
        "reactor_loom",
        "reactor_wait.rs",
        "        wake();",
        "        drop(wake);",
        "earlier_insert",
    ),
    (
        "reactor_recheck",
        "reactor_loom",
        "reactor_wait.rs",
        "let again = driver.next_deadline();",
        "let again = None;",
        "empty_insert",
    ),
    (
        "reactor_saturation",
        "reactor_loom",
        "reactor_wait.rs",
        " || limit == u64::MAX - 1",
        "",
        "saturated_insert",
    ),
    (
        "reactor_idle_spin",
        "reactor_loom",
        "reactor_wait.rs",
        "return deadline.map(|d| d.remaining(driver.now()));",
        "return Some(deadline.map_or(Duration::ZERO, |d| d.remaining(driver.now())));",
        "idle_block",
    ),
    (
        "reactor_rounding",
        "reactor_loom",
        "reactor_wait.rs",
        "d.remaining(driver.now())",
        "Duration::from_millis(d.remaining(driver.now()).as_millis() as u64)",
        "exact_wait",
    ),
    (
        "reactor_shutdown_claim",
        "reactor_loom",
        "reactor_wait.rs",
        "if !driver.stopping() {",
        "if true {",
        "stop",
    ),
    (
        "reactor_retry_errors",
        "reactor_loom",
        "reactor_wait.rs",
        "error.kind() == io::ErrorKind::Interrupted",
        "true",
        "poll_error",
    ),
    (
        "reactor_fatal_interrupt",
        "reactor_loom",
        "reactor_wait.rs",
        "error.kind() == io::ErrorKind::Interrupted",
        "false",
        "interrupt",
    ),
    (
        "reactor_awake",
        "reactor_loom",
        "reactor_wait.rs",
        "sleep_until.store(AWAKE, Ordering::SeqCst);",
        "// Deliberately leave the old park publication.",
        "idle_block",
    ),
    (
        "reactor_publication",
        "reactor_loom",
        "reactor_wait.rs",
        "sleep_until.store(sleep_limit(deadline), Ordering::SeqCst);",
        "sleep_until.store(AWAKE, Ordering::SeqCst);",
        "earlier_insert",
    ),
    (
        "reactor_insert_hook",
        "reactor_loom",
        "timer_wheel.rs",
        "notify_inserted(tw, deadline.saturated_nanos().min(u64::MAX - 1));",
        "// Deliberately omit the process-wheel insert hook.",
        "earlier_insert",
    ),
    (
        "reactor_insert_rounding",
        "reactor_loom",
        "timer_wheel.rs",
        "notify_inserted(tw, deadline.saturated_nanos().min(u64::MAX - 1));",
        "notify_inserted(tw, deadline.millis.saturating_add(1).saturating_mul(1_000_000));",
        "same_millisecond_insert",
    ),
    (
        "reactor_bucket_order",
        "reactor_loom",
        "timer_wheel.rs",
        "d.min((*entry).deadline())",
        "d",
        "earliest_timer",
    ),
    (
        "reactor_level_order",
        "reactor_loom",
        "timer_wheel.rs",
        "let l1_start = ((w.current_ms / L1_MS) as usize + 1) & (L1_SIZE - 1);",
        "let l1_start = (w.current_ms / L1_MS) as usize & (L1_SIZE - 1);",
        "earliest_timer",
    ),
    (
        "reactor_overflow_order",
        "reactor_loom",
        "timer_wheel.rs",
        "let overflow = list_earliest(w.overflow);",
        "let overflow = unsafe { w.overflow.as_ref().map(HewTimerEntry::deadline) };",
        "earliest_timer",
    ),
    (
        "reactor_level_overlap",
        "reactor_loom",
        "timer_wheel.rs",
        "[l0, l1, overflow].into_iter().flatten().min()",
        "l0.or(l1).or(overflow)",
        "earliest_timer",
    ),
    (
        "reactor_slot_start",
        "reactor_loom",
        "timer_wheel.rs",
        "let l0_start = (w.current_ms / L0_MS) as usize & (L0_SIZE - 1);",
        "let l0_start = (w.current_ms / L0_MS) as usize & (L0_SIZE - 2);",
        "earliest_timer",
    ),
    (
        "reactor_bucket_start",
        "reactor_loom",
        "timer_wheel.rs",
        "let l1_start = ((w.current_ms / L1_MS) as usize + 1) & (L1_SIZE - 1);",
        "let l1_start = ((w.current_ms / L1_MS) as usize + 1) & (L1_SIZE - 2);",
        "earliest_timer",
    ),
    (
        "reactor_insert_saturated",
        "reactor_loom",
        "timer_wheel.rs",
        "notify_inserted(tw, deadline.saturated_nanos().min(u64::MAX - 1));",
        "notify_inserted(tw, deadline.saturated_nanos());",
        "empty_saturated_insert",
    ),
    (
        "reactor_insert_lock",
        "reactor_loom",
        "timer_wheel.rs",
        "    drop(w);\n    notify_inserted(",
        "    notify_inserted(",
        "empty_insert",
    ),
    (
        "worker_wake_refused_spinner",
        "worker_wake_loom",
        "scheduler_wake.rs",
        "    spinning.fetch_sub(1, Ordering::SeqCst);\n    false",
        "    false",
        "refused_spin",
    ),
    (
        "worker_wake_leaves_twice",
        "worker_wake_loom",
        "scheduler_wake.rs",
        "    parked.fetch_sub(1, Ordering::SeqCst);",
        "    parked.fetch_sub(2, Ordering::SeqCst);",
        "another_left",
    ),
    (
        "worker_wake_publisher_fence",
        "worker_wake_loom",
        "scheduler_wake.rs",
        "    fence(Ordering::SeqCst);\n    // A spinner takes the work",
        "    // A spinner takes the work",
        "park",
    ),
    (
        "worker_wake_park_fence",
        "worker_wake_loom",
        "scheduler_wake.rs",
        "    parked.fetch_add(1, Ordering::SeqCst);\n    fence(Ordering::SeqCst);",
        "    parked.fetch_add(1, Ordering::SeqCst);",
        "park",
    ),
    (
        "worker_wake_spin_fence",
        "worker_wake_loom",
        "scheduler_wake.rs",
        "    spinning.fetch_sub(1, Ordering::SeqCst);\n    fence(Ordering::SeqCst);",
        "    spinning.fetch_sub(1, Ordering::SeqCst);",
        "pass_on",
    ),
    (
        "turn_wake_check_before_publish",
        "turn_wake_loom",
        "turn_wake_handshake.rs",
        "    pending.store(true, Ordering::Release);\n    fence(Ordering::SeqCst);\n    notify();",
        "    notify();\n    pending.store(true, Ordering::Release);\n    fence(Ordering::SeqCst);",
        "deliver_races_park",
    ),
    (
        "turn_wake_missing_deliver_fence",
        "turn_wake_loom",
        "turn_wake_handshake.rs",
        "    pending.store(true, Ordering::Release);\n    fence(Ordering::SeqCst);\n    notify();",
        "    pending.store(true, Ordering::Release);\n    notify();",
        "deliver_races_park",
    ),
    (
        "turn_wake_missing_park_fence",
        "turn_wake_loom",
        "turn_wake_handshake.rs",
        "    parked.store(true, Ordering::Release);\n    fence(Ordering::SeqCst);",
        "    parked.store(true, Ordering::Release);",
        "deliver_races_park",
    ),
    (
        "turn_wake_clear_pending_unlocked",
        "turn_wake_loom",
        "turn_wake_handshake.rs",
        "    let mut guard = woken\n        .lock()\n        .unwrap_or_else(std::sync::PoisonError::into_inner);\n    pending.store(false, Ordering::Release);\n    take(&mut guard);",
        "    let mut guard = woken\n        .lock()\n        .unwrap_or_else(std::sync::PoisonError::into_inner);\n    take(&mut guard);\n    drop(guard);\n    pending.store(false, Ordering::Release);",
        "drain_races_second_deliver_then_park",
    ),
    (
        "wait_slot_epoch",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let pending = epoch.wrapping_add(EPOCH_ONE) | cut | PENDING;",
        "let pending = epoch | cut | PENDING;",
        "loom_re_pend_after_a_read_is_not_pending_throughout",
    ),
    (
        "wait_slot_claim_epoch",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.state\n            .compare_exchange(\n                node.state,\n                node.state & !MODE_MASK,\n                Ordering::SeqCst,\n                Ordering::Acquire,\n            )\n            .is_ok()",
        "        self.disarm()",
        "loom_re_pend_after_a_read_is_not_pending_throughout",
    ),
    (
        "wait_slot_prepare_rmw",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        let _ = self\n            .state\n            .fetch_update(Ordering::SeqCst, Ordering::SeqCst, |word| {\n                Some((word & !MODE_MASK) | ARMED)\n            });",
        "        let word = self.state.load(Ordering::SeqCst);\n        self.state.store((word & !MODE_MASK) | ARMED, Ordering::SeqCst);",
        "loom_wake_never_leaves_a_satisfied_wait_pending",
    ),
    (
        "wait_slot_pending_visibility",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.state.load(Ordering::SeqCst) & MODE_MASK == PENDING\n    }",
        "        self.state.load(Ordering::Acquire) & MODE_MASK == PENDING\n    }",
        "loom_concurrent_cycle_is_seen_by_one_member",
    ),
    (
        "wait_slot_claim_or_wake",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.state.fetch_and(!MODE_MASK, Ordering::SeqCst) & MODE_MASK == PENDING",
        "        let word = self.state.load(Ordering::SeqCst);\n        self.state.store(word & !MODE_MASK, Ordering::SeqCst);\n        word & MODE_MASK == PENDING",
        "loom_claim_and_wake_have_one_winner",
    ),
    (
        "wait_slot_registration",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "            if self.state.load(Ordering::SeqCst) == state {",
        "            if true {",
        "loom_snapshot_never_reads_a_torn_registration",
    ),
    (
        "wait_slot_read_period",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "            if self.state.load(Ordering::SeqCst) == state {",
        "            if self.state.load(Ordering::SeqCst) & MODE_MASK == PENDING {",
        "loom_select_replacing_an_ask_is_read_whole",
    ),
    (
        "wait_slot_read_overlaps_end",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "            if self.state.load(Ordering::SeqCst) == state {",
        "            if self.seq.load(Ordering::Relaxed) == seq {",
        "loom_ended_select_is_read_whole_or_not_at_all",
    ),
    (
        "wait_slot_read_order",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let state = self.state.load(Ordering::SeqCst);\n            if state & MODE_MASK != PENDING {\n                return None;\n            }\n            let seq = self.seq.load(Ordering::Acquire);",
        "let seq = self.seq.load(Ordering::Acquire);\n            let state = self.state.load(Ordering::SeqCst);\n            if state & MODE_MASK != PENDING {\n                return None;\n            }",
        "loom_select_replacing_an_ask_is_read_whole",
    ),
    (
        "wait_slot_early_flags",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.disarm();\n\n        let mut observed",
        "        self.flags.store(\n            if wait.extra.is_empty() && wait.waker.is_none() { 0 } else { FLAG_HAS_EXTRA }\n                | if wait.shielded { FLAG_SHIELDED } else { 0 },\n            Ordering::Relaxed,\n        );\n        self.disarm();\n\n        let mut observed",
        "loom_ask_replacing_a_select_is_read_whole",
    ),
    (
        "wait_slot_inherited_pending",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.disarm();\n\n        let mut observed",
        "        let mut observed",
        "loom_unconfirmed_registration_is_never_read_as_pending",
    ),
    (
        "wait_slot_lost_alternatives",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "                targets: wait.extra.into(),",
        "                targets: Box::default(),",
        "loom_select_replacing_an_ask_is_read_whole",
    ),
    (
        "wait_slot_stale_token",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.primary_token\n            .store(primary.token().as_usize(), Ordering::Relaxed);\n",
        "",
        "loom_select_replacing_an_ask_is_read_whole",
    ),
    (
        "wait_slot_stale_flags",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "self.flags.store(flags, Ordering::Relaxed);",
        "self.flags.fetch_or(flags, Ordering::Relaxed);",
        "loom_ask_replacing_cleanup_is_read_whole",
    ),
    (
        "wait_slot_shield_ignored",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "                    shielded: flags & FLAG_SHIELDED != 0,",
        "                    shielded: false,",
        "loom_cleanup_replacing_a_select_is_read_whole",
    ),
    (
        "wait_slot_no_target",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        self.primary_target.is_some() && !self.shielded",
        "        !self.shielded",
        "loom_wait_on_tasks_alone_cannot_fault",
    ),
    (
        "wait_slot_lost_waker",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "                waker: wait.waker.cloned(),",
        "                waker: None,",
        "loom_resumed_ask_replacing_a_select_is_read_whole",
    ),
    (
        "wait_slot_waker_without_extra",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let has_extra = !wait.extra.is_empty() || wait.waker.is_some();",
        "let has_extra = !wait.extra.is_empty();",
        "loom_resumed_ask_replacing_a_select_is_read_whole",
    ),
    (
        "wait_slot_ended_pending",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let was_pending = current && self.disarm();",
        "let was_pending = current && self.is_pending();",
        "loom_ended_ask_is_read_whole_or_not_at_all",
    ),
    (
        "wait_slot_ended_rearm",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "self.seq.store(reg_seq + 2, Ordering::Release);",
        "self.seq.store(reg_seq, Ordering::Release);",
        "loom_ended_ask_is_read_whole_or_not_at_all",
    ),
    (
        "wait_slot_ended_skips_alternatives",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "if !current || self.flags.load(Ordering::Relaxed) & FLAG_HAS_EXTRA != 0 {",
        "if !current {",
        "loom_ended_resumed_ask_is_read_whole_or_not_at_all",
    ),
    (
        "wait_slot_ended_waker_kept",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "                .map(std::mem::take)",
        "                .and(None::<Extra>)",
        "loom_ended_resumed_ask_is_read_whole_or_not_at_all",
    ),
    (
        "wait_slot_replaced_arm",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "    pub(crate) fn prepare(&self, reg_seq: u64) {\n        if self.seq.load(Ordering::Acquire) != reg_seq {",
        "    pub(crate) fn prepare(&self, reg_seq: u64) {\n        if false {",
        "loom_replaced_registration_cannot_touch_its_successor",
    ),
    (
        "wait_slot_replaced_confirm",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "        if self.seq.load(Ordering::Acquire) != reg_seq {\n            return false;",
        "        if false {\n            return false;",
        "loom_replaced_registration_cannot_touch_its_successor",
    ),
    (
        "wait_slot_replaced_end",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let current = self\n            .seq\n            .compare_exchange(reg_seq, reg_seq + 1, Ordering::AcqRel, Ordering::Acquire)\n            .is_ok();",
        "let current = true;",
        "loom_replaced_registration_cannot_touch_its_successor",
    ),
    (
        "wait_slot_confirmed_twice",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "if word & MODE_MASK != ARMED {",
        "if word & MODE_MASK == 0 {",
        "loom_wait_pends_once_per_arming",
    ),
    (
        "wait_slot_claim_stays_armed",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "node.state & !MODE_MASK,",
        "(node.state & !MODE_MASK) | ARMED,",
        "loom_wait_pends_once_per_arming",
    ),
    (
        "wait_slot_ended_revived",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "self.seq.store(reg_seq + 2, Ordering::Release);",
        "self.seq.store(reg_seq - 2, Ordering::Release);",
        "loom_ended_wait_is_never_revived",
    ),
    (
        "wait_slot_ended_blocks_next",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "self.seq.store(reg_seq + 2, Ordering::Release);",
        "self.seq.store(reg_seq + 1, Ordering::Release);",
        "loom_ended_wait_is_never_revived",
    ),
    (
        "wait_slot_end_unclaimed",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let current = self\n            .seq\n            .compare_exchange(reg_seq, reg_seq + 1, Ordering::AcqRel, Ordering::Acquire)\n            .is_ok();",
        "let current = self.seq.load(Ordering::Acquire) == reg_seq;",
        "loom_end_from_another_continuation_spares_an_ask",
    ),
    (
        "wait_slot_replaced_end_keeps_waker",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "if !current || self.flags.load(Ordering::Relaxed) & FLAG_HAS_EXTRA != 0 {",
        "if current && self.flags.load(Ordering::Relaxed) & FLAG_HAS_EXTRA != 0 {",
        "loom_end_from_another_continuation_spares_an_ask",
    ),
    (
        "wait_slot_read_ending",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "            if seq & 1 != 0 {\n                spin_loop();\n                continue;\n            }\n",
        "",
        "loom_ended_select_is_read_whole_or_not_at_all",
    ),
    (
        "wait_slot_walk_visibility",
        "wait_slot_loom",
        "actor_native_wait_graph_slot.rs",
        "let state = self.state.load(Ordering::SeqCst);\n            if state & MODE_MASK != PENDING {\n                return None;",
        "let state = self.state.load(Ordering::Acquire);\n            if state & MODE_MASK != PENDING {\n                return None;",
        "loom_concurrent_cycle_is_walked_by_one_member",
    ),
    (
        "cancellation_later_phase",
        "cancellation",
        "cancel_state.rs",
        ".is_ok()",
        ".is_ok() || state.load(Ordering::Acquire) > HewCancellationState::Completed as i32",
        None,
    ),
    (
        "await_later_phase",
        "await",
        "await_state.rs",
        "        .is_err()\n",
        "        .is_err()\n        && state.load(Ordering::Acquire) <= AwaitCancelStatus::TimedOut as i32\n",
        None,
    ),
    (
        "read_slot_lost_deposit",
        "read_slot",
        "read_slot.rs",
        "    if s.cancelled.load(Ordering::Acquire) != 0 {\n        return false;",
        "    if s.cancelled.load(Ordering::Acquire) != 0 || status == ReadStatus::Error {\n        return false;",
        "read_slot_teardown",
    ),
    (
        "deadline_rounding",
        "failure_properties",
        "timer_deadline.rs",
        "fraction_ns: (fraction % 1_000_000) as u32",
        "fraction_ns: 0",
        "generated_deadlines",
    ),
    (
        "deadline_overflow",
        "failure_properties",
        "timer_deadline.rs",
        "duration.as_secs().checked_mul(1_000)?",
        "duration.as_secs().wrapping_mul(1_000)",
        "generated_deadlines",
    ),
    (
        "fault_shutdown_gap",
        "fault_loom",
        "exit_status/state.rs",
        "self.publication_in_flight() || self.open_count() > 0",
        "self.open_count() > 0 || self.publication_in_flight()",
        None,
    ),
    (
        "channel_lost_message",
        "channel_loom",
        "channel_core.rs",
        "inner.queue.push_back(envelope.into());",
        "drop(envelope);",
        "handoff",
    ),
    (
        "channel_capacity",
        "channel_loom",
        "channel_core.rs",
        "if inner.queue.len() >= inner.capacity {\n                inner",
        "if false && inner.queue.len() >= inner.capacity {\n                inner",
        "backpressure",
    ),
    (
        "channel_cancel_release",
        "channel_loom",
        "channel_core.rs",
        "if let Some(item) = w.item.take() {\n                Self::drop_envelope(layout.as_ref(), item);\n            }\n        }\n    }\n\n    // ── Close edges",
        "if let Some(item) = w.item.take() {\n                drop(item);\n            }\n        }\n    }\n\n    // ── Close edges",
        "detach_promotion",
    ),
    (
        "channel_fault_eof",
        "channel_loom",
        "channel_core.rs",
        "None if inner.sink_fault => return (3, None),",
        "None if inner.sink_fault => return (2, None),",
        "fault_drain",
    ),
    (
        "channel_close_wake",
        "channel_loom",
        "channel_core.rs",
        "Self::wake_native(native_producers);\n        for w in wakes",
        "drop(native_producers);\n        for w in wakes",
        "close_send",
    ),
    (
        "channel_premature_eof",
        "channel_loom",
        "channel_core.rs",
        "if inner.sink_handles > 0 {",
        "if false && inner.sink_handles > 0 {",
        "last_sink",
    ),
    (
        "channel_observer",
        "channel_loom",
        "channel_core.rs",
        "let previous = inner.native_consumer.replace(NativeRegistration::Observe({",
        "let previous = Some(NativeRegistration::Observe({",
        "observation",
    ),
    (
        "channel_order_poll_send",
        "channel_loom",
        "channel_core.rs",
        "inner.queue.push_back(envelope.into());",
        "inner.queue.push_front(envelope.into());",
        "order",
    ),
    (
        "channel_order_try_send",
        "channel_loom",
        "channel_core.rs",
        "return (TrySendResult::Full, Some(item));\n            }\n            inner.queue.push_back(",
        "return (TrySendResult::Full, Some(item));\n            }\n            inner.queue.push_front(",
        "order",
    ),
    (
        "channel_order_await_send",
        "channel_loom",
        "channel_core.rs",
        "{\n                inner.queue.push_back(item.into());",
        "{\n                inner.queue.push_front(item.into());",
        "order",
    ),
    (
        "channel_order_blocking_send",
        "channel_loom",
        "channel_core.rs",
        "{\n                    inner.queue.push_back(item.into());",
        "{\n                    inner.queue.push_front(item.into());",
        "order",
    ),
    (
        "channel_order_poll_receive",
        "channel_loom",
        "channel_core.rs",
        "match inner.queue.pop_front()",
        "match inner.queue.pop_back()",
        "order",
    ),
    (
        "channel_order_pop",
        "channel_loom",
        "channel_core.rs",
        "item = inner.queue.pop_front()",
        "item = inner.queue.pop_back()",
        "order",
    ),
    (
        "channel_order_blocking_receive",
        "channel_loom",
        "channel_core.rs",
        "if let Some(v) = inner.queue.pop_front()",
        "if let Some(v) = inner.queue.pop_back()",
        "order",
    ),
    (
        "channel_order_promoted_message",
        "channel_loom",
        "channel_core.rs",
        "w.item.take() {\n            inner.queue.push_back(",
        "w.item.take() {\n            inner.queue.push_front(",
        "promotion",
    ),
    (
        "channel_order_promoted_sender",
        "channel_loom",
        "channel_core.rs",
        "inner.producers.pop_front()?",
        "inner.producers.pop_back()?",
        "promotion",
    ),
    (
        "channel_order_parked_sender",
        "channel_loom",
        "channel_core.rs",
        "inner.producers.push_back(",
        "inner.producers.push_front(",
        "promotion",
    ),
    (
        "channel_capacity_try_send",
        "channel_loom",
        "channel_core.rs",
        "inner.queue.len() >= inner.capacity {\n                return (TrySendResult::Full",
        "inner.queue.len() > inner.capacity {\n                return (TrySendResult::Full",
        "order",
    ),
    (
        "channel_capacity_await_send",
        "channel_loom",
        "channel_core.rs",
        "inner.queue.len() < inner.capacity {\n                inner",
        "inner.queue.len() <= inner.capacity {\n                inner",
        "order",
    ),
    (
        "channel_capacity_blocking_send",
        "channel_loom",
        "channel_core.rs",
        "inner.queue.len() < inner.capacity {\n                    inner",
        "inner.queue.len() <= inner.capacity {\n                    inner",
        "blocked_sender",
    ),
    (
        "channel_capacity_race",
        "channel_loom",
        "channel_core.rs",
        "return (TrySendResult::Full, Some(item));\n            }\n",
        "return (TrySendResult::Full, Some(item));\n            }\n            drop(inner);\n            let mut inner = self.locked();\n",
        "two_senders",
    ),
    (
        "channel_room_for_one",
        "channel_loom",
        "channel_core.rs",
        "capacity: capacity.max(1),",
        "capacity: 1,",
        "order",
    ),
    (
        "channel_delivery_parked_receiver",
        "channel_loom",
        "channel_core.rs",
        "inner.queue.push_back(envelope.into());\n            consumer_wake = inner.consumer.take();",
        "inner.queue.push_back(envelope.into());\n            consumer_wake = None;",
        "delivery",
    ),
    (
        "channel_delivery_blocked_receiver",
        "channel_loom",
        "channel_core.rs",
        "item = None;\n                    break;\n                }\n                inner.foreign_waiters += 1;",
        "item = None;\n                    break;\n                }\n                inner.foreign_waiters += 0;",
        "delivery",
    ),
    (
        "channel_close_parked_receiver",
        "channel_loom",
        "channel_core.rs",
        "inner.sink_closed = true;\n            consumer_wake = inner.consumer.take();",
        "inner.sink_closed = true;\n            consumer_wake = None;",
        "closed_reader",
    ),
    (
        "channel_close_polling_receiver",
        "channel_loom",
        "channel_core.rs",
        "            consumer.wake();\n        }\n        if notify_foreign {\n            self.cv.notify_all();\n        }\n    }\n\n    /// The consumer closed",
        "            drop(consumer);\n        }\n        if notify_foreign {\n            self.cv.notify_all();\n        }\n    }\n\n    /// The consumer closed",
        "closed_reader",
    ),
    (
        "channel_close_blocked_receiver",
        "channel_loom",
        "channel_core.rs",
        "inner.sink_closed = true;\n            consumer_wake = inner.consumer.take();\n            native_consumer = inner\n                .native_consumer\n                .take()\n                .and_then(NativeRegistration::into_waker);\n            notify_foreign = inner.foreign_waiters != 0;",
        "inner.sink_closed = true;\n            consumer_wake = inner.consumer.take();\n            native_consumer = inner\n                .native_consumer\n                .take()\n                .and_then(NativeRegistration::into_waker);\n            notify_foreign = false;",
        "closed_reader",
    ),
    (
        "channel_close_parked_sender",
        "channel_loom",
        "channel_core.rs",
        "wakes.push(w);",
        "let _ = w;",
        "closed_writer",
    ),
    (
        "channel_close_blocked_sender",
        "channel_loom",
        "channel_core.rs",
        "wakes.push(w);\n            }\n            notify_foreign = inner.foreign_waiters != 0;",
        "wakes.push(w);\n            }\n            notify_foreign = false;",
        "closed_writer",
    ),
    (
        "channel_close_discards_accepted",
        "channel_loom",
        "channel_core.rs",
        "            inner.sink_closed = true;\n            consumer_wake",
        "            inner.sink_closed = true;\n            inner.queue.clear();\n            consumer_wake",
        "ended_drain",
    ),
    (
        "channel_end_before_message_poll",
        "channel_loom",
        "channel_core.rs",
        "match inner.queue.pop_front()",
        "match (!inner.sink_closed).then(|| inner.queue.pop_front()).flatten()",
        "ended_drain",
    ),
    (
        "channel_end_before_message_pop",
        "channel_loom",
        "channel_core.rs",
        "item = inner.queue.pop_front()",
        "item = (!inner.sink_closed).then(|| inner.queue.pop_front()).flatten()",
        "ended_drain",
    ),
    (
        "channel_end_before_message_blocking",
        "channel_loom",
        "channel_core.rs",
        "if let Some(v) = inner.queue.pop_front()",
        "if let Some(v) = (!inner.sink_closed).then(|| inner.queue.pop_front()).flatten()",
        "ended_drain",
    ),
    (
        "channel_end_before_message_ready",
        "channel_loom",
        "channel_core.rs",
        "        if !inner.queue.is_empty() {\n            return 1;",
        "        if !inner.queue.is_empty() && !inner.sink_closed {\n            return 1;",
        "ended_drain",
    ),
    (
        "channel_end_parks_receiver",
        "channel_loom",
        "channel_core.rs",
        "        if !inner.queue.is_empty() || inner.sink_closed || inner.sink_fault {\n            // A faulted",
        "        if (inner.queue.is_empty() && inner.sink_closed)\n            || (!inner.queue.is_empty() && !inner.sink_closed)\n            || inner.sink_fault\n        {\n            // A faulted",
        "ended_drain",
    ),
    (
        "channel_fault_before_message",
        "channel_loom",
        "channel_core.rs",
        "            let mut inner = self.locked();\n            match inner.queue",
        "            let mut inner = self.locked();\n            if inner.sink_fault {\n                return (3, None);\n            }\n            match inner.queue",
        "ended_drain",
    ),
    (
        "channel_open_answers_end",
        "channel_loom",
        "channel_core.rs",
        "                if inner.sink_closed {\n                    item = None;",
        "                if true {\n                    item = None;",
        "delivery",
    ),
    (
        "channel_close_first_parked_sender",
        "channel_loom",
        "channel_core.rs",
        "            while let Some(mut w) = inner.producers.pop_front() {\n                if let Some(item) = w.item.take() {\n                    discarded",
        "            if let Some(mut w) = inner.producers.pop_front() {\n                if let Some(item) = w.item.take() {\n                    discarded",
        "closed_writer",
    ),
    (
        "channel_close_first_polling_sender",
        "channel_loom",
        "channel_core.rs",
        "Self::wake_native(native_producers);\n        for w in wakes",
        "Self::wake_native(native_producers.into_iter().take(1).collect());\n        for w in wakes",
        "closed_writer",
    ),
    (
        "channel_close_first_blocked_sender",
        "channel_loom",
        "channel_core.rs",
        "            unsafe { Self::wake(w) };\n        }\n        if notify_foreign {\n            self.cv.notify_all();\n        }\n        (layout, discarded)",
        "            unsafe { Self::wake(w) };\n        }\n        if notify_foreign {\n            self.cv.notify_one();\n        }\n        (layout, discarded)",
        "closed_writer",
    ),
    (
        "channel_close_first_blocked_receiver",
        "channel_loom",
        "channel_core.rs",
        "        if notify_foreign {\n            self.cv.notify_all();\n        }\n    }\n\n    /// The consumer closed",
        "        if notify_foreign {\n            self.cv.notify_one();\n        }\n    }\n\n    /// The consumer closed",
        "closed_reader",
    ),
    (
        "channel_closed_stream_delivers",
        "channel_loom",
        "channel_core.rs",
        "discarded.extend(inner.queue.drain(..).map(QueueItem::into_content));",
        "",
        "closed_writer",
    ),
    (
        "channel_fault_parked_receiver",
        "channel_loom",
        "channel_core.rs",
        "            consumer_wake = inner.consumer.take();\n            layout = inner.elem_layout;",
        "            consumer_wake = None;\n            layout = inner.elem_layout;",
        "closed_reader",
    ),
    (
        "channel_fault_polling_receiver",
        "channel_loom",
        "channel_core.rs",
        "            native_wakes = inner\n                .native_consumer\n                .take()",
        "            native_wakes = None::<NativeRegistration>",
        "closed_reader",
    ),
    (
        "channel_fault_first_parked_sender",
        "channel_loom",
        "channel_core.rs",
        "while let Some(mut producer) = inner.producers.pop_front()",
        "if let Some(mut producer) = inner.producers.pop_front()",
        "closed_writer",
    ),
    (
        "channel_fault_polling_sender",
        "channel_loom",
        "channel_core.rs",
        "for peer in native_wakes {",
        "for peer in native_wakes.into_iter().take(1) {",
        "closed_writer",
    ),
    (
        "channel_fault_blocked_waiter",
        "channel_loom",
        "channel_core.rs",
        "                .collect::<Vec<_>>();\n            notify_foreign = inner.foreign_waiters != 0;",
        "                .collect::<Vec<_>>();\n            notify_foreign = false;",
        "closed_writer",
    ),
    (
        "channel_detach_first_sender",
        "channel_loom",
        "channel_core.rs",
        "inner.producers.remove(pos)",
        "inner.producers.pop_front()",
        "detached_sender",
    ),
    (
        "channel_detach_other_receiver",
        "channel_loom",
        "channel_core.rs",
        "Some(w) if w.slot == slot => inner.consumer.take(),",
        "Some(_) => inner.consumer.take(),",
        "detached_receiver",
    ),
    (
        "channel_cancelled_slot_woken",
        "channel_loom",
        "channel_core.rs",
        "        if do_wake {",
        "        if do_wake || true {",
        "detached_receiver",
    ),
    (
        "channel_room_polling_sender_pop",
        "channel_loom",
        "channel_core.rs",
        "                std::mem::take(&mut inner.native_producers)\n            } else {\n                SmallVec::new()\n            };\n            notify_foreign = inner.foreign_waiters != 0;\n        }\n        if let Some(w) = producer_wake {\n            // SAFETY: the waiter",
        "                SmallVec::new()\n            } else {\n                SmallVec::new()\n            };\n            notify_foreign = inner.foreign_waiters != 0;\n        }\n        if let Some(w) = producer_wake {\n            // SAFETY: the waiter",
        "room",
    ),
    (
        "channel_least_capacity",
        "channel_loom",
        "channel_core.rs",
        "capacity: capacity.max(1),",
        "capacity,",
        "least_capacity",
    ),
    (
        "channel_slot_reference",
        "channel_loom",
        "channel_core.rs",
        "        unsafe { hew_read_slot_free(w.slot) };\n    }\n\n    // ── Checked native peers",
        "        let _ = w.slot;\n    }\n\n    // ── Checked native peers",
        "promotion",
    ),
    (
        "channel_teardown_slot_reference",
        "channel_loom",
        "channel_core.rs",
        "                Self::drop_envelope(layout.as_ref(), item);\n            }\n            // SAFETY: as above — the core owned this in-flight ref.\n            unsafe { hew_read_slot_free(w.slot) };",
        "                Self::drop_envelope(layout.as_ref(), item);\n            }",
        "abandoned",
    ),
    (
        "channel_release_lock",
        "channel_loom",
        "channel_core.rs",
        "                drop(inner);\n                Self::drop_envelope(layout.as_ref(), item);\n                return STREAM_AWAIT_READY;",
        "                Self::drop_envelope(layout.as_ref(), item);\n                return STREAM_AWAIT_READY;",
        "refused_send",
    ),
    (
        "channel_registration_lock",
        "channel_loom",
        "channel_core.rs",
        "                        drop(inner);\n                        drop(previous);",
        "                        drop(previous);",
        "replaced_receiver",
    ),
    (
        "channel_cancelled_wait",
        "channel_loom",
        "channel_core.rs",
        "        cancelled.store(true, std::sync::atomic::Ordering::Release);\n        if inner.foreign_waiters != 0 {",
        "        cancelled.store(true, std::sync::atomic::Ordering::Release);\n        if false && inner.foreign_waiters != 0 {",
        "cancelled_wait",
    ),
    (
        "fault_id_wrap",
        "fault_records",
        "exit_status/state.rs",
        "        let Ok(id) = self\n            .next_id\n            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |id| {\n                (id != 0).then(|| id.checked_add(1)).flatten()\n            })\n        else {\n            self.record_unrecovered();\n            return FaultRecord::NONE;\n        };\n",
        "        let id = self.next_id.fetch_add(1, Ordering::AcqRel);\n",
        "fault_record_ids",
    ),
    (
        "fault_provisional_recovery",
        "fault_records",
        "exit_status/state.rs",
        "matches!(self, Self::Handled | Self::Accepted | Self::Unrecovered)",
        "true",
        "fault_rulings_preserve",
    ),
    (
        "fault_table_overflow",
        "fault_records",
        "exit_status/state.rs",
        "        self.record_unrecovered();\n        FaultRecord::NONE",
        "        FaultRecord::NONE",
        "fault_table_exhaustion",
    ),
    (
        "fault_publication_gap",
        "fault_loom",
        "exit_status/state.rs",
        "self.publication_in_flight()\n            || self.terminal.load(Ordering::Acquire)\n            || self.open_count() > 0",
        "self.terminal.load(Ordering::Acquire)\n            || self.open_count() > 0\n            || self.publication_in_flight()",
        None,
    ),
    (
        "fault_terminal_erased",
        "fault_loom",
        "exit_status/state.rs",
        "if !ruling.settles() {",
        "if ruling == FaultRuling::Handled { self.terminal.store(false, Ordering::Release); }\n        if !ruling.settles() {",
        None,
    ),
    (
        "fault_slot_claim_race",
        "fault_loom",
        "exit_status/state.rs",
        "            if slot\n                .compare_exchange(0, id, Ordering::AcqRel, Ordering::Acquire)\n                .is_ok()\n            {",
        "            if slot.load(Ordering::Acquire) == 0 {\n                slot.store(id, Ordering::Release);",
        "two_crashes",
    ),
    (
        "fault_slot_overwrite",
        "fault_records",
        "exit_status/state.rs",
        "            if slot\n                .compare_exchange(0, id, Ordering::AcqRel, Ordering::Acquire)\n                .is_ok()\n            {",
        "            slot.store(id, Ordering::Release);\n            if true {",
        "fault_table_exhaustion",
    ),
    (
        "fault_shutdown_open_record",
        "fault_loom",
        "exit_status/state.rs",
        "self.publication_in_flight() || self.open_count() > 0",
        "self.publication_in_flight()",
        "publication_shutdown",
    ),
    (
        "restart_window_clock_wrap",
        "restart",
        "supervisor/restart_history.rs",
        "now.wrapping_sub(stamp) <=",
        "now.saturating_sub(stamp) <=",
        "restart_window_full_width",
    ),
    (
        "restart_window_never_expires",
        "failure_properties",
        "supervisor/restart_history.rs",
        ".take_while(|time| within_window(now, **time, window_ns))",
        ".take_while(|_| true)",
        "generated_crash_histories",
    ),
    (
        "restart_budget_fixed_32",
        "restart",
        "supervisor/restart_history.rs",
        "        while self.0.len() >= limit {",
        "        let limit = limit.min(32);\n        while self.0.len() >= limit {",
        "restart_budget_above_32",
    ),
    (
        "restart_spent_resurrection",
        "failure_properties",
        "supervisor/restart_policy.rs",
        ".filter_map(|(role, spent)| (!spent).then_some(role))",
        ".filter_map(|(role, spent)| Some(role))",
        "generated_restart_groups",
    ),
    (
        "stop_order_forward",
        "failure_properties",
        "supervisor/restart_policy.rs",
        "std::cmp::Reverse((rank, identity))",
        "(rank, identity)",
        "generated_stop_order",
    ),
    (
        "channel_callback_lock",
        "channel_loom",
        "channel_core.rs",
        "            inner.queue.push_back(envelope.into());\n            consumer_wake = inner.consumer.take();\n            native_consumer = inner\n                .native_consumer\n                .take()\n                .and_then(NativeRegistration::into_waker);\n",
        "            inner.queue.push_back(envelope.into());\n            consumer_wake = inner.consumer.take();\n            native_consumer = inner\n                .native_consumer\n                .take()\n                .and_then(NativeRegistration::into_waker);\n            if let Some(wake) = native_consumer.as_ref() { wake.wake(); }\n",
        "reentrant",
    ),
    (
        "executor_resume_admission",
        "executor",
        "coro_exec.rs",
        "cas_tag(a, ContTag::Parked, ContTag::Resuming)",
        "cas_tag(a, ContTag::Done, ContTag::Resuming)",
        "executor_raw_tag_admission",
    ),
    (
        "executor_checked_cleanup",
        "executor",
        "coro_exec.rs",
        "if !a.checked_invocation.load(Ordering::Acquire).is_null() {",
        "if false && !a.checked_invocation.load(Ordering::Acquire).is_null() {",
        "executor_teardown_respects_checked_owner",
    ),
    (
        "executor_dangling_slot",
        "executor",
        "coro_exec.rs",
        "let handle = a.suspended_cont.swap(ptr::null_mut(), Ordering::AcqRel);\n    // SAFETY: we won the single `… -> Destroyed` CAS",
        "let handle = a.suspended_cont.load(Ordering::Acquire);\n    // SAFETY: we won the single `… -> Destroyed` CAS",
        "executor_teardown_respects_checked_owner",
    ),
    (
        "executor_crash_cleanup",
        "executor",
        "coro_exec.rs",
        "unsafe { cont::hew_cont_frame_free(handle) };",
        "unsafe { cont::hew_cont_destroy(handle) };",
        "executor_crash_frees_allocation",
    ),
    (
        "executor_rearm_live_slot",
        "executor",
        "coro_exec.rs",
        "if !a.suspended_cont.load(Ordering::Acquire).is_null() {",
        "if false && !a.suspended_cont.load(Ordering::Acquire).is_null() {",
        "executor_raw_tag_admission",
    ),
    (
        "executor_relaxed_publication",
        "executor_loom",
        "coro_exec.rs",
        "        Ordering::AcqRel,\n        Ordering::Acquire,",
        "        Ordering::Relaxed,\n        Ordering::Relaxed,",
        "two_resumes",
    ),
    (
        "executor_crash_teardown",
        "executor_loom",
        "coro_exec.rs",
        "        _ => return ExecGuard::Refused,\n    };\n    if !won",
        "        ContTag::Resuming => cas_tag(a, ContTag::Resuming, ContTag::Destroyed),\n        _ => return ExecGuard::Refused,\n    };\n    if !won",
        "crash_destroy",
    ),
    (
        "executor_crash_leak",
        "executor_loom",
        "coro_exec.rs",
        "unsafe { cont::hew_cont_frame_free(handle) };",
        "let _ = handle; // Deliberately leak the crashed frame.",
        "two_crashes",
    ),
    (
        "executor_resume_before_park_ends",
        "executor_loom",
        "coro_exec.rs",
        "    if handle.is_null() {\n        return None;",
        "    if false && handle.is_null() {\n        return None;",
        "park_resume",
    ),
    (
        "waker",
        "waker",
        "waker_target.rs",
        "unsafe { Self::retain(&self.0) }",
        "Self(self.0)",
        None,
    ),
    (
        "cancellation",
        "cancellation",
        "cancel_state.rs",
        ".compare_exchange(0, requested_reason, Ordering::AcqRel, Ordering::Acquire)",
        ".swap(requested_reason, Ordering::AcqRel)",
        None,
    ),
    ("await", "await", "await_state.rs", ".is_err()", ".is_ok()", None),
    (
        "timer",
        "timer",
        "timer_entry.rs",
        "cur == entry && unsafe { (*cur).generation } == generation",
        "cur == entry",
        "core_timer_removal_preserves_sibling_links",
    ),
    (
        "timer_index_collapse",
        "timer",
        "timer_index.rs",
        "*node = sibling;",
        "*node = Node::Empty;",
        "core_timer_index_radix_three_keys_branching",
    ),
    (
        "timer_index_split_order",
        "timer",
        "timer_index.rs",
        "if key & bit == 0 {",
        "if key & bit != 0 {",
        "core_timer_index_radix_two_keys_full_width",
    ),
    (
        "timer_index_highest_bit",
        "timer",
        "timer_index.rs",
        "let bit = 1 << (key ^ found).ilog2();",
        "let bit = 1 << (key ^ found).ilog2().min(usize::BITS - 2);",
        "core_timer_index_radix_three_keys_full_width",
    ),
    (
        # Only odd keys are accepted twice, so the even ones still panic.
        "timer_index_duplicate_accepted",
        "timer",
        "timer_index.rs",
        '        assert_ne!(found, key, "timer address already registered");\n        let bit',
        '        if found == key && key % 2 == 1 {\n            return;\n        }\n        assert_ne!(found, key, "timer address already registered");\n        let bit',
        "core_timer_index_radix_duplicate_key_panics",
    ),
    (
        "timer_index_visit_order",
        "timer",
        "timer_index.rs",
        "pending[len] = &children[1];\n                    len += 1;\n                    cur = &children[0];",
        "pending[len] = &children[0];\n                    len += 1;\n                    cur = &children[1];",
        "core_timer_index_radix_visits_each_entry_in_key_order",
    ),
    (
        "timer_index_middle_split",
        "timer",
        "timer_index.rs",
        "        while matches!(node, Node::Branch(mask, _) if *mask > bit) {",
        "        if matches!(node, Node::Branch(mask, _) if *mask > bit) {",
        "core_timer_index_radix_four_keys_nested_drop",
    ),
    (
        "timer_index_double_free",
        "timer",
        "timer_index.rs",
        "            self.len -= 1;\n            // SAFETY: `detach`",
        "            self.len -= 1;\n            drop(unsafe { Box::from_raw(self.branches[self.len]) });\n            // SAFETY: `detach`",
        "core_timer_index_radix_four_keys_nested_drop",
    ),
    (
        "timer_index_leak",
        "timer",
        "timer_index.rs",
        "        pending.drain();\n        drop(leaf);",
        "        // Deliberately leave the detached branches allocated.\n        drop(leaf);",
        "core_timer_index_radix_three_keys_branching",
    ),
    (
        "wheel_generation",
        "timer",
        "timer_wheel.rs",
        "w.next_generation = w.next_generation.wrapping_add(1);",
        "w.next_generation = 1;",
        "wheel_registration_preserves",
    ),
    (
        "wheel_bucket",
        "timer",
        "timer_wheel.rs",
        "let slot = (deadline / L0_MS) as usize & (L0_SIZE - 1);",
        "let slot = ((deadline / L0_MS) as usize + 1) & (L0_SIZE - 1);",
        "wheel_registration_preserves",
    ),
    (
        "wheel_removal",
        "await_race",
        "timer_wheel.rs",
        "let removed = remove_entry(&mut w, entry, generation);",
        "let removed: *mut c_void = ptr::null_mut();",
        None,
    ),
    (
        "wheel_firing",
        "sleep_teardown",
        "timer_wheel.rs",
        "fire_expired_entries(expired)",
        "0",
        None,
    ),
    (
        "cancellation_delivery",
        "cancellation_delivery",
        "cancel_token_wake.rs",
        "if requested {",
        "if false && requested {",
        None,
    ),
    (
        "cancellation_inherited_at_creation",
        "cancellation_delivery",
        "cancel_token.rs",
        ".store(parent.reached_reason(), Ordering::Release);",
        ".store(0, Ordering::Release);",
        None,
    ),
    (
        "cancellation_carried_by_the_sweep",
        "cancellation_delivery",
        "cancel_token.rs",
        ".store((*(*next).parent).reached_reason(), Ordering::Release);",
        ".store(0, Ordering::Release);",
        None,
    ),
    (
        "await_race",
        "await_race",
        "await_cancel.rs",
        "unsafe { cancel_timer(reg) };",
        "// Deliberately leave the deadline attached.",
        None,
    ),
    (
        "sleep_teardown",
        "sleep_teardown",
        "coro_sleep.rs",
        "CoroStatus::Cancelled as i32,\n            Ordering::AcqRel",
        "CoroStatus::Pending as i32,\n            Ordering::AcqRel",
        None,
    ),
    (
        "semaphore_handoff",
        "semaphore",
        "semaphore.rs",
        "if previous == ACQUIRED {",
        "if false && previous == ACQUIRED {",
        None,
    ),
    (
        "semaphore_stranded_waiter",
        "semaphore",
        "semaphore.rs",
        "if waiter.status.load(Ordering::Acquire) == PENDING {\n            waiter.status.store(ACQUIRED, Ordering::Release);",
        "if false && waiter.status.load(Ordering::Acquire) == PENDING {\n            waiter.status.store(ACQUIRED, Ordering::Release);",
        None,
    ),
    (
        "semaphore_timeout",
        "semaphore",
        "semaphore.rs",
        "if waiter.status.load(Ordering::Acquire) == PENDING {\n            waiter.status.store(TIMED_OUT, Ordering::Release);",
        "if waiter.status.load(Ordering::Acquire) == PENDING {\n            waiter.status.store(ACQUIRED, Ordering::Release);",
        None,
    ),
    (
        "supervisor_admission",
        "supervisor",
        "lifetime/pin_state.rs",
        "state & CLOSING != 0 || state & PINS == PINS",
        "state & PINS == PINS",
        "supervisor_pin_count",
    ),
    (
        "supervisor_drain",
        "supervisor",
        "lifetime/pin_state.rs",
        "self.access.load(Ordering::Acquire) == CLOSING",
        "self.access.load(Ordering::Acquire) & CLOSING != 0",
        None,
    ),
    (
        "supervisor_drain_notification",
        "supervisor",
        "lifetime/pin_state.rs",
        "previous & CLOSING != 0 && previous & PINS == 1",
        "false",
        "final_supervisor_pin",
    ),
    (
        "managed_quota",
        "managed_budget",
        "owned_value_budget/budget_limit.rs",
        "live.checked_add(reserved)",
        "live.checked_add(0)",
        "managed_quota",
    ),
    (
        "managed_quota_empty_request",
        "managed_budget",
        "owned_value_budget/budget_limit.rs",
        "if bytes == 0 {",
        "if bytes == u64::MAX {",
        "managed_quota",
    ),
    (
        "managed_acquisition",
        "managed_budget",
        "owned_value_budget/account.rs",
        "self.owner.release(&self.storage);",
        "// Deliberately leak the abandoned graph.",
        None,
    ),
    (
        "managed_reservation",
        "managed_budget",
        "owned_value_budget/account.rs",
        "self.owner.ledger().reserved -= self.bytes;",
        "self.owner.ledger().reserved -= 0;",
        None,
    ),
    (
        "heap_shrink",
        "heap",
        "mem.rs",
        "unsafe { hew_dealloc(ptr, old_size, align) };",
        "// Deliberately retain the allocation at size zero.",
        "general_heap_realloc",
    ),
    (
        "heap_relocated_owner",
        "heap",
        "mem.rs",
        "    new_ptr\n",
        "    ptr\n",
        "general_heap_realloc",
    ),
    (
        "heap_empty_layout",
        "heap",
        "mem.rs",
        "    if size == 0 {\n        return None;\n    }\n",
        "",
        "general_heap_layout",
    ),
    (
        "heap_unchecked_layout",
        "heap",
        "mem.rs",
        "    let Some(layout) = floor_layout(size, align) else {\n        return ptr::null_mut();\n    };\n    // SAFETY: layout has",
        "    let layout = unsafe { Layout::from_size_align_unchecked(size, align) };\n    // SAFETY: layout has",
        "general_heap_alloc_asks",
    ),
    (
        "heap_rounded_layout",
        "heap",
        "mem.rs",
        "    let ptr = unsafe { alloc(layout) };",
        "    let ptr = unsafe { alloc(layout.pad_to_align()) };",
        "general_heap_alloc_asks",
    ),
    (
        "heap_unchecked_growth",
        "heap",
        "mem.rs",
        "    if floor_layout(new_size, align).is_none() {",
        "    if false {",
        "general_heap_realloc_asks",
    ),
    (
        "heap_unchecked_old_layout",
        "heap",
        "mem.rs",
        "    let Some(old_layout) = floor_layout(old_size, align) else {\n        return ptr::null_mut();\n    };",
        "    let old_layout = unsafe { Layout::from_size_align_unchecked(old_size, align) };",
        "general_heap_realloc_asks",
    ),
    (
        "heap_unpaired_free_returns",
        "heap",
        "mem.rs",
        "        std::alloc::handle_alloc_error(Layout::new::<u8>());",
        "        return;",
        "general_heap_dealloc_asks",
    ),
    (
        "heap_free_rounded_layout",
        "heap",
        "mem.rs",
        "    unsafe { dealloc(ptr, layout) };",
        "    unsafe { dealloc(ptr, layout.pad_to_align()) };",
        "general_heap_dealloc_asks",
    ),
    (
        "heap_failed_growth_returns",
        "heap",
        "mem.rs",
        "    if new_ptr.is_null() {",
        "    if false && new_ptr.is_null() {",
        "general_heap_realloc_asks",
    ),
    (
        "read_slot_publication",
        "read_slot",
        "read_slot.rs",
        "if s.status\n        .compare_exchange(\n            ReadStatus::Pending as i32,",
        "if s.status\n        .compare_exchange(\n            s.status.load(Ordering::Acquire),",
        None,
    ),
    (
        "read_slot_lifetime",
        "read_slot",
        "read_slot.rs",
        "if prev != 1 {",
        "if prev != 2 {",
        "read_slot_teardown",
    ),
    (
        "root_readiness",
        "root_driver",
        "coro_root/poll.rs",
        "if !ready {",
        "if false {",
        None,
    ),
    (
        "root_spurious_abort",
        "root_driver",
        "coro_root/poll.rs",
        "if !ready {\n            return None;",
        "if !ready {\n            std::process::abort();",
        None,
    ),
    (
        "root_completed_resume",
        "root_driver",
        "coro_root/poll.rs",
        "if frame.is_null() || unsafe { hew_cont_done(*frame) } {",
        "if frame.is_null() {",
        None,
    ),
    (
        "root_yielded",
        "root_driver",
        "coro_root/poll.rs",
        "if unsafe { hew_coro_state_status(state) } == CoroStatus::Yielded as i32 {",
        "if false {",
        None,
    ),
    (
        "root_destroy",
        "root_driver",
        "coro_root/poll.rs",
        "unsafe { hew_cont_destroy(*frame) };",
        "// Deliberately skip destruction.",
        None,
    ),
    (
        "root_unfinished_destroy",
        "root_driver",
        "coro_root/poll.rs",
        "if !unsafe { hew_cont_done(*frame) } {",
        "if false {",
        None,
    ),
    (
        "root_clear",
        "root_driver",
        "coro_root/poll.rs",
        "*frame = std::ptr::null_mut();",
        "// Deliberately keep the dangling handle.",
        None,
    ),
    (
        "root_after_free",
        "root_driver",
        "coro_root/poll.rs",
        "unsafe { hew_cont_destroy(*frame) };",
        "unsafe { hew_cont_destroy(*frame) }; unsafe { hew_cont_done(*frame) };",
        None,
    ),
    (
        "root_result",
        "root_driver",
        "coro_root/poll.rs",
        "Some(unsafe { hew_coro_state_private_status(state) })",
        "Some(unsafe { hew_coro_state_status(state) })",
        None,
    ),
    (
        "vector_growth",
        "vector",
        "vec.rs",
        "new_cap.checked_mul(2)?",
        "new_cap.saturating_mul(2)",
        "vector_capacity",
    ),
    (
        "vector_extent",
        "vector",
        "vec.rs",
        "let size = capacity\n            .checked_mul((*v).elem_size)\n            .unwrap_or_else(|| allocation_size_overflow());",
        "let size = capacity.wrapping_mul((*v).elem_size);",
        "vector_buffer_layout",
    ),
    (
        "vector_cow",
        "vector",
        "vec.rs",
        "if v.is_null() || hew_vec_is_unique(v) {",
        "if true {",
        "vector_shared_set",
    ),
    (
        "vector_private_detach",
        "vector",
        "vec.rs",
        "if v.is_null() || hew_vec_is_unique(v) {",
        "if v.is_null() {",
        "vector_i32_ops",
    ),
    (
        "vector_sized_header_offset",
        "vector",
        "hew-cabi/src/mem.rs",
        "unsafe { base.add(HEADER).cast::<c_void>() }",
        "unsafe { base.add(1).cast::<c_void>() }",
        "vector_sized_headers_are_distinct_and_independently_releasable",
    ),
    (
        "vector_width_push_move",
        "vector_width",
        "vec/managed.rs",
        "if moved == 0 {\n            try_push_owned(slot, data)",
        "if moved != 0 {\n            try_push_owned(slot, data)",
        None,
    ),
    (
        "vector_width_set_move",
        "vector_width",
        "vec/managed.rs",
        "set_owned_release(slot, index, data, moved == 0, element)",
        "set_owned_release(slot, index, data, moved != 0, element)",
        None,
    ),
    (
        "vector_width_backing_owner",
        "vector_width",
        "vec.rs",
        "if value.owners.fetch_add(1, Ordering::Relaxed) >= isize::MAX as usize {",
        "if value.owners.fetch_add(0, Ordering::Relaxed) >= isize::MAX as usize {",
        None,
    ),
    (
        "vector_width_element_owner",
        "vector_width",
        "vec.rs",
        "let displaced = HewReleaseCursor::detached(slot.cast(), layout);",
        "let displaced = HewReleaseCursor::detached(scratch.cast(), layout);",
        None,
    ),
    (
        "vector_width_remove",
        "vector_width",
        "vec.rs",
        "((*v).len - index - 1) * width,",
        "0, // Deliberately omit the suffix shift.",
        None,
    ),
    (
        "vector_width_release_rest",
        "vector_width",
        "vec.rs",
        "        if stop < end {\n            pending.push(ReleaseItem::VectorElements {",
        "        if false && stop < end {\n            pending.push(ReleaseItem::VectorElements {",
        None,
    ),
    (
        "vector_width_narrowing",
        "vector_width",
        "vec/bounds.rs",
        "W::try_from(index)",
        "W::try_from(index as usize as i64)",
        None,
    ),
    (
        "vector_spurious_abort",
        "vector",
        "vec.rs",
        "unsafe fn try_unique(\n    slot: *mut *mut HewVec,\n    needed: usize,\n) -> Result<(*mut HewVec, OldVector), i32> {",
        "unsafe fn try_unique(\n    slot: *mut *mut HewVec,\n    needed: usize,\n) -> Result<(*mut HewVec, OldVector), i32> { unsafe { abort_vector() };",
        "vector_shared_set",
    ),
    (
        "vector_interior",
        "vector",
        "vec.rs",
        "offset.map_or(source, |offset| (*v).data.add(offset).cast())",
        "source",
        "vector_interior_inputs",
    ),
    (
        "vector_header_lifetime",
        "vector",
        "vec.rs",
        "        crate::mem::buf_free(v.cast()); // ALLOCATOR-PAIRING: GlobalAlloc",
        "        crate::mem::buf_free(v.cast()); // ALLOCATOR-PAIRING: GlobalAlloc\n        (*v).len = 0;",
        "vector_shared_set",
    ),
    (
        "vector_header_uninitialized",
        "vector",
        "vec.rs",
        "(*v).len = 0;\n        (*v).front = 0;\n        (*v).cap = 0;",
        "(*v).len = 0;\n        (*v).cap = 0;",
        "vector_header_starts",
    ),
    (
        "vector_remove",
        "vector",
        "vec.rs",
        "((*v).len - index - 1) * width,",
        "0, // Deliberately omit the suffix shift.",
        "vector_cow_mutations",
    ),
    (
        "vector_get",
        "vector",
        "vec.rs",
        "        match (*v).elem_kind {\n            ElemKind::String => {\n                let raw = (*v).data.cast::<*const HewString>().add(idx).read();",
        "        let idx = 0;\n        match (*v).elem_kind {\n            ElemKind::String => {\n                let raw = (*v).data.cast::<*const HewString>().add(idx).read();",
        "vector_get_clone",
    ),
    (
        "vector_index_narrowing",
        "vector",
        "vec/bounds.rs",
        "W::try_from(index)",
        "W::try_from(index as u32 as i64)",
        "vector_index_u32",
    ),
    (
        "vector_range_narrowing",
        "vector",
        "vec/bounds.rs",
        "W::try_from(end)",
        "W::try_from(end as u32 as i64)",
        "vector_range_u32",
    ),
    (
        "vector_miss_writes_output",
        "vector",
        "vec.rs",
        "let Some(idx) = checked_index(index, (*v).len) else {\n            return Ok(false);",
        "let Some(idx) = checked_index(index, (*v).len) else {\n            out.cast::<u8>().write(1);\n            return Ok(false);",
        "vector_failed_owned",
    ),
    (
        "vector_truncate_narrowing",
        "vector",
        "vec.rs",
        "checked_range(0, new_len, old_len)",
        "checked_range(0, new_len as u32 as i64, old_len)",
        "vector_truncate_to_any_other_length",
    ),
    (
        "vector_truncate_leak",
        "vector",
        "vec.rs",
        "for index in new_len..old_len {\n                    cursors.push(",
        "for index in new_len + 1..old_len {\n                    cursors.push(",
        "vector_truncate_to_zero",
    ),
    (
        "vector_copy",
        "vector",
        "vec.rs",
        "let status = clone_fn.map_or(0, |clone_fn| {\n            clone_fn(data, dst.cast::<core::ffi::c_void>())\n        });",
        "let status = 0;",
        "vector_owned_copy_move",
    ),
    (
        "vector_move",
        "vector",
        "vec.rs",
        "// source's heap is now owned by the Vec; the source is dead.\n        if elem_size > 0 {\n            core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);",
        "// source's heap is now owned by the Vec; the source is dead.\n        if elem_size > 0 {\n            core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);\n            if let Some(clone) = layout.clone_fn { clone(data, dst.cast()); }",
        "vector_owned_copy_move",
    ),
    (
        "vector_pop",
        "vector",
        "vec.rs",
        "// Move out: byte-copy to `out`, leaving no live copy in the buffer (the",
        "if let Some(drop) = layout.drop_fn { drop(src.cast()); }\n        // Move out: byte-copy to `out`, leaving no live copy in the buffer (the",
        "vector_owned_copy_move",
    ),
    (
        "vector_direct_abort",
        "vector",
        "vec.rs",
        "Layout::from_size_align(size.max(1), align).unwrap_or_else(|_| allocation_size_overflow())",
        "Layout::from_size_align(size.max(1), align).unwrap_or_else(|_| libc::abort())",
        "vector_buffer_layout_checks_full_width_extents",
    ),
    (
        "vector_clear",
        "vector",
        "vec.rs",
        "(*v).len = new_len;\n        HewReleaseCursor::join(cursors)",
        "(*v).len = new_len;\n        drop(cursors);\n        ptr::null_mut()",
        "vector_owned_self_overwrite",
    ),
    (
        "vector_displaced_identity",
        "vector",
        "vec.rs",
        "let displaced = HewReleaseCursor::detached(slot.cast(), layout);",
        "let displaced = HewReleaseCursor::detached(scratch.cast(), layout);",
        "vector_owned_self_overwrite",
    ),
    (
        "vector_direct_drop_double",
        "vector",
        "vec.rs",
        "            // All borrows of `v` have ended; drop the stashed element directly.\n            let _ = release_or_detach(displaced_buf.as_mut_ptr().cast(), layout);",
        "            // Deliberately drop the displaced element twice.\n            let _ = release_or_detach(displaced_buf.as_mut_ptr().cast(), layout);\n            let _ = release_or_detach(displaced_buf.as_mut_ptr().cast(), layout);",
        "vector_owned_self_overwrite",
    ),
    (
        "vector_direct_drop_leak",
        "vector",
        "vec.rs",
        "            // All borrows of `v` have ended; drop the stashed element directly.\n            let _ = release_or_detach(displaced_buf.as_mut_ptr().cast(), layout);",
        "            // Deliberately omit dropping the displaced element.",
        "vector_owned_self_overwrite",
    ),
    (
        "vector_direct_drop_staged_after_commit",
        "vector",
        "vec.rs",
        "            scratch_guard.live = false;\n            drop(scratch_guard);\n            drop(scratch_buf);",
        "            // Deliberately drop the staged replacement after installing it.\n            drop(scratch_guard);\n            drop(scratch_buf);",
        "vector_owned_self_overwrite",
    ),
]
# Truncation copies only the surviving prefix. Other mutations detach
# the complete live range through the ordinary owner-slot operation.
DETACH = "let (v, _old) = unique(slot, 0);"
DETACHES = {
    "remove_owned": 'let idx = require_index(index, len, "Vec.remove()");',
    "swap": "if i == j {\n            return;\n        }",
    "pop": "if (*v).len == 0 {\n            return 0;\n        }",
}
MUTATIONS += [
    (
        f"vector_width_{name}_detach",
        "vector_width",
        "vec.rs",
        before + "\n        " + DETACH,
        before,
        None,
    )
    for name, before in DETACHES.items()
]
MUTATIONS += [
    (
        "vector_width_set_detach",
        "vector_width",
        "vec.rs",
        "let (v, _old) = match try_unique(slot, 0) {\n            Ok(private) => private,",
        "let v = match try_unique(slot, 0) {\n            Ok(_) => v,",
        None,
    ),
    (
        "vector_width_truncate_detach",
        "vector_width",
        "vec.rs",
        "if !hew_vec_is_unique(v) {",
        "if false {",
        None,
    ),
    (
        "vector_width_managed_detach",
        "vector_width",
        "vec/managed.rs",
        "return try_unique(slot, 0).err().unwrap_or(0);",
        "return 0;",
        None,
    ),
    (
        "vector_width_append_detach",
        "vector_width",
        "vec.rs",
        "let (dst, _old) = try_unique(slot, new_len)?;",
        "// Deliberately write into shared storage.",
        None,
    ),
    (
        "vector_width_push_detach",
        "vector_width",
        "vec.rs",
        "let (v, _old) = try_unique(slot, new_len)?;\n        let data = ensure_cap_with_source(v, new_len, data);\n        let dst = (*v).data.add(len * elem_size);\n        // Memcpy first",
        "let data = ensure_cap_with_source(v, new_len, data);\n        let dst = (*v).data.add(len * elem_size);\n        // Memcpy first",
        None,
    ),
]
# Each send's refusal at an ended channel: the text after its check.
REFUSALS = {
    "poll": "return (2, Some(envelope));",
    "slot": "// Consumer gone",
    "blocking": "// The channel reached",
    "try": "return (TrySendResult::Closed, Some(item));",
}
ENDS = ["stream_closed", "sink_closed", "sink_fault"]


def refuses(ends):
    return "if " + " || ".join(f"inner.{end}" for end in ends) + " {"


MUTATIONS += [
    (
        f"channel_{name}_send_after_{end}",
        "channel_loom",
        "channel_core.rs",
        refuses(ENDS) + indent + after,
        refuses([e for e in ENDS if e != end]) + indent + after,
        "refused_send",
    )
    for name, after in REFUSALS.items()
    for indent in ["\n" + " " * (20 if name == "blocking" else 16)]
    for end in ENDS
]
CONCURRENT = {
    "cancellation_delivery",
    "await_race",
    "sleep_teardown",
    "semaphore",
    "supervisor",
    "managed_budget",
    "read_slot",
}
# Loom binaries: feature -> (binary, assertion prefix its models name).
BINARIES = {
    "periodic_loom": ("periodic", "periodic:"),
    "reactor_loom": ("reactor", "reactor:"),
    "worker_wake_loom": ("worker-wake", "worker wake:"),
    "turn_wake_loom": ("turn-wake", "turn wake:"),
    "channel_loom": ("channels", "channel:"),
    "fault_loom": ("faults", "fault:"),
    "executor_loom": ("executor", "executor:"),
}
# Defects that leave a thread waiting for good, which Loom reports itself.
STRANDED = {
    "channel_callback_lock",
    "channel_delivery_blocked_receiver",
    "channel_close_blocked_receiver",
    "channel_close_blocked_sender",
    "channel_close_first_blocked_receiver",
    "channel_close_first_blocked_sender",
    "channel_fault_blocked_waiter",
    "channel_release_lock",
    "channel_registration_lock",
    "reactor_insert_lock",
    "channel_cancelled_wait",
    "channel_blocking_send_after_stream_closed",
    "channel_blocking_send_after_sink_closed",
    "channel_blocking_send_after_sink_fault",
}
KANI_PREFIXES = (
    "protocol",
    "wheel",
    "lifecycle",
    "heap",
    "root",
    "vector",
    "executor",
    "fault",
    "restart",
    "one-shot",
)


def cargo(proof, *args):
    return [
        "cargo",
        args[0],
        "--manifest-path",
        str(proof / "Cargo.toml"),
        "--locked",
        *args[1:],
    ]


def check(proof, name, feature, harness):
    """The command that must find the defect, and whether its output did."""
    if feature in BINARIES:
        binary, prefix = BINARIES[feature]
        args = cargo(proof, "run", "--features", feature, "--bin", binary)
        if harness:
            args += ["--", harness]

        def detected(result):
            failure = result.returncode != 0 and "panicked at" in result.stderr
            if name == "executor_relaxed_publication":
                return (
                    failure
                    and "Causality violation:" in result.stderr
                    and "UnsafeCell" in result.stderr
                )
            stranded = name in STRANDED and "deadlock" in result.stderr
            return failure and (prefix in result.stderr or stranded)

        return args, detected
    if feature in ("failure_properties", "wait_slot_loom"):
        selection = harness or "failure_properties"
        args = cargo(proof, "test", "--features", feature, "--lib", "--", selection)

        def detected(result):
            if feature == "failure_properties":
                return (
                    result.returncode != 0
                    and "minimal failing input:" in result.stdout
                    and "Test failed:" in result.stdout
                )
            return (
                result.returncode != 0
                and "panicked at" in result.stdout
                and f"{selection} ... FAILED" in result.stdout
            )

        return args, detected
    if feature == "vector_width":
        args = [sys.executable, proof / "check_vector_widths.py", "--runtime-only"]

        # Only a 32-bit word narrows an index to one the vector holds.
        widths = [32] if name == "vector_width_narrowing" else [64, 32]

        def detected(result):
            return result.returncode != 0 and all(
                f"Production Vec mismatch on {bits}-bit" in result.stdout
                for bits in widths
            )

        return args, detected
    if feature in CONCURRENT and harness is None:
        args = cargo(
            proof, "run", "--features", "loom", "--bin", "protocols", "--", feature
        )

        def detected(result):
            return (
                result.returncode != 0
                and "panicked at" in result.stderr
                and any(p + ":" in result.stderr for p in ("protocol", "lifecycle"))
            )

        return args, detected
    # No concrete playback: the trace it asks the solver for costs several times
    # the proof, in time and memory, and the failed check is the finding.
    args = command(proof, feature)
    if harness and feature != "read_slot":
        if "--harness" in args:
            args[args.index("--harness") + 1] = harness
        else:
            # Everything after `--cbmc-args` goes to the solver.
            at = args.index("--output-format")
            args[at:at] = ["--harness", harness]

    def detected(result):
        named = any(f'Failed Checks: "{p}:' in result.stdout for p in KANI_PREFIXES)
        # These witnesses free a retained object. Their expected violation is
        # Kani's built-in memory check, not a user assertion after UB.
        freed = name in (
            "read_slot_lifetime",
            "vector_interior",
            "timer_index_double_free",
        ) and (
            "Failed Checks: dereference failure: deallocated dynamic object"
            in result.stdout
            or (
                name == "vector_interior"
                and "Failed Checks: memcpy source region readable" in result.stdout
            )
        )
        # A C abort outside `abort_vector` fails as an invoked process abort.
        aborted = (
            name == "vector_direct_abort"
            and "Failed Checks: Function abort() was invoked" in result.stdout
        )
        # The harness reads null once a duplicate insert returns.
        returned = (
            name == "timer_index_duplicate_accepted"
            and "Failed Checks: dereference failure: pointer NULL" in result.stdout
        )
        # `run.command` turns on the solver's leak check where a harness owns
        # everything it allocates, so a leak there is always the defect's.
        leaked = (
            "--memory-leak-check" in args
            and "Failed Checks: dynamically allocated memory never freed"
            in result.stdout
        )
        return (
            result.returncode == 1
            and "VERIFICATION:- FAILED" in result.stdout
            and (named or freed or leaked or aborted or returned)
        )

    return args, detected


def source_path(root, filename):
    if filename.startswith("hew-cabi/"):
        return root / filename
    return root / "hew-runtime/src" / filename


class Tree:
    """A copy of the runtime, C-ABI, and proof sources, with its own build output."""

    def __init__(self, folder):
        self.folder = folder
        # The whole runtime source tree, so every file a host includes is present.
        self.runtime = folder / "hew-runtime/src"
        shutil.copytree(ROOT / "hew-runtime/src", self.runtime)
        shutil.copytree(
            ROOT / "hew-cabi",
            folder / "hew-cabi",
            ignore=shutil.ignore_patterns("target"),
        )
        root_manifest = (ROOT / "Cargo.toml").read_text()
        workspace_manifest = root_manifest.split("\n[profile.", 1)[0]
        workspace_manifest = re.sub(
            r"(?ms)^members\s*=\s*\[.*?\]",
            'members = ["hew-cabi"]',
            workspace_manifest,
            count=1,
        )
        workspace_manifest = re.sub(
            r"(?ms)^exclude\s*=\s*\[.*?\]",
            'exclude = ["proofs/runtime_protocols"]',
            workspace_manifest,
            count=1,
        )
        (folder / "Cargo.toml").write_text(workspace_manifest + "\n")
        self.proof = folder / "proofs/runtime_protocols"
        shutil.copytree(
            PROOFS, self.proof, ignore=shutil.ignore_patterns("target", "__pycache__")
        )
        self.env = {**os.environ, "CARGO_TARGET_DIR": str(folder / "target")}

    def undetected(self, logs, name, feature, filename, before, after, harness):
        """How the checks missed this defect, or None where they reject it.

        A timeout says nothing about the defect, so it is neither a rejection,
        even where another harness of the same run found one, nor a survival.
        """
        source = source_path(ROOT, filename).read_text()
        target = source_path(self.folder, filename)
        args, detected = check(self.proof, name, feature, harness)
        try:
            target.write_text(source.replace(before, after, 1))
            result = subprocess.run(args, text=True, capture_output=True, env=self.env)
        finally:
            target.write_text(source)
        log = logs / f"mutant-{name}.log"
        log.write_text(result.stdout + result.stderr)
        if "CBMC timed out" in result.stdout:
            return f"TIMED OUT {name}: a proof reached its time limit; see {log}"
        if not detected(result):
            return f"SURVIVED {name}: no counterexample; see {log}"
        print(f"Rejected {name} with a counterexample", flush=True)
        return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--mutation", choices=[mutation[0] for mutation in MUTATIONS])
    parser.add_argument(
        "--feature", choices=sorted({mutation[1] for mutation in MUTATIONS})
    )
    # Most checks keep one core busy, in up to two and a half gigabytes.
    parser.add_argument(
        "--jobs", type=int, default=min(4, max(1, (os.cpu_count() or 1) // 2))
    )
    selected = anchors.parse(
        parser,
        [(m[0], source_path(ROOT, m[2]), m[3]) for m in MUTATIONS],
    )
    mutations = [
        m
        for m in MUTATIONS
        if (not selected.mutation or m[0] == selected.mutation)
        and (not selected.feature or m[1] == selected.feature)
    ]
    if not mutations:
        raise SystemExit("No implementation defects selected")
    logs = PROOFS / "target/proof-logs"
    logs.mkdir(parents=True, exist_ok=True)
    jobs = min(selected.jobs, len(mutations))
    with tempfile.TemporaryDirectory(prefix="hew-protocol-mutants-") as directory:
        trees = SimpleQueue()
        for number in range(jobs):
            trees.put(Tree(Path(directory) / str(number)))

        def attempt(mutation):
            tree = trees.get()
            try:
                defect = tree.undetected(logs, *mutation)
            finally:
                trees.put(tree)
            if defect:
                print(defect, flush=True)
            return defect

        with ThreadPoolExecutor(jobs) as pool:
            results = pool.map(attempt, mutations)
            undetected = [defect for defect in results if defect]
    if undetected:
        raise SystemExit(
            "\n".join(
                [
                    f"{len(undetected)} of {len(mutations)} implementation defects were not rejected:"
                ]
                + undetected
            )
        )
    print(f"Rejected all {len(mutations)} implementation defects", flush=True)


if __name__ == "__main__":
    main()
