----------------------------- MODULE Supervision -----------------------------
(***************************************************************************)
(* Hew supervision as hew-runtime/src/supervisor implements it.            *)
(*                                                                         *)
(* One state record `st` holds the runtime state; each action is one       *)
(* critical section or one supervisor turn of the runtime.  Comments cite  *)
(* the code each step follows (paths relative to hew-runtime/src).  The    *)
(* README in this directory states what is modelled and what is not.      *)
(*                                                                         *)
(* Tree: flat, the root R supervises actors a, b, c in declaration order;  *)
(* nested, R supervises the nested supervisor N and the actor c, and N     *)
(* supervises a and b.                                                     *)
(***************************************************************************)
EXTENDS Naturals, Sequences, FiniteSets, TLC

CONSTANTS
    Nested,       \* BOOLEAN: the nested tree instead of the flat one
    StratR,       \* "one_for_one" | "one_for_all" | "rest_for_one"
    StratN,
    KindA, KindB, KindC, KindN,   \* "permanent" | "transient" | "temporary"
    MaxRR, MaxRN, \* intensity: at most this many restarts ...
    Window,       \* ... within this many ticks (inclusive, restart_history.rs:31)
    MaxTime,      \* clock bound
    MaxCrash,     \* crash bound
    MaxRoleStop,  \* bound on stop(role) requests
    MaxPark,      \* bound on constructor suspensions
    Hooks,        \* BOOLEAN: children declare #[on(crash)] and may answer any CrashAction
    RootStop,     \* BOOLEAN: stop(root) and the program's end may happen
    MainReturn,   \* BOOLEAN: main may return before the program's end
    Terminate,    \* BOOLEAN: terminate(root) and terminate(R.N) may be requested
    StuckInit,    \* BOOLEAN: a replacement's init may never finish before the program's end
    MaxInitFault, \* bound on replacements that fault in init
    Mutation      \* "none" or the name of one deliberate defect (README)

ASSUME Mutation \in {"none", "budget_le", "window_exclusive", "no_running_check",
                     "no_publish_cancel_check", "settle_joined_twice", "rest_prefix",
                     "restart_temporary", "no_group_wake", "ending_not_gone",
                     "stop_restarts", "detached_new_record", "no_group_join",
                     "no_hand_over", "hook_escalate_keeps_running",
                     "group_restarts_temporary", "group_restarts_stopped",
                     "stop_during_build_escalates", "group_rebuilds_given_up",
                     "stop_not_held", "root_stop_not_held",
                     "late_crash_unrecovered", "terminate_held",
                     "end_waits_for_init", "held_stop_never_applies",
                     "nested_left_running", "root_held_never_applies",
                     "end_skips_held_stops", "main_return_cuts",
                     "init_fault_uncharged", "init_fault_gives_up",
                     "held_stop_no_notify"}

(* ---------------------------------------------------------------------- *)
(* The tree                                                                *)
(* ---------------------------------------------------------------------- *)
None == "none"
Sups == IF Nested THEN {"R", "N"} ELSE {"R"}
Kids(s) == IF s = "N" THEN <<"a", "b">>
           ELSE IF Nested THEN <<"N", "c">> ELSE <<"a", "b", "c">>
KidSet(s) == {Kids(s)[i] : i \in 1..Len(Kids(s))}
ActorRoles == {"a", "b", "c"}
Roles == IF Nested THEN ActorRoles \cup {"N"} ELSE ActorRoles
Owner(r) == IF Nested /\ r \in {"a", "b"} THEN "N" ELSE "R"
Parent(s) == IF s = "N" THEN "R" ELSE None
Kind(r) == CASE r = "a" -> KindA [] r = "b" -> KindB [] r = "c" -> KindC [] r = "N" -> KindN
Strat(s) == IF s = "N" THEN StratN ELSE StratR
MaxR(s) == IF s = "N" THEN MaxRN ELSE MaxRR
Pos(r) == CHOOSE i \in 1..Len(Kids(Owner(r))) : Kids(Owner(r))[i] = r
Below(s) == IF s = "R" THEN Roles ELSE {"a", "b"}
MaxRec == 2 * MaxCrash
Recs == 1..MaxRec
SupOf(r) == r  \* the nested role "N" names the supervisor it holds

(* Restart kinds, mod.rs:512 restart_policy_restarts and role_book.rs:210.  *)
Restarts(kind, reason) ==
    CASE kind = "permanent" -> TRUE
      [] kind = "temporary" -> FALSE
      [] OTHER -> reason # "stopped"

\* A role request's ruling (role_book.rs:210 request_ruling): a stop returns
\* the role only when its kind restarts after Stopped.
ReqRuling(r, cause) == IF Restarts(Kind(r), cause) THEN "Returning" ELSE "Gone"

NoGroup == [on |-> FALSE, fails |-> <<>>, roles |-> {}, stopping |-> None,
            phase |-> "stop", todo |-> <<>>, held |-> FALSE, origin |-> "join",
            stuck |-> FALSE, cut |-> FALSE]

(* ---------------------------------------------------------------------- *)
(* State                                                                   *)
(* ---------------------------------------------------------------------- *)
VARIABLE st

vars == <<st>>

Init ==
    st = [now      |-> 0,
          \* roles: the latest incarnation and its slot (roster + role book)
          inc      |-> [r \in Roles |-> 1],
          ast      |-> [r \in ActorRoles |-> "run"],
          occ      |-> [r \in Roles |-> TRUE],
          rul      |-> [r \in Roles |-> "Live"],
          req      |-> [r \in Roles |-> FALSE],
          flt      |-> [r \in Roles |-> 0],
          pend     |-> [r \in Roles |-> {}],
          spent    |-> [r \in Roles |-> FALSE],
          crec     |-> [r \in ActorRoles |-> 0],
          hook     |-> [r \in ActorRoles |-> "restart"],
          gaveup   |-> [r \in ActorRoles |-> 0],  \* the incarnation a GiveUp answer left down
          \* supervisors
          srun     |-> [s \in Sups |-> TRUE],
          scanc    |-> [s \in Sups |-> FALSE],
          ending   |-> [s \in Sups |-> None],
          sst      |-> [s \in Sups |-> "run"],
          selfup   |-> [s \in Sups |-> TRUE],
          smb      |-> [s \in Sups |-> <<>>],
          hist     |-> [s \in Sups |-> <<>>],
          grp      |-> [s \in Sups |-> NoGroup],
          tdq      |-> [s \in Sups |-> <<>>],
          tdcur    |-> [s \in Sups |-> None],
          notifyUp |-> [s \in Sups |-> FALSE],
          \* fault records (exit_status/state.rs)
          rec      |-> [k \in Recs |-> "unused"],
          fin      |-> [k \in Recs |-> 0],
          rrole    |-> [k \in Recs |-> None],   \* the role whose crash opened it
          rsup     |-> [k \in Recs |-> 0],      \* N's incarnation above that role, 0 when none
          rinc     |-> [k \in Recs |-> 0],      \* the incarnation whose crash opened it
          joined   |-> [k \in Recs |-> 0],      \* the record it waits on (exit_status.rs JOINED)
          handed   |-> [s \in Sups |-> [i |-> 0, k |-> 0]],  \* exit_status.rs HANDED_OVER
          unrec    |-> FALSE,
          nrec     |-> 0,
          crashes  |-> 0,
          roleStops |-> 0,
          parks    |-> 0,
          initFaults |-> 0,
          stopReq  |-> FALSE,
          heldStop |-> FALSE,
          heldRecs |-> {},     \* records whose restart a held stop of N waits for
          rootHeld |-> FALSE,
          returned |-> FALSE,  \* `main` returned
          ended    |-> FALSE,  \* a shutdown request or a signal arrived
          termReq  |-> FALSE,  \* terminate(root) was requested
          termN    |-> 0,      \* the incarnation of N that terminate(R.N) ended
          rootHeldRecs |-> {}, \* records whose restart a held stop of R waits for
          \* history, read only by the properties
          charges  |-> <<>>,
          retries  |-> <<>>,   \* replacements retried after a fault in init
          initGiveups |-> <<>>, \* give-ups a fault in init caused
          escs     |-> <<>>,
          pubs     |-> <<>>,
          groups   |-> <<>>,
          declined |-> [r \in Roles |-> 0],
          lost     |-> FALSE]

SupInc(w, s) == IF s = "N" THEN w.inc["N"] ELSE 1

(* ---------------------------------------------------------------------- *)
(* Reading a role (role_book.rs, role.rs:150 ruling_at)                    *)
(* ---------------------------------------------------------------------- *)
OwnRuling(w, r) ==   \* role_book.rs:144
    IF w.rul[r] = "Live" /\ w.pend[r] # {} THEN "Returning" ELSE w.rul[r]

PassesDown(w, r) ==  \* role_book.rs:154
    IF w.rul[r] # "Live" THEN w.rul[r]
    ELSE IF \E m \in w.pend[r] : m[2] THEN "Returning" ELSE None

\* The ruling a reader of role r gets: the outermost ending supervisor or
\* nested hop on the path overrides the role's own ruling.
EffRuling(w, r) ==
    LET s == Owner(r)
        o1 == IF w.ending[s] # None THEN w.ending[s] ELSE None
        o2 == IF s = "N" /\ PassesDown(w, "N") # None THEN PassesDown(w, "N") ELSE o1
        o3 == IF s = "N" /\ w.ending["R"] # None THEN w.ending["R"] ELSE o2
    IN IF o3 # None THEN o3 ELSE OwnRuling(w, r)

(* ---------------------------------------------------------------------- *)
(* Restart budget (restart_history.rs, mod.rs:2167-2174)                   *)
(* ---------------------------------------------------------------------- *)
InWindow(w, t) ==
    IF Mutation = "window_exclusive" THEN w.now - t < Window ELSE w.now - t <= Window

Recent(w, s) == Cardinality({i \in DOMAIN w.hist[s] : InWindow(w, w.hist[s][i])})

WithinBudget(w, s) ==   \* restart.rs:522 and 622
    IF Mutation = "budget_le" THEN Recent(w, s) <= MaxR(s) ELSE Recent(w, s) < MaxR(s)

\* role.rs:664 budget_allows (no backoff modelled)
BudgetAllows(w, s) == Parent(s) # None \/ (MaxR(s) > 0 /\ Recent(w, s) < MaxR(s))

Charge(w, s) ==   \* restart_history.rs:6 record: keep at most `limit` stamps
    LET h == w.hist[s]
        h1 == IF Len(h) >= MaxR(s) /\ Len(h) > 0 THEN Tail(h) ELSE h
    IN [w EXCEPT !.hist[s] = IF MaxR(s) = 0 THEN h ELSE Append(h1, w.now),
                 !.charges = Append(@, [s |-> s, i |-> SupInc(w, s), t |-> w.now])]

(* ---------------------------------------------------------------------- *)
(* Strategies (restart_policy.rs:21 choose_roles)                          *)
(* ---------------------------------------------------------------------- *)
CodeChoose(w, s, f) ==
    LET live == {r \in KidSet(s) : ~w.spent[r]}
        sel == CASE Strat(s) = "one_for_one" -> {r \in live : r = f}
                 [] Strat(s) = "one_for_all" -> live
                 [] Strat(s) = "rest_for_one" ->
                        IF Mutation = "rest_prefix" THEN {r \in live : Pos(r) <= Pos(f)}
                        ELSE {r \in live : Pos(r) >= Pos(f)}
    IN IF f \in sel THEN sel ELSE {}

(* ---------------------------------------------------------------------- *)
(* Fault records (exit_status.rs:143, exit_status/state.rs:164)            *)
(* ---------------------------------------------------------------------- *)
Release(w, k) == [w EXCEPT !.pend = [r \in Roles |-> {m \in @[r] : m[1] # k}]]

Open(w, k) == w.rec[k] \in {"open", "escalated"}

\* A restart is in flight that brings back the role whose crash opened k:
\* its owner's group took the role, or an ancestor's restart took the nested
\* supervisor above it (spec 5.3, 5.5), or one already brought it back.
\* Settling k unrecovered then would fail the program although the role
\* returns.
Restoring(w, k) ==
    LET r == w.rrole[k] IN
    /\ r # None
    /\ \/ LET g == w.grp[Owner(r)] IN
            g.on /\ w.srun[Owner(r)] /\ r \in g.roles /\ ~w.spent[r]
       \/ w.occ[r] /\ w.inc[r] > w.rinc[k] /\ ~w.spent[r] /\ \A s \in Sups : w.srun[s]
       \/ /\ w.rsup[k] # 0 /\ w.rsup[k] = w.inc["N"] /\ ~w.spent["N"]
          /\ \/ \E j \in Recs : j # k /\ w.rec[j] = "escalated" /\ w.srun["R"]
                               /\ \E i \in DOMAIN w.escs : w.escs[i].k = j /\ w.escs[i].i = w.rsup[k]
             \/ w.grp["R"].on /\ w.srun["R"] /\ "N" \in w.grp["R"].roles

\* exit_status.rs join_handed_over: an unrecovered ruling on a record whose
\* subtree an ancestor's restart took over joins that restart's open record.
JoinInto(w, k) ==
    IF w.rsup[k] # 0 /\ w.handed["N"].i = w.rsup[k] /\ w.handed["N"].k \notin {0, k}
       /\ Open(w, w.handed["N"].k) /\ Mutation # "no_hand_over"
    THEN w.handed["N"].k ELSE 0

\* Settle each record joined to k with k's ruling (exit_status.rs take_joined).
SettleJoined(w, k, ruling) ==
    LET J == {j \in Recs : w.joined[j] = k}
        w1 == [w EXCEPT !.fin = [j \in Recs |-> IF j \in J THEN @[j] + 1 ELSE @[j]],
                        !.rec = [j \in Recs |-> IF j \in J THEN ruling ELSE @[j]],
                        !.joined = [j \in Recs |-> IF j \in J THEN 0 ELSE @[j]],
                        !.pend = [r \in Roles |-> {m \in @[r] : m[1] \notin J}],
                        !.handed = [s \in Sups |-> IF @[s].k = k THEN [i |-> 0, k |-> 0] ELSE @[s]]]
    IN w1

\* "handled", "accepted" (a ruling the program declared, exit_status.rs
\* FaultRuling::Accepted) and "unrecovered" settle; "escalated" and "armed"
\* leave it open.
Settle(w, k, ruling) ==
    IF k = 0 THEN w
    ELSE IF ruling = "unrecovered" /\ Open(w, k) /\ JoinInto(w, k) # 0
    THEN LET into == JoinInto(w, k)
         IN [w EXCEPT !.joined = [j \in Recs |-> IF j = k \/ @[j] = k THEN into ELSE @[j]]]
    ELSE LET w1 == IF ruling = "unrecovered"
                   THEN [w EXCEPT !.unrec = TRUE,
                                  !.lost = @ \/ (Open(w, k) /\ Restoring(w, k))]
                   ELSE w
             open == Open(w, k)
         IN CASE ruling \in {"handled", "accepted", "unrecovered"} ->
                    LET w2 == [w1 EXCEPT !.fin[k] = @ + 1] IN
                    IF open THEN SettleJoined(Release([w2 EXCEPT !.rec[k] = ruling], k), k, ruling)
                    ELSE w2
              [] ruling = "escalated" ->
                    IF w.rec[k] = "open" THEN [w1 EXCEPT !.rec[k] = "escalated"] ELSE w1
              [] OTHER -> w1

SettleAll(w, F, ruling) ==   \* F: a sequence of <<role, record>>
    LET Go[i \in 0..Len(F)] == IF i = 0 THEN w ELSE Settle(Go[i - 1], F[i][2], ruling)
    IN Go[Len(F)]

(* ---------------------------------------------------------------------- *)
(* Role book writes (role_book.rs:289 rule)                                *)
(* ---------------------------------------------------------------------- *)
RuledRestart(w, r) ==  \* role_book.rs:327
    IF w.rul[r] = "Gone" THEN w ELSE [w EXCEPT !.rul[r] = "Returning"]

Spend(w, r) ==         \* teardown.rs:233 mark_child_spec_spent; role_book.rs:337
    [w EXCEPT !.spent[r] = TRUE, !.rul[r] = "Gone"]

\* role.rs:724 publish_crash_ruling: the crashed role's ruling, its record
\* and the pending marks on the siblings its strategy takes and on the nested
\* role above.  `k` is a fresh record.
PublishCrashRuling(w, r, k) ==
    LET s == Owner(r)
        returns == ~w.spent[r] /\ Restarts(Kind(r), "crashed") /\ BudgetAllows(w, s)
        \* role_book.rs:423 faulted: only the occupant's first fault counts
        mine == w.occ[r] /\ w.flt[r] = 0
        w1 == IF mine
              THEN [w EXCEPT !.flt[r] = k,
                             !.pend[r] = IF w.req[r] THEN @ ELSE @ \cup {<<k, TRUE>>},
                             !.rul[r] = IF ~w.req[r] /\ @ = "Live"
                                        THEN (IF returns THEN "Returning" ELSE "Gone")
                                        ELSE @]
              ELSE w
        taken == IF Strat(s) = "one_for_one" THEN {}
                 ELSE {t \in CodeChoose(w, s, r) \ {r} :
                          Kind(t) # "temporary" \/ Mutation = "group_restarts_temporary"}
        w2 == [w1 EXCEPT !.pend = [t \in Roles |->
                   IF t \in taken /\ w1.rul[t] # "Gone" THEN @[t] \cup {<<k, TRUE>>} ELSE @[t]]]
        w3 == IF s = "N" /\ w2.rul["N"] # "Gone"
              THEN [w2 EXCEPT !.pend["N"] = @ \cup {<<k, FALSE>>}] ELSE w2
    IN [w3 EXCEPT !.rec[k] = "open", !.nrec = k, !.rrole[k] = r,
                  !.rsup[k] = IF s = "N" THEN w.inc["N"] ELSE 0, !.rinc[k] = w.inc[r]]

(* ---------------------------------------------------------------------- *)
(* Supervisor mailbox (mod.rs:1163 admit_child_event)                      *)
(* ---------------------------------------------------------------------- *)
Ev(t, r, i, k) == [t |-> t, r |-> r, i |-> i, k |-> k]

\* Send a system event; a refused send settles its record unrecovered.
SendEv(w, s, e) ==
    IF w.selfup[s] THEN [w EXCEPT !.smb[s] = Append(@, e)]
    ELSE Settle(w, e.k, "unrecovered")

\* A group restart's waker raises GroupRestart once the stop it waits for ends.
WakeGroup(w, s, r) ==
    IF w.grp[s].on /\ w.grp[s].stopping = r /\ Mutation # "no_group_wake"
    THEN SendEv(w, s, Ev("group", r, 0, 0)) ELSE w

(* ---------------------------------------------------------------------- *)
(* Supervisor end (teardown.rs:31, 54, 179; mod.rs:2779)                   *)
(* ---------------------------------------------------------------------- *)

\* teardown.rs:54 begin_supervisor_end: the parent's nested role is ruled by
\* the end's cause, then the supervisor's own book records its ending, which
\* every role below reads.
BeginEnd(w, s, cause) ==
    IF s = "N"
    THEN LET w1 == IF w.occ["N"] /\ ~w.req["N"] /\ w.flt["N"] = 0 /\ w.rul["N"] = "Live"
                   THEN [w EXCEPT !.req["N"] = TRUE, !.rul["N"] = ReqRuling("N", cause)]
                   ELSE w
             r == IF OwnRuling(w1, "N") = "Returning" THEN "Returning" ELSE "Gone"
         IN IF w1.ending["N"] # None THEN w1
            ELSE [w1 EXCEPT !.ending["N"] = IF Mutation = "ending_not_gone" THEN None ELSE r]
    ELSE IF w.ending[s] # None \/ Mutation = "ending_not_gone" THEN w
         ELSE [w EXCEPT !.ending[s] = "Gone"]

\* teardown.rs:179 publish_supervisor_cancellation, then running = 0.  A group
\* parked in the roster has its records settled; one a dispatch holds keeps
\* them (restart.rs:230).
Cancel(w, s) ==
    LET g == w.grp[s]
        w1 == [w EXCEPT !.scanc[s] = TRUE, !.srun[s] = FALSE]
    IN IF g.on /\ ~g.held
       THEN [SettleAll(w1, g.fails, "unrecovered") EXCEPT !.grp[s].fails = <<>>]
       ELSE w1

\* teardown.rs:31 request_supervisor_shutdown and the teardown task it
\* publishes (teardown.rs:524 SupervisorTeardown::new).  A second request
\* finds the teardown claimed (teardown.rs:11) and changes nothing more.
StartTeardown(w, s, cause) ==
    IF w.sst[s] # "run" THEN w
    ELSE [Cancel(BeginEnd(w, s, cause), s) EXCEPT !.sst[s] = "td_self"]

\* mod.rs:2779 stop_and_maybe_escalate, then the caller's settle.  A
\* supervisor with a parent first hands its subtree to the record it
\* escalates, so the records its stop settles unrecovered join it.
HandOver(w, s, k) ==
    IF k # 0 /\ Open(w, k) /\ w.handed[s].k = 0 /\ Mutation # "no_hand_over"
    THEN [w EXCEPT !.handed[s] = [i |-> SupInc(w, s), k |-> k]] ELSE w

StopAndEscalate(w, s, k) ==
    LET w0 == IF Parent(s) = None THEN w ELSE HandOver(w, s, k)
        w1 == Cancel(BeginEnd(w0, s, "crashed"), s) IN
    IF Parent(s) = None
    THEN Settle(StartTeardown(w1, s, "crashed"), k, "unrecovered")
    ELSE IF w1.selfup[Parent(s)]
         THEN Settle([w1 EXCEPT !.smb[Parent(s)] = Append(@, Ev("escalated", s, SupInc(w1, s), k)),
                                !.escs = Append(@, [s |-> s, i |-> SupInc(w1, s), k |-> k])],
                     k, "escalated")
         ELSE Settle(w1, k, "unrecovered")

(* ---------------------------------------------------------------------- *)
(* Group restarts (restart.rs:76-456, native.rs:774-860)                   *)
(* ---------------------------------------------------------------------- *)
Ended(w, r) == IF r = None THEN TRUE ELSE IF r = "N" THEN w.sst["N"] = "ended" ELSE w.ast[r] = "ended"

\* restart.rs:230 return_group_restart: park the group in the roster.
Park(w, s, g) ==
    IF w.scanc[s]
    THEN [SettleAll(w, g.fails, "unrecovered") EXCEPT !.grp[s] = [g EXCEPT !.held = FALSE, !.fails = <<>>]]
    ELSE [w EXCEPT !.grp[s] = [g EXCEPT !.held = FALSE]]

\* The group came back without its roles: restart.rs:95-110 settles the
\* earlier failures and escalates the last; restart.rs:1150-1163 escalates
\* the first and settles the rest.
\* The ruling comes first, so the rest join an escalation.  A supervisor
\* already stopping (a requested stop cancelled the build) has no failure of
\* its own: it neither escalates nor charges its parent (restart.rs:460).
FailGroup(w, s, F, origin) ==
    IF Len(F) = 0 THEN w
    ELSE LET answered == IF origin = "join" THEN F[Len(F)][2] ELSE F[1][2]
             rest == CASE Mutation = "settle_joined_twice" -> F
                       [] origin = "join" -> SubSeq(F, 1, Len(F) - 1)
                       [] OTHER -> Tail(F)
             w1 == IF w.scanc[s] /\ Mutation # "stop_during_build_escalates"
                   THEN Settle(w, answered, "unrecovered")
                   ELSE StopAndEscalate(w, s, answered)
         IN SettleAll(w1, rest, "unrecovered")

\* restart.rs:285 stop_group_role and mod.rs:2587 take_child_slot_by_identity:
\* the role returns, its occupant leaves the slot and stops gracefully; a
\* nested supervisor's teardown begins.  A temporary role, or one whose
\* requested stop keeps it down, is stopped and spent, not started again
\* (spec 5.2).  A nested supervisor the group brings back is handed to the
\* group's first record.
StaysDown(w, r) ==
    \/ Kind(r) = "temporary" /\ Mutation # "group_restarts_temporary"
    \/ r \in ActorRoles /\ w.gaveup[r] = w.inc[r] /\ Mutation # "group_rebuilds_given_up"
    \/ w.req[r] /\ ReqRuling(r, "stopped") = "Gone" /\ Mutation # "group_restarts_stopped"

StopGroupRole(w, s, g, r) ==
    LET down == StaysDown(w, r)
        w0 == IF down THEN Spend(w, r) ELSE RuledRestart(w, r)
        w1 == [w0 EXCEPT !.occ[r] = FALSE,
                         !.grp[s] = [g EXCEPT !.stopping = r, !.held = FALSE],
                         !.handed = IF r = "N" /\ ~down /\ Len(g.fails) > 0 /\ g.fails[1][2] # 0
                                       /\ Open(w, g.fails[1][2]) /\ @["N"].k = 0
                                       /\ Mutation # "no_hand_over"
                                    THEN [@ EXCEPT !["N"] = [i |-> w.inc["N"], k |-> g.fails[1][2]]]
                                    ELSE @]
        \* An occupant that has already ended completes its stop at once
        \* (ChildStop::begin on a finished completion).
        w2 == IF Ended(w, r) THEN SendEv(w1, s, Ev("group", r, 0, 0)) ELSE w1
    IN IF r = "N"
       THEN StartTeardown(w2, "N", "stopped")
       ELSE [w2 EXCEPT !.ast[r] = IF @ = "run" THEN "drain" ELSE @]

\* The roles a group restarts, in start order (native.rs:774).
StartOrder(S) ==
    LET n == Cardinality(S)
    IN [i \in 1..n |-> CHOOSE r \in S : Cardinality({q \in S : Pos(q) < Pos(r)}) = i - 1]

\* restart.rs:125 advance_group_restart for a group a dispatch holds.
Advance(w, s, g) ==
    LET sets == {CodeChoose(w, s, g.fails[i][1]) : i \in 1..Len(g.fails)}
        roles == UNION sets
    IN IF {} \in sets
       THEN LET keep == g.stopping # None /\ ~Ended(w, g.stopping)
                w1 == [w EXCEPT !.grp[s] = IF keep THEN [g EXCEPT !.fails = <<>>, !.held = FALSE]
                                           ELSE NoGroup]
            IN FailGroup(w1, s, g.fails, g.origin)
       ELSE LET g1 == [g EXCEPT !.roles = roles,
                                !.stopping = IF g.stopping # None /\ Ended(w, g.stopping)
                                             THEN None ELSE g.stopping]
                busy == {r \in roles : w.occ[r]}
            IN IF g1.stopping # None THEN Park(w, s, g1)
               ELSE IF busy # {}
                    THEN LET r == CHOOSE q \in busy : \A p \in busy : Pos(p) <= Pos(q)
                         IN StopGroupRole(w, s, g1, r)
                    ELSE [w EXCEPT !.grp[s] = [g1 EXCEPT !.phase = "build",
                                                          !.todo = StartOrder(roles)]]

\* restart.rs:76 restart_children_for_strategy
JoinGroup(w, s, f, k) ==
    IF CodeChoose(w, s, f) = {}
    THEN StopAndEscalate(w, s, k)
    ELSE LET g0 == IF w.grp[s].on THEN w.grp[s] ELSE NoGroup
             g1 == [g0 EXCEPT !.on = TRUE, !.fails = Append(@, <<f, k>>), !.held = TRUE,
                              !.origin = "join"]
         IN Advance(w, s, g1)

\* restart.rs:497 restart_with_budget_and_strategy and restart.rs:631
\* restart_child_supervisor_with_budget once the role is restartable.
RestartWithBudget(w, s, r, k) ==
    IF WithinBudget(w, s)
    THEN JoinGroup(Charge(w, s), s, r, k)
    ELSE StopAndEscalate(w, s, k)

\* A fresh nested supervisor and its children (the nested init function).
FreshN(w) ==
    [w EXCEPT !.srun["N"] = TRUE, !.scanc["N"] = FALSE, !.ending["N"] = None,
              !.sst["N"] = "run", !.selfup["N"] = TRUE, !.smb["N"] = <<>>,
              !.hist["N"] = <<>>, !.grp["N"] = NoGroup, !.tdq["N"] = <<>>,
              !.tdcur["N"] = None, !.notifyUp["N"] = FALSE,
              !.inc = [r \in Roles |-> IF r \in {"a", "b"} THEN @[r] + 1 ELSE @[r]],
              !.ast = [r \in ActorRoles |-> IF r \in {"a", "b"} THEN "run" ELSE @[r]],
              !.occ = [r \in Roles |-> IF r \in {"a", "b"} THEN TRUE ELSE @[r]],
              !.rul = [r \in Roles |-> IF r \in {"a", "b"} THEN "Live" ELSE @[r]],
              !.req = [r \in Roles |-> IF r \in {"a", "b"} THEN FALSE ELSE @[r]],
              !.flt = [r \in Roles |-> IF r \in {"a", "b"} THEN 0 ELSE @[r]],
              !.pend = [r \in Roles |-> IF r \in {"a", "b"} THEN {} ELSE @[r]],
              !.spent = [r \in Roles |-> IF r \in {"a", "b"} THEN FALSE ELSE @[r]],
              !.gaveup = [r \in ActorRoles |-> IF r \in {"a", "b"} THEN 0 ELSE @[r]]]

\* Publication of one replacement (native.rs:675 publish; role_book.rs:369
\* installed).  An install over a gone role stops the new incarnation at once.
Install(w, s, r) ==
    LET w0 == [w EXCEPT !.inc[r] = @ + 1, !.occ[r] = TRUE, !.flt[r] = 0, !.req[r] = FALSE,
                        !.pubs = Append(@, [r |-> r, i |-> w.inc[r] + 1, by |-> s,
                                            canc |-> w.scanc[s], kind |-> Kind(r)])]
        gone == w.rul[r] = "Gone"
        w1 == IF gone THEN w0 ELSE [w0 EXCEPT !.rul[r] = "Live"]
    IN IF r = "N"
       THEN LET w2 == FreshN(w1) IN IF gone THEN StartTeardown(w2, "N", "stopped") ELSE w2
       ELSE [w1 EXCEPT !.ast[r] = IF gone THEN "drain" ELSE "run"]

GroupComplete(w, s, g) ==
    [SettleAll(w, g.fails, "handled") EXCEPT
        !.grp[s] = NoGroup,
        !.groups = Append(@, [s |-> s, failed |-> {g.fails[i][1] : i \in 1..Len(g.fails)},
                              built |-> g.roles, spent |-> {r \in KidSet(s) : w.spent[r]}])]

(* ---------------------------------------------------------------------- *)
(* A supervisor's ruling on one child end (restart.rs:837)                 *)
(* ---------------------------------------------------------------------- *)
\* restart.rs:876 CRASH_ACTION_ESCALATE: the supervisor stops and escalates
\* once, as when its budget runs out; at the root the role is spent and the
\* tree fails, which stops it and asks the program to shut down.
EscalateHook(w, s, r, k) ==
    IF Parent(s) = None THEN StopAndEscalate(Spend(w, r), s, k)
    ELSE IF Mutation # "hook_escalate_keeps_running" THEN StopAndEscalate(w, s, k)
    ELSE IF w.selfup[Parent(s)]
         THEN Settle([w EXCEPT !.smb[Parent(s)] = Append(@, Ev("escalated", s, SupInc(w, s), k)),
                               !.escs = Append(@, [s |-> s, i |-> SupInc(w, s), k |-> k])],
                     k, "escalated")
         ELSE Settle(Spend(w, r), k, "unrecovered")

Decide(w, s, r, reason, gone, k) ==
    LET h == IF reason = "crashed" THEN w.hook[r] ELSE "restart" IN
    CASE h = "giveup" -> Settle(Spend(w, r), k, "accepted")
      [] h = "escalate" -> EscalateHook(w, s, r, k)
      [] OTHER ->
           IF gone THEN Settle(Spend(w, r), k, "unrecovered")
           ELSE IF ~Restarts(Kind(r), reason) /\ Mutation # "restart_temporary"
           THEN Settle(Spend(w, r), k, "accepted")
           ELSE RestartWithBudget(RuledRestart(w, r), s, r, k)

(* ---------------------------------------------------------------------- *)
(* Supervisor dispatch (lifecycle.rs:241)                                  *)
(* ---------------------------------------------------------------------- *)
\* restart.rs:1073 join_group_restart: a crash from an incarnation whose slot
\* a pending group took joins that group when it brings the role back.
JoinsGroup(w, s, r, k) ==
    LET g == w.grp[s] IN
    k # 0 /\ g.on /\ ~w.scanc[s] /\ r \in g.roles /\ ~w.spent[r] /\ Mutation # "no_group_join"

\* lifecycle.rs:707 crash_is_declared: a crash its role's policy leaves down
\* (`temporary`) is ruled as declared even when no slot names it.
CrashRuling(r) == IF Restarts(Kind(r), "crashed") THEN "unrecovered" ELSE "accepted"

\* lifecycle.rs:27 settle_stopped_child_event: a crash event a stopping tree
\* drops settles by whether the program declared its ruling, decided where
\* the crash was reported (lifecycle.rs:673 notify_child_actor_end_event).
DroppedCrashRuling(w, r) ==
    CASE w.hook[r] = "giveup" -> "accepted"
      [] w.hook[r] = "escalate" -> "unrecovered"
      [] OTHER -> CrashRuling(r)

HandleChildEnd(w, s, e) ==   \* restart.rs:991 and mod.rs:2720
    LET r == e.r IN
    IF ~(w.occ[r] /\ w.inc[r] = e.i)
    THEN \* restart.rs dispatch_child_lifecycle_event: a hook answer recorded
         \* while a group held the slot rules the crash.
         IF e.t = "crashed" /\ w.hook[r] = "escalate" /\ ~w.scanc[s]
         THEN StopAndEscalate(w, s, e.k)
         ELSE IF e.t = "crashed" /\ w.hook[r] = "giveup" /\ Mutation # "group_rebuilds_given_up"
         THEN Settle(w, e.k, "accepted")
         ELSE IF e.t = "crashed" /\ JoinsGroup(w, s, r, e.k)
         THEN [w EXCEPT !.grp[s].fails = Append(@, <<r, e.k>>)]
         \* restart.rs role_came_back: the group that took the slot already
         \* started the role again, so it answered this crash.
         ELSE IF /\ e.t = "crashed" /\ w.occ[r] /\ w.inc[r] > e.i /\ ~w.spent[r]
                 /\ w.srun[s] /\ ~w.scanc[s] /\ Mutation # "late_crash_unrecovered"
         THEN Settle(w, e.k, "handled")
         ELSE Settle(w, e.k, IF e.t = "crashed" THEN DroppedCrashRuling(w, r) ELSE "none")
    ELSE LET gone == w.req[r] /\ ReqRuling(r, "stopped") # "Returning" /\ Mutation # "stop_restarts"
         IN Decide([w EXCEPT !.occ[r] = FALSE], s, r, e.t, gone, e.k)

\* lifecycle.rs:87: a nested role whose requested stop keeps it down
\* (`declined` records that request) is not restarted or charged.
HandleEscalated(w, s, e) ==   \* lifecycle.rs:87 and restart.rs:594-723
    IF \/ ~(w.occ["N"] /\ w.inc["N"] = e.i)
       \/ w.declined["N"] = e.i /\ Mutation # "stop_during_build_escalates"
    THEN Settle(w, e.k, "unrecovered")
    ELSE IF Kind("N") = "temporary" THEN Settle(w, e.k, "accepted")
    ELSE RestartWithBudget(w, s, "N", e.k)

HandleNestedStopped(w, s, e) ==   \* restart.rs:1168
    IF ~(w.occ["N"] /\ w.inc["N"] = e.i) THEN w
    ELSE LET restart == Restarts(Kind("N"), "stopped")
             w1 == [w EXCEPT !.spent["N"] = ~restart, !.occ["N"] = FALSE,
                             !.rul["N"] = IF @ = "Gone" THEN "Gone"
                                          ELSE IF restart THEN "Returning" ELSE "Gone"]
         IN IF restart THEN RestartWithBudget(w1, s, "N", 0) ELSE w1

HandleGroup(w, s) ==   \* restart.rs:1110
    LET g == w.grp[s] IN
    IF ~g.on THEN w
    ELSE IF g.phase = "build"
         THEN [w EXCEPT !.grp[s].held = TRUE, !.grp[s].origin = "resume"]
         ELSE IF g.stopping # None /\ ~Ended(w, g.stopping) THEN w
         ELSE Advance(w, s, [g EXCEPT !.held = TRUE, !.origin = "resume"])

Handle(w, s, e) ==
    IF ~w.srun[s] /\ Mutation # "no_running_check"
    THEN Settle(w, e.k, CASE e.t = "crashed" -> DroppedCrashRuling(w, e.r)
                          [] e.t = "escalated" -> "unrecovered"
                          [] OTHER -> "none")
    ELSE CASE e.t \in {"crashed", "stopped"} -> HandleChildEnd(w, s, e)
           [] e.t = "escalated" -> HandleEscalated(w, s, e)
           [] e.t = "nstopped" -> HandleNestedStopped(w, s, e)
           [] OTHER -> HandleGroup(w, s)

\* While a constructor is suspended, child events wait in the construction
\* buffer (lifecycle.rs:132) and only GroupRestart resumes it.
Building(w, s) == w.grp[s].on /\ w.grp[s].phase = "build"

RemoveAt(q, i) == SubSeq(q, 1, i - 1) \o SubSeq(q, i + 1, Len(q))

DispatchTo(s) ==
    LET queue == st.smb[s]
        Ready(i) ==
            IF Building(st, s) /\ st.srun[s]
            THEN queue[i].t = "group" /\ \A j \in 1..(i - 1) : queue[j].t # "group"
            ELSE i = 1
    IN IF ~st.selfup[s] \/ (Building(st, s) /\ st.grp[s].held) THEN {}
       ELSE {Handle([st EXCEPT !.smb[s] = RemoveAt(@, i)], s, queue[i]) :
                i \in {j \in 1..Len(queue) : Ready(j)}}
Dispatch(s) == st' \in DispatchTo(s)

(* ---------------------------------------------------------------------- *)
(* Construction of a group's replacements (native.rs:799)                  *)
(* ---------------------------------------------------------------------- *)
\* The program's end cancelled the construction (native.rs poll,
\* restart.rs advance_native_construction): the roles not yet built stay
\* down, every record is unrecovered, and the supervisor does not give up.
\* The cut is the end's own choice, so a role the group had already brought
\* back does not make its record lost to a restart.
CutBuild(w, s, g) ==
    LET down == {g.todo[i] : i \in DOMAIN g.todo}
        w1 == [w EXCEPT !.spent = [r \in Roles |-> IF r \in down THEN TRUE ELSE @[r]],
                        !.rul = [r \in Roles |-> IF r \in down THEN "Gone" ELSE @[r]],
                        !.grp[s] = NoGroup]
    IN [SettleAll(w1, g.fails, "unrecovered") EXCEPT !.lost = w.lost]

BuildStep(s) ==
    LET g == st.grp[s] IN
    /\ Building(st, s) /\ g.held
    /\ IF g.cut
       THEN st' = CutBuild(st, s, g)
       ELSE IF Len(g.todo) = 0
       THEN st' = GroupComplete(st, s, g)
       ELSE LET r == Head(g.todo)
                refuse == (st.scanc[s] /\ Mutation # "no_publish_cancel_check")
                          \/ (st.spent[r] /\ r = "N")
            IN IF refuse
               THEN st' = FailGroup([st EXCEPT !.grp[s] = NoGroup], s, g.fails, g.origin)
               \* A replacement whose init never finishes builds nothing.
               ELSE /\ ~g.stuck
                    \* An actor role spent since the group took it, by a
                    \* crash hook that answered GiveUp, is not started again
                    \* (native.rs poll).
                    /\ IF st.spent[r]
                       THEN st' = [st EXCEPT !.grp[s].todo = Tail(g.todo), !.grp[s].roles = @ \ {r}]
                       ELSE st' = [Install(st, s, r) EXCEPT !.grp[s].todo = Tail(g.todo)]

\* A replacement faults in its init (spec 5.5): a crash of its role.  Within
\* the intensity it is charged and the strategy picks the roles again, so a
\* group strategy stops the siblings already rebuilt and roles not yet built
\* still start; past it the supervisor gives up as for any crash
\* (restart.rs answer_faulted_replacement).  A nested supervisor whose
\* rebuild fails is the same step at its parent.
InitFault(s) ==
    LET g == st.grp[s] IN
    /\ st.initFaults < MaxInitFault
    /\ Building(st, s) /\ g.held /\ ~g.cut /\ ~g.stuck /\ Len(g.todo) > 0
    /\ LET r == Head(g.todo)
           unbuilt == {g.todo[i] : i \in DOMAIN g.todo}
           w == [st EXCEPT !.initFaults = @ + 1]
           within == WithinBudget(st, s)
           stamp == [s |-> s, i |-> SupInc(st, s), t |-> st.now]
       IN /\ ~st.scanc[s] /\ ~st.spent[r]
          /\ IF within /\ Mutation # "init_fault_gives_up"
             THEN LET w1 == IF Mutation = "init_fault_uncharged" THEN w ELSE Charge(w, s)
                      fails == [i \in DOMAIN g.fails |->
                                   IF g.fails[i][1] \in unbuilt THEN g.fails[i]
                                   ELSE <<r, g.fails[i][2]>>]
                  IN st' = Advance([w1 EXCEPT !.retries = Append(@, stamp)], s,
                                   [g EXCEPT !.fails = fails, !.phase = "stop", !.todo = <<>>])
             ELSE st' = FailGroup([w EXCEPT !.grp[s] = NoGroup,
                                            !.initGiveups = Append(@, [within |-> within])],
                                  s, g.fails, g.origin)

\* A replacement's init waits on something that never comes, before the
\* program's end arrives.
StickBuild(s) ==
    LET g == st.grp[s] IN
    /\ StuckInit /\ ~st.ended /\ Building(st, s) /\ Len(g.todo) > 0 /\ ~g.stuck
    /\ st' = [st EXCEPT !.grp[s].stuck = TRUE]

\* A constructor suspends; its readiness resumes it through GroupRestart.
ParkBuild(s) ==
    LET g == st.grp[s] IN
    /\ Building(st, s) /\ g.held /\ Len(g.todo) > 0 /\ st.parks < MaxPark
    /\ st' = [Park([st EXCEPT !.parks = @ + 1], s, g) EXCEPT
                 !.smb[s] = IF st.selfup[s] THEN Append(@, Ev("group", None, 0, 0)) ELSE @]

(* ---------------------------------------------------------------------- *)
(* Children                                                                *)
(* ---------------------------------------------------------------------- *)
Alive(w, r) == w.ast[r] \in {"run", "drain"}

\* A turn traps: the crash frame publishes the ruling and opens the record
\* (actor/free.rs:3011 publish_supervised_crash_ruling).  The crash hook
\* chooses its CrashAction here.
Crash(r) ==
    /\ Alive(st, r)
    /\ st.crashes < MaxCrash /\ st.nrec < MaxRec
    /\ \E h \in (IF Hooks THEN {"restart", "giveup", "escalate"} ELSE {"restart"}) :
         LET k == st.nrec + 1
             w == PublishCrashRuling(st, r, k)
         IN st' = [w EXCEPT !.ast[r] = "crashing", !.crec[r] = k, !.hook[r] = h,
                            !.gaveup[r] = IF h = "giveup" THEN st.inc[r] ELSE @,
                            !.crashes = @ + 1]

\* Cleanup finishes and the terminal notification goes to the supervisor
\* (actor/free.rs publish_crash_fault_record and publish_terminal_
\* notification).  It finds the crash frame's record by incarnation, also
\* once a group took the slot (role.rs publish_crash_ruling reads the role's
\* last occupant; role_book.rs faulted keeps the record with it).  The
\* mutation opens another record for a detached incarnation.  A hook that
\* answered GiveUp after a group took the slot spends the role before the
\* incarnation ends, so the group does not start it again (restart.rs
\* record_taken_crash_answer).
CrashEnd(r) ==
    /\ st.ast[r] = "crashing"
    /\ LET s == Owner(r)
           found == (st.occ[r] /\ st.flt[r] = st.crec[r]) \/ Mutation # "detached_new_record"
       IN /\ found \/ st.nrec < MaxRec
          /\ LET w == IF found THEN st ELSE PublishCrashRuling(st, r, st.nrec + 1)
                 k == IF found THEN st.crec[r] ELSE st.nrec + 1
                 w0 == [w EXCEPT !.ast[r] = "ended"]
                 w1 == IF ~st.occ[r] /\ st.hook[r] = "giveup" /\ Mutation # "group_rebuilds_given_up"
                       THEN Spend(w0, r) ELSE w0
             IN st' = WakeGroup(SendEv(w1, s, Ev("crashed", r, st.inc[r], k)), s, r)

\* A graceful stop finishes: queued turns and stop hooks ran.
StopFinish(r) ==
    /\ st.ast[r] = "drain"
    /\ LET s == Owner(r)
           w1 == [st EXCEPT !.ast[r] = "ended"]
       IN st' = WakeGroup(SendEv(w1, s, Ev("stopped", r, st.inc[r], 0)), s, r)

(* ---------------------------------------------------------------------- *)
(* Requests                                                                *)
(* ---------------------------------------------------------------------- *)
\* stop(sup.role) (role.rs:487 role_request) on a live role: the ruling
\* follows the request; an actor drains, a nested supervisor tears down and
\* tells its parent when it has stopped (role.rs:514-523).
ApplyStop(v, r) ==
    LET w == [v EXCEPT !.req[r] = TRUE,
                       !.rul[r] = ReqRuling(r, "stopped"),
                       !.declined[r] = IF ReqRuling(r, "stopped") = "Gone"
                                       THEN v.inc[r] ELSE @]
    IN IF r = "N"
       THEN [StartTeardown(w, "N", "stopped") EXCEPT !.notifyUp["N"] = TRUE]
       ELSE [w EXCEPT !.ast[r] = "drain"]

RoleStop(r) ==
    /\ st.roleStops < MaxRoleStop
    /\ st.occ[r] /\ OwnRuling(st, r) = "Live" /\ EffRuling(st, r) = OwnRuling(st, r)
    /\ IF r = "N" THEN st.sst["N"] = "run" ELSE st.ast[r] = "run"
    /\ st' = ApplyStop([st EXCEPT !.roleStops = @ + 1], r)

\* stop(R.N) while N restarts a child after a crash: the crash's pending mark
\* on N's role holds the request (role_book.rs requested), which applies once
\* that restart settles (role_book.rs settled), so the crash counts as
\* recovered (spec 5.3, 5.5).
RoleStopHeld ==
    /\ Nested /\ st.roleStops < MaxRoleStop /\ ~st.heldStop
    /\ st.occ["N"] /\ st.rul["N"] = "Live" /\ st.pend["N"] # {}
    /\ st.sst["N"] = "run"
    /\ LET w == [st EXCEPT !.roleStops = @ + 1, !.heldRecs = {m[1] : m \in {p \in st.pend["N"] :
                                                        st.rul[st.rrole[p[1]]] = "Returning"}}]
       IN st' = IF Mutation = "stop_not_held" THEN ApplyStop(w, "N")
                ELSE [w EXCEPT !.heldStop = TRUE]

\* The hold survives N's own restart and applies to the incarnation installed
\* next (role_book.rs installed); a ruling that keeps N down drops it.
HeldStopApplies ==
    /\ Mutation # "held_stop_never_applies"
    /\ st.heldStop
    /\ \/ /\ st.occ["N"] /\ OwnRuling(st, "N") = "Live" /\ st.sst["N"] = "run"
          /\ st' = [ApplyStop([st EXCEPT !.heldStop = FALSE], "N") EXCEPT
                       !.notifyUp["N"] = Mutation # "held_stop_no_notify"]
       \/ /\ st.rul["N"] = "Gone"
          /\ st' = [st EXCEPT !.heldStop = FALSE]

\* stop(root): lifecycle.rs:942 stop_local_supervisor
\* R restarts children to answer a crash: a group restart is in flight, or one
\* of its roles holds a crash's mark and is not gone (lifecycle.rs
\* restarting, role_book.rs Roles::restarting).
RootRestarting(w) ==
    \/ w.grp["R"].on
    \/ \E r \in Roles : Owner(r) = "R" /\ w.pend[r] # {} /\ w.rul[r] # "Gone"

StopRootNow(w) == [StartTeardown(w, "R", "stopped") EXCEPT !.stopReq = TRUE, !.rootHeld = FALSE]

\* stop(root): lifecycle.rs hew_supervisor_stop_native.  A stop that meets a
\* restart answering a crash is held until it settles (hold_stop_for_restart,
\* apply_held_stop; spec 5.3).  The mutation cuts the restart at once.
StopRoot ==
    /\ RootStop /\ ~st.stopReq /\ ~st.rootHeld /\ st.sst["R"] = "run"
    /\ IF RootRestarting(st)
       THEN LET recs == {m[1] : m \in UNION {st.pend[r] : r \in {q \in Roles : Owner(q) = "R"}}}
                w == [st EXCEPT !.rootHeldRecs =
                                  {k \in recs : st.rrole[k] # None /\ st.rul[st.rrole[k]] = "Returning"}]
            IN st' = IF Mutation = "root_stop_not_held" THEN StopRootNow(w)
                     ELSE [w EXCEPT !.rootHeld = TRUE]
       ELSE st' = StopRootNow(st)

\* terminate(root): lifecycle.rs hew_supervisor_terminate_native.  A
\* terminate is never held (spec 5.3): it drops a held stop and stops R
\* at once, which cuts a restart under way.  The mutation holds it as a stop.
TerminateRoot ==
    /\ Terminate /\ ~st.termReq /\ ~st.stopReq /\ st.sst["R"] = "run"
    /\ IF Mutation = "terminate_held" /\ RootRestarting(st)
       THEN st' = [st EXCEPT !.termReq = TRUE, !.rootHeld = TRUE]
       ELSE st' = [StopRootNow(st) EXCEPT !.termReq = TRUE]

\* terminate(R.N) while N restarts a child after a crash (role_book.rs
\* requested): never held, it ends N at once and cuts that restart (spec
\* 5.3, 5.5).  The mutation holds it as a stop.
RoleTerminateN ==
    /\ Terminate /\ Nested /\ st.roleStops < MaxRoleStop
    /\ st.occ["N"] /\ PassesDown(st, "N") = None /\ st.pend["N"] # {}
    /\ st.sst["N"] = "run"
    /\ LET w == [st EXCEPT !.roleStops = @ + 1, !.termN = st.inc["N"]]
       IN st' = IF Mutation = "terminate_held" THEN [w EXCEPT !.heldStop = TRUE]
                ELSE ApplyStop([w EXCEPT !.heldStop = FALSE, !.heldRecs = {}], "N")

\* A shutdown request or a termination signal arrives (program_end.rs request,
\* end_arrived, supervisor cut_for_program_end; spec 5.3).  A stop held
\* behind a restart applies at once, and a construction suspended in a
\* replacement's `init` (parked, or stuck) is cancelled at its next poll; one
\* running a step finishes it.  A restart that begins later runs.  The
\* mutations wait for both, or cut the construction and leave the held stops
\* to their restart.
EndCuts(w) ==
    LET w0 == [w EXCEPT !.ended = TRUE,
                        !.grp = [s \in Sups |-> IF Building(w, s)
                                                   /\ (w.grp[s].stuck \/ ~w.grp[s].held)
                                                THEN [@[s] EXCEPT !.cut = TRUE]
                                                ELSE @[s]]]
        w1 == IF w0.heldStop /\ w0.occ["N"] /\ w0.rul["N"] = "Live"
                 /\ ~w0.req["N"] /\ w0.sst["N"] = "run"
              THEN ApplyStop([w0 EXCEPT !.heldStop = FALSE], "N")
              ELSE w0
    IN IF Mutation = "end_skips_held_stops" THEN w0
       ELSE IF w1.rootHeld /\ w1.sst["R"] = "run" THEN StopRootNow(w1) ELSE w1

EndArrives ==
    /\ RootStop /\ ~st.ended
    /\ st' = IF Mutation = "end_waits_for_init" THEN [st EXCEPT !.ended = TRUE]
             ELSE EndCuts(st)

\* `main` returns (program_end.rs finish_root).  It is not an end that cuts a
\* restart (spec 5.3): a restart under way is ordinary work, so it
\* finishes and a held stop applies once it settles.  The mutation cuts as
\* the program's end does.
MainReturns ==
    /\ RootStop /\ MainReturn /\ ~st.returned
    /\ st' = IF Mutation = "main_return_cuts" /\ ~st.ended
             THEN [EndCuts(st) EXCEPT !.returned = TRUE, !.ended = FALSE]
             ELSE [st EXCEPT !.returned = TRUE]

\* Once no work remains after `main` returned, or once the program's end
\* arrived, the program stops R (shutdown.rs stop_program).  After an end it
\* takes over a restart under way; after `main` returned alone, a restart is
\* work that holds the program.
EndProgram ==
    /\ RootStop /\ ~st.stopReq /\ st.sst["R"] = "run"
    /\ \/ st.ended
       \/ st.returned /\ ~RootRestarting(st) /\ ~st.rootHeld
          /\ \A s \in Sups : ~st.grp[s].on
    /\ st' = StopRootNow(st)

\* The held stop applies in the turn that settles the last restart.
RootHeldApplies ==
    /\ Mutation # "root_held_never_applies"
    /\ st.rootHeld /\ ~RootRestarting(st)
    /\ st' = IF st.sst["R"] = "run" THEN StopRootNow(st) ELSE [st EXCEPT !.rootHeld = FALSE]

(* ---------------------------------------------------------------------- *)
(* Teardown (teardown.rs:638 SupervisorTeardown::step)                     *)
(* ---------------------------------------------------------------------- *)
\* Occupied children, latest started first (teardown.rs:801).
Occupied(w, s) == {r \in KidSet(s) : w.occ[r]}
ReverseStart(w, s) ==
    LET S == Occupied(w, s) n == Cardinality(S)
    IN [i \in 1..n |-> CHOOSE r \in S : Cardinality({q \in S : Pos(q) > Pos(r)}) = i - 1]

FinishSup(w, s) ==
    LET w1 == [w EXCEPT !.sst[s] = "ended"]
        w2 == IF s = "N" /\ w.notifyUp["N"]
              THEN SendEv(w1, "R", Ev("nstopped", "N", w.inc["N"], 0)) ELSE w1
    IN IF s = "N" THEN WakeGroup(w2, "R", "N") ELSE w2

TdStep(s) ==
    CASE st.sst[s] = "td_self" ->
            \* the self actor drains its mailbox and quiesces
            /\ st.smb[s] = <<>> /\ ~(Building(st, s) /\ st.grp[s].held)
            /\ st' = [st EXCEPT !.selfup[s] = FALSE,
                                !.sst[s] = IF st.grp[s].on THEN "td_group" ELSE "td_children",
                                !.tdq[s] = IF st.grp[s].on THEN <<>> ELSE ReverseStart(st, s)]
      [] st.sst[s] = "td_group" ->
            \* Stage::Constructor: drain the constructor, finish the stop
            \* under way, abandon the group (mod.rs:725)
            LET g == st.grp[s] IN
            /\ Ended(st, g.stopping)
            /\ st' = [SettleAll(st, g.fails, "unrecovered") EXCEPT
                        !.grp[s] = NoGroup, !.sst[s] = "td_children",
                        !.tdq[s] = ReverseStart(st, s)]
      [] st.sst[s] = "td_children" ->
            IF st.tdq[s] = <<>>
            THEN \* Stage::Retiring: every incarnation below has ended
                 /\ \A r \in KidSet(s) : Ended(st, r)
                 /\ st' = FinishSup(st, s)
            ELSE LET r == Head(st.tdq[s])
                     w == [st EXCEPT !.tdq[s] = Tail(@), !.tdcur[s] = r]
                 IN IF ~st.occ[r]
                    THEN st' = [w EXCEPT !.tdcur[s] = None]
                    ELSE IF r = "N"
                         THEN \* teardown.rs:838 start_nested: detach, then N's teardown;
                              \* the mutation detaches N and leaves it running
                              st' = IF Mutation = "nested_left_running"
                                    THEN [w EXCEPT !.occ["N"] = FALSE, !.sst[s] = "td_stopping"]
                                    ELSE [StartTeardown([w EXCEPT !.occ["N"] = FALSE], "N", "stopped")
                                            EXCEPT !.sst[s] = "td_stopping"]
                         ELSE \* teardown.rs:890 start_child
                              st' = [w EXCEPT !.occ[r] = FALSE, !.sst[s] = "td_stopping",
                                              !.ast[r] = IF @ = "run" THEN "drain" ELSE @]
      [] st.sst[s] = "td_stopping" ->
            /\ Ended(st, st.tdcur[s])
            /\ st' = [st EXCEPT !.sst[s] = "td_children", !.tdcur[s] = None]
      [] OTHER -> FALSE

Tick == st.now < MaxTime /\ st' = [st EXCEPT !.now = @ + 1]

(* ---------------------------------------------------------------------- *)
(* Specification                                                           *)
(* ---------------------------------------------------------------------- *)
Fair ==
    \/ \E s \in Sups : Dispatch(s) \/ BuildStep(s) \/ TdStep(s)
    \/ \E r \in ActorRoles : CrashEnd(r) \/ StopFinish(r)
    \/ HeldStopApplies
    \/ RootHeldApplies

Next ==
    \/ Fair
    \/ \E s \in Sups : ParkBuild(s) \/ StickBuild(s) \/ InitFault(s)
    \/ \E r \in ActorRoles : Crash(r)
    \/ \E r \in Roles : RoleStop(r)
    \/ RoleStopHeld
    \/ StopRoot
    \/ TerminateRoot
    \/ RoleTerminateN
    \/ MainReturns
    \/ EndArrives
    \/ EndProgram
    \/ Tick

Spec == Init /\ [][Next]_vars

\* When each fair action can take a step that changes the state.  The
\* fairness below is stated over these rather than over ENABLED, which TLC
\* evaluates by running the action at every transition; FairGuardsExact
\* checks that the two agree.
DispatchOn(s) ==
    /\ st.selfup[s]
    /\ st.smb[s] # <<>>
    /\ ~(Building(st, s) /\ st.grp[s].held)
    /\ (Building(st, s) /\ st.srun[s]) => \E i \in DOMAIN st.smb[s] : st.smb[s][i].t = "group"
BuildOn(s) ==
    LET g == st.grp[s] IN
    /\ Building(st, s) /\ g.held
    /\ \/ g.cut
       \/ Len(g.todo) = 0
       \/ ~g.stuck
       \/ st.scanc[s] /\ Mutation # "no_publish_cancel_check"
       \/ st.spent[Head(g.todo)] /\ Head(g.todo) = "N"
TdOn(s) ==
    CASE st.sst[s] = "td_self" -> st.smb[s] = <<>> /\ ~(Building(st, s) /\ st.grp[s].held)
      [] st.sst[s] = "td_group" -> Ended(st, st.grp[s].stopping)
      [] st.sst[s] = "td_children" -> st.tdq[s] # <<>> \/ \A r \in KidSet(s) : Ended(st, r)
      [] st.sst[s] = "td_stopping" -> Ended(st, st.tdcur[s])
      [] OTHER -> FALSE
CrashEndOn(r) ==
    /\ st.ast[r] = "crashing"
    /\ \/ st.occ[r] /\ st.flt[r] = st.crec[r]
       \/ Mutation # "detached_new_record"
       \/ st.nrec < MaxRec
StopFinishOn(r) == st.ast[r] = "drain"
HeldStopOn ==
    /\ Mutation # "held_stop_never_applies"
    /\ st.heldStop
    /\ \/ st.occ["N"] /\ OwnRuling(st, "N") = "Live" /\ st.sst["N"] = "run"
       \/ st.rul["N"] = "Gone"
RootHeldOn == Mutation # "root_held_never_applies" /\ st.rootHeld /\ ~RootRestarting(st)

\* ENABLED <<Dispatch(s)>>_vars is that some state in DispatchTo(s) differs
\* from this one.  It is written out because TLC caches no definition inside
\* ENABLED, and Handle nests them deeply.
FairGuardsExact ==
    /\ \A s \in Sups : /\ DispatchOn(s) <=> \E next \in DispatchTo(s) : next # st
                       /\ BuildOn(s) <=> ENABLED <<BuildStep(s)>>_vars
                       /\ TdOn(s) <=> ENABLED <<TdStep(s)>>_vars
    /\ \A r \in ActorRoles : /\ CrashEndOn(r) <=> ENABLED <<CrashEnd(r)>>_vars
                             /\ StopFinishOn(r) <=> ENABLED <<StopFinish(r)>>_vars
    /\ HeldStopOn <=> ENABLED <<HeldStopApplies>>_vars
    /\ RootHeldOn <=> ENABLED <<RootHeldApplies>>_vars

Quiet ==
    /\ \A s \in Sups : ~DispatchOn(s) /\ ~BuildOn(s) /\ ~TdOn(s)
    /\ \A r \in ActorRoles : ~CrashEndOn(r) /\ ~StopFinishOn(r)
    /\ ~HeldStopOn /\ ~RootHeldOn

\* Weak fairness of every action in Fair.  A behaviour either comes to rest
\* with none of them able to step, or keeps changing state, and then weak
\* fairness of A is that steps which are A's, or which leave a state where A
\* cannot step, recur.
FairSpec == Spec /\
    \/ <>[]Quiet
    \/ /\ \A s \in Sups : /\ []<><<~DispatchOn(s) \/ Dispatch(s)>>_vars
                          /\ []<><<~BuildOn(s) \/ BuildStep(s)>>_vars
                          /\ []<><<~TdOn(s) \/ TdStep(s)>>_vars
       /\ \A r \in ActorRoles : /\ []<><<~CrashEndOn(r) \/ CrashEnd(r)>>_vars
                                /\ []<><<~StopFinishOn(r) \/ StopFinish(r)>>_vars
       /\ []<><<~HeldStopOn \/ HeldStopApplies>>_vars
       /\ []<><<~RootHeldOn \/ RootHeldApplies>>_vars

(* ---------------------------------------------------------------------- *)
(* Properties                                                              *)
(* ---------------------------------------------------------------------- *)

\* Restart intensity: at most MaxR(s) charges by one supervisor incarnation
\* within any window of Window + 1 ticks.  The budget is charged once per
\* ruling (restart.rs:521-523, 618-623), so one group restart of several
\* roles is one charge, and each joined failure is one more.
IntensityBound ==
    \A c \in {st.charges[j] : j \in DOMAIN st.charges} :
        Cardinality({j \in DOMAIN st.charges :
                        /\ st.charges[j].s = c.s /\ st.charges[j].i = c.i
                        /\ c.t - Window <= st.charges[j].t /\ st.charges[j].t <= c.t})
            <= MaxR(c.s)

\* A replacement that faults in init counts against the intensity like any
\* crash (spec 5.5): each retry is a charge, and the supervisor gives up over
\* one only when the intensity is spent.
Same(log, e) == Cardinality({j \in DOMAIN log : log[j] = e})
InitFaultCharged ==
    \A j \in DOMAIN st.retries : Same(st.retries, st.retries[j]) <= Same(st.charges, st.retries[j])
InitFaultRetriedWithinIntensity ==
    \A j \in DOMAIN st.initGiveups : ~st.initGiveups[j].within

\* A supervisor incarnation escalates at most once.
EscalateAtMostOnce ==
    \A j1, j2 \in DOMAIN st.escs :
        (j1 # j2) => (st.escs[j1].s # st.escs[j2].s \/ st.escs[j1].i # st.escs[j2].i)

\* Every fault record is settled by exactly one ruling (spec 5.8).
OneRulingPerRecord == \A k \in Recs : st.fin[k] <= 1

\* No replacement is published by a supervisor whose stop has begun.
NoRestartAfterCancel == \A j \in DOMAIN st.pubs : ~st.pubs[j].canc

\* A role whose requested stop its restart kind does not bring back keeps
\* its last incarnation (spec 5.2, 5.6).
StoppedRoleStaysStopped ==
    \A r \in Roles : st.declined[r] # 0 => st.inc[r] = st.declined[r]

\* A role whose crash hook answered GiveUp keeps that incarnation, also when a
\* group took its slot while the hook ran (spec 5.3).
GiveUpStaysDown ==
    \A r \in ActorRoles : st.gaveup[r] # 0 => st.inc[r] = st.gaveup[r]

\* Once the root's stop begins, every role below reads Gone (spec 5.10.3 rule 2).
StoppingTreeIsGone ==
    st.stopReq => \A r \in Roles : EffRuling(st, r) = "Gone"

\* Each strategy restarts exactly the roles spec 5.3 names: one_for_one the
\* failed roles, one_for_all every child, rest_for_one the failed child and
\* every child declared after it; a role already spent is not restarted.
SpecChoose(s, F, spentSet) ==
    CASE Strat(s) = "one_for_one" -> F
      [] Strat(s) = "one_for_all" -> KidSet(s) \ spentSet
      [] Strat(s) = "rest_for_one" ->
            {r \in KidSet(s) : \E f \in F : Pos(r) >= Pos(f)} \ spentSet
StrategyRestartsItsRoles ==
    \A j \in DOMAIN st.groups :
        st.groups[j].built = SpecChoose(st.groups[j].s, st.groups[j].failed, st.groups[j].spent)

\* A temporary child is never restarted (spec 5.2), also not by a group.
TemporaryNeverRestarted ==
    \A j \in DOMAIN st.pubs : st.pubs[j].kind # "temporary"

\* An open record always has an authority that will rule on it: the crash
\* frame that opened it, an event queued to a supervisor, or a group restart
\* that took it over (spec 5.8: handing a record to nothing leaves it open
\* with no ruling to come).
HoldsDirect(k) ==
    \/ \E r \in ActorRoles : st.ast[r] = "crashing" /\ st.crec[r] = k
    \/ \E s \in Sups : \E j \in DOMAIN st.smb[s] : st.smb[s][j].k = k
    \/ \E s \in Sups : \E j \in DOMAIN st.grp[s].fails : st.grp[s].fails[j][2] = k
\* A joined record is held by whatever holds the record it joined.
Holds(k) ==
    \/ HoldsDirect(k)
    \/ st.joined[k] # 0 /\ HoldsDirect(st.joined[k])
EveryOpenRecordHasAnOwner ==
    \A k \in Recs : st.rec[k] \in {"open", "escalated"} => Holds(k)

\* A stop of the root that meets a restart answering a crash takes the tree
\* only once every crash that restart answers has settled (spec 5.3):
\* the stop cuts none of them.  A terminate of R or of R.N and the program's
\* end do cut the restart they meet, and a held stop of R then applies.
RootStopWaits ==
    st.stopReq /\ ~st.ended /\ ~st.termReq /\ st.termN = 0
        => \A k \in st.rootHeldRecs : st.rec[k] # "open"

\* A stop of N held behind a crash's restart lets that restart settle, so the
\* crash counts as recovered (spec 5.3, 5.5): it is settled unrecovered only
\* when the restart itself gave up and escalated.  The stop of the whole tree,
\* a terminate and the program's end do not wait.
HeldStopRecovers ==
    ~st.stopReq /\ ~st.ended =>
        \A k \in st.heldRecs :
            st.rec[k] = "unrecovered" => \E j \in DOMAIN st.escs : st.escs[j].k = k

\* A requested stop is not a failure (spec 5.5): a supervisor whose stop was
\* requested never escalates.
RequestedStopIsNotAFailure ==
    \A j \in DOMAIN st.escs : st.escs[j].s = "N" => st.declined["N"] # st.escs[j].i

\* No record is settled unrecovered while a restart that brings its role back
\* is in flight: the program's exit status follows the roles' fate (spec 5.8).
NoRecordLostToARestart == ~st.lost

\* Liveness.
EveryRecordSettles ==
    \A k \in Recs : (st.rec[k] \in {"open", "escalated"}) ~> (st.rec[k] \in {"handled", "accepted", "unrecovered"})

\* restarted(role) returns: a crashed role is ruled Live or Gone.
CrashIsRuled ==
    \A r \in ActorRoles :
        (st.ast[r] = "crashing") ~> (EffRuling(st, r) \in {"Live", "Gone"})

\* A held stop of R applies, or R ends otherwise: no restart holds it forever.
HeldRootStopApplies == st.rootHeld ~> ~st.rootHeld

\* A held stop of N applies once N's restart settles, or the tree's stop takes
\* it over (spec 5.3, 5.5).
HeldStopSettles == st.heldStop ~> (~st.heldStop \/ st.stopReq)

\* A requested stop of a nested role whose kind restarts after Stopped brings
\* it back, held or not: its parent hears of the stop and rules on the role
\* (spec 5.5), or the tree's own end takes it over.
StoppedNestedIsRuled ==
    (st.occ["N"] /\ st.sst["N"] = "ended" /\ st.req["N"]) ~>
        (~(st.occ["N"] /\ st.sst["N"] = "ended") \/ st.sst["R"] # "run")

\* A terminate takes effect at once (spec 5.3): the supervisor it names
\* has begun to stop, whatever restart it met.
TerminateCuts ==
    /\ st.termReq => st.sst["R"] # "run"
    /\ (st.termN # 0 /\ st.inc["N"] = st.termN) => st.sst["N"] # "run"

\* The program's end does not wait for a restart (spec 5.3): a
\* replacement whose init never finishes is cancelled and the stops held
\* behind it apply, or the tree's stop takes N's over.
EndDoesNotWait ==
    st.ended ~> (/\ \A s \in Sups : ~st.grp[s].stuck
                 /\ ~st.rootHeld
                 /\ ~st.heldStop \/ st.stopReq)

\* The program's end applies the stops held before it at once (spec 5.3):
\* in the step it arrives, no stop is still held over a running
\* supervisor, unless another stop, its own or the tree's, already ends it.
\* A stop held over N's own construction applies when the cut construction
\* ends (EndDoesNotWait).
EndAppliesHeldStops ==
    [][~st.ended /\ st'.ended =>
         /\ st'.rootHeld => st'.sst["R"] # "run"
         /\ st'.heldStop => \/ st'.req["N"] \/ st'.rul["N"] = "Gone" \/ st'.stopReq
                            \/ ~(st'.occ["N"] /\ st'.rul["N"] = "Live" /\ st'.sst["N"] = "run")]_vars

\* `main` returning cuts no restart (spec 5.3): until a shutdown or a
\* signal arrives, no construction is cut.
MainReturnCutsNothing == ~st.ended => \A s \in Sups : ~st.grp[s].cut

ShutdownCompletes ==
    st.stopReq ~> (/\ \A s \in Sups : st.sst[s] = "ended"
                   /\ \A r \in ActorRoles : st.ast[r] = "ended")
=============================================================================
