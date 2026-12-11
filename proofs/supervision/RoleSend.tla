------------------------------ MODULE RoleSend ------------------------------
(***************************************************************************)
(* Calls through a supervised role while the role restarts.                *)
(*                                                                         *)
(* A call resolves the role's current occupant and admits its request      *)
(* there (actor/spawn.rs submit_native_request, local_handles.rs           *)
(* with_current_actor), then classifies a refusal by the incarnation that  *)
(* refused it (role.rs actor_role_refusal_restarts): Gone is Dead; a role  *)
(* returning, or Live with another incarnation than the refused one, is    *)
(* restarting.  The role restarts within its budget or, when Budget runs   *)
(* out, is spent.                                                          *)
(***************************************************************************)
EXTENDS Naturals, FiniteSets

CONSTANTS
    NCallers,     \* callers, each making one call
    MaxCrash,     \* crash bound
    Budget,       \* restarts the supervisor allows; a crash past it spends the role
    Mutation      \* "none" | "redeliver" | "rerun" | "drop_fallback" | "classify_by_ruling"

VARIABLES
    inc,      \* the latest incarnation's number
    occ,      \* the incarnation in the role's slot, 0 when vacant
    alive,    \* the slot's occupant still admits requests
    ruling,   \* "Live" | "Returning" | "Gone"
    crashes,
    mbox,     \* incarnation -> callers whose requests it has admitted
    pc,       \* caller -> "start" | "admitted" | "closed" | "done"
    target,   \* caller -> the incarnation it admitted into
    answer,   \* caller -> "none" | "ok" | "trapped" | "restarting" | "dead"
    runs      \* caller -> times its request ran

vars == <<inc, occ, alive, ruling, crashes, mbox, pc, target, answer, runs>>

Callers == 1..NCallers
Incs == 1..(MaxCrash + 1)

Init ==
    /\ inc = 1 /\ occ = 1 /\ alive = TRUE /\ ruling = "Live" /\ crashes = 0
    /\ mbox = [i \in Incs |-> {}]
    /\ pc = [c \in Callers |-> "start"]
    /\ target = [c \in Callers |-> 0]
    /\ answer = [c \in Callers |-> "none"]
    /\ runs = [c \in Callers |-> 0]

(* The role --------------------------------------------------------------- *)

\* A turn traps: the crash frame publishes Returning (or Gone past the
\* budget) before it releases any caller; the actor stops admitting.  Its
\* queued requests get the crash fallback (actor/free.rs terminal drain).
Crash ==
    /\ occ # 0 /\ alive /\ crashes < MaxCrash
    /\ alive' = FALSE
    /\ crashes' = crashes + 1
    /\ ruling' = IF crashes < Budget THEN "Returning" ELSE "Gone"
    /\ answer' = [c \in Callers |->
                    IF c \in mbox[occ] /\ answer[c] = "none" /\ Mutation # "drop_fallback"
                    THEN "trapped" ELSE answer[c]]
    /\ mbox' = IF Mutation = "redeliver" /\ occ < MaxCrash + 1
               THEN [mbox EXCEPT ![occ] = {}, ![occ + 1] = @ \cup mbox[occ]]
               ELSE [mbox EXCEPT ![occ] = {}]
    /\ UNCHANGED <<inc, occ, pc, target, runs>>

\* The supervisor takes the ended occupant out of the slot.
Vacate ==
    /\ occ # 0 /\ ~alive
    /\ occ' = 0
    /\ UNCHANGED <<inc, alive, ruling, crashes, mbox, pc, target, answer, runs>>

\* The replacement is published: the slot holds it and the role is Live.
Install ==
    /\ occ = 0 /\ ruling = "Returning"
    /\ inc' = inc + 1 /\ occ' = inc + 1 /\ alive' = TRUE /\ ruling' = "Live"
    /\ UNCHANGED <<crashes, mbox, pc, target, answer, runs>>

\* The occupant runs one admitted request and replies.
Run ==
    /\ occ # 0 /\ alive
    /\ \E c \in mbox[occ] :
          /\ mbox' = IF Mutation = "rerun" THEN mbox ELSE [mbox EXCEPT ![occ] = @ \ {c}]
          /\ runs' = [runs EXCEPT ![c] = @ + 1]
          /\ answer' = [answer EXCEPT ![c] = IF @ = "none" THEN "ok" ELSE @]
    /\ UNCHANGED <<inc, occ, alive, ruling, crashes, pc, target>>

(* A caller ---------------------------------------------------------------- *)

\* Resolve the role's occupant and admit there; a vacant slot or a terminal
\* occupant refuses with Closed.
Admit(c) ==
    /\ pc[c] = "start"
    /\ IF occ # 0 /\ alive
       THEN /\ pc' = [pc EXCEPT ![c] = "admitted"]
            /\ target' = [target EXCEPT ![c] = occ]
            /\ mbox' = [mbox EXCEPT ![occ] = @ \cup {c}]
       ELSE /\ pc' = [pc EXCEPT ![c] = "closed"]
            /\ target' = [target EXCEPT ![c] = inc]
            /\ UNCHANGED mbox
    /\ UNCHANGED <<inc, occ, alive, ruling, crashes, answer, runs>>

\* Classify a refusal (role.rs refusal_restarts): a returning role, or a
\* Live one whose occupant is another incarnation than the refused one, is
\* restarting.  The mutation reads only the ruling, so a refusal by an
\* incarnation already replaced reads as Dead.
Classify(c) ==
    /\ pc[c] = "closed"
    /\ pc' = [pc EXCEPT ![c] = "done"]
    /\ answer' = [answer EXCEPT ![c] =
                    IF \/ ruling = "Returning"
                       \/ Mutation # "classify_by_ruling" /\ ruling = "Live" /\ inc # target[c]
                    THEN "restarting" ELSE "dead"]
    /\ UNCHANGED <<inc, occ, alive, ruling, crashes, mbox, target, runs>>

Next ==
    \/ Crash \/ Vacate \/ Install \/ Run
    \/ \E c \in Callers : Admit(c) \/ Classify(c)

Spec == Init /\ [][Next]_vars
FairSpec == Spec /\ WF_vars(Vacate) /\ WF_vars(Install) /\ WF_vars(Run)
                 /\ \A c \in Callers : WF_vars(Admit(c)) /\ WF_vars(Classify(c))

(* Properties --------------------------------------------------------------- *)

\* Dead is the answer for a role that is gone, never for one that returns
\* (spec 5.10.3): Gone is final, so a dead answer must find the role Gone.
NoFalseDead == \A c \in Callers : answer[c] = "dead" => ruling = "Gone"

\* A request runs at most once, and only in the incarnation that admitted it.
AtMostOnce == \A c \in Callers : runs[c] <= 1
NoDeliveryToAnotherIncarnation ==
    \A i \in Incs : \A c \in mbox[i] : target[c] = i

\* Every call gets exactly one answer.
EveryCallAnswered == \A c \in Callers : <>(answer[c] # "none")
=============================================================================
