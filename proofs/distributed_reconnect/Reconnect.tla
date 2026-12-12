----------------------------- MODULE Reconnect -----------------------------
(***************************************************************************)
(* Remote calls from node A to node B across connection loss, reconnection *)
(* and restarts of B, as hew-runtime/src/connection and hew_node implement *)
(* them.  Paths are relative to hew-runtime/src.                           *)
(*                                                                         *)
(* A connection is one admission: a transport id, which the transport      *)
(* recycles, and a publication token, which is never reissued              *)
(* (connection/reconnect.rs:96-114).  B's session incarnation advances on  *)
(* every start (node_identity.rs:439-473).  Calls and fire-and-forget      *)
(* sends share the request path (request_state.rs:13-19), so a call stands *)
(* for both.                                                               *)
(***************************************************************************)
EXTENDS Naturals, FiniteSets

CONSTANTS
    Calls,      \* number of calls A makes
    MaxSess,    \* B's sessions: B restarts MaxSess - 1 times
    MaxPub,     \* admissions
    Ids,        \* transport connection ids (fewer ids than admissions forces reuse)
    Mutation    \* "none" or one deliberate defect (README)

ASSUME Mutation \in {"none", "replay_on_reconnect", "no_incarnation_checks", "duplicate_frames",
                     "no_remove", "remove_before_fail", "no_claim_gate",
                     "accept_lower_session"}

Ks == 1..Calls
Sessions == 1..MaxSess
IdSet == 1..Ids
None == 0

VARIABLES
    bsess,    \* B's current session
    conns,    \* installed connection entries at A, keyed by publication token
    nextPub,
    claim,    \* the publication A routes to B through, None when none is published
    claimSess,\* the newest session A has admitted for B
    calls,    \* k -> [st, pub, sess]: the call, the publication it went out on, its target incarnation
    net,      \* frames in flight
    execs,    \* k -> [n: times B ran the request, in: the sessions it ran in]
    done      \* k -> [n, pub, sess, cur]: completions, the completing frame and A's newest session for B then

vars == <<bsess, conns, nextPub, claim, claimSess, calls, net, execs, done>>

Init ==
    /\ bsess = 1
    /\ conns = [p \in {} |-> 0]
    /\ nextPub = 1
    /\ claim = None
    /\ claimSess = 0
    /\ calls = [k \in Ks |-> [st |-> "new", pub |-> None, sess |-> 0]]
    /\ net = {}
    /\ execs = [k \in Ks |-> [n |-> 0, in |-> {}]]
    /\ done = [k \in Ks |-> [n |-> 0, pub |-> None, sess |-> 0, cur |-> 0]]

Pubs == DOMAIN conns
Open(p) == p \in Pubs /\ conns[p].tr = "open"
UsedIds == {conns[p].id : p \in {q \in Pubs : conns[q].tr # "gone"}}
Put(p, rec) == [q \in Pubs \cup {p} |-> IF q = p THEN rec ELSE conns[q]]
Without(p) == [q \in Pubs \ {p} |-> conns[q]]

(* Admission (connection/admission.rs:371-596) ------------------------------ *)

\* B dials (or answers) with its current session.  A refuses a lower
\* session than one it has admitted (identity_claim.rs:295-300) and a
\* transport id still installed (admission.rs:43, 330).  A later admission
\* supersedes the published one.  A then closes the superseded transport
\* (identity_claim.rs:853-856, 1139-1163), which is a later Drop: until it,
\* frames still arrive on the old connection and only the gates refuse them.
\* Its reader then exits as an unexpected drop and cleans up
\* (connection/reader.rs:59-79).
Admit ==
    /\ nextPub <= MaxPub
    /\ \E id \in IdSet \ UsedIds, s \in {bsess} \cup (IF Mutation = "accept_lower_session"
                                                     THEN 1..bsess ELSE {}) :
         /\ s >= claimSess \/ Mutation = "accept_lower_session"
         /\ conns' = Put(nextPub, [id |-> id, sess |-> s, tr |-> "open", failed |-> FALSE])
         /\ claim' = nextPub
         /\ claimSess' = IF s > claimSess THEN s ELSE claimSess
         /\ nextPub' = nextPub + 1
    /\ UNCHANGED <<bsess, calls, net, execs, done>>

(* Loss and restart ---------------------------------------------------------- *)

\* The transport fails: frames on it are lost; the route goes only if this
\* publication still owns it (routing.rs:231-252).
Drop(p) ==
    /\ Open(p)
    /\ conns' = [conns EXCEPT ![p].tr = "closed"]
    /\ net' = {f \in net : f.pub # p}
    /\ claim' = IF claim = p THEN None ELSE claim
    /\ UNCHANGED <<bsess, nextPub, claimSess, calls, execs, done>>

\* The reader's cleanup fails the pending calls of its transport id with
\* ConnectionDropped (hew_node/mod.rs:742-763, keyed by id, not by
\* publication) and then removes the entry, freeing the id (reader.rs:63-73).
FailId(p) ==
    /\ p \in Pubs /\ conns[p].tr = "closed" /\ ~conns[p].failed
    /\ calls' = [k \in Ks |-> IF calls[k].st = "pending" /\ calls[k].pub \in Pubs
                                 /\ conns[calls[k].pub].id = conns[p].id
                              THEN [calls[k] EXCEPT !.st = "dropped"] ELSE calls[k]]
    /\ conns' = [conns EXCEPT ![p].failed = TRUE]
    /\ UNCHANGED <<bsess, nextPub, claim, claimSess, net, execs, done>>

Remove(p) ==
    /\ p \in Pubs /\ conns[p].tr = "closed"
    /\ conns[p].failed \/ Mutation = "remove_before_fail"
    /\ conns' = IF Mutation = "remove_before_fail" /\ ~conns[p].failed
                THEN [conns EXCEPT ![p].tr = "gone"] ELSE Without(p)
    /\ claim' = IF claim = p THEN None ELSE claim
    /\ UNCHANGED <<bsess, nextPub, claimSess, calls, net, execs, done>>

\* Under the mutation the entry leaves the manager before its cleanup fails
\* calls; a "gone" entry no longer holds its id.
LateFail(p) ==
    /\ p \in Pubs /\ conns[p].tr = "gone"
    /\ calls' = [k \in Ks |-> IF calls[k].st = "pending" /\ calls[k].pub \in Pubs
                                 /\ conns[calls[k].pub].id = conns[p].id
                              THEN [calls[k] EXCEPT !.st = "dropped"] ELSE calls[k]]
    /\ conns' = Without(p)
    /\ UNCHANGED <<bsess, nextPub, claim, claimSess, net, execs, done>>

\* B restarts with the next session.  Its old connections die with the old
\* process; A learns of each through a Drop.  Frames already in flight stay:
\* replies from the old session can still reach A, and requests on an old
\* session's connection meet BRun's session guard.
RestartB ==
    /\ bsess < MaxSess
    /\ bsess' = bsess + 1
    /\ UNCHANGED <<conns, nextPub, claim, claimSess, calls, net, execs, done>>

(* Calls ----------------------------------------------------------------------- *)

\* A calls through a PID it holds for some session of B.  Routing refuses a
\* PID whose incarnation is not the route's (routing.rs:306-316,
\* connection/send.rs:257-263) with StaleRef.
Call(k) ==
    /\ calls[k].st = "new"
    /\ \E t \in 1..claimSess :
         IF claim # None /\ Open(claim)
            /\ (t = conns[claim].sess \/ Mutation = "no_incarnation_checks")
         THEN /\ calls' = [calls EXCEPT ![k] = [st |-> "pending", pub |-> claim, sess |-> t]]
              /\ net' = net \cup {[kind |-> "req", k |-> k, pub |-> claim, tgt |-> t]}
         ELSE /\ calls' = [calls EXCEPT ![k].st = "refused"]
              /\ UNCHANGED net
    /\ UNCHANGED <<bsess, conns, nextPub, claim, claimSess, execs, done>>

\* Under the mutation, a reconnect resends a pending call on the new
\* publication.  The runtime has no such path (reconnect.rs:548-550).
Replay(k) ==
    /\ Mutation = "replay_on_reconnect"
    /\ calls[k].st = "pending" /\ claim # None /\ claim # calls[k].pub /\ Open(claim)
    /\ calls' = [calls EXCEPT ![k].pub = claim]
    /\ net' = net \cup {[kind |-> "req", k |-> k, pub |-> claim, tgt |-> conns[claim].sess]}
    /\ UNCHANGED <<bsess, conns, nextPub, claim, claimSess, execs, done>>

\* B receives on a live connection of its own session and runs the request
\* only when the target is its own incarnation (connection/control.rs:302-308,
\* reader.rs:262).  Its reply goes back on the request's publication
\* (hew_node/inbound.rs:431-435).
BRun(f) ==
    /\ f \in net /\ f.kind = "req"
    /\ f.pub \in Pubs /\ conns[f.pub].sess = bsess
    /\ net' = (IF Mutation = "duplicate_frames" THEN net ELSE net \ {f})
              \cup (IF f.tgt = bsess \/ Mutation = "no_incarnation_checks"
                    THEN {[kind |-> "rep", k |-> f.k, sess |-> bsess,
                           pub |-> f.pub]}
                    ELSE {})
    /\ execs' = IF f.tgt = bsess \/ Mutation = "no_incarnation_checks"
                THEN [execs EXCEPT ![f.k] = [n |-> @.n + 1, in |-> @.in \cup {bsess}]]
                ELSE execs
    /\ UNCHANGED <<bsess, conns, nextPub, claim, claimSess, calls, done>>

\* A takes a reply only from a published, open connection
\* (connection/peer.rs:306-318) and completes the call that went out on
\* that connection and publication, removing it (hew_node/mod.rs:869-933).
ARecv(f) ==
    /\ f \in net /\ f.kind = "rep"
    /\ net' = IF Mutation = "no_remove" THEN net ELSE net \ {f}
    /\ IF /\ Open(f.pub) /\ (f.pub = claim \/ Mutation = "no_claim_gate")
          /\ calls[f.k].st = "pending" \/ (Mutation = "no_remove" /\ calls[f.k].st = "ok")
          /\ calls[f.k].pub = f.pub
       THEN /\ calls' = [calls EXCEPT ![f.k].st = "ok"]
            /\ done' = [done EXCEPT ![f.k] = [n |-> @.n + 1, pub |-> f.pub, sess |-> f.sess,
                                               cur |-> claimSess]]
       ELSE UNCHANGED <<calls, done>>
    /\ UNCHANGED <<bsess, conns, nextPub, claim, claimSess, execs>>

Next ==
    \/ Admit \/ RestartB
    \/ \E p \in Pubs : Drop(p) \/ FailId(p) \/ Remove(p) \/ LateFail(p)
    \/ \E k \in Ks : Call(k) \/ Replay(k)
    \/ \E f \in net : BRun(f) \/ ARecv(f)

Spec == Init /\ [][Next]_vars

\* Liveness: every connection A holds for an old session of B, and every
\* superseded one, eventually drops; cleanup and delivery progress.
FairSpec == Spec
    /\ \A q \in 1..MaxPub : WF_vars(q \in Pubs /\ (conns[q].sess < bsess \/ q # claim) /\ Drop(q))
    /\ \A p \in 1..MaxPub : WF_vars(FailId(p)) /\ WF_vars(Remove(p)) /\ WF_vars(LateFail(p))
    /\ WF_vars(\E f \in net : BRun(f) \/ ARecv(f))

(* Properties -------------------------------------------------------------------- *)

\* A request runs at most once, across reconnects and restarts.
AtMostOnce == \A k \in Ks : execs[k].n <= 1

\* A request runs only in the incarnation its PID names.
NoCrossIncarnationDelivery ==
    \A k \in Ks : \A s \in execs[k].in : s = calls[k].sess

\* At most one reply completes a call, and only one from the publication
\* and session the call went to.
OneCompletion == \A k \in Ks : done[k].n <= 1
ReplyFromItsSession ==
    \A k \in Ks : done[k].n > 0 => done[k].pub = calls[k].pub /\ done[k].sess = calls[k].sess

\* Once A has admitted a newer session of B, no reply from an older one
\* completes a call (HEW-DIST-SPEC.md lines 593-596).
NoReplyFromOldSession == \A k \in Ks : done[k].n > 0 => done[k].sess = done[k].cur

\* A call fails ConnectionDropped only when its own connection failed.
NoSpuriousDrop ==
    \A k \in Ks : calls[k].st = "dropped" =>
        calls[k].pub \notin Pubs \/ conns[calls[k].pub].tr # "open"

\* A's admitted session for B never goes backwards.
SessionsAdvance == claim # None /\ claim \in Pubs => conns[claim].sess = claimSess

\* Every call A sends is answered or failed.
EveryCallSettles == \A k \in Ks : calls[k].st = "pending" ~> calls[k].st \in {"ok", "dropped"}
=============================================================================
