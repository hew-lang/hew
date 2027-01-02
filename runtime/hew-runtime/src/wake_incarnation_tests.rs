//! A wake names the actor that registered it, not that actor's address.
//!
//! The allocator hands a freed actor's memory straight to the next spawn, so a
//! wake that arrives after its actor died could otherwise resume a stranger
//! with nothing ready behind it.

use crate::lifetime::live_actors;
use crate::scheduler::NoWorkerSchedulerForTest;
use crate::test_actor::{assert_not_woken, assert_woken, TrackedTestActor};

#[test]
fn a_wake_resumes_only_the_incarnation_that_registered_it() {
    let sched = NoWorkerSchedulerForTest::install();
    let victim = TrackedTestActor::install_parked();
    let registered = victim.incarnation();

    let replacement = victim.reincarnate_parked();
    assert!(
        live_actors::shares_identity_slot_for_test(registered.token(), replacement.token()),
        "the replacement must reuse the dead incarnation's identity slot"
    );
    crate::resume::enqueue_resume_by_incarnation(registered);
    assert_not_woken(&sched, &victim, "stale");

    crate::resume::enqueue_resume_by_incarnation(replacement);
    assert_woken(&sched, &victim, "own");
}
