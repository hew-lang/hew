//! Another node observes a supervised child that restarts meanwhile.

use super::claim_wait::SuspicionRig;
use super::*;
use crate::envelope::{LinkReqPayload, MonitorReqPayload, CTRL_MONITOR_DOWN, CTRL_MONITOR_REQ};
use crate::supervisor::order_hooks::{self as order, Point};
use crate::supervisor::test_tree::{
    end_delays, first_actor_role, noop_child_dispatch, role, spawn_plain, spawn_tree,
};
use crate::supervisor::{current_actor_role, RoleOccupant};

/// The child crashed and waits out a restart delay when the request arrives.
/// The delay ends, and the replacement runs, before the answer goes out. The
/// other node hears of the crash.
fn hears_of_the_crash(request: u64, notice: u64) {
    const PEER: u16 = 44;
    const REFERENCE: u64 = 9;
    const HOUR_NS: i64 = 3_600_000_000_000;
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    crate::hew_node::tests::inbound_test_codec(noop_child_dispatch, 0);
    let rig = SuspicionRig::with_published_monitor(PEER);
    // SAFETY: the test owns the tree until its stop, and the rig its manager.
    unsafe {
        let mut child = role(
            crate::supervisor::ROLE_KIND_ACTOR,
            crate::supervisor::RESTART_PERMANENT,
            0,
            spawn_plain,
        );
        child.backoff_initial_ns = HOUR_NS;
        child.backoff_maximum_ns = HOUR_NS;
        let sup = spawn_tree(crate::supervisor::STRATEGY_ONE_FOR_ONE, 5, &[child]);
        let token = first_actor_role(sup);
        let target = Location::role(test_node_id(1), token.as_usize() as u64, 1).unwrap();
        let (_lease, offer) = (*rig.mgr)
            .service_exports
            .export(
                test_node_session(PEER),
                1,
                target,
                crate::xnode_serial::service_contract("tests.Counter.handle"),
            )
            .expect("the role is exported to the peer");

        let RoleOccupant::Occupied(running) = current_actor_role(token) else {
            panic!("the first child runs");
        };
        let pin = crate::lifetime::live_actors::pin_incarnation(running).expect("a live child");
        crate::actor::hew_actor_trap(pin.as_ptr(), 1);
        drop(pin);
        while !matches!(current_actor_role(token), RoleOccupant::Vacant(_)) {
            std::thread::yield_now();
        }

        let observer = test_location(PEER, 7);
        let payload = if request == CTRL_MONITOR_REQ {
            crate::envelope::encode_monitor_req_payload(&MonitorReqPayload {
                grant_id: offer.grant_id,
                watcher: observer,
                ref_id: REFERENCE,
                target,
                setup_id: 11,
            })
        } else {
            crate::envelope::encode_link_req_payload(&LinkReqPayload {
                grant_id: offer.grant_id,
                reciprocal_ref: 0,
                linker: observer,
                ref_id: REFERENCE,
                target,
                policy_tag: 0,
                reciprocate: 1,
                setup_id: 11,
            })
        }
        .expect("the request encodes");
        let frame = ControlFrame {
            version: WIRE_VERSION,
            ctrl_kind: request,
            payload,
        };
        order::hold(Point::RemoteObserved, usize::try_from(REFERENCE).unwrap());
        let manager = rig.mgr as usize;
        let reader = std::thread::spawn(move || {
            handle_control_frame(manager as *mut HewConnMgr, 0, 95, 400, &frame);
        });
        order::wait_held(Point::RemoteObserved);
        end_delays(sup);
        while !matches!(current_actor_role(token), RoleOccupant::Occupied(_)) {
            std::thread::yield_now();
        }
        order::release(Point::RemoteObserved);
        reader.join().unwrap();

        while rig.sent(notice).is_empty() {
            std::thread::yield_now();
        }
        let down = crate::envelope::decode_monitor_down_payload(&rig.sent(notice)[0].payload)
            .expect("the notice decodes");
        assert_eq!((down.ref_id, down.target), (REFERENCE, target));
        assert_eq!(
            down.end_reason,
            crate::internal::types::ActorEndReason::Crashed as u8,
            "the child it asked about crashed"
        );
        crate::supervisor::hew_supervisor_stop(sup);
    }
    crate::exit_status::reset_process_exit_status();
}

#[test]
fn a_remote_monitor_hears_of_a_crash_whose_restart_overtakes_the_answer() {
    hears_of_the_crash(CTRL_MONITOR_REQ, CTRL_MONITOR_DOWN);
}

#[test]
fn a_remote_link_hears_of_a_crash_whose_restart_overtakes_the_answer() {
    hears_of_the_crash(CTRL_LINK_REQ, CTRL_LINK_DOWN);
}
