//! Another node observes a supervised child that restarts meanwhile.

use super::claim_wait::SuspicionRig;
use super::*;
use crate::envelope::{LinkReqPayload, MonitorReqPayload, CTRL_MONITOR_DOWN, CTRL_MONITOR_REQ};
use crate::supervisor::order_hooks::{self as order, Point};
use crate::supervisor::test_tree::{
    end_delays, first_actor_role, noop_child_dispatch, role, spawn_plain, spawn_tree,
};
use crate::supervisor::{current_actor_role, RoleOccupant};

const PEER: u16 = 44;
const REFERENCE: u64 = 9;
const HOUR_NS: i64 = 3_600_000_000_000;

/// What overtakes the answer to another node's request.
#[derive(Clone, Copy, PartialEq)]
enum Overtaken {
    /// The child crashed before the request and waits out a restart delay. The
    /// delay ends and the replacement runs.
    ByTheRestart,
    /// The child crashes and is freed.
    ByTheCrash,
}

fn request_frame(kind: u64, target: Location, grant_id: u64) -> ControlFrame {
    let observer = test_location(PEER, 7);
    let payload = if kind == CTRL_MONITOR_REQ {
        crate::envelope::encode_monitor_req_payload(&MonitorReqPayload {
            grant_id,
            watcher: observer,
            ref_id: REFERENCE,
            target,
            setup_id: 11,
        })
    } else {
        crate::envelope::encode_link_req_payload(&LinkReqPayload {
            grant_id,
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
    ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: kind,
        payload,
    }
}

/// The other node hears of the crash, whatever overtakes the answer.
fn hears_of_the_crash(request: u64, overtaken: Overtaken) {
    let (notice, result) = if request == CTRL_MONITOR_REQ {
        (
            CTRL_MONITOR_DOWN,
            crate::envelope::CTRL_MONITOR_SETUP_RESULT,
        )
    } else {
        (CTRL_LINK_DOWN, crate::envelope::CTRL_LINK_SETUP_RESULT)
    };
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
        let crash = || {
            let pin = crate::lifetime::live_actors::pin_incarnation(running).expect("a live child");
            crate::actor::hew_actor_trap(pin.as_ptr(), 1);
            drop(pin);
            while !matches!(current_actor_role(token), RoleOccupant::Vacant(_)) {
                std::thread::yield_now();
            }
            while crate::lifetime::live_actors::pin_incarnation(running).is_some() {
                std::thread::yield_now();
            }
        };
        if overtaken == Overtaken::ByTheRestart {
            crash();
        }

        let frame = request_frame(request, target, offer.grant_id);
        order::hold(Point::RemoteObserved, usize::try_from(REFERENCE).unwrap());
        let manager = rig.mgr as usize;
        let reader = std::thread::spawn(move || {
            handle_control_frame(manager as *mut HewConnMgr, 0, 95, 400, &frame);
        });
        order::wait_held(Point::RemoteObserved);
        match overtaken {
            Overtaken::ByTheRestart => {
                end_delays(sup);
                while !matches!(current_actor_role(token), RoleOccupant::Occupied(_)) {
                    std::thread::yield_now();
                }
            }
            Overtaken::ByTheCrash => crash(),
        }
        order::release(Point::RemoteObserved);
        reader.join().unwrap();

        // The notice is queued before the result of the request.
        while rig.sent(result).is_empty() {
            std::thread::yield_now();
        }
        let setup = crate::envelope::decode_setup_result_payload(&rig.sent(result)[0].payload)
            .expect("the result decodes");
        assert_eq!(setup.status, crate::envelope::SETUP_STATUS_ACCEPTED);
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
    hears_of_the_crash(CTRL_MONITOR_REQ, Overtaken::ByTheRestart);
}

#[test]
fn a_remote_link_hears_of_a_crash_whose_restart_overtakes_the_answer() {
    hears_of_the_crash(CTRL_LINK_REQ, Overtaken::ByTheRestart);
}

#[test]
fn a_remote_monitor_hears_of_a_crash_that_overtakes_the_answer() {
    hears_of_the_crash(CTRL_MONITOR_REQ, Overtaken::ByTheCrash);
}

#[test]
fn a_remote_link_hears_of_a_crash_that_overtakes_the_answer() {
    hears_of_the_crash(CTRL_LINK_REQ, Overtaken::ByTheCrash);
}
