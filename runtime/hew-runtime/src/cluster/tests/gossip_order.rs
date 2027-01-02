//! Membership news can reach a node in any order, more than once and in any
//! batches. A node must still settle on the newest claim about each member.

use super::*;
use proptest::prelude::*;
use std::collections::{BTreeMap, BTreeSet};

/// What is known about a member. A later session outranks every incarnation of
/// an earlier one, and at one incarnation the graver state wins, so a claim is
/// newer exactly when it compares greater.
type Claim = (Option<u32>, u64, i32);

const ADDRESS: &[u8] = b"10.0.0.2:9000\0";

/// Frames that carry one piece of news before it is dropped.
const FRAMES: usize = 8;

fn table(cluster: &HewCluster) -> BTreeMap<u16, Claim> {
    let members = cluster.members.lock_or_recover().clone();
    members
        .iter()
        .map(|member| {
            let session = cluster.member_session(member.node_id);
            (member.node_id, (session, member.incarnation, member.state))
        })
        .collect()
}

fn queued(cluster: &HewCluster) -> Vec<(u16, u32, i32, u64)> {
    cluster
        .take_swim_gossip(u16::MAX, MAX_GOSSIP_EVENTS)
        .into_iter()
        .map(|(node, session, state, incarnation)| (node, session.unwrap_or(0), state, incarnation))
        .collect()
}

proptest! {
    #[test]
    fn every_order_of_gossip_settles_on_the_newest_claims(
        // Members the node met before it knew any session.
        met in proptest::collection::btree_map(2..5_u16, (0..4_u64, 0..4_i32), 0..3),
        // Node 1 is the receiver; session 0 and the states outside 0 to 3 are
        // not claims.
        batches in proptest::collection::vec(
            proptest::collection::vec((1..5_u16, 0..4_u32, -1..5_i32, 0..4_u64), 0..6),
            0..6,
        ),
    ) {
        let mut reported: Vec<(u16, u8)> = Vec::new();
        let mut cluster = HewCluster::new(make_config(1));
        // SAFETY: `reported` outlives the cluster's last delivery below.
        unsafe {
            hew_cluster_set_membership_callback(
                &raw mut cluster,
                collect_membership_events,
                (&raw mut reported).cast(),
            );
        }
        let mut newest: BTreeMap<u16, Claim> = BTreeMap::new();
        let mut answered = BTreeSet::new();
        let mut expected = Vec::new();
        let mut learn = |node, claim: Claim, answered: &mut BTreeSet<u16>| {
            let known = newest.get(&node).copied();
            if known >= Some(claim) {
                return;
            }
            newest.insert(node, claim);
            // A probe sent before a member is known alive, or began this
            // session, says nothing about it.
            if claim.2 == MEMBER_ALIVE || known.is_none_or(|known| known.0 != claim.0) {
                answered.insert(node);
            }
            let event = match claim.2 {
                MEMBER_ALIVE if known.is_some_and(|known| known.2 == MEMBER_ALIVE) => return,
                MEMBER_ALIVE => HEW_MEMBERSHIP_EVENT_NODE_JOINED,
                MEMBER_SUSPECT => HEW_MEMBERSHIP_EVENT_NODE_SUSPECT,
                MEMBER_DEAD => HEW_MEMBERSHIP_EVENT_NODE_DEAD,
                _ => HEW_MEMBERSHIP_EVENT_NODE_LEFT,
            };
            expected.push((node, event));
        };

        for (&node, &(incarnation, state)) in &met {
            cluster.upsert_member(node, state, incarnation, ADDRESS);
            learn(node, (None, incarnation, state), &mut answered);
        }
        for batch in &batches {
            for member in cluster.members.lock_or_recover().iter_mut() {
                member.probe_sent_ms = Some(1);
            }
            answered.clear();
            cluster.apply_swim_gossip(batch);
            for &(node, session, state, incarnation) in batch {
                if node != 1 && session != 0 && (MEMBER_ALIVE..=MEMBER_LEFT).contains(&state) {
                    learn(node, (Some(session), incarnation, state), &mut answered);
                }
            }
            for member in cluster.members.lock_or_recover().iter() {
                prop_assert_eq!(member.probe_sent_ms.is_none(), answered.contains(&member.node_id));
            }
        }
        prop_assert_eq!(table(&cluster), newest.clone());
        prop_assert_eq!(&reported, &expected);
        for member in cluster.members.lock_or_recover().iter() {
            prop_assert_eq!(member.addr.starts_with(ADDRESS), met.contains_key(&member.node_id));
        }

        // It passes on what it settled on, so a node that hears only that
        // agrees.
        let news = queued(&cluster);
        prop_assert_eq!(news.len(), newest.len());
        let other = HewCluster::new(make_config(9));
        other.apply_swim_gossip(&news);
        newest.retain(|_, claim| claim.0.is_some());
        prop_assert_eq!(table(&other), newest);
    }

    #[test]
    fn news_rides_eight_frames_and_an_obituary_every_frame_to_the_buried(
        steps in proptest::collection::vec(
            prop_oneof![
                (2..5_u16, 0..4_i32).prop_map(|(node, state)| Step::Learn(node, state)),
                (2..6_u16, 0..4_usize).prop_map(|(to, room)| Step::Send(to, room)),
            ],
            0..40,
        ),
    ) {
        let cluster = HewCluster::new(make_config(1));
        let mut states = BTreeMap::new();
        let mut queue: VecDeque<(u16, i32, u64, usize)> = VecDeque::new();
        for (step, incarnation) in steps.iter().zip(1..) {
            match *step {
                Step::Learn(node, state) => {
                    cluster.apply_swim_gossip(&[(node, 1, state, incarnation)]);
                    states.insert(node, (state, incarnation));
                    queue.retain(|news| news.0 != node);
                    queue.push_back((node, state, incarnation, FRAMES));
                }
                Step::Send(to, room) => {
                    let obituary = states.get(&to).filter(|state| state.0 == MEMBER_DEAD);
                    let mut frame: Vec<_> = obituary
                        .map(|&(state, incarnation)| (to, Some(1), state, incarnation))
                        .into_iter()
                        .collect();
                    frame.truncate(room);
                    for (node, state, incarnation, left) in &mut queue {
                        if frame.len() < room && (obituary.is_none() || *node != to) {
                            frame.push((*node, Some(1), *state, *incarnation));
                            *left -= 1;
                        }
                    }
                    queue.retain(|news| news.3 > 0);
                    prop_assert_eq!(cluster.take_swim_gossip(to, room), frame);
                }
            }
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum Step {
    /// Hear of a member's new state, each time at a higher incarnation.
    Learn(u16, i32),
    /// Send a frame with room for this much news.
    Send(u16, usize),
}
