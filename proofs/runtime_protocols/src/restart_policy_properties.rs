use super::*;
use proptest::prelude::*;
proptest! {
    #![proptest_config(ProptestConfig{cases:1024,..ProptestConfig::default()})]
    #[test]
    fn generated_restart_groups_match_declarations_and_spent_policy(
        rows in prop::collection::btree_map(any::<u16>(),(any::<bool>(),any::<bool>()),1..20),
        strategy in 0i32..3, failed_index in any::<usize>(), reverse in any::<bool>()
    ){
        let mut roster:Vec<_>=rows.into_iter().enumerate().map(|(index,(identity,(nested,spent)))|{
            (if nested{RestartChildRole::Supervisor{index,identity:u64::from(identity)}}else{RestartChildRole::Actor(u64::from(identity))},spent)
        }).collect();
        if reverse{roster.reverse();}
        let failed=roster[failed_index%roster.len()].0;
        let can_restart=roster.iter().any(|(role,spent)|*role==failed && !spent);
        let mut expected=Vec::new();
        if can_restart{
            for &(role,spent) in &roster{
                let eligible=match strategy{0=>role==failed,1=>true,_=>role.identity()>=failed.identity()};
                if eligible && !spent{expected.push(role);}
            }
        }
        expected.sort_by_key(|role|role.identity());
        roster.sort_by_key(|(role,_)|role.identity());
        let positions: Vec<_>=roster.into_iter().map(|(role,spent)|Declaration{
            set:false, roles:role.eligible(spent).into_iter().collect()
        }).collect();
        prop_assert_eq!(choose_roles(&positions,strategy,failed),expected);
    }
}

proptest! {
    #![proptest_config(ProptestConfig{cases:1024,..ProptestConfig::default()})]
    #[test]
    fn generated_stop_order_reverses_start_order(
        (identities, started) in prop::collection::btree_set(any::<u16>(), 1..20)
            .prop_flat_map(|set| {
                let identities: Vec<u64> = set.into_iter().map(u64::from).collect();
                let count = identities.len();
                (Just(identities.clone()).prop_shuffle(), prop::collection::vec(any::<bool>(), count))
                    .prop_map(move |(order, listed)| (identities.clone(), (order, listed)))
            }),
        reverse in any::<bool>()
    ){
        let (order, listed) = started;
        // Roles attached without a declaration are missing from the start order.
        let startup: Vec<u64> = order.iter().zip(&listed).filter_map(|(id, listed)| listed.then_some(*id)).collect();
        let mut unlisted: Vec<u64> = identities.iter().copied().filter(|id| !startup.contains(id)).collect();
        unlisted.sort_unstable();
        // They started first, so they stop last; the listed stop latest started first.
        let mut expected: Vec<u64> = startup.iter().rev().copied().collect();
        expected.extend(unlisted.iter().rev());
        let mut roles: Vec<RestartChildRole> = identities.iter().enumerate().map(|(index, &identity)| {
            if index % 2 == 0 { RestartChildRole::Actor(identity) } else { RestartChildRole::Supervisor { index, identity } }
        }).collect();
        if reverse { roles.reverse(); }
        stop_order(&mut roles, &startup, |role| role.identity());
        prop_assert_eq!(roles.iter().map(|role| role.identity()).collect::<Vec<_>>(), expected);
    }
}

#[test]
fn set_members_share_a_declaration_but_restart_individually() {
    use RestartChildRole::Actor;
    let roster = [
        Declaration {
            set: true,
            roles: vec![Actor(8), Actor(99)],
        },
        Declaration {
            set: false,
            roles: vec![Actor(1)],
        },
        Declaration {
            set: true,
            roles: vec![],
        },
        Declaration {
            set: true,
            roles: vec![Actor(7), Actor(101)],
        },
    ];
    for strategy in [
        STRATEGY_ONE_FOR_ONE,
        STRATEGY_ONE_FOR_ALL,
        STRATEGY_REST_FOR_ONE,
    ] {
        assert_eq!(choose_roles(&roster, strategy, Actor(8)), [Actor(8)]);
    }
    assert_eq!(
        choose_roles(&roster, STRATEGY_REST_FOR_ONE, Actor(1)),
        [Actor(1), Actor(7), Actor(101)]
    );
    assert_eq!(
        choose_roles(&roster, STRATEGY_ONE_FOR_ALL, Actor(1)),
        [Actor(8), Actor(99), Actor(1), Actor(7), Actor(101)]
    );
}
