//! Generated graphs, resolved and compared with trying every combination of
//! versions.

use super::*;
use proptest::prelude::*;
use proptest::test_runner::TestCaseResult;

const NAMES: [&str; 4] = ["ga", "gb", "gc", "gd"];

#[derive(Debug, Clone)]
struct Dep {
    requirement: String,
    /// Used only when the feature `more` of the package that declares it is on.
    optional: bool,
    /// Whether it turns on that package's feature `more`.
    more: bool,
    /// Whether it names the second registry. Otherwise the package comes from
    /// the same registry as the one that declares it, and the root uses the
    /// first.
    second: bool,
}

type Deps = BTreeMap<usize, Dep>;

/// For the first this compiler is too new, for the second too old.
const OTHER_COMPILERS: [&str; 2] = ["<0.0.1", ">=9999.0.0"];

#[derive(Debug, Clone)]
struct Release {
    deps: Deps,
    /// An index into `OTHER_COMPILERS`.
    hew: Option<usize>,
}

/// A version, and whether it is in the second registry.
type Id = (bool, semver::Version);
/// Each package's versions in both registries.
type Graph = Vec<BTreeMap<Id, Release>>;
type Requirements = BTreeMap<usize, BTreeSet<String>>;

fn dep() -> impl Strategy<Value = Dep> {
    let operator = prop::sample::select(&["^", "~", ">=", "<=", "<=", "<", "="][..]);
    let requirement = prop_oneof![
        1 => Just("*".to_owned()),
        3 => (operator, 1u64..3, 0u64..3)
            .prop_map(|(op, major, minor)| format!("{op}{major}.{minor}.0")),
    ];
    let flag = prop::bool::weighted;
    (requirement, flag(0.2), flag(0.3), flag(0.15)).prop_map(
        |(requirement, optional, more, second)| Dep {
            requirement,
            optional,
            more,
            second,
        },
    )
}

fn deps(from: usize) -> impl Strategy<Value = Deps> {
    prop::collection::btree_map(from..=NAMES.len(), dep(), 0..4).prop_map(|mut deps| {
        deps.remove(&NAMES.len());
        deps
    })
}

/// Without `back`, a package depends only on later ones.
fn graph(back: bool) -> impl Strategy<Value = Graph> {
    (0..NAMES.len())
        .map(|index| {
            let from = if back { 0 } else { index + 1 };
            let version = (1u64..3, 0u64..3).prop_map(|(a, b)| semver::Version::new(a, b, 0));
            let hew = prop_oneof![9 => Just(None), 1 => (0..2usize).prop_map(Some)];
            let release = (deps(from), hew).prop_map(|(deps, hew)| Release { deps, hew });
            let id = (prop::bool::weighted(0.4), version);
            prop::collection::btree_map(id, release, 1..6)
        })
        .collect::<Vec<_>>()
}

fn root() -> impl Strategy<Value = Deps> {
    deps(0).prop_map(|mut root| {
        for dep in root.values_mut() {
            dep.optional = false;
        }
        root
    })
}

/// The requirements on each package when `chosen` gives the versions, or
/// `None` if that is no answer: a requirement fails, or packages depend on
/// each other in a circle.
fn requirements(graph: &Graph, root: &Deps, chosen: &[&Id]) -> Option<Requirements> {
    fn visit(
        graph: &Graph,
        chosen: &[&Id],
        (deps, on, second): (&Deps, bool, bool),
        more: &mut BTreeSet<usize>,
        path: &mut Vec<usize>,
        wanted: &mut Requirements,
    ) -> Option<()> {
        for (&package, dep) in deps.iter().filter(|(_, dep)| on || !dep.optional) {
            let (in_second, version) = chosen[package];
            if path.contains(&package)
                || *in_second != (second || dep.second)
                || !VersionReq::parse(&dep.requirement)
                    .unwrap()
                    .matches(version)
            {
                return None;
            }
            wanted
                .entry(package)
                .or_default()
                .insert(dep.requirement.clone());
            if dep.more {
                more.insert(package);
            }
            let below = (
                &graph[package][chosen[package]].deps,
                more.contains(&package),
                *in_second,
            );
            path.push(package);
            visit(graph, chosen, below, more, path, wanted)?;
            path.pop();
        }
        Some(())
    }

    // A feature can be turned on after the package was visited without it.
    let mut more = BTreeSet::new();
    loop {
        let before = more.clone();
        let mut wanted = Requirements::new();
        visit(
            graph,
            chosen,
            (root, false, false),
            &mut more,
            &mut Vec::new(),
            &mut wanted,
        )?;
        if more == before {
            let admitted = |(&package, requirements): (&usize, _)| {
                let id = chosen[package];
                best(&graph[package], id.0, requirements, &id.1) == Some(id)
            };
            return wanted.iter().all(admitted).then_some(wanted);
        }
    }
}

/// The highest version that the requirements and the compiler admit, among those
/// up to `limit`. `None` also if a higher one was made for an earlier compiler.
fn best<'a>(
    versions: &'a BTreeMap<Id, Release>,
    second: bool,
    requirements: &BTreeSet<String>,
    limit: &semver::Version,
) -> Option<&'a Id> {
    let requirements: Vec<_> = requirements
        .iter()
        .map(|text| VersionReq::parse(text).unwrap())
        .collect();
    let in_registry = versions.iter().rev().filter(|(id, _)| id.0 == second);
    for (id, release) in in_registry {
        if requirements.iter().all(|req| req.matches(&id.1)) {
            match release.hew {
                Some(0) => return None,
                None if id.1 <= *limit => return Some(id),
                _ => {}
            }
        }
    }
    None
}

fn has_answer(graph: &Graph, root: &Deps) -> bool {
    let mut combinations = vec![Vec::new()];
    for versions in graph {
        combinations = combinations
            .iter()
            .flat_map(|prefix: &Vec<&Id>| {
                versions
                    .keys()
                    .map(move |version| prefix.iter().copied().chain([version]).collect())
            })
            .collect();
    }
    combinations
        .iter()
        .any(|chosen| requirements(graph, root, chosen).is_some())
}

/// The highest version of each package that everything asking for it admits.
/// Whatever can ask for a package must come before it. `None` if that leaves
/// some package without a version.
fn highest(graph: &Graph, root: &Deps) -> Option<BTreeMap<String, String>> {
    #[derive(Clone, Default)]
    struct Wanted {
        requirements: BTreeSet<String>,
        more: bool,
        from: BTreeSet<bool>,
    }

    fn ask(wanted: &mut [Wanted], deps: &Deps, more: bool, second: bool) {
        for (&package, dep) in deps.iter().filter(|(_, dep)| more || !dep.optional) {
            let wanted = &mut wanted[package];
            wanted.requirements.insert(dep.requirement.clone());
            wanted.more |= dep.more;
            wanted.from.insert(second || dep.second);
        }
    }

    let limit = semver::Version::new(u64::MAX, 0, 0);
    let mut wanted = vec![Wanted::default(); NAMES.len()];
    ask(&mut wanted, root, false, false);
    let mut chosen = BTreeMap::new();
    for (index, versions) in graph.iter().enumerate() {
        let Wanted {
            requirements,
            more,
            from,
        } = wanted[index].clone();
        if requirements.is_empty() {
            continue;
        }
        let second = from.contains(&true);
        if from.len() > 1 {
            return None;
        }
        let id = best(versions, second, &requirements, &limit)?;
        chosen.insert(NAMES[index].to_owned(), id.1.to_string());
        ask(&mut wanted, &versions[id].deps, more, second);
    }
    Some(chosen)
}

fn dependencies(deps: &Deps) -> String {
    use std::fmt::Write as _;

    let mut text = String::new();
    for (package, dep) in deps {
        let name = NAMES[*package];
        let Dep {
            requirement,
            optional,
            ..
        } = dep;
        let features = if dep.more { "[\"more\"]" } else { "[]" };
        let registry = if dep.second {
            ", registry = \"second\""
        } else {
            ""
        };
        let _ = writeln!(
            text,
            "{name} = {{ version = \"{requirement}\", optional = {optional}, features = {features}{registry} }}"
        );
    }
    text
}

fn registry_id(second: bool) -> String {
    if second {
        "https://second.example/api/v1".to_owned()
    } else {
        crate::config::default_registry_identity()
    }
}

fn resolve(graph: &Graph, root: &Deps) -> Result<Resolved, ResolveError> {
    let (dir, registry) = test_registry();
    for (name, versions) in NAMES.iter().zip(graph) {
        for ((second, version), Release { deps, hew }) in versions {
            let optional: Vec<_> = deps
                .iter()
                .filter(|(_, dep)| dep.optional)
                .map(|(package, _)| NAMES[*package])
                .collect();
            let hew = hew.map_or_else(String::new, |index| {
                format!("hew = \"{}\"\n", OTHER_COMPILERS[index])
            });
            let text = format!(
                "[package]\nname = \"{name}\"\nversion = \"{version}\"\n{hew}\n\
                 [dependencies]\n{}\n[features]\nmore = {optional:?}\n",
                dependencies(deps)
            );
            let version = version.to_string();
            let package = registry.package_dir_for(&registry_id(*second), name, &version);
            std::fs::create_dir_all(&package).unwrap();
            std::fs::write(package.join("hew.toml"), text).unwrap();
        }
    }
    let path = dir.path().join("root.toml");
    let text = format!(
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n{}",
        dependencies(root)
    );
    std::fs::write(&path, text).unwrap();
    let named = BTreeMap::from([("second".to_owned(), registry_id(true))]);
    let sources = RegistrySources::new(registry_id(false), None, named);
    let manifest = manifest::parse_manifest(&path).unwrap();
    resolve_all_from_root_with_sources(&manifest, dir.path(), &registry, &sources)
}

fn check(graph: &Graph, root: &Deps, result: &Result<Resolved, ResolveError>) -> TestCaseResult {
    let resolved = match result {
        Ok(resolved) => resolved,
        Err(error) => {
            prop_assert!(
                !has_answer(graph, root),
                "refused a graph that has an answer: {error}"
            );
            match error {
                ResolveError::CircularDependency { .. }
                | ResolveError::CompilerRange { .. }
                | ResolveError::ConflictingSources { .. } => {}
                ResolveError::UnresolvableDeps { failures } => {
                    for failure in failures {
                        let index = NAMES
                            .iter()
                            .position(|name| *name == failure.package)
                            .unwrap();
                        let wanted = parse_requirements(&failure.requirements).unwrap();
                        let second = failure.registry == registry_id(true);
                        let fits =
                            |id: &Id| id.0 == second && wanted.iter().all(|req| req.matches(&id.1));
                        prop_assert!(!graph[index].keys().any(fits), "{failure:?} is no conflict");
                    }
                }
                other => prop_assert!(false, "{other:?}"),
            }
            return Ok(());
        }
    };
    let versions: Vec<Id> = NAMES
        .iter()
        .zip(graph)
        .map(|(name, versions)| match resolved.get(*name) {
            Some(package) => {
                let source = PackageSource::Registry {
                    registry: registry_id(true),
                };
                (package.source == source, package.version.parse().unwrap())
            }
            None => versions.keys().next().unwrap().clone(),
        })
        .collect();
    let wanted = requirements(graph, root, &versions.iter().collect::<Vec<_>>());
    let given = resolved.iter().map(|(name, package)| {
        let index = NAMES.iter().position(|known| known == name).unwrap();
        (index, package.requirements.iter().cloned().collect())
    });
    prop_assert_eq!(wanted, Some(given.collect()));
    for (name, package) in resolved {
        let index = NAMES.iter().position(|known| known == name).unwrap();
        let direct = root.get(&index).map(|dep| &dep.requirement);
        prop_assert_eq!(package.direct_requirement.as_ref(), direct);
    }
    Ok(())
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(256))]

    #[test]
    fn a_graph_resolves_to_the_highest_versions_or_any_that_fit(
        graph in graph(false),
        root in root(),
    ) {
        let result = resolve(&graph, &root);
        check(&graph, &root, &result)?;
        if let Some(highest) = highest(&graph, &root) {
            let versions: BTreeMap<_, _> = result?.into_iter()
                .map(|(name, package)| (name, package.version))
                .collect();
            prop_assert_eq!(versions, highest);
        }
    }

    #[test]
    fn packages_whose_versions_depend_on_each_other_resolve_if_any_fit(
        graph in graph(true),
        root in root(),
    ) {
        check(&graph, &root, &resolve(&graph, &root))?;
    }
}

fn ask(package: usize, requirement: &str) -> (usize, Dep) {
    let dep = Dep {
        requirement: requirement.to_owned(),
        optional: false,
        more: false,
        second: false,
    };
    (package, dep)
}

fn release<const N: usize>(second: bool, major: u64, deps: [(usize, Dep); N]) -> (Id, Release) {
    let id = (second, semver::Version::new(major, 0, 0));
    let deps = deps.into();
    (id, Release { deps, hew: None })
}

/// `gd` is chosen from the first registry, and then `gc`'s feature brings in
/// `ga`, which wants it from the second.
#[test]
fn a_version_from_one_registry_does_not_answer_for_another() {
    let (ga, mut from_second) = ask(0, "*");
    (from_second.optional, from_second.second) = (true, true);
    let (gc, mut with_feature) = ask(2, "*");
    with_feature.more = true;
    let graph = vec![
        [release(true, 2, [ask(3, "^3")])].into(),
        BTreeMap::new(),
        [
            release(false, 1, []),
            release(false, 2, [(ga, from_second)]),
        ]
        .into(),
        [
            release(false, 3, [(gc, with_feature)]),
            release(true, 1, []),
        ]
        .into(),
    ];
    let resolved = resolve(&graph, &[ask(2, "*"), ask(3, "*")].into()).unwrap();
    assert_eq!(resolved["gc"].version, "1.0.0");
    assert_eq!(resolved["gd"].version, "3.0.0");
}

/// The first registry's `gc` 1.0.0 is ruled out. The second's is not.
#[test]
fn a_version_ruled_out_in_one_registry_stays_possible_in_another() {
    let (gc, mut from_second) = ask(2, "*");
    from_second.second = true;
    let mut outdated = release(false, 1, []);
    outdated.1.hew = Some(0);
    let graph = vec![
        BTreeMap::new(),
        [release(false, 2, []), release(false, 3, [ask(2, "=1.0.0")])].into(),
        [outdated, release(true, 1, [])].into(),
        BTreeMap::new(),
    ];
    let resolved = resolve(&graph, &[ask(1, "*"), (gc, from_second)].into()).unwrap();
    assert_eq!(resolved["gb"].version, "2.0.0");
    assert_eq!(resolved["gc"].version, "1.0.0");
}
