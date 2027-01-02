//! Test discovery, selection and execution shared by native and web hosts.
pub mod discovery;
pub mod output;
mod property;
pub mod runner;
use discovery::TestCase;
use std::path::{Path, PathBuf};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TestPartition {
    shard: u64,
    total: u64,
}

impl TestPartition {
    pub fn parse(value: &str) -> Result<Self, String> {
        let Some(specification) = value.strip_prefix("hash:") else {
            return Err(format!(
                "unsupported partition `{value}`; expected hash:SHARD/TOTAL"
            ));
        };
        let Some((shard, total)) = specification.split_once('/') else {
            return Err(format!(
                "invalid partition `{value}`; expected hash:SHARD/TOTAL"
            ));
        };
        let shard = shard
            .parse::<u64>()
            .map_err(|_| format!("invalid partition shard in `{value}`"))?;
        let total = total
            .parse::<u64>()
            .map_err(|_| format!("invalid partition total in `{value}`"))?;
        if total == 0 || shard == 0 || shard > total {
            return Err(format!(
                "partition `{value}` must satisfy 1 <= SHARD <= TOTAL"
            ));
        }
        Ok(Self { shard, total })
    }

    fn contains(self, identity: &str) -> bool {
        stable_hash(identity) % self.total + 1 == self.shard
    }
}

pub fn stable_hash(value: &str) -> u64 {
    // FNV-1a is deliberately fixed here: DefaultHasher makes no stability
    // promise, while CI partitions must not reshuffle between Rust releases.
    let mut hash = 0xcbf2_9ce4_8422_2325_u64;
    for byte in value.as_bytes() {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    hash
}

pub fn test_identity(test: &discovery::TestCase, root: &Path) -> String {
    if let Some(doc) = &test.doc {
        return doc.identity.clone();
    }
    let file = Path::new(&test.file);
    let relative = file.strip_prefix(root).unwrap_or(file);
    format!(
        "{}::{}",
        hew_compile::display_path(relative).replace('\\', "/"),
        test.name
    )
}

pub fn test_selector(test: &discovery::TestCase) -> String {
    if let Some(doc) = &test.doc {
        return doc.selector.clone();
    }
    let file = hew_compile::display_path(Path::new(&test.file));
    format!("{file}::{}", test.name)
}

pub fn parse_seed(value: &str) -> Result<u64, String> {
    let parsed = match value
        .strip_prefix("0x")
        .or_else(|| value.strip_prefix("0X"))
    {
        Some(hex) => u64::from_str_radix(hex, 16),
        None => value.parse(),
    };
    parsed.map_err(|_| format!("`{value}` is not a decimal or 0x-prefixed hex seed"))
}

pub fn split_selector(path: PathBuf, doc: bool) -> (PathBuf, Option<String>) {
    let value = path.to_string_lossy();
    if let Some((file, name)) = value.rsplit_once("::") {
        if Path::new(file)
            .extension()
            .is_some_and(|ext| ext == "hew" || (doc && ext == "md"))
            && !name.is_empty()
        {
            return (PathBuf::from(file), Some(name.to_owned()));
        }
    }
    (path, None)
}

pub fn select(
    all_tests: &mut Vec<TestCase>,
    root: &Path,
    paths: &[String],
    selected_names: &[Option<String>],
    ignored: bool,
    partition: Option<TestPartition>,
    filter: Option<&str>,
) -> Result<(), &'static str> {
    all_tests.retain(|test| {
        paths.iter().zip(selected_names).any(|(path, name)| {
            Path::new(
                test.doc
                    .as_ref()
                    .map_or(test.file.as_str(), |doc| doc.origin.as_str()),
            )
            .starts_with(Path::new(path))
                && name.as_ref().is_none_or(|name| {
                    test.name == *name
                        || test
                            .doc
                            .as_ref()
                            .is_some_and(|doc| doc.identity.ends_with(&format!("::{name}")))
                })
        })
    });
    if ignored {
        all_tests.retain(|test| test.ignored);
    }
    if all_tests.is_empty() {
        return Err("No tests matched the requested selectors.");
    }
    if let Some(partition) = partition {
        all_tests.retain(|test| partition.contains(&test_identity(test, root)));
    }
    if let Some(pattern) = filter {
        all_tests.retain(|test| test_identity(test, root).contains(pattern));
    }
    if all_tests.is_empty() {
        return Err("No tests matched the requested selection.");
    }

    Ok(())
}
#[cfg(test)]
mod partition_tests {
    use super::*;

    #[test]
    fn partition_parser_accepts_nextest_hash_syntax() {
        assert_eq!(
            TestPartition::parse("hash:2/4").unwrap(),
            TestPartition { shard: 2, total: 4 }
        );
    }

    #[test]
    fn partition_parser_rejects_missing_and_out_of_range_shards() {
        for invalid in ["2/4", "hash:0/4", "hash:5/4", "hash:1/0", "hash:a/4"] {
            assert!(TestPartition::parse(invalid).is_err(), "accepted {invalid}");
        }
    }

    #[test]
    fn every_identity_belongs_to_exactly_one_partition() {
        for identity in [
            "tests/hew/actor_test.hew::actor_starts",
            "tests/hew/path_test.hew::glob_is_sorted",
            "tests/hew/vec_test.hew::vec_pushes",
        ] {
            let owners = (1..=4)
                .filter(|shard| {
                    TestPartition {
                        shard: *shard,
                        total: 4,
                    }
                    .contains(identity)
                })
                .count();
            assert_eq!(owners, 1, "partition ownership for {identity}");
        }
    }

    #[test]
    fn identity_is_repository_relative_and_path_stable() {
        let test = discovery::TestCase {
            name: "works".into(),
            file: "/repo/tests/hew/sample_test.hew".into(),
            module_entry: None,
            occurrence: hew_types::DeclarationOccurrence::new(
                None,
                &(0..0),
                hew_types::DeclarationKind::Function,
                0,
            ),
            ignored: false,
            ignore_reason: None,
            should_panic: false,
            should_panic_message: None,
            timeout_ns: None,
            serial: false,
            clock: crate::discovery::TestClock::Deterministic,
            doc: None,
        };
        assert_eq!(
            test_identity(&test, Path::new("/repo")),
            "tests/hew/sample_test.hew::works"
        );
    }
}
