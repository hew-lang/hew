//! The standard libraries that the compiles of this process share.

use std::sync::{Arc, Mutex, PoisonError};

use crate::{CheckedStd, FrontendOptions, StdKey};

/// One each for the targets that a run can mix, and one more for the sources
/// before an edit that a compile beside it still uses.
const KEPT: usize = 4;

/// Most recently used last.
static KEPT_STD: Mutex<Vec<Arc<CheckedStd>>> = Mutex::new(Vec::new());

impl FrontendOptions {
    /// Compile with the standard library that an earlier compile in this
    /// process with the same sources and target left, or leave this one's for
    /// the next. Each request reads the files it reaches, even when the
    /// inventory is unchanged.
    pub fn share_std(&mut self) {
        self.use_std(|key| take(&KEPT_STD, key));
    }
}

fn take(kept: &Mutex<Vec<Arc<CheckedStd>>>, key: &StdKey) -> Arc<CheckedStd> {
    // Building only takes the sources in; what a program needs of them is
    // analysed on first use, outside this lock.
    let mut kept = kept.lock().unwrap_or_else(PoisonError::into_inner);
    let found = kept.iter().position(|std| std.key() == key);
    let std = match found {
        Some(index) => kept.remove(index),
        None => Arc::new(CheckedStd::build(key)),
    };
    if kept.len() == KEPT {
        kept.remove(0);
    }
    kept.push(Arc::clone(&std));
    std
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_library_is_shared_by_key_and_the_oldest_goes_first() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir(dir.path().join("std")).unwrap();
        let key = |index: usize| {
            std::fs::write(
                dir.path().join(format!("std/probe{index}.hew")),
                "pub fn value() -> i64 { 1 }",
            )
            .unwrap();
            FrontendOptions {
                module_search_paths: Some(vec![dir.path().to_owned()]),
                ..FrontendOptions::default()
            }
            .std_key()
        };
        let kept = Mutex::default();
        let keys: Vec<_> = (0..=KEPT).map(key).collect();
        let first = take(&kept, &keys[0]);
        assert!(Arc::ptr_eq(&first, &take(&kept, &keys[0])));
        for key in &keys[1..] {
            assert!(!Arc::ptr_eq(&first, &take(&kept, key)));
        }
        assert_eq!(kept.lock().unwrap().len(), KEPT);
        assert!(!Arc::ptr_eq(&first, &take(&kept, &keys[0])));
    }
}
