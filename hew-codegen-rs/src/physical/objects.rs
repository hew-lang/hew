//! Objects of programs compiled before, for test suites that compile the same
//! programs again and again.
//!
//! Most changes to the compiler leave the LLVM module of most programs as it
//! was. Optimizing and emitting that module again gives the same objects and
//! takes about half of a compile.
//!
//! A key covers everything that decides the objects: the module's bitcode, the
//! [`Facts`] that the rest of the compile reads, and the identity of the code
//! that runs from there on. The source, its imports, the standard library and
//! every earlier stage act only through the first two. The runtime is not part
//! of an object, and every program is linked and run anew.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_types::timing::Phase;
use inkwell::module::Module;
use sha2::{Digest as _, Sha256};

use super::finish::Facts;
use super::NativeUnits;
use crate::llvm::{CodegenError, CodegenResult};

/// The program's own object in an entry. The others are its units.
const PROGRAM: &str = "program.o";

/// A directory of objects by key.
#[derive(Debug)]
pub struct ObjectCache {
    directory: PathBuf,
    identity: String,
}

impl ObjectCache {
    /// Use `directory`, for a compiler whose code from LLVM construction on has
    /// `identity`: compilers that could emit one module differently must have
    /// different identities.
    #[must_use]
    pub fn new(directory: PathBuf, identity: &str) -> Self {
        Self {
            directory,
            identity: format!("{identity} {:?}", inkwell::support::get_llvm_version()),
        }
    }

    pub(super) fn entry(&self, module: &Module<'_>, facts: &Facts) -> Entry {
        let _phase = Phase::start("object key");
        let bitcode = module.write_bitcode_to_memory();
        let facts = format!("{facts:?}");
        let mut hash = Sha256::new();
        for part in [
            self.identity.as_bytes(),
            facts.as_bytes(),
            bitcode.as_slice(),
        ] {
            hash.update((part.len() as u64).to_le_bytes());
            hash.update(part);
        }
        let key = hash.finalize();
        let name = key
            .iter()
            .fold(String::new(), |hex, byte| hex + &format!("{byte:02x}"));
        Entry {
            path: self.directory.join(&name[..2]).join(&name[2..]),
            rechecked: key[31] < 8,
        }
    }
}

/// Where one module's objects are, or will be.
pub(super) struct Entry {
    path: PathBuf,
    /// One key in 32 is compiled every time, and compared with what the cache
    /// holds, so that a gap in the key cannot stay unnoticed.
    rechecked: bool,
}

impl Entry {
    /// Copy the objects kept here, the program's own to `object_path`.
    pub(super) fn load(
        &self,
        object_path: &Path,
    ) -> CodegenResult<Option<Option<Arc<NativeUnits>>>> {
        if self.rechecked || !self.path.is_dir() {
            return Ok(None);
        }
        copy(&self.path.join(PROGRAM), object_path)?;
        let count = self.units()?;
        if count == 0 {
            return Ok(Some(None));
        }
        let directory = tempfile::Builder::new().prefix("hew-units-").tempdir()?;
        let mut objects = Vec::new();
        for index in 0..count {
            let object = directory.path().join(unit(index));
            copy(&self.path.join(unit(index)), &object)?;
            objects.push(object);
        }
        Ok(Some(Some(Arc::new(NativeUnits {
            _directory: directory,
            objects,
        }))))
    }

    /// Keep the objects of a compile, or compare them with those kept before.
    pub(super) fn keep(
        &self,
        object_path: &Path,
        units: Option<&NativeUnits>,
    ) -> CodegenResult<()> {
        let units = units.map_or(&[][..], |units| &units.objects);
        if self.path.is_dir() {
            return self.compare(object_path, units);
        }
        let parent = self.path.parent().expect("an entry lies in the cache");
        std::fs::create_dir_all(parent).map_err(|error| CodegenError::unwritable(parent, error))?;
        // Others may read the cache, so an entry appears complete or not at all.
        let staging = tempfile::Builder::new().prefix("new-").tempdir_in(parent)?;
        copy(object_path, &staging.path().join(PROGRAM))?;
        for (index, object) in units.iter().enumerate() {
            copy(object, &staging.path().join(unit(index)))?;
        }
        match std::fs::rename(staging.path(), &self.path) {
            // Another compile of the same module was first.
            Err(_) if self.path.is_dir() => Ok(()),
            renamed => renamed.map_err(|error| CodegenError::unwritable(&self.path, error)),
        }
    }

    fn compare(&self, object_path: &Path, units: &[PathBuf]) -> CodegenResult<()> {
        let mut same = self.units()? == units.len();
        let kept = std::iter::once(self.path.join(PROGRAM))
            .chain((0..units.len()).map(|index| self.path.join(unit(index))));
        for (kept, new) in
            kept.zip(std::iter::once(object_path).chain(units.iter().map(PathBuf::as_path)))
        {
            same = same && std::fs::read(&kept)? == std::fs::read(new)?;
        }
        if same {
            return Ok(());
        }
        Err(CodegenError::FailClosed(format!(
            "this module compiles to other objects than those kept in `{}`, so the \
             cache's key misses something that decides them",
            self.path.display()
        )))
    }

    fn units(&self) -> CodegenResult<usize> {
        Ok(std::fs::read_dir(&self.path)?.count().saturating_sub(1))
    }
}

fn unit(index: usize) -> String {
    format!("unit-{index}.o")
}

fn copy(from: &Path, to: &Path) -> CodegenResult<()> {
    std::fs::copy(from, to)
        .map(|_| ())
        .map_err(|error| CodegenError::unwritable(to, error))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::llvm::OptLevel;
    use inkwell::context::Context;

    fn entry(directory: &Path, rechecked: bool) -> Entry {
        Entry {
            path: directory.join("ab").join("cdef"),
            rechecked,
        }
    }

    fn written(directory: &Path, name: &str, contents: &str) -> PathBuf {
        let path = directory.join(name);
        std::fs::write(&path, contents).unwrap();
        path
    }

    fn units(objects: Vec<PathBuf>) -> NativeUnits {
        NativeUnits {
            _directory: tempfile::tempdir().unwrap(),
            objects,
        }
    }

    #[test]
    fn a_kept_program_comes_back_with_its_units_in_order() {
        let directory = tempfile::tempdir().unwrap();
        let program = written(directory.path(), "main.o", "program");
        let parts = (0..12)
            .map(|index| written(directory.path(), &format!("{index}.o"), &index.to_string()))
            .collect();
        let entry = entry(directory.path(), false);
        let loaded = directory.path().join("loaded.o");
        assert!(entry.load(&loaded).unwrap().is_none());

        entry.keep(&program, Some(&units(parts))).unwrap();
        let back = entry.load(&loaded).unwrap().unwrap().unwrap();
        assert_eq!(std::fs::read(loaded).unwrap(), b"program");
        let contents: Vec<_> = back
            .objects
            .iter()
            .map(|object| std::fs::read_to_string(object).unwrap())
            .collect();
        let expected: Vec<_> = (0..12).map(|index| index.to_string()).collect();
        assert_eq!(contents, expected);
    }

    #[test]
    fn a_rechecked_entry_refuses_a_different_object() {
        let directory = tempfile::tempdir().unwrap();
        let first = written(directory.path(), "first.o", "one");
        let other = written(directory.path(), "other.o", "two");
        let entry = entry(directory.path(), true);
        entry.keep(&first, None).unwrap();
        assert!(entry
            .load(&directory.path().join("loaded.o"))
            .unwrap()
            .is_none());
        entry.keep(&first, None).unwrap();
        assert!(entry.keep(&other, None).is_err());
        assert!(entry.keep(&first, Some(&units(vec![other]))).is_err());
    }

    #[test]
    fn everything_that_decides_an_object_is_in_its_key() {
        let context = Context::create();
        let module = context.create_module("program");
        let facts = |opt_level, carriers| Facts {
            triple: "x86_64-unknown-linux-gnu".into(),
            opt_level,
            sanitizer: None,
            symtab: super::super::symtab::SymtabFacts::default(),
            carriers,
            divisible: false,
            hosted: false,
            reloadable: false,
        };
        let cache = ObjectCache::new("cache".into(), "one");
        let base = cache.entry(&module, &facts(OptLevel::O0, 1)).path;
        assert_eq!(cache.entry(&module, &facts(OptLevel::O0, 1)).path, base);
        assert_ne!(cache.entry(&module, &facts(OptLevel::O2, 1)).path, base);
        assert_ne!(cache.entry(&module, &facts(OptLevel::O0, 2)).path, base);
        let other = ObjectCache::new("cache".into(), "two");
        assert_ne!(other.entry(&module, &facts(OptLevel::O0, 1)).path, base);
        module.add_function("f", context.void_type().fn_type(&[], false), None);
        assert_ne!(cache.entry(&module, &facts(OptLevel::O0, 1)).path, base);
    }
}
