//! `hew tool compile --object-cache` reuses objects, and nothing else.

use crate::support;

use std::path::Path;
use std::process::Command;

fn compile(source: &Path, out: &Path, cache: &Path) {
    let output = Command::new(support::hew_binary())
        .args(["tool", "compile", "--opt-level", "0,2", "--emit-dir"])
        .arg(out)
        .arg("--object-cache")
        .arg(cache)
        .arg(source)
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
}

fn entries(cache: &Path) -> usize {
    std::fs::read_dir(cache)
        .unwrap()
        .map(|prefix| std::fs::read_dir(prefix.unwrap().path()).unwrap().count())
        .sum()
}

fn output(program: &Path) -> String {
    let output = Command::new(program).output().unwrap();
    assert!(output.status.success(), "{output:?}");
    String::from_utf8(output.stdout).unwrap()
}

#[test]
fn an_unchanged_program_reuses_its_objects_and_a_changed_one_does_not() {
    support::require_codegen();
    let dir = tempfile::tempdir().unwrap();
    let source = dir.path().join("greet.hew");
    let cache = dir.path().join("cache");
    std::fs::write(&source, "fn main() { println(\"one\"); }\n").unwrap();

    let first = dir.path().join("first");
    compile(&source, &first, &cache);
    assert_eq!(entries(&cache), 2, "one entry for each level");
    let second = dir.path().join("second");
    compile(&source, &second, &cache);
    assert_eq!(entries(&cache), 2);

    std::fs::write(&source, "fn main() { println(\"two\"); }\n").unwrap();
    let third = dir.path().join("third");
    compile(&source, &third, &cache);
    assert_eq!(entries(&cache), 4);

    for level in ["O0", "O2"] {
        let object = |out: &Path| std::fs::read(out.join(level).join("greet.o")).unwrap();
        assert!(object(&first) == object(&second), "{level}");
        let program = |out: &Path| {
            out.join(level)
                .join(format!("greet{}", std::env::consts::EXE_SUFFIX))
        };
        assert_eq!(output(&program(&second)), "one\n");
        assert_eq!(output(&program(&third)), "two\n");
    }
}
