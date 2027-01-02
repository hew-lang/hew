//! Write `packages/hew/compiler` as a package that builds outside this
//! checkout, for `hew pkg publish`.
//!
//! In the checkout, its crate uses the compiler crates and the browser host by
//! path. Those crates embed files from all over the repository, so the
//! published crate takes them from the release's Git tag instead of a copy.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use toml::{Table, Value};

use crate::Result;

const PACKAGE: &str = "packages/hew/compiler";
const REPOSITORY: &str = "https://github.com/hew-lang/hew";
const HOST_FILES: [&str; 4] = ["index.js", "wasi.js", "stack.js", "worker.js"];
const USAGE: &str =
    "usage: xtask compiler-package --output DIR --runtime hew_runtime.wasm [--rev REV] [--repository URL]

writes the hew.compiler package to the new directory DIR. Its crate takes the
compiler from REV of the repository, or from this checkout without --rev.";

struct Options {
    output: PathBuf,
    runtime: PathBuf,
    rev: Option<String>,
    repository: String,
}

pub(crate) fn run(root: &Path, args: &[String]) -> Result<()> {
    let options = parse(args)?;
    let root = root
        .canonicalize()
        .map_err(|error| format!("{}: {error}", root.display()))?;
    let source = root.join(PACKAGE);
    let output = &options.output;
    if output.exists() {
        return Err(format!("{} already exists", output.display()));
    }

    let workspace = table(&root.join("Cargo.toml"))?;
    let version = lookup(&workspace, &["workspace", "package", "version"])?
        .as_str()
        .ok_or("workspace.package.version is not a string")?
        .to_owned();

    for name in tracked_files(&root)? {
        copy(&source.join(&name), &output.join(&name))?;
    }
    for name in HOST_FILES {
        copy(
            &root.join("web/hew-wasm-host/src").join(name),
            &output.join("web").join(name),
        )?;
    }
    copy(&options.runtime, &output.join("web/hew_runtime.wasm"))?;
    copy(
        &root.join("rust-toolchain.toml"),
        &output.join("rust-toolchain.toml"),
    )?;
    // Cargo keeps these versions and only moves the workspace's own crates to
    // their new source.
    copy(&root.join("Cargo.lock"), &output.join("Cargo.lock"))?;

    let location = |path: &Path| -> Result<Table> {
        let mut table = Table::new();
        if let Some(rev) = &options.rev {
            table.insert("git".into(), options.repository.clone().into());
            table.insert("rev".into(), rev.clone().into());
        } else {
            let path = path
                .canonicalize()
                .map_err(|error| format!("{}: {error}", path.display()))?;
            table.insert("path".into(), path.display().to_string().into());
        }
        Ok(table)
    };
    let cargo = standalone(&table(&source.join("Cargo.toml"))?, &workspace, |path| {
        location(&source.join(path))
    })?;
    write(&output.join("Cargo.toml"), &cargo)?;

    let mut hew = table(&source.join("hew.toml"))?;
    let package = hew
        .get_mut("package")
        .and_then(Value::as_table_mut)
        .ok_or("hew.toml has no [package]")?;
    // The program and the compiler inside it share the runtime's data layout.
    package.insert("hew".into(), format!("={version}").into());
    package.insert("version".into(), version.into());
    write(&output.join("hew.toml"), &hew)?;

    let status = Command::new("cargo")
        .args(["metadata", "--format-version", "1", "--quiet"])
        .current_dir(output)
        .stdout(std::process::Stdio::null())
        .status()
        .map_err(|error| format!("run cargo metadata: {error}"))?;
    if !status.success() {
        return Err("cargo cannot resolve the written crate".into());
    }
    println!("{}", output.display());
    Ok(())
}

fn parse(args: &[String]) -> Result<Options> {
    let (mut output, mut runtime, mut rev, mut repository) = (None, None, None, None);
    for pair in args.chunks(2) {
        let [flag, value] = pair else {
            return Err(USAGE.into());
        };
        let slot = match flag.as_str() {
            "--output" => &mut output,
            "--runtime" => &mut runtime,
            "--rev" => &mut rev,
            "--repository" => &mut repository,
            _ => return Err(format!("unknown option {flag}\n\n{USAGE}")),
        };
        *slot = Some(value.clone());
    }
    Ok(Options {
        output: output.ok_or(USAGE)?.into(),
        runtime: runtime.ok_or(USAGE)?.into(),
        rev,
        repository: repository.unwrap_or_else(|| REPOSITORY.into()),
    })
}

/// The crate manifest without its workspace: inherited values written out, and
/// each path dependency replaced by what `location` gives for it.
fn standalone(
    manifest: &Table,
    workspace: &Table,
    location: impl Fn(&str) -> Result<Table>,
) -> Result<Table> {
    let mut manifest = manifest.clone();
    manifest.remove("lints");
    if let Some(package) = manifest.get_mut("package").and_then(Value::as_table_mut) {
        for (key, value) in package.iter_mut().filter(|(_, value)| inherits(value)) {
            *value = lookup(workspace, &["workspace", "package", key])?.clone();
        }
    }
    let dependencies = manifest
        .get_mut("dependencies")
        .and_then(Value::as_table_mut)
        .ok_or("the crate has no dependencies")?;
    for (name, value) in dependencies.iter_mut() {
        if inherits(value) {
            *value = lookup(workspace, &["workspace", "dependencies", name])?.clone();
        }
        let path = value.get("path").and_then(Value::as_str).map(str::to_owned);
        if let (Some(path), Some(dependency)) = (path, value.as_table_mut()) {
            dependency.remove("path");
            dependency.extend(location(&path)?);
        }
    }
    // The size and speed of the compiler in the program come from these.
    let mut release = Table::new();
    for key in ["opt-level", "codegen-units"] {
        let value = lookup(workspace, &["profile", "release", key])?;
        release.insert(key.into(), value.clone());
    }
    manifest.insert(
        "profile".into(),
        Table::from_iter([("release".to_owned(), release.into())]).into(),
    );
    // Keeps Cargo from looking for a workspace around the package.
    manifest.insert("workspace".into(), Table::new().into());
    Ok(manifest)
}

fn inherits(value: &Value) -> bool {
    value.get("workspace").and_then(Value::as_bool) == Some(true)
}

fn lookup<'a>(table: &'a Table, path: &[&str]) -> Result<&'a Value> {
    let (first, rest) = path.split_first().expect("a path has a first key");
    let mut value = table.get(*first);
    for key in rest {
        value = value.and_then(|value| value.get(*key));
    }
    value.ok_or_else(|| format!("missing {} in Cargo.toml", path.join(".")))
}

/// Files of the package that Git tracks, without build output beside them.
fn tracked_files(root: &Path) -> Result<Vec<String>> {
    let output = Command::new("git")
        .args(["ls-files", "-z"])
        .current_dir(root.join(PACKAGE))
        .output()
        .map_err(|error| format!("run git ls-files: {error}"))?;
    let files: Vec<String> = String::from_utf8(output.stdout)
        .map_err(|error| error.to_string())?
        .split_terminator('\0')
        .map(str::to_owned)
        .collect();
    if !output.status.success() || files.is_empty() {
        return Err(format!("git lists no files in {PACKAGE}"));
    }
    Ok(files)
}

fn copy(from: &Path, to: &Path) -> Result<()> {
    let parent = to.parent().ok_or("a file needs a directory")?;
    fs::create_dir_all(parent).map_err(|error| format!("{}: {error}", parent.display()))?;
    fs::copy(from, to)
        .map(|_| ())
        .map_err(|error| format!("copy {} to {}: {error}", from.display(), to.display()))
}

fn table(path: &Path) -> Result<Table> {
    let text = fs::read_to_string(path).map_err(|error| format!("{}: {error}", path.display()))?;
    toml::from_str(&text).map_err(|error| format!("{}: {error}", path.display()))
}

fn write(path: &Path, table: &Table) -> Result<()> {
    let text = toml::to_string_pretty(table).map_err(|error| error.to_string())?;
    fs::write(path, text).map_err(|error| format!("{}: {error}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn standalone_manifest_needs_no_workspace() {
        let manifest = toml::from_str(
            "[package]\nname = \"a\"\nversion.workspace = true\n\
             [dependencies]\ncompiler = { path = \"../compiler\", features = [\"x\"] }\n\
             serde.workspace = true\nlibc = \"0.2\"\n[lints]\nworkspace = true\n",
        )
        .unwrap();
        let workspace = toml::from_str(
            "[workspace.package]\nversion = \"1.2.3\"\n\
             [workspace.dependencies]\nserde = { version = \"1\" }\n\
             [profile.release]\nopt-level = \"s\"\ncodegen-units = 1\nlto = true\n",
        )
        .unwrap();
        let written = standalone(&manifest, &workspace, |path| {
            assert_eq!(path, "../compiler");
            Ok(Table::from_iter([("rev".to_owned(), "v1.2.3".into())]))
        })
        .unwrap();
        let expected: Table = toml::from_str(
            "[package]\nname = \"a\"\nversion = \"1.2.3\"\n\
             [dependencies]\ncompiler = { rev = \"v1.2.3\", features = [\"x\"] }\n\
             serde = { version = \"1\" }\nlibc = \"0.2\"\n[workspace]\n\
             [profile.release]\nopt-level = \"s\"\ncodegen-units = 1\n",
        )
        .unwrap();
        assert_eq!(written, expected);
    }
}
