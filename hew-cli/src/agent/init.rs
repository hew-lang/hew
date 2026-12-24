//! `hew agent init`: teach the agents that work on a project how to use Hew,
//! in the instructions file they already read.

use std::path::{Path, PathBuf};

use crate::failure::{Failure, Kind};

/// The instructions file most coding agents read.
pub const DEFAULT_FILE: &str = "AGENTS.md";

const START: &str = "<!-- hew agent init: start -->";
const END: &str = "<!-- hew agent init: end -->";

const BLOCK: &str = "\
## Hew

This project is written in Hew. Ask the compiler rather than guess:

- `hew agent` prints the whole command line, and `hew agent context` prints
  this project's packages, dependencies and files as JSON.
- `hew check --format json` type-checks. Look up a code it reports with
  `hew explain <CODE>`, and apply its machine-checked fixes with `hew fix`.
- `hew explain <NAME>` also covers keywords, lints and the standard library,
  such as `hew explain select` or `hew explain Vec.push`. Search it with
  `hew explain --search \"read file\"`.
- `hew query def|refs|hover|calls FILE:LINE:COLUMN` answers what an editor
  would. `hew query symbols` lists declarations and their positions.
- Before you finish, run `hew fmt`, `hew check` and `hew test`.
";

#[derive(Debug, clap::Args)]
pub struct InitArgs {
    /// Instructions file to write, relative to the project.
    #[arg(long, value_name = "FILE", default_value = DEFAULT_FILE)]
    pub file: PathBuf,
    /// Write nothing; exit 1 when the file is missing the section or has an
    /// old one.
    #[arg(long)]
    pub check: bool,
}

pub fn cmd_init(args: &InitArgs) -> Result<(), Failure> {
    let directory = std::env::current_dir().map_err(|error| {
        Failure::new(
            Kind::File,
            format!("cannot read the current directory: {error}"),
        )
    })?;
    let root = hew_pkg::workspace::find_root(&directory)
        .or_else(|| hew_pkg::project::find_package_root(&directory))
        .unwrap_or(directory);
    let path = root.join(&args.file);
    let cannot = |action: &str, error: std::io::Error| {
        Failure::new(
            Kind::File,
            format!("cannot {action} {}: {error}", path.display()),
        )
    };
    let current = match std::fs::read_to_string(&path) {
        Ok(text) => Some(text),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
        Err(error) => return Err(cannot("read", error)),
    };
    let updated = with_block(current.as_deref().unwrap_or_default()).ok_or_else(|| {
        Failure::new(
            Kind::Command,
            format!("{} has `{START}` without `{END}`", path.display()),
        )
        .help("restore the end marker, or delete the section and run `hew agent init` again")
    })?;
    if current.as_deref() == Some(updated.as_str()) {
        println!("{} is up to date", shown(&path));
        return Ok(());
    }
    if args.check {
        return Err(Failure::new(
            Kind::Command,
            format!("the Hew section of {} is missing or old", shown(&path)),
        )
        .help("run `hew agent init`"));
    }
    std::fs::write(&path, updated).map_err(|error| cannot("write", error))?;
    println!(
        "{} {}",
        if current.is_some() {
            "updated"
        } else {
            "created"
        },
        shown(&path)
    );
    Ok(())
}

/// `text` with the current section: in place of an older one, or at the end.
/// `None` when an older section has lost its end marker.
fn with_block(text: &str) -> Option<String> {
    let section = format!("{START}\n{BLOCK}{END}\n");
    let Some(start) = text.find(START) else {
        let before = text.trim_end();
        return Some(if before.is_empty() {
            section
        } else {
            format!("{before}\n\n{section}")
        });
    };
    let end = start + text[start..].find(END)? + END.len();
    let after = text[end..].strip_prefix('\n').unwrap_or(&text[end..]);
    Some(format!("{}{section}{after}", &text[..start]))
}

fn shown(path: &Path) -> String {
    crate::display_relative_to_cwd(path).display().to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_section_is_added_once_and_replaced_in_place() {
        let first = with_block("# Rules\n\nBe kind.\n").expect("section");
        assert!(first.starts_with("# Rules\n\nBe kind.\n\n<!-- hew"));
        assert_eq!(with_block(&first).as_deref(), Some(first.as_str()));

        let old = format!("before\n{START}\nold text\n{END}\nafter\n");
        let updated = with_block(&old).expect("section");
        assert!(updated.starts_with("before\n") && updated.ends_with("after\n"));
        assert!(!updated.contains("old text") && updated.contains(BLOCK));

        assert_eq!(with_block(&format!("{START}\nold")), None);
    }
}
