//! What each command does besides printing: the files it writes, the network
//! it uses, and whether it runs the project's code. clap cannot express this,
//! so it is stated here once, for `hew agent schema` and `hew agent mcp`.

use serde::Serialize;

/// What a command changes or contacts.
#[derive(Clone, Copy, Debug, Serialize)]
pub struct Effects {
    /// The files or records it writes; empty for a command that only reads.
    pub writes: &'static str,
    /// What it contacts; empty for a command that works offline.
    pub network: &'static str,
    /// Whether it runs the program, its tests or its generators.
    pub runs_code: bool,
    /// Whether it changes the registry, credentials or keys, or works until
    /// someone stops it. `hew agent mcp` leaves these commands out.
    pub needs_person: bool,
}

const READS: Effects = Effects {
    writes: "",
    network: "",
    runs_code: false,
    needs_person: false,
};

const fn writes(writes: &'static str) -> Effects {
    Effects { writes, ..READS }
}

const fn compiles(writes: &'static str, runs_code: bool) -> Effects {
    Effects {
        writes,
        network: MISSING,
        runs_code,
        needs_person: false,
    }
}

const fn asks_registry(writes: &'static str) -> Effects {
    Effects {
        writes,
        network: REGISTRY,
        ..READS
    }
}

const fn person(effects: Effects) -> Effects {
    Effects {
        needs_person: true,
        ..effects
    }
}

const MISSING: &str = "the registry, for dependencies that are not installed";
const REGISTRY: &str = "the registry";
const DEPENDENCIES: &str = "hew.lock and .hew/packages when a dependency is missing";
const GENERATED: &str = "generated sources that are out of date";
const MANIFEST: &str = "hew.toml, hew.lock and .hew/packages";

/// Every command that does something itself, by its path after `hew`.
const COMMANDS: &[(&str, Effects)] = &[
    ("add", asks_registry(MANIFEST)),
    ("agent", READS),
    ("agent context", READS),
    ("agent init", writes("AGENTS.md")),
    (
        "agent mcp",
        person(compiles("what the called tools write", true)),
    ),
    ("agent schema", READS),
    ("bench", compiles("baselines under .hew with --save", true)),
    (
        "build",
        compiles("the program, and build files under target", false),
    ),
    ("check", compiles(DEPENDENCIES, false)),
    (
        "clean",
        writes("deletes build output; with --deps, installed packages too"),
    ),
    ("completions", READS),
    ("debug", person(compiles("a debug build", true))),
    ("debug attach", person(READS)),
    ("debug symbolize", READS),
    ("doc", writes("the output directory")),
    (
        "doctor",
        Effects {
            network: "the registry, unless --offline",
            ..READS
        },
    ),
    ("env", READS),
    (
        "eval",
        Effects {
            runs_code: true,
            ..READS
        },
    ),
    ("explain", READS),
    (
        "fix",
        compiles("the selected sources, unless --dry-run", false),
    ),
    ("fmt", writes("the named files, unless --check or --stdin")),
    (
        "generate",
        compiles("generated sources, unless --check", true),
    ),
    ("init", writes("hew.toml, starter sources and .gitignore")),
    ("live", person(compiles("a temporary build", true))),
    ("lsp", person(READS)),
    ("machine diagram", writes(GENERATED)),
    ("machine list", writes(GENERATED)),
    (
        "new",
        writes("a new package directory and its Git repository"),
    ),
    ("node admit", person(writes("a node credential"))),
    (
        "node authority",
        person(writes("a private key, when it does not exist")),
    ),
    (
        "node identity",
        person(writes("a private key, when it does not exist")),
    ),
    ("observe", person(compiles("a build of the program", true))),
    (
        "pkg deprecate",
        person(asks_registry("the package's record in the registry")),
    ),
    ("pkg index list", READS),
    ("pkg index resolve", READS),
    ("pkg index sync", asks_registry("the local package index")),
    ("pkg info", asks_registry("")),
    ("pkg install", asks_registry("hew.lock and .hew/packages")),
    ("pkg key generate", person(writes("a signing key"))),
    ("pkg key info", asks_registry("")),
    ("pkg key list", asks_registry("")),
    (
        "pkg key register",
        person(asks_registry("the account's keys in the registry")),
    ),
    ("pkg key registry", asks_registry("")),
    ("pkg list", READS),
    (
        "pkg login",
        person(asks_registry("the stored registry login")),
    ),
    ("pkg logout", person(writes("the stored registry login"))),
    ("pkg namespace info", asks_registry("")),
    (
        "pkg namespace register",
        person(asks_registry("the account's namespaces in the registry")),
    ),
    (
        "pkg native build",
        compiles("the package's native archive", false),
    ),
    ("pkg outdated", asks_registry("")),
    (
        "pkg publish",
        person(asks_registry("a permanent package version in the registry")),
    ),
    ("pkg search", asks_registry("")),
    (
        "pkg yank",
        person(asks_registry("the package's record in the registry")),
    ),
    ("query calls", READS),
    ("query cow", compiles(DEPENDENCIES, false)),
    ("query def", READS),
    ("query hover", READS),
    ("query refs", READS),
    ("query symbols", READS),
    ("remove", asks_registry(MANIFEST)),
    ("run", compiles("a temporary build", true)),
    (
        "test",
        compiles("test builds, and coverage with --coverage", true),
    ),
    ("tree", READS),
    ("update", asks_registry(MANIFEST)),
    ("version", READS),
    ("wire check", READS),
    ("wire emit", READS),
];

/// The effects of the command at `path`, without the leading `hew`.
pub fn of(path: &[String]) -> Option<Effects> {
    let path = path.join(" ");
    COMMANDS
        .iter()
        .find(|(command, _)| *command == path)
        .map(|(_, effects)| *effects)
}

#[cfg(test)]
pub fn paths() -> impl Iterator<Item = &'static str> {
    COMMANDS.iter().map(|(path, _)| *path)
}
