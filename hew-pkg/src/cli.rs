//! Package-manager command surface: the everyday dependency commands at the
//! `hew` CLI's top level (`hew add`, `hew remove`, `hew update`, `hew tree`)
//! and the rest under `hew pkg` (`hew pkg install`, `hew pkg publish`, …).

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::io::Read as _;
use std::path::{Path, PathBuf};

use clap::Subcommand;
use serde_json::json;

use crate::failure::{Failure, Kind};
use crate::format::FormatArgs;
use crate::package_name::{
    invalid_message as invalid_package_name_message, is_valid as is_valid_package_name,
};
use crate::{
    checksum, client, config, credentials, failure, index, lockfile, manifest, package_fs, publish,
    registry, resolver, signing, tarball,
};

/// The everyday dependency commands, flattened into the `hew` CLI's top
/// level: `hew add`, `hew remove`, `hew update` and `hew tree`.
#[derive(Debug, Subcommand)]
pub enum DependencyCommand {
    /// Add a dependency to hew.toml
    Add(AddCommand),
    /// Show dependency tree
    Tree {
        #[command(flatten)]
        format: FormatArgs,
    },
    /// Move locked dependencies to the newest versions that hew.toml admits
    Update {
        /// Package to update (all if omitted)
        package: Option<String>,
        /// Allow packages without publisher or registry signatures
        #[arg(long)]
        allow_unsigned: bool,
    },
    /// Remove a dependency
    Remove {
        /// Package name
        package: String,
    },
}

/// `hew add` arguments.
// `version` here is the dependency requirement; suppress the auto `--version`
// flag that `propagate_version` on the `hew` CLI would add.
#[derive(Debug, clap::Args)]
#[command(disable_version_flag = true)]
pub struct AddCommand {
    /// Package name: a member of this workspace, or a package in the registry.
    /// Optional with --path
    #[arg(required_unless_present = "path")]
    pub package: Option<String>,
    /// Version requirement (default: `^` and the version found)
    #[arg(long, value_name = "REQ")]
    pub version: Option<String>,
    /// Use a named registry from config
    #[arg(long, short = 'r')]
    pub registry: Option<String>,
    /// Add the package in a local directory
    #[arg(long, value_name = "DIR", conflicts_with = "registry")]
    pub path: Option<PathBuf>,
    /// Print the manifest change without writing hew.toml
    #[arg(long)]
    pub dry_run: bool,
}

/// Everything else about packages and the registry, under `hew pkg`.
#[derive(Debug, Subcommand)]
pub enum PkgCommand {
    /// Install dependencies into .hew/packages/
    Install {
        /// Require an up-to-date lock file
        #[arg(long)]
        locked: bool,
        /// Use a named registry from config
        #[arg(long, short = 'r')]
        registry: Option<String>,
        /// Resolve exclusively from the local package cache
        #[arg(long, conflicts_with = "registry")]
        offline: bool,
        /// Allow installing packages without publisher or registry signatures
        #[arg(long)]
        allow_unsigned: bool,
    },
    /// Publish this package, or every workspace member, to the registry
    Publish {
        /// Use a named registry from config
        #[arg(long, short = 'r')]
        registry: Option<String>,
        /// Install into the local package registry only; never contacts a
        /// remote registry
        #[arg(long, conflicts_with = "registry")]
        local: bool,
        /// Build and validate the archive without uploading it
        #[arg(long)]
        dry_run: bool,
        /// Allow dependencies without publisher or registry signatures
        #[arg(long)]
        allow_unsigned: bool,
        /// Publish every member of the enclosing workspace, in dependency
        /// order
        #[arg(long)]
        workspace: bool,
        /// Attach a native archive bound to one selected source package
        #[arg(long = "native-archive", conflicts_with = "local")]
        native_archives: Vec<PathBuf>,
        /// Where upload credentials come from
        #[arg(long, value_enum, default_value_t = PublishAuth::Credentials, conflicts_with = "local")]
        auth: PublishAuth,
    },
    /// Build release-qualified native package archives
    Native {
        #[command(subcommand)]
        action: NativeAction,
    },
    /// List packages in the local registry
    List {
        #[command(flatten)]
        format: FormatArgs,
    },
    /// Search packages in the registry
    Search {
        /// Search query
        query: String,
        /// Filter by category
        #[arg(long)]
        category: Option<String>,
        /// Page number (1-based)
        #[arg(long, default_value = "1")]
        page: u32,
        /// Results per page
        #[arg(long, default_value = "20")]
        per_page: u32,
        /// Use a named registry from config
        #[arg(long, short = 'r')]
        registry: Option<String>,
        #[command(flatten)]
        format: FormatArgs,
    },
    /// Show package info
    Info {
        /// Package name
        package: String,
        /// Use a named registry from config
        #[arg(long, short = 'r')]
        registry: Option<String>,
        #[command(flatten)]
        format: FormatArgs,
    },
    /// Compare dependencies with the newest versions in the registry
    Outdated {
        #[command(flatten)]
        format: FormatArgs,
    },
    /// Log in to the registry via GitHub
    Login,
    /// Log out from the registry
    Logout,
    /// Manage signing keys
    Key {
        #[command(subcommand)]
        action: KeyAction,
    },
    /// Manage namespace ownership
    Namespace {
        #[command(subcommand)]
        action: NamespaceAction,
    },
    /// Yank a published version
    // The positional `version` is the version to yank; suppress the auto
    // `--version` flag that `propagate_version` on the `hew` CLI would add.
    #[command(disable_version_flag = true)]
    Yank {
        /// Version to yank
        version: String,
        /// Reason for yanking
        #[arg(long)]
        reason: Option<String>,
        /// Undo a previous yank
        #[arg(long)]
        undo: bool,
    },
    /// Deprecate a package
    Deprecate {
        /// Package to deprecate (defaults to current project)
        package: Option<String>,
        /// Deprecation message
        #[arg(long)]
        message: Option<String>,
        /// Suggested replacement package
        #[arg(long)]
        successor: Option<String>,
        /// Undo deprecation
        #[arg(long)]
        undo: bool,
    },
    /// Manage local package index
    Index {
        #[command(subcommand)]
        action: IndexAction,
    },
}

/// `hew pkg publish --auth`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, clap::ValueEnum)]
pub enum PublishAuth {
    /// The token from `hew pkg login` and the key from `hew pkg key generate`.
    Credentials,
    /// Trusted publishing: exchange the workflow's OIDC token for a grant
    /// bound to a key that exists only in this process.
    GithubActions,
}

fn init_follow_up_hint(template: manifest::ManifestTemplate, project_dir: &Path) -> String {
    let commands = match template {
        manifest::ManifestTemplate::Lib => "`hew test`",
        manifest::ManifestTemplate::Bin | manifest::ManifestTemplate::Actor => {
            "`hew run`, then `hew test`"
        }
    };
    if project_dir == Path::new(".") {
        return format!("Next: {commands}");
    }
    let directory = project_dir.display().to_string();
    let directory = if directory.contains(' ') {
        format!("\"{directory}\"")
    } else {
        directory
    };
    format!("Next: `cd {directory}`, then {commands}")
}

#[derive(Debug, Subcommand)]
pub enum IndexAction {
    /// Sync the local package index from the registry
    Sync,
    /// Resolve a package version from the local index
    // `--version` here is the requirement to resolve; suppress the auto
    // `--version` flag that `propagate_version` on the `hew` CLI would add.
    #[command(disable_version_flag = true)]
    Resolve {
        /// Package name
        package: String,
        /// Version requirement
        #[arg(long, default_value = "*")]
        version: String,
    },
    /// List all versions of a package in the local index
    List {
        /// Package name
        package: String,
    },
}

#[derive(Debug, Subcommand)]
pub enum KeyAction {
    /// Generate a new Ed25519 signing keypair
    Generate,
    /// Register the existing local signing key with the registry
    Register {
        /// Use a named registry from config
        #[arg(long, short = 'r')]
        registry: Option<String>,
    },
    /// List registered signing keys
    List,
    /// Look up a signing key by fingerprint
    Info {
        /// Key fingerprint (e.g. SHA256:...)
        fingerprint: String,
    },
    /// Show the registry's public signing key
    Registry,
}

#[derive(Debug, Subcommand)]
pub enum NamespaceAction {
    /// Register a custom namespace prefix
    Register {
        /// Namespace prefix to claim
        prefix: String,
    },
    /// Show info about a namespace
    Info {
        /// Namespace prefix to look up
        prefix: String,
    },
}

#[derive(Debug, Subcommand)]
pub enum NativeAction {
    /// Build the package's Rust static library for publication
    Build {
        /// Native target triple (defaults to the compiler host)
        #[arg(long)]
        target: Option<String>,
        /// Destination .tar.zst archive
        #[arg(long)]
        output: PathBuf,
    },
}

/// Execute `hew add`, `hew remove`, `hew update` or `hew tree`.
/// `native_target` is the canonical target selected by the compiler driver.
pub fn dispatch_dependency(cmd: &DependencyCommand, native_target: &str) {
    let cfg = load_config_or_exit();
    let registry = registry::Registry::with_root(config::registry_path(&cfg));
    match cmd {
        DependencyCommand::Add(command) => cmd_add(command),
        DependencyCommand::Tree { format } => cmd_tree(&registry, *format),
        DependencyCommand::Update {
            package,
            allow_unsigned,
        } => {
            cmd_update(
                package.as_deref(),
                &registry,
                &cfg,
                native_target,
                *allow_unsigned,
            );
        }
        DependencyCommand::Remove { package } => cmd_remove(package),
    }
}

/// Execute a `hew pkg` subcommand.
/// `native_target` is the canonical target selected by the compiler driver.
#[expect(clippy::too_many_lines, reason = "one arm for each package command")]
pub fn dispatch(
    cmd: &PkgCommand,
    native_target: &str,
    check_generation: impl Fn(&Path) -> Result<(), String>,
) {
    let cfg = load_config_or_exit();
    let registry = registry::Registry::with_root(config::registry_path(&cfg));

    match cmd {
        PkgCommand::Native { action } => {
            if let Err(error) = cmd_native(action, native_target, &check_generation) {
                failure::exit(Kind::Command, error);
            }
        }
        PkgCommand::Install {
            locked,
            registry: reg,
            offline,
            allow_unsigned,
        } => cmd_install(
            *locked,
            *offline,
            *allow_unsigned,
            &registry,
            reg.as_deref(),
            &cfg,
            native_target,
        ),
        PkgCommand::Publish {
            registry: reg,
            local,
            dry_run,
            allow_unsigned,
            workspace,
            native_archives,
            auth,
        } => cmd_publish(
            &registry,
            reg.as_deref(),
            &PublishFlags {
                local: *local,
                dry_run: *dry_run,
                allow_unsigned: *allow_unsigned,
                workspace: *workspace,
                native_archives: native_archives.clone(),
                auth: *auth,
            },
            &check_generation,
        ),
        PkgCommand::List { format } => cmd_list(&registry, *format),
        PkgCommand::Search {
            query,
            category,
            page,
            per_page,
            registry: reg,
            format,
        } => cmd_search(
            &SearchRequest {
                query,
                category: category.as_deref(),
                page: *page,
                per_page: *per_page,
            },
            &registry,
            reg.as_deref(),
            *format,
        ),
        PkgCommand::Info {
            package,
            registry: reg,
            format,
        } => cmd_info(package, &registry, reg.as_deref(), *format),
        PkgCommand::Outdated { format } => cmd_outdated(*format),
        PkgCommand::Login => cmd_login(),
        PkgCommand::Logout => cmd_logout(),
        PkgCommand::Key { action } => match action {
            KeyAction::Generate => cmd_key_generate(),
            KeyAction::Register { registry: reg } => cmd_key_register(reg.as_deref()),
            KeyAction::List => cmd_key_list(),
            KeyAction::Info { fingerprint } => cmd_key_info(fingerprint),
            KeyAction::Registry => cmd_registry_key(),
        },
        PkgCommand::Namespace { action } => match action {
            NamespaceAction::Register { prefix } => cmd_namespace_register(prefix),
            NamespaceAction::Info { prefix } => cmd_namespace_info(prefix),
        },
        PkgCommand::Yank {
            version,
            reason,
            undo,
        } => cmd_yank(version, reason.as_deref(), *undo),
        PkgCommand::Deprecate {
            package,
            message,
            successor,
            undo,
        } => cmd_deprecate(
            package.as_deref(),
            message.as_deref(),
            successor.as_deref(),
            *undo,
        ),
        PkgCommand::Index { action } => match action {
            IndexAction::Sync => cmd_index_sync(),
            IndexAction::Resolve { package, version } => {
                cmd_index_resolve(package, version);
            }
            IndexAction::List { package } => cmd_index_list(package),
        },
    }
}

fn cmd_native(
    action: &NativeAction,
    target: &str,
    check_generation: &impl Fn(&Path) -> Result<(), String>,
) -> Result<(), String> {
    let root = std::env::current_dir().map_err(|error| error.to_string())?;
    match action {
        NativeAction::Build { output, .. } => {
            check_generation(&root)?;
            crate::native_prebuilt::NativeIdentity::current(target).route()?;
            let archive = crate::native_prebuilt::build(&root, target)?;
            if let Some(parent) = output.parent().filter(|path| !path.as_os_str().is_empty()) {
                std::fs::create_dir_all(parent).map_err(|error| error.to_string())?;
            }
            crate::atomic_fs::write_atomic(output, &archive.data, 0o644)
                .map_err(|error| error.to_string())?;
            println!("Native archive: {}", output.display());
            println!("Checksum: {}", archive.checksum);
        }
    }
    Ok(())
}

/// Validate the manifest of the package rooted at `root`, resolving every
/// declared dependency against the configured registry. Returns the list of
/// problems found; an empty list means the manifest is valid.
///
/// This is the manifest half of `hew check` in package mode — the CLI runs it
/// before type-checking the package's entry point.
///
/// # Errors
///
/// Returns a rendered message when the manifest cannot be read or parsed.
pub fn manifest_issues(root: &Path) -> Result<Vec<String>, String> {
    let cfg = load_config_or_exit();
    let registry = registry::Registry::with_root(config::registry_path(&cfg));
    let manifest_path = root.join(crate::project::MANIFEST_FILE);
    let m = manifest::parse_manifest(&manifest_path)
        .map_err(|e| format!("cannot load {}: {e}", manifest_path.display()))?;
    let sources = workspace_sources(resolver::RegistrySources::default_source(), root)?;
    Ok(collect_manifest_issues(&m, root, &registry, &sources))
}

/// Scaffold a manifest-first Hew project in `dir`, creating the directory if
/// needed: the back end of `hew init` and `hew new`.
/// The package name is the directory's name in lower case, with hyphens and
/// spaces as underscores.
///
/// Never destructive: errors if `hew.toml` already exists, skips any scaffold
/// source file that already exists, and merges (never replaces) `.gitignore`.
pub fn run_init(dir: &Path, template: manifest::ManifestTemplate) {
    let cfg = load_config_or_exit();
    cmd_init(dir, template, &cfg);
}

/// Look up a named registry in config, exiting with the standard
/// unknown-registry diagnostic if `name` is not configured.
///
/// Shared by [`make_client`] and the publish token-resolution path so a
/// typo'd `--registry NAME` always gets this precise message rather than
/// being misreported by whatever check happens to run first.
fn resolve_named_registry_or_exit(name: &str) -> config::RemoteRegistry {
    let cfg = load_config_or_exit();
    config::get_named_registry(&cfg, name).unwrap_or_else(|| {
        Failure::new(Kind::Usage, format!("unknown registry '{name}'"))
            .help(format!(
                "configure it in ~/.hew/config.toml under [registries.{name}]"
            ))
            .exit();
    })
}

/// Build a [`RegistryClient`] for the given named registry (or default).
fn make_client(registry_name: Option<&str>) -> client::RegistryClient {
    match registry_name {
        Some(name) => {
            let remote = resolve_named_registry_or_exit(name);
            let mut c = client::RegistryClient::with_url(remote.api);
            if let Some(mode) = remote.wire_names {
                c = c.with_wire_names(mode);
            }
            if let Some(fallback) = remote.fallback_api {
                c = if let Some(mode) = remote.fallback_wire_names {
                    c.with_fallback_wire_names(fallback, mode)
                } else {
                    c.with_fallback(fallback)
                };
            }
            let cred_path = credentials::credentials_path();
            if let Ok(token) = credentials::get_named_token(&cred_path, name) {
                c = c.with_token(token);
            }
            c
        }

        None => client::RegistryClient::new(),
    }
}

fn registry_sources_or_exit(
    cfg: &config::PkgConfig,
    registry_name: Option<&str>,
) -> resolver::RegistrySources {
    let (default_registry, default_selector) = match registry_name {
        Some(name) => {
            let remote = config::get_named_registry(cfg, name).unwrap_or_else(|| {
                Failure::new(Kind::Usage, format!("unknown registry '{name}'"))
                    .help(format!(
                        "configure it in ~/.hew/config.toml under [registries.{name}]"
                    ))
                    .exit();
            });
            (
                config::registry_identity(&remote.api),
                Some(name.to_string()),
            )
        }
        None => (config::default_registry_identity(), None),
    };
    resolver::RegistrySources::new(
        default_registry,
        default_selector,
        config::named_registry_identities(cfg),
    )
}

/// Let `sources` resolve the members of the workspace enclosing the package
/// at `package_root`, if there is one, from their directories.
///
/// # Errors
///
/// Returns the rendered workspace error when that workspace cannot be loaded.
fn workspace_sources(
    sources: resolver::RegistrySources,
    package_root: &Path,
) -> Result<resolver::RegistrySources, String> {
    Ok(
        match crate::workspace::find_enclosing(package_root).map_err(|e| e.to_string())? {
            Some(workspace) => sources.with_workspace(&workspace),
            None => sources,
        },
    )
}

/// Let `sources` keep what the `hew.lock` in `root` holds, except `updated`:
/// a change to `hew.toml` moves only the packages it is about.
fn keep_locked(
    sources: resolver::RegistrySources,
    root: &Path,
    updated: Option<&str>,
) -> resolver::RegistrySources {
    match lockfile::read_lockfile(&root.join(crate::project::LOCK_FILE)) {
        Ok(lock) => sources.keeping(&lock, updated),
        Err(_) => sources,
    }
}

/// Resolve the API token required for an authenticated registry call.
///
/// Injecting `cred_path` keeps this unit-testable without `$HOME` mutation.
///
/// # Errors
///
/// Returns [`credentials::CredentialError::NotLoggedIn`] when no token is
/// stored for the target registry (default or named), or
/// [`credentials::CredentialError::Parse`]/[`credentials::CredentialError::Io`]
/// when the credentials file exists but cannot be read.
fn resolve_registry_token(
    cred_path: &Path,
    registry_name: Option<&str>,
) -> Result<String, credentials::CredentialError> {
    match registry_name {
        Some(name) => credentials::get_named_token(cred_path, name),
        None => credentials::get_token(cred_path),
    }
}

fn not_logged_in() -> ! {
    Failure::new(Kind::NotLoggedIn, "not logged in to the registry")
        .help("run `hew pkg login` first")
        .exit()
}

/// The package enclosing the current directory.
#[must_use]
pub fn package_root_or_exit() -> PathBuf {
    let cwd = std::env::current_dir().unwrap_or_else(|error| {
        failure::exit(
            Kind::File,
            format!("cannot read the current directory: {error}"),
        )
    });
    crate::project::find_package_root(&cwd).unwrap_or_else(|| {
        Failure::new(
            Kind::NoManifest,
            format!("no hew.toml in {} or any parent directory", cwd.display()),
        )
        .help("run `hew init` to create a package here, or pass `-C DIR` to work in another")
        .exit()
    })
}

/// The package around the current directory, or every member at a workspace
/// root.
fn package_roots_or_exit() -> Vec<PathBuf> {
    let root = package_root_or_exit();
    if crate::workspace::find_root(&root).as_ref() != Some(&root) {
        return vec![root];
    }
    let workspace =
        crate::workspace::load(&root).unwrap_or_else(|error| failure::exit(Kind::Manifest, error));
    workspace.members.into_iter().map(|m| m.dir).collect()
}

fn manifest_or_exit(path: &Path) -> manifest::HewManifest {
    manifest::parse_manifest(path).unwrap_or_else(|error| {
        failure::exit(Kind::Manifest, format!("{}: {error}", path.display()))
    })
}

fn load_config_or_exit() -> config::PkgConfig {
    config::load_config().unwrap_or_else(|error| {
        failure::exit(Kind::File, error);
    })
}

fn cmd_init(dir: &Path, template: manifest::ManifestTemplate, cfg: &config::PkgConfig) {
    let name = init_package_name_or_exit(dir);
    if let Err(error) = std::fs::create_dir_all(dir) {
        failure::exit(
            Kind::File,
            format!("cannot create directory '{}': {error}", dir.display()),
        );
    }
    let manifest_path = dir.join("hew.toml");
    if manifest_path.exists() {
        failure::exit(Kind::Command, "hew.toml already exists");
    }
    let project = template.manifest(&name, cfg.defaults.as_ref());
    match manifest::save_manifest(&manifest_path, &project) {
        Ok(()) => {
            let mut created = write_template_sources(dir, &name, template);

            write_init_gitignore(dir);
            created.push(".gitignore".to_string());

            match manifest::parse_manifest(&manifest_path) {
                Ok(m) => println!("Created hew.toml: {}", m.summary()),
                Err(e) => {
                    eprintln!("hew init: warning: created manifest may be invalid: {e}");
                    println!("Created hew.toml for project `{name}`");
                }
            }
            println!("Scaffolded {}", created.join(", "));
            match crate::workspace::join(dir, &name) {
                Ok(Some(root)) => println!("Joined the workspace in {}", root.display()),
                Ok(None) => {}
                Err(error) => {
                    eprintln!(
                        "warning: {name} is not a member of the workspace around it: {error}"
                    );
                }
            }
            println!("{}", init_follow_up_hint(template, dir));
        }
        Err(e) => {
            failure::exit(Kind::Command, e);
        }
    }
}

/// The package name `hew init` gives the project in `dir`, which need not
/// exist yet. Exits when no import could spell it.
fn init_package_name_or_exit(dir: &Path) -> String {
    let resolved = dir.canonicalize().unwrap_or_else(|_| dir.to_path_buf());
    let name = resolved
        .file_name()
        .and_then(std::ffi::OsStr::to_str)
        .unwrap_or("myproject")
        .to_lowercase()
        .replace(['-', ' '], "_");
    if let Err(error) = crate::package_name::check_importable(&name) {
        Failure::new(Kind::Command, error)
            .help("the package takes its directory's name; choose another directory name")
            .exit()
    }
    name
}

/// Write the template's source file and a test that calls it, returning the
/// names of the files created. A source file already there is left alone and
/// gets no test, since the template's test would not match it.
fn write_template_sources(
    dir: &Path,
    name: &str,
    template: manifest::ManifestTemplate,
) -> Vec<String> {
    let source = template.scaffold_source(name);
    if dir.join(&source).exists() {
        return Vec::new();
    }
    let (content, test) = match template {
        manifest::ManifestTemplate::Lib => (LIB_SOURCE.to_string(), LIB_TEST),
        manifest::ManifestTemplate::Actor => (ACTOR_SOURCE.to_string(), ACTOR_TEST),
        manifest::ManifestTemplate::Bin => (BIN_SOURCE.replace("PACKAGE", name), BIN_TEST),
    };
    let test_source = source.replace(".hew", "_test.hew");
    let mut created = Vec::new();
    for (filename, content) in [(source, content.as_str()), (test_source, test)] {
        let path = dir.join(&filename);
        if path.exists() {
            continue;
        }
        match std::fs::write(&path, content) {
            Ok(()) => created.push(filename),
            Err(error) => eprintln!("warning: could not create {filename}: {error}"),
        }
    }
    created
}

const BIN_SOURCE: &str = r#"pub fn greeting(name: string) -> string {
    f"Hello from {name}!"
}

fn main() {
    println(greeting("PACKAGE"));
}
"#;

const BIN_TEST: &str = r#"#[test]
fn greeting_names_the_program() {
    assert(greeting("a test") == "Hello from a test!");
}
"#;

const LIB_SOURCE: &str = "/// Add two numbers.
pub fn add(a: i64, b: i64) -> i64 {
    a + b
}
";

const LIB_TEST: &str = "#[test]
fn add_returns_the_sum() {
    assert(add(2, 3) == 5);
}
";

const ACTOR_SOURCE: &str = r#"pub actor Counter {
    var count: i64 = 0;

    receive fn increment() -> i64 {
        count += 1;
        count
    }
}

fn main() {
    let counter = spawn Counter;
    for _ in 0..3 {
        println(counter.increment().expect("counter is running"));
    }
}
"#;

const ACTOR_TEST: &str = r#"#[test]
fn increment_returns_the_new_count() {
    let counter = spawn Counter;
    assert(counter.increment().expect("counter is running") == 1);
    assert(counter.increment().expect("counter is running") == 2);
}
"#;

/// Write a `.gitignore` with `target/` and `.hew/` entries.
fn write_init_gitignore(dir: &Path) {
    ensure_gitignore_entry(dir, ".hew/");
    ensure_gitignore_entry(dir, "target/");
}

/// Append `entry` to `.gitignore` if not already present.
///
/// Never destructive: a `.gitignore` that exists but cannot be read as UTF-8
/// (or fails to read for any reason other than being absent) is left
/// untouched rather than overwritten. Only a genuinely missing file is
/// created from scratch.
fn ensure_gitignore_entry(dir: &Path, entry: &str) {
    let path = dir.join(".gitignore");
    match std::fs::read_to_string(&path) {
        Ok(contents) => {
            if contents.lines().any(|l| l.trim() == entry) {
                return;
            }
            let updated = if contents.ends_with('\n') {
                format!("{contents}{entry}\n")
            } else if contents.is_empty() {
                format!("{entry}\n")
            } else {
                format!("{contents}\n{entry}\n")
            };
            let _ = std::fs::write(&path, updated);
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            let _ = std::fs::write(&path, format!("{entry}\n"));
        }
        Err(e) => {
            eprintln!(
                "warning: could not update {}: {e} (leaving the file unchanged)",
                path.display()
            );
        }
    }
}

/// `path`, which the user gave from the current directory, as seen from the
/// package at `root` above it.
fn from_package_root(root: &Path, path: &Path) -> PathBuf {
    let below = std::env::current_dir()
        .ok()
        .and_then(|cwd| cwd.strip_prefix(root).map(Path::to_path_buf).ok())
        .unwrap_or_default();
    if path.is_absolute() || below.as_os_str().is_empty() {
        return path.to_path_buf();
    }
    relative_from(&below, path)
}

/// `path` relative to the directory that `below` is relative to, without a
/// `..` that only leaves `below` again.
fn relative_from(below: &Path, path: &Path) -> PathBuf {
    use std::path::Component;
    let mut joined = below.to_path_buf();
    let mut rest = path.components().peekable();
    // Past the first name, `..` may leave a symbolic link's target.
    while let Some(component) =
        rest.next_if(|c| matches!(c, Component::CurDir | Component::ParentDir))
    {
        if component == Component::ParentDir && !joined.pop() {
            joined.push(component);
            break;
        }
    }
    joined.extend(rest);
    if joined.as_os_str().is_empty() {
        joined.push(".");
    }
    joined
}

fn cmd_add(command: &AddCommand) {
    let root = package_root_or_exit();
    let manifest_path = root.join(crate::project::MANIFEST_FILE);
    let package = manifest_or_exit(&manifest_path).package.name;
    let addition = match &command.path {
        Some(path) => local_addition(command, &root, path),
        None => named_addition(command, &root),
    }
    .unwrap_or_else(|error| error.exit());
    if addition.name == package {
        failure::exit(Kind::Usage, format!("`{package}` cannot depend on itself"));
    }
    if command.dry_run {
        println!("Would add {addition} to hew.toml");
        return;
    }
    match manifest::set_dependency(&manifest_path, &addition.name, &addition.spec) {
        Ok(()) => println!("Added {addition} to hew.toml"),
        Err(error) => failure::exit(Kind::Manifest, error),
    }
}

/// A dependency that `hew add` writes to `hew.toml`.
struct Addition {
    name: String,
    spec: manifest::DepSpec,
    /// The directory of a workspace member that the requirement finds.
    member: Option<String>,
}

impl fmt::Display for Addition {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match (&self.spec, &self.member) {
            (
                manifest::DepSpec::Table(manifest::DepTable {
                    path: Some(path), ..
                }),
                _,
            ) => write!(f, "{} from {path}", self.name),
            (spec, Some(member)) => {
                write!(f, "{}@{} from workspace member {member}", self.name, spec)
            }
            (spec, None) => write!(f, "{}@{}", self.name, spec),
        }
    }
}

/// The package at `path`, which the command line names relative to the
/// current directory. It contacts no registry: the package's own `hew.toml`
/// says what it is called.
fn local_addition(command: &AddCommand, root: &Path, path: &Path) -> Result<Addition, Failure> {
    let path = from_package_root(root, path);
    let directory = root.join(&path);
    let manifest_path = directory.join(crate::project::MANIFEST_FILE);
    let package = match manifest::parse_manifest(&manifest_path) {
        Ok(dependency) => dependency.package,
        Err(manifest::ManifestError::WorkspaceRoot) => {
            let members = crate::workspace::load(&directory)
                .map_err(|error| Failure::new(Kind::Manifest, error))?
                .members;
            let failure = Failure::new(
                Kind::Usage,
                format!(
                    "`{}` is a workspace, not a package",
                    hew_compile::portable_path(&path)
                ),
            );
            return Err(members.iter().fold(failure, |failure, member| {
                let member_path = resolver::workspace_lock_path(&directory, &member.dir);
                failure.help(format!(
                    "`hew add --path {}` adds {}",
                    hew_compile::portable_path(&path.join(member_path)),
                    member.name()
                ))
            }));
        }
        Err(error) => {
            return Err(Failure::new(
                Kind::Manifest,
                format!(
                    "cannot load the package at `{}`: {error}",
                    hew_compile::portable_path(&path)
                ),
            ))
        }
    };
    if let Some(name) = command
        .package
        .as_deref()
        .filter(|name| *name != package.name)
    {
        return Err(Failure::new(
            Kind::Manifest,
            format!(
                "the package at `{}` is called `{}`, not `{name}`",
                hew_compile::portable_path(&path),
                package.name
            ),
        ));
    }
    if let Some(requirement) = &command.version {
        if !requirement_admits(requirement, &package.version)? {
            return Err(Failure::new(
                Kind::Manifest,
                format!(
                    "the package at `{}` is version {}, which `{requirement}` does not admit",
                    hew_compile::portable_path(&path),
                    package.version
                ),
            ));
        }
    }
    Ok(Addition {
        name: package.name,
        spec: manifest::DepSpec::Table(manifest::DepTable {
            version: command.version.clone().unwrap_or_else(|| "*".to_owned()),
            optional: None,
            features: None,
            default_features: None,
            registry: None,
            path: Some(hew_compile::portable_path(&path)),
        }),
        member: None,
    })
}

/// The package that the command line names: a member of the workspace around
/// `root`, or else one from the registry.
fn named_addition(command: &AddCommand, root: &Path) -> Result<Addition, Failure> {
    let name = command
        .package
        .as_deref()
        .expect("clap requires a package or a path");
    if !is_valid_package_name(name) {
        return Err(Failure::new(
            Kind::Usage,
            invalid_package_name_message(name),
        ));
    }
    if let Some(requirement) = &command.version {
        resolver::VersionReq::parse(requirement)
            .map_err(|error| Failure::new(Kind::Usage, error))?;
    }
    if command.registry.is_none() {
        let workspace = crate::workspace::find_enclosing(root)
            .map_err(|error| Failure::new(Kind::Manifest, error))?;
        if let Some((workspace, member)) = workspace
            .as_ref()
            .and_then(|workspace| Some((workspace, workspace.member(name)?)))
        {
            let requirement = command
                .version
                .clone()
                .unwrap_or_else(|| format!("^{}", member.version()));
            if !requirement_admits(&requirement, member.version())? {
                return Err(Failure::new(
                    Kind::Manifest,
                    format!(
                        "the workspace member {name} is version {}, which `{requirement}` does \
                         not admit",
                        member.version()
                    ),
                ));
            }
            return Ok(Addition {
                name: name.to_owned(),
                spec: manifest::DepSpec::Version(requirement),
                member: Some(resolver::workspace_lock_path(&workspace.root, &member.dir)),
            });
        }
    }

    // Refuse an unknown package, or an unreachable registry, before touching
    // hew.toml: nothing could ever resolve the dependency.
    let local = "for a package on this computer, use `hew add --path DIR`";
    let entries = make_client(command.registry.as_deref())
        .get_package(name)
        .map_err(|error| Failure::new(Kind::from(&error), error).help(local))?;
    if entries.is_empty() {
        return Err(Failure::new(
            Kind::PackageNotFound,
            format!("package `{name}` not found in registry"),
        )
        .help(local));
    }
    let wanted = command.version.as_deref().unwrap_or("*");
    let newest = resolver::resolve_version_from_entries(&entries, wanted)
        .map_err(|error| Failure::new(Kind::PackageNotFound, error))?
        .ok_or_else(|| {
            let versions: Vec<_> = entries
                .iter()
                .filter(|entry| !entry.yanked.is_yanked())
                .map(|entry| entry.vers.as_str())
                .collect();
            Failure::new(
                Kind::PackageNotFound,
                format!("no published version of `{name}` matches `{wanted}`"),
            )
            .help(if versions.is_empty() {
                "every published version was yanked".to_owned()
            } else {
                format!("published versions: {}", versions.join(", "))
            })
        })?;
    let requirement = command
        .version
        .clone()
        .unwrap_or_else(|| format!("^{}", newest.version));
    let spec = match &command.registry {
        Some(registry) => manifest::DepSpec::Table(manifest::DepTable {
            version: requirement,
            optional: None,
            features: None,
            default_features: None,
            registry: Some(registry.clone()),
            path: None,
        }),
        None => manifest::DepSpec::Version(requirement),
    };
    Ok(Addition {
        name: name.to_owned(),
        spec,
        member: None,
    })
}

/// Whether the requirement from the command line admits a package's version.
fn requirement_admits(requirement: &str, version: &str) -> Result<bool, Failure> {
    let requirement = resolver::VersionReq::parse(requirement)
        .map_err(|error| Failure::new(Kind::Usage, error))?;
    Ok(semver::Version::parse(version).is_ok_and(|version| requirement.matches(&version)))
}

fn cmd_install(
    locked: bool,
    offline: bool,
    allow_unsigned: bool,
    registry: &registry::Registry,
    registry_name: Option<&str>,
    cfg: &config::PkgConfig,
    native_target: &str,
) {
    let mode = InstallMode {
        lock: if locked {
            LockUse::Exact
        } else {
            LockUse::Resolve
        },
        offline,
        allow_unsigned,
        write_lock: true,
        progress: Progress::Stdout,
    };
    for root in package_roots_or_exit() {
        let m = manifest_or_exit(&root.join(crate::project::MANIFEST_FILE));
        let sources = workspace_sources(registry_sources_or_exit(cfg, registry_name), &root)
            .unwrap_or_else(|error| failure::exit(Kind::Manifest, error));
        let sources = keep_locked(sources, &root, None);
        install_dependencies(&root, &m, registry, &sources, mode, Some(native_target))
            .unwrap_or_else(|error| error.exit());
    }
}

/// What an install does with `hew.lock`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LockUse {
    /// Resolve the manifest and rewrite the lock if that changes it.
    Resolve,
    /// Follow an up-to-date lock, adding only the pin of a native prebuilt
    /// for a target it has none for yet.
    Follow,
    /// Follow an up-to-date lock and leave it as it is.
    Exact,
}

/// How [`install_dependencies`] resolves and what it writes.
#[derive(Debug, Clone, Copy)]
pub(crate) struct InstallMode {
    pub lock: LockUse,
    /// Resolve exclusively from the local package cache.
    pub offline: bool,
    /// Permit installing packages that lack publisher or registry signatures.
    pub allow_unsigned: bool,
    /// Write `hew.lock` and add `.hew/` to `.gitignore`. Publish installs
    /// only into `.hew/packages`, so the packed tree stays as authored.
    pub write_lock: bool,
    /// Where the installed packages are listed.
    pub progress: Progress,
}

/// Where an install lists what it did: stdout for `hew pkg install`, whose
/// answer that is, and stderr for a build that installed on the way.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Progress {
    Stdout,
    Stderr,
}

impl Progress {
    fn line(self, text: &str) {
        match self {
            Self::Stdout => println!("{text}"),
            Self::Stderr => eprintln!("{text}"),
        }
    }
}

/// How a build may obtain the dependencies it is missing.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, clap::Args)]
pub struct DependencyPolicy {
    /// Require hew.lock to be up to date, and install exactly what it pins.
    #[arg(long)]
    pub locked: bool,
    /// Install missing dependencies from the local package cache only.
    #[arg(long)]
    pub offline: bool,
}

/// Install the dependencies that the package at `root` declares and does not
/// have yet, as `hew pkg install` run there would. A package whose
/// `.hew/packages` already matches its `hew.lock` costs a few file reads.
///
/// # Errors
///
/// Returns the rendered reason when the manifest or lock cannot be used, or a
/// dependency cannot be obtained under `policy`.
pub fn ensure_installed(
    root: &Path,
    policy: DependencyPolicy,
    native_target: &str,
) -> Result<(), Failure> {
    let manifest_path = root.join(crate::project::MANIFEST_FILE);
    let m = manifest::parse_manifest(&manifest_path).map_err(|error| {
        Failure::new(
            Kind::Manifest,
            format!("cannot load {}: {error}", manifest_path.display()),
        )
    })?;
    if m.dependencies.is_empty() {
        return Ok(());
    }
    let cfg = config::load_config().map_err(|error| Failure::new(Kind::File, error))?;
    let sources = configured_sources(&cfg, root)?;
    let registry = registry::Registry::with_root(config::registry_path(&cfg));
    // `--locked` also holds every installed registry package to the checksum
    // that `hew.lock` records, so it builds only what the lock pins.
    let integrity = if policy.locked {
        Integrity::Checksum
    } else {
        Integrity::Provenance
    };
    if installed_state(root, &m, &registry, &sources, integrity) == InstalledState::Complete {
        return Ok(());
    }
    // Packages placed by hand, without a lock, are the author's to manage.
    if !policy.locked && packages_placed_by_hand(root) && unlocked_packages_satisfy(root, &m) {
        return Ok(());
    }

    if policy.locked {
        // Refuse before leaving anything behind.
        current_lock(root, &m, &sources)?;
    }
    let cannot = |action: &str, path: &Path, error: &std::io::Error| {
        Failure::new(
            Kind::File,
            format!("cannot {action} {}: {error}", path.display()),
        )
    };
    // Builds of one package may run side by side; the first installs and the
    // rest find its work done.
    let state = root.join(".hew");
    std::fs::create_dir_all(&state).map_err(|error| cannot("create", &state, &error))?;
    ensure_gitignore_entry(root, ".hew/");
    let lock_path = state.join("install.lock");
    let guard = std::fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(&lock_path)
        .map_err(|error| cannot("open", &lock_path, &error))?;
    guard
        .lock()
        .map_err(|error| cannot("lock", &lock_path, &error))?;
    let lock = match installed_state(root, &m, &registry, &sources, integrity) {
        InstalledState::Complete => return Ok(()),
        _ if policy.locked => LockUse::Exact,
        InstalledState::Missing => LockUse::Follow,
        InstalledState::Unlocked => LockUse::Resolve,
    };
    install_dependencies(
        root,
        &m,
        &registry,
        &keep_locked(sources, root, None),
        InstallMode {
            lock,
            offline: policy.offline,
            allow_unsigned: false,
            write_lock: true,
            progress: Progress::Stderr,
        },
        Some(native_target),
    )
    .map(drop)
}

/// The state of the dependencies of the package at `root`, or `None` for a
/// workspace root, which has none of its own.
///
/// # Errors
///
/// Returns a [`Failure`] when a manifest or the configuration cannot be read.
pub fn package_state(root: &Path) -> Result<Option<InstalledState>, Failure> {
    let path = root.join(crate::project::MANIFEST_FILE);
    let text = std::fs::read_to_string(&path).map_err(|error| Failure::new(Kind::File, error))?;
    let is_workspace = toml::from_str::<toml::Table>(&text)
        .is_ok_and(|table| crate::workspace::declares_workspace(&table));
    if is_workspace {
        return crate::workspace::load(root)
            .map(|_| None)
            .map_err(|error| Failure::new(Kind::Manifest, error));
    }
    let m = manifest::parse_manifest(&path).map_err(|error| Failure::new(Kind::Manifest, error))?;
    if m.dependencies.is_empty() {
        return Ok(Some(InstalledState::Complete));
    }
    let cfg = config::load_config().map_err(|error| Failure::new(Kind::File, error))?;
    let sources = configured_sources(&cfg, root)?;
    let registry = registry::Registry::with_root(config::registry_path(&cfg));
    Ok(Some(installed_state(
        root,
        &m,
        &registry,
        &sources,
        Integrity::Provenance,
    )))
}

/// Ask the default registry one small question.
///
/// # Errors
///
/// Returns why it did not answer.
pub fn registry_reachable() -> Result<String, String> {
    let endpoint = config::discover_registry().api;
    make_client(None)
        .search("hew", None, 1, 1)
        .map(|_| endpoint.clone())
        .map_err(|error| format!("{endpoint}: {error}"))
}

fn configured_sources(
    cfg: &config::PkgConfig,
    root: &Path,
) -> Result<resolver::RegistrySources, Failure> {
    let sources = resolver::RegistrySources::new(
        config::default_registry_identity(),
        None,
        config::named_registry_identities(cfg),
    );
    Ok(workspace_sources(sources, root)?)
}

/// What a package's `.hew/packages` holds, compared with its lock.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InstalledState {
    /// Every package that `hew.lock` pins, at its pinned version.
    Complete,
    /// `hew.lock` matches the manifest, but not all of it is installed.
    Missing,
    /// `hew.lock` is absent or does not match the manifest.
    Unlocked,
}

fn installed_state(
    root: &Path,
    m: &manifest::HewManifest,
    registry: &registry::Registry,
    sources: &resolver::RegistrySources,
    integrity: Integrity,
) -> InstalledState {
    let Some(lock) = lockfile::read_lockfile(&root.join(crate::project::LOCK_FILE))
        .ok()
        .filter(|lock| lockfile::validate_lockfile(lock).is_ok())
        .filter(|lock| {
            !lockfile::is_lock_stale_for_registries(
                lock,
                m,
                sources.default_registry(),
                sources.named(),
                &sources.workspace_lock_paths(root),
            )
        })
    else {
        return InstalledState::Unlocked;
    };
    // Registry packages are judged by the copies this project builds, not by
    // the package cache, which may be gone; `hew pkg install` needs that.
    let Some(installed) = installed_registry_packages(root, &lock, integrity) else {
        return InstalledState::Missing;
    };
    // A path package changes without the manifest here changing: a new
    // version, path or requirement anywhere below the root needs a new lock.
    match resolve_locked_graph(root, m, &lock, registry, sources, &installed) {
        Ok(_) => {}
        // An installed copy that no longer holds what was published is
        // installed again from the lock.
        Err(LockedGraphError::Package(_)) => return InstalledState::Missing,
        Err(LockedGraphError::Graph(_)) => return InstalledState::Unlocked,
    }
    let packages = project_packages_path(root);
    let complete = lock.packages.iter().all(|entry| {
        crate::paths::package_link(&packages, &entry.name)
            .ok()
            .filter(|link| links_to_locked_path(root, link, entry))
            .and_then(|link| manifest::parse_manifest(&link.join("hew.toml")).ok())
            .is_some_and(|installed| {
                installed.package.name == entry.name && installed.package.version == entry.version
            })
    });
    if complete {
        InstalledState::Complete
    } else {
        InstalledState::Missing
    }
}

/// The installed copy of each registry package that `lock` pins, by its
/// identity, or `None` when one is absent, lacks a signature by its
/// registry's known key or, under [`Integrity::Checksum`], differs from the checksum the
/// lock records.
fn installed_registry_packages(
    root: &Path,
    lock: &lockfile::LockFile,
    integrity: Integrity,
) -> Option<BTreeMap<(String, String, String), PathBuf>> {
    let packages = project_packages_path(root);
    lock.packages
        .iter()
        .filter(|entry| matches!(entry.source.as_str(), "registry" | "local"))
        .map(|entry| {
            let path = crate::paths::package_link(&packages, &entry.name)
                .ok()
                .filter(|path| path.join("hew.toml").is_file())?;
            if integrity == Integrity::Checksum
                && checksum::compute_dir_checksum(&path).ok() != entry.checksum
            {
                return None;
            }
            let trusted = config::known_registry_keys(entry.registry.as_deref()?);
            if registry::is_unproved(&path, trusted.as_deref()) {
                return None;
            }
            let identity = (
                entry.registry.clone()?,
                entry.name.clone(),
                entry.version.clone(),
            );
            Some((identity, path))
        })
        .collect()
}

/// How closely a build checks the registry packages it builds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Integrity {
    /// The origin each installed copy records, and that it still holds the
    /// tree published under it.
    Provenance,
    /// Its provenance and the checksum `hew.lock` records for it, as
    /// `--locked` requires.
    Checksum,
}

/// Whether the installed `link` still leads to the directory that `entry`
/// locks. A copied project keeps links into the project it was copied from.
fn links_to_locked_path(root: &Path, link: &Path, entry: &lockfile::LockedPackage) -> bool {
    let Some(path) = entry.path.as_deref() else {
        return true;
    };
    // A package that could not be linked is a copy, current while it holds
    // what its source does.
    if std::fs::read_link(link).is_err() {
        let checksum = |dir: &Path| checksum::compute_dir_checksum(dir).ok();
        return checksum(link).is_some_and(|copy| checksum(&root.join(path)) == Some(copy));
    }
    match (link.canonicalize(), root.join(path).canonicalize()) {
        (Ok(linked), Ok(locked)) => linked == locked,
        _ => false,
    }
}

/// Written before the first package, so that packages left by a publish or an
/// interrupted install are not taken for ones that somebody placed by hand.
pub const INSTALLED_MARKER: &str = ".hew/installed";

/// Whether the packages of the package at `root` were put there by hand:
/// Hew never installed there, and there is no lock to install from again.
#[must_use]
pub fn packages_placed_by_hand(root: &Path) -> bool {
    !root.join(crate::project::LOCK_FILE).exists() && !root.join(INSTALLED_MARKER).exists()
}

/// Remove an installed entry, or anything else, without following links:
/// removing `.hew/packages` leaves the sources of its linked path
/// dependencies alone.
pub use crate::atomic_fs::remove_entry;

/// Whether `packages` holds `name` at a version that `requirement` admits.
fn installed_package_admits(packages: &Path, name: &str, requirement: &str) -> bool {
    crate::paths::package_link(packages, name)
        .ok()
        .and_then(|link| manifest::parse_manifest(&link.join("hew.toml")).ok())
        .is_some_and(|installed| {
            installed.package.name == name
                && resolver::VersionReq::parse(requirement).is_ok_and(|requirement| {
                    semver::Version::parse(&installed.package.version)
                        .is_ok_and(|version| requirement.matches(&version))
                })
        })
}

/// Whether `.hew/packages` holds a version that admits every requirement of
/// the package `m` and of everything it depends on.
fn unlocked_packages_satisfy(root: &Path, m: &manifest::HewManifest) -> bool {
    let packages = project_packages_path(root);
    let requirements = |m: &manifest::HewManifest| -> Vec<(String, String)> {
        m.dependencies
            .iter()
            .map(|(name, spec)| (name.clone(), spec.version_req().to_string()))
            .collect()
    };
    let mut pending = requirements(m);
    let mut visited = BTreeSet::new();
    while let Some((name, requirement)) = pending.pop() {
        let installed = crate::paths::package_link(&packages, &name)
            .ok()
            .and_then(|link| manifest::parse_manifest(&link.join("hew.toml")).ok());
        let Some(installed) = installed else {
            return false;
        };
        let admitted = resolver::VersionReq::parse(&requirement).is_ok_and(|requirement| {
            semver::Version::parse(&installed.package.version)
                .is_ok_and(|version| requirement.matches(&version))
        });
        if installed.package.name != name || !admitted {
            return false;
        }
        if visited.insert(name) {
            pending.extend(requirements(&installed));
        }
    }
    true
}

/// Fetch the registry packages that `lockfile` pins and the cache lacks, each
/// at its pinned version. The caller verifies every checksum afterwards.
fn fetch_locked_packages(
    lockfile: &lockfile::LockFile,
    registry: &registry::Registry,
    sources: &resolver::RegistrySources,
    allow_unsigned: bool,
) -> Result<(), Failure> {
    let mut online = OnlinePackages::new(registry, sources, allow_unsigned);
    for entry in lockfile.packages.iter().filter(|e| e.source == "registry") {
        let Some(registry_id) = entry.registry.as_deref() else {
            continue;
        };
        let cached = registry
            .pin_package_dir_for_if_present(registry_id, &entry.name, &entry.version)
            .map_err(|error| {
                format!(
                    "cannot resolve locked package {}@{} generation: {error}",
                    entry.name, entry.version
                )
            })?;
        let trusted = config::known_registry_keys(registry_id);
        if cached.is_some_and(|pin| !registry::is_unproved(pin.path(), trusted.as_deref())) {
            continue;
        }
        let registry_selector = if registry_id == sources.default_registry() {
            sources.default_selector().map(ToString::to_string)
        } else {
            let selector = sources
                .named()
                .iter()
                .find(|(_, identity)| identity.as_str() == registry_id)
                .map(|(name, _)| name.clone());
            // A registry that is not configured here has no client to ask;
            // verification names the missing package.
            if selector.is_none() {
                continue;
            }
            selector
        };
        online.published(registry_id, registry_selector.as_deref(), &entry.name)?;
        online.fetch(registry_id, &entry.name, &entry.version)?;
    }
    Ok(())
}

/// Name the cause when the package cache cannot supply a locked package that
/// replaces a changed copy in `.hew/packages`: that copy is why the install
/// ran. Any other `error` is returned as it is.
fn unreplaceable_copy(
    root: &Path,
    lock: &lockfile::LockFile,
    registry: &registry::Registry,
    error: Failure,
) -> Failure {
    let packages = project_packages_path(root);
    let changed = lock
        .packages
        .iter()
        .filter(|entry| matches!(entry.source.as_str(), "registry" | "local"))
        .find(|entry| {
            let cached = entry.registry.as_deref().is_some_and(|registry_id| {
                registry
                    .pin_package_dir_for_if_present(registry_id, &entry.name, &entry.version)
                    .is_ok_and(|pin| pin.is_some())
            });
            !cached
                && crate::paths::package_link(&packages, &entry.name)
                    .ok()
                    .filter(|copy| copy.join("hew.toml").is_file())
                    .is_some_and(|copy| {
                        checksum::compute_dir_checksum(&copy).ok() != entry.checksum
                    })
        });
    match changed {
        Some(entry) => Failure::new(
            error.kind,
            format!(
                "the copy of {}@{} in .hew/packages differs from hew.lock, and the package \
                 cache cannot replace it; run `hew pkg install` online\n  {}",
                entry.name, entry.version, error.message
            ),
        ),
        None => error,
    }
}

/// The `hew.lock` of the package `m` at `root`, which `--locked` requires to
/// match the manifest.
fn current_lock(
    root: &Path,
    m: &manifest::HewManifest,
    sources: &resolver::RegistrySources,
) -> Result<lockfile::LockFile, Failure> {
    let lock =
        lockfile::read_lockfile(&root.join(crate::project::LOCK_FILE)).map_err(
            |error| match error {
                lockfile::LockError::Missing => {
                    "--locked requires a hew.lock file, but none was found".to_string()
                }
                error => error.to_string(),
            },
        )?;
    lockfile::validate_lockfile(&lock).map_err(|error| error.to_string())?;
    if lockfile::is_lock_stale_for_registries(
        &lock,
        m,
        sources.default_registry(),
        sources.named(),
        &sources.workspace_lock_paths(root),
    ) {
        return Err(format!(
            "{}\nRun `hew pkg install` to update it.",
            lockfile::LockError::Stale
        )
        .into());
    }
    Ok(lock)
}

/// Resolve the dependencies of the package `m` rooted at `root` and
/// materialize them in its `.hew/packages`. Workspace members in `sources`
/// link from their directories; registry packages are fetched and verified.
/// With a `native_target`, registry packages with a `[native]` Rust crate
/// also select their signed prebuilt for that target and pin it in
/// `hew.lock`; publish passes `None` because it never links native code.
/// Path dependencies are linked: a symbolic link on Unix and a directory
/// junction on Windows, so a package's installed root and its source
/// canonicalize to one directory. Windows copies one a junction cannot
/// reach, on a network share or a volume without reparse points. Returns
/// each canonical installed root of a path dependency, link or copy, mapped
/// to its resolved local source.
///
/// # Errors
///
/// Returns the rendered diagnostic of the first step that fails.
#[expect(
    clippy::too_many_lines,
    reason = "install has many sequential steps that are clearest in one function"
)]
pub(crate) fn install_dependencies(
    root: &Path,
    m: &manifest::HewManifest,
    registry: &registry::Registry,
    registry_sources: &resolver::RegistrySources,
    mode: InstallMode,
    native_target: Option<&str>,
) -> Result<BTreeMap<PathBuf, PathBuf>, Failure> {
    manifest::check_compiler_range(&m.package)?;
    let follows_lock = mode.lock != LockUse::Resolve;
    let lock_path = root.join(crate::project::LOCK_FILE);
    // Native pins carry forward only where this install selects prebuilts.
    let previous_lockfile = native_target
        .and_then(|_| lockfile::read_lockfile(&lock_path).ok())
        .filter(|lockfile| lockfile::validate_lockfile(lockfile).is_ok());

    let (locked_lockfile, pinned_locked_registry) = if follows_lock {
        let lf = current_lock(root, m, registry_sources)?;
        let unreplaceable = |error: Failure| unreplaceable_copy(root, &lf, registry, error);
        if !mode.offline {
            fetch_locked_packages(&lf, registry, registry_sources, mode.allow_unsigned)
                .map_err(unreplaceable)?;
        }
        let pinned = verify_locked_registry_packages(&lf, registry)
            .map_err(|error| unreplaceable(error.into()))?;
        (Some(lf), pinned)
    } else {
        (None, BTreeMap::new())
    };

    if m.dependencies.is_empty() && locked_lockfile.is_none() {
        let lf = lockfile::LockFile {
            packages: Vec::new(),
        };
        if mode.write_lock {
            if let Err(e) = lockfile::write_lockfile(&lock_path, &lf) {
                eprintln!("hew pkg install: cannot write hew.lock: {e}");
            }
            mode.progress.line("Nothing to install.");
        }
        return Ok(BTreeMap::new());
    }

    if mode.offline {
        eprintln!(
            "Offline mode: using cached packages from {}; the registry will not be contacted.",
            registry.root().display()
        );
    }
    // Locked resolution uses only the immutable paths verified above. Online
    // resolution admits only versions confirmed by this registry session;
    // offline resolution explicitly admits the local cache.
    let offline_registry = if mode.offline && locked_lockfile.is_none() {
        pin_offline_registry_packages(registry, registry_sources)?
    } else {
        BTreeMap::new()
    };
    let offline_paths = pinned_registry_paths(&offline_registry);
    let mut online = OnlinePackages::new(registry, registry_sources, mode.allow_unsigned);
    let resolved = if let Some(lockfile) = &locked_lockfile {
        resolve_locked_graph(
            root,
            m,
            lockfile,
            registry,
            registry_sources,
            &pinned_registry_paths(&pinned_locked_registry),
        )
        .map_err(String::from)?
    } else {
        let resolved = if mode.offline {
            resolver::resolve_all_pinned_with_sources(
                m,
                root,
                registry,
                registry_sources,
                &offline_paths,
            )
        } else {
            resolver::resolve_from(m, root, registry_sources, &mut online)
        };
        let mut resolved = resolved.map_err(|error| match error {
            resolver::ResolveError::Registry(failure) => *failure,
            resolver::ResolveError::UnresolvableDeps { failures } if mode.offline => {
                unresolved_message("offline cache could not resolve:", &failures, registry).into()
            }
            resolver::ResolveError::UnresolvableDeps { failures } => {
                online.no_matching_version(&failures).into()
            }
            error => error.to_string().into(),
        })?;
        mark_local_publications(&mut resolved, |identity| {
            offline_registry
                .get(identity)
                .or_else(|| online.fetched.get(identity))
                .map(VerifiedRegistryPackage::path)
        })?;
        resolved
    };
    let local_packages = project_packages_path(root);
    std::fs::create_dir_all(&local_packages)
        .map_err(|e| format!("cannot create .hew/packages/: {e}"))?;
    std::fs::write(root.join(INSTALLED_MARKER), "")
        .map_err(|e| format!("cannot write {INSTALLED_MARKER}: {e}"))?;
    if mode.write_lock {
        ensure_gitignore_entry(root, ".hew/");
    }

    let mut local_sources = BTreeMap::new();

    let mut lock_packages: Vec<lockfile::LockedPackage> = Vec::new();

    for (name, package) in &resolved {
        if !is_valid_package_name(name) {
            return Err(invalid_package_name_message(name).into());
        }
        let version = &package.version;
        let (target, source, locked_path, locked_registry, pkg_checksum) = match &package.source {
            resolver::PackageSource::Registry {
                registry: registry_id,
            }
            | resolver::PackageSource::Local {
                registry: registry_id,
            } => {
                let source_kind = if matches!(package.source, resolver::PackageSource::Local { .. })
                {
                    "local"
                } else {
                    "registry"
                };
                if locked_lockfile.is_some() {
                    let pinned = pinned_locked_registry
                        .get(&(registry_id.clone(), name.clone(), version.clone()))
                        .expect("locked registry resolution must retain its verified path");
                    (
                        pinned.path().to_path_buf(),
                        source_kind,
                        None,
                        Some(registry_id.clone()),
                        Some(pinned.checksum.clone()),
                    )
                } else if mode.offline {
                    let pinned = offline_registry
                        .get(&(registry_id.clone(), name.clone(), version.clone()))
                        .expect("offline registry resolution must retain its pinned path");
                    (
                        pinned.path().to_path_buf(),
                        source_kind,
                        None,
                        Some(registry_id.clone()),
                        Some(pinned.checksum.clone()),
                    )
                } else {
                    let pinned = online
                        .fetched
                        .get(&(registry_id.clone(), name.clone(), version.clone()))
                        .expect("online registry resolution must retain its verified path");
                    (
                        pinned.path().to_path_buf(),
                        source_kind,
                        None,
                        Some(registry_id.clone()),
                        Some(pinned.checksum.clone()),
                    )
                }
            }
            resolver::PackageSource::Path(path) => (
                path.clone(),
                "path",
                Some(
                    package
                        .direct_path
                        .clone()
                        .unwrap_or_else(|| resolver::workspace_lock_path(root, path)),
                ),
                None,
                None,
            ),
        };

        let mut native = previous_lockfile
            .as_ref()
            .and_then(|lockfile| {
                lockfile.packages.iter().find(|entry| {
                    entry.name == *name
                        && entry.version == *version
                        && entry.registry == locked_registry
                        && entry.checksum == pkg_checksum
                        && entry.source == source
                })
            })
            .map(|entry| entry.native.clone())
            .unwrap_or_default();
        if let Some(native_target) = native_target.filter(|_| source == "registry" && !mode.offline)
        {
            let manifest = manifest::parse_manifest(&target.join("hew.toml"))
                .map_err(|error| error.to_string())?;
            if manifest
                .native
                .as_ref()
                .and_then(manifest::NativeLib::rust_crate)
                .is_some()
            {
                let artifact = crate::native_prebuilt::install(&target, &manifest, native_target)?;
                let identity = crate::native_prebuilt::NativeIdentity::current(native_target);
                let selected = artifact
                    .as_ref()
                    .map(crate::native_prebuilt::PrebuiltArtifact::lock_pin);
                let previous = native.iter().find(|pin| pin.identity == identity);
                let addition = previous.is_none() && mode.lock == LockUse::Follow;
                if follows_lock && previous != selected.as_ref() && !addition {
                    return Err(
                        "native artifact does not match hew.lock; run `hew pkg install` to update it"
                            .to_string()
                            .into(),
                    );
                }
                native.retain(|pin| pin.identity != identity);
                native.extend(selected);
                native.sort_by_key(|pin| pin.identity.route().expect("validated native identity"));
            }
        }

        lock_packages.push(lockfile::LockedPackage {
            name: name.clone(),
            requirement: package.direct_requirement.clone(),
            version: version.clone(),
            checksum: pkg_checksum.clone(),
            signature: None,
            native,
            source: source.to_string(),
            registry: locked_registry,
            path: locked_path,
        });

        let link = crate::paths::package_link(&local_packages, name)?;
        if let Some(outer) = crate::paths::linked_package_above(&local_packages, &link) {
            let current = resolved
                .get(&outer)
                .is_some_and(|other| matches!(other.source, resolver::PackageSource::Path(_)));
            if !current {
                // The link of a path dependency the project no longer has.
                let stale = crate::paths::package_link(&local_packages, &outer)?;
                crate::atomic_fs::remove_entry(&stale)
                    .map_err(|e| format!("cannot remove {}: {e}", stale.display()))?;
            }
        }
        if let Some(outer) = crate::paths::linked_package_above(&local_packages, &link) {
            return Err(format!(
                "cannot install {name} inside {outer}: {outer} is a path dependency, \
                 so {name} would be written into its source"
            )
            .into());
        }
        if let Some(parent) = link.parent() {
            std::fs::create_dir_all(parent)
                .map_err(|e| format!("cannot create {}: {e}", parent.display()))?;
        }
        let materialization = match &package.source {
            resolver::PackageSource::Registry { .. } | resolver::PackageSource::Local { .. } => {
                replace_registry_package_copy_verified(
                    &link,
                    &target,
                    pkg_checksum
                        .as_deref()
                        .expect("verified registry package has a checksum"),
                )
            }
            resolver::PackageSource::Path(_) => {
                replace_local_package_materialization(&link, &target)
            }
        };
        let materialization = materialization
            .map_err(|e| format!("cannot materialize project package for {name}: {e}"))?;
        if let resolver::PackageSource::Path(source) = &package.source {
            let installed = link.canonicalize().map_err(|error| error.to_string())?;
            local_sources.insert(installed, source.clone());
        }
        mode.progress
            .line(&format!("  {} {name}@{version}", materialization.verb()));
    }

    if let Some(mut lock) = locked_lockfile {
        if mode.lock == LockUse::Follow && add_native_pins(&mut lock, &lock_packages) {
            lockfile::write_lockfile(&lock_path, &lock).map_err(|error| {
                Failure::new(Kind::File, format!("cannot write hew.lock: {error}"))
            })?;
        }
        mode.progress.line("Used locked dependency graph");
    } else if mode.write_lock {
        // Skip the write when the resolved graph didn't change, so an
        // up-to-date `hew pkg install` does not rewrite hew.lock. Compare
        // structurally (both sides sorted by name, as `write_lockfile`
        // orders them) so formatting alone never forces a write.
        let mut lf = lockfile::LockFile {
            packages: lock_packages,
        };
        lf.packages.sort_by(|a, b| a.name.cmp(&b.name));
        let unchanged = lockfile::read_lockfile(&lock_path).is_ok_and(|mut existing| {
            existing.packages.sort_by(|a, b| a.name.cmp(&b.name));
            existing == lf
        });
        if unchanged {
            mode.progress.line("hew.lock is already up to date");
        } else if let Err(e) = lockfile::write_lockfile(&lock_path, &lf) {
            return Err(format!("cannot write hew.lock: {e}").into());
        } else {
            mode.progress.line("Wrote hew.lock");
        }
    }
    Ok(local_sources)
}

/// Copy the native pins of `installed` into `lock` and say whether that
/// changed it.
fn add_native_pins(lock: &mut lockfile::LockFile, installed: &[lockfile::LockedPackage]) -> bool {
    let mut changed = false;
    for entry in &mut lock.packages {
        let Some(package) = installed.iter().find(|package| package.name == entry.name) else {
            continue;
        };
        if entry.native != package.native {
            entry.native.clone_from(&package.native);
            changed = true;
        }
    }
    changed
}

#[derive(Debug)]
struct VerifiedRegistryPackage {
    pinned: crate::atomic_fs::PinnedDir,
    checksum: String,
}

impl VerifiedRegistryPackage {
    fn path(&self) -> &Path {
        self.pinned.path()
    }
}

fn pinned_registry_paths(
    packages: &BTreeMap<(String, String, String), VerifiedRegistryPackage>,
) -> BTreeMap<(String, String, String), PathBuf> {
    packages
        .iter()
        .map(|(identity, package)| (identity.clone(), package.path().to_path_buf()))
        .collect()
}

fn pin_offline_registry_packages(
    registry: &registry::Registry,
    sources: &resolver::RegistrySources,
) -> Result<BTreeMap<(String, String, String), VerifiedRegistryPackage>, String> {
    let mut identities = sources.named().values().cloned().collect::<BTreeSet<_>>();
    identities.insert(sources.default_registry().to_string());
    let mut pinned = BTreeMap::new();

    for registry_id in identities {
        let packages = registry
            .try_list_packages_for(&registry_id)
            .map_err(|error| {
                format!("cannot enumerate offline cache for registry `{registry_id}`: {error}")
            })?;
        for package in packages {
            let identity = (
                registry_id.clone(),
                package.name.clone(),
                package.version.clone(),
            );
            if pinned.contains_key(&identity) {
                continue;
            }

            let package_pin = if package.pin.is_generation()
                && package.path.starts_with(registry.source_root(&registry_id))
            {
                package.pin
            } else {
                let slot = registry.package_slot_for(&registry_id, &package.name, &package.version);
                let staged = crate::atomic_fs::StagedDir::new(&slot).map_err(|error| {
                    format!(
                        "cannot stage cache publication for {}@{}: {error}",
                        package.name, package.version
                    )
                })?;
                copy_dir(package.pin.path(), staged.path()).map_err(|error| {
                    format!(
                        "cannot copy cached package {}@{}: {error}",
                        package.name, package.version
                    )
                })?;
                let staged_checksum =
                    checksum::compute_dir_checksum(staged.path()).map_err(|error| {
                        format!(
                            "cannot verify cache copy for {}@{}: {error}",
                            package.name, package.version
                        )
                    })?;
                let published = staged.publish_pinned(&slot).map_err(|error| {
                    format!(
                        "cannot publish migrated cache for {}@{}: {error}",
                        package.name, package.version
                    )
                })?;
                let published_checksum =
                    checksum::compute_dir_checksum(published.path()).map_err(|error| {
                        format!(
                            "cannot verify migrated cache for {}@{}: {error}",
                            package.name, package.version
                        )
                    })?;
                if published_checksum != staged_checksum {
                    return Err(format!(
                        "migrated cache changed before pinning for {}@{}",
                        package.name, package.version
                    ));
                }
                published
            };
            let checksum = checksum::compute_dir_checksum(package_pin.path()).map_err(|error| {
                format!(
                    "cannot verify offline cache for {}@{}: {error}",
                    package.name, package.version
                )
            })?;
            pinned.insert(
                identity,
                VerifiedRegistryPackage {
                    pinned: package_pin,
                    checksum,
                },
            );
        }
    }

    Ok(pinned)
}

fn verify_locked_registry_packages(
    lockfile: &lockfile::LockFile,
    registry: &registry::Registry,
) -> Result<BTreeMap<(String, String, String), VerifiedRegistryPackage>, String> {
    let mut pinned = BTreeMap::new();
    for entry in &lockfile.packages {
        if !matches!(entry.source.as_str(), "registry" | "local") {
            continue;
        }
        let expected = entry
            .checksum
            .as_deref()
            .expect("validated registry lock entry must have a checksum");
        let registry_id = entry
            .registry
            .as_deref()
            .expect("validated registry lock entry must have an identity");
        let pin = registry
            .pin_package_dir_for_if_present(registry_id, &entry.name, &entry.version)
            .map_err(|error| {
                format!(
                    "cannot resolve locked package {}@{} generation: {error}",
                    entry.name, entry.version
                )
            })?
            .ok_or_else(|| {
                format!(
                    "locked package {}@{} is missing from cache; run `hew pkg install` \
                     online to fetch it again",
                    entry.name, entry.version
                )
            })?;
        let unresolved_path = pin.path().display().to_string();
        let pin = pin.canonicalize().map_err(|error| {
            format!(
                "locked package {}@{} is missing from cache at {}: {error}",
                entry.name, entry.version, unresolved_path
            )
        })?;
        let path = pin.path();
        if !path.join("hew.toml").is_file() {
            return Err(format!(
                "locked package {}@{} is missing from cache at {}; run `hew pkg install` \
                 online to fetch it again",
                entry.name,
                entry.version,
                path.display()
            ));
        }
        let manifest =
            manifest::parse_manifest(&path.join("hew.toml")).map_err(|error| error.to_string())?;
        let provenance = registry::source_provenance(path, &manifest)
            .map_err(|error| {
                format!(
                    "locked package {}@{} in the package cache: {error}",
                    entry.name, entry.version
                )
            })?
            .ok_or_else(|| {
                format!(
                    "locked package {}@{} is missing explicit source provenance",
                    entry.name, entry.version
                )
            })?;
        let actual_source = if provenance.origin == registry::CacheOrigin::LocalPublication {
            "local"
        } else {
            "registry"
        };
        if entry.source != actual_source || provenance.registry != registry_id {
            return Err(format!(
                "locked package {}@{} source origin does not match cached provenance",
                entry.name, entry.version
            ));
        }
        let actual = checksum::compute_dir_checksum(path).map_err(|error| {
            format!(
                "cannot verify checksum for {}@{}: {error}",
                entry.name, entry.version
            )
        })?;
        if actual != expected {
            return Err(format!(
                "checksum mismatch for {}@{}\n  expected: {expected}\n  actual:   {actual}",
                entry.name, entry.version
            ));
        }
        pinned.insert(
            (
                registry_id.to_string(),
                entry.name.clone(),
                entry.version.clone(),
            ),
            VerifiedRegistryPackage {
                pinned: pin,
                checksum: actual,
            },
        );
    }
    Ok(pinned)
}

/// Why a lock does not describe the graph that the manifests at a root do.
#[derive(Debug)]
enum LockedGraphError {
    /// A registry package at its pinned path is not the one it claims to be.
    Package(String),
    /// The manifests resolve to another graph.
    Graph(String),
}

impl From<LockedGraphError> for String {
    fn from(error: LockedGraphError) -> Self {
        match error {
            LockedGraphError::Package(message) | LockedGraphError::Graph(message) => message,
        }
    }
}

/// The dependency graph that the manifests at `root` describe now, resolved
/// against the registry packages at the `pinned` paths, provided it is the
/// graph `lock` records. Every reachable path package is read again, so a
/// changed path, requirement or version anywhere below the root refuses the
/// lock.
fn resolve_locked_graph(
    root: &Path,
    m: &manifest::HewManifest,
    lock: &lockfile::LockFile,
    registry: &registry::Registry,
    sources: &resolver::RegistrySources,
    pinned: &BTreeMap<(String, String, String), PathBuf>,
) -> Result<BTreeMap<String, resolver::ResolvedPackage>, LockedGraphError> {
    let mut resolved = resolver::resolve_all_pinned_with_sources(
        m, root, registry, sources, pinned,
    )
    .map_err(|error| {
        LockedGraphError::Graph(match error {
            resolver::ResolveError::UnresolvableDeps { failures } => {
                unresolved_message("locked graph could not resolve:", &failures, registry)
            }
            error => error.to_string(),
        })
    })?;
    let marked = mark_local_publications(&mut resolved, |identity| {
        pinned.get(identity).map(PathBuf::as_path)
    });
    if let Err(package) = marked {
        // A changed graph outranks a damaged copy: it needs a new lock, which
        // installs every copy again. Judge it by the origins the lock records.
        for (name, package) in &mut resolved {
            let resolver::PackageSource::Registry { registry } = &package.source else {
                continue;
            };
            let locked_local = lock
                .packages
                .iter()
                .any(|entry| entry.name == *name && entry.source == "local");
            if locked_local {
                package.source = resolver::PackageSource::Local {
                    registry: registry.clone(),
                };
            }
        }
        validate_locked_resolution(root, lock, &resolved).map_err(LockedGraphError::Graph)?;
        return Err(LockedGraphError::Package(package));
    }
    validate_locked_resolution(root, lock, &resolved).map_err(LockedGraphError::Graph)?;
    Ok(resolved)
}

fn unresolved_message(
    heading: &str,
    failures: &[resolver::UnresolvedDep],
    registry: &registry::Registry,
) -> String {
    use std::fmt::Write as _;
    let mut message = heading.to_string();
    for failure in failures {
        let _ = write!(
            message,
            "\n  {} [{}] in {}",
            failure.package,
            failure.requirements.join(", "),
            registry.root().display()
        );
    }
    message
}

/// Resolution selectors name registry scopes. The pinned generation `pin`
/// gives for each selected package supplies its actual origin; package
/// contents cannot assert this fact.
fn mark_local_publications<'a>(
    resolved: &mut BTreeMap<String, resolver::ResolvedPackage>,
    pin: impl Fn(&(String, String, String)) -> Option<&'a Path>,
) -> Result<(), String> {
    for (name, package) in resolved {
        let resolver::PackageSource::Registry {
            registry: registry_id,
        } = &package.source
        else {
            continue;
        };
        let identity = (registry_id.clone(), name.clone(), package.version.clone());
        let selected = pin(&identity).expect("selected cached package must retain its pin");
        let manifest = manifest::parse_manifest(&selected.join("hew.toml"))
            .map_err(|error| error.to_string())?;
        let provenance = registry::source_provenance(selected, &manifest)?.ok_or_else(|| {
            format!(
                "cached package {name}@{} is missing explicit source provenance",
                package.version
            )
        })?;
        if provenance.registry != *registry_id {
            return Err(format!(
                "cached package {name} source scope does not match resolution"
            ));
        }
        if provenance.origin == registry::CacheOrigin::LocalPublication {
            package.source = resolver::PackageSource::Local {
                registry: registry_id.clone(),
            };
        }
    }
    Ok(())
}

fn validate_locked_resolution(
    root: &Path,
    lockfile: &lockfile::LockFile,
    resolved: &BTreeMap<String, resolver::ResolvedPackage>,
) -> Result<(), String> {
    let locked = lockfile
        .packages
        .iter()
        .map(|package| (package.name.as_str(), package))
        .collect::<BTreeMap<_, _>>();

    for (name, package) in resolved {
        let entry = locked
            .get(name.as_str())
            .ok_or_else(|| format!("locked dependency graph is missing `{name}`"))?;
        let expected_source = match &package.source {
            resolver::PackageSource::Registry { .. } => "registry",
            resolver::PackageSource::Local { .. } => "local",
            resolver::PackageSource::Path(_) => "path",
        };
        if entry.version != package.version || entry.source != expected_source {
            return Err(format!(
                "locked dependency `{name}` is {}@{} but resolution requires {}@{}",
                entry.source, entry.version, expected_source, package.version
            ));
        }
        if let resolver::PackageSource::Registry { registry }
        | resolver::PackageSource::Local { registry } = &package.source
        {
            if entry.registry.as_deref() != Some(registry) {
                return Err(format!(
                    "locked dependency `{name}` registry identity does not match the resolved graph"
                ));
            }
        }
        if let resolver::PackageSource::Path(resolved_path) = &package.source {
            let path_matches = entry.path.as_deref().is_some_and(|locked_path| {
                package.direct_path.as_deref() == Some(locked_path)
                    || root
                        .join(locked_path)
                        .canonicalize()
                        .is_ok_and(|path| &path == resolved_path)
            });
            if !path_matches {
                return Err(format!(
                    "locked path for dependency `{name}` does not match the resolved graph"
                ));
            }
        }
    }

    if let Some(extra) = lockfile
        .packages
        .iter()
        .find(|entry| !resolved.contains_key(&entry.name))
    {
        return Err(format!(
            "locked dependency graph contains unreachable package `{}`",
            extra.name
        ));
    }
    Ok(())
}

/// The packages of the configured registries, each fetched when the graph first
/// needs it.
struct OnlinePackages<'a> {
    registry: &'a registry::Registry,
    sources: &'a resolver::RegistrySources,
    allow_unsigned: bool,
    /// What a registry published of a package, by registry and name.
    published: BTreeMap<(String, String), (client::RegistryClient, Vec<index::IndexEntry>)>,
    /// The packages in the cache that the registry confirmed in this install,
    /// by registry, name and version.
    fetched: BTreeMap<(String, String, String), VerifiedRegistryPackage>,
}

impl<'a> OnlinePackages<'a> {
    fn new(
        registry: &'a registry::Registry,
        sources: &'a resolver::RegistrySources,
        allow_unsigned: bool,
    ) -> Self {
        Self {
            registry,
            sources,
            allow_unsigned,
            published: BTreeMap::new(),
            fetched: BTreeMap::new(),
        }
    }

    /// Ask the registry once for the versions of `name`.
    fn published(
        &mut self,
        registry_id: &str,
        selector: Option<&str>,
        name: &str,
    ) -> Result<&[index::IndexEntry], Failure> {
        let key = (registry_id.to_owned(), name.to_owned());
        if !self.published.contains_key(&key) {
            let client = make_client(selector);
            if client.registry_identity() != registry_id {
                return Err(format!(
                    "registry client identity mismatch for `{name}`: resolver selected `{registry_id}`, client uses `{}`",
                    client.registry_identity()
                )
                .into());
            }
            // The registry is authoritative in online mode. A failed request
            // must never admit an unconfirmed cache entry.
            let entries = client.get_package(name).map_err(|error| {
                Failure::new(
                    Kind::from(&error),
                    format!(
                        "registry request failed for package `{name}` at `{}`: {error}; cached package path `{}` was not used (rerun with `hew pkg install --offline` to use cached packages)",
                        client.package_url(name),
                        self.registry.source_root(registry_id).join(name).display()
                    ),
                )
            })?;
            self.published.insert(key.clone(), (client, entries));
        }
        Ok(&self.published[&key].1)
    }

    fn no_matching_version(&self, failures: &[resolver::UnresolvedDep]) -> String {
        let messages: Vec<_> = failures
            .iter()
            .map(|failure| {
                let key = (failure.registry.clone(), failure.package.clone());
                let url = self.published.get(&key).map_or_else(
                    || failure.registry.clone(),
                    |(client, _)| client.package_url(&failure.package),
                );
                format!(
                    "registry `{url}` has no version of package `{}` matching [{}]; cached package path `{}` was not used",
                    failure.package,
                    failure.requirements.join(", "),
                    self.registry
                        .source_root(&failure.registry)
                        .join(&failure.package)
                        .display()
                )
            })
            .collect();
        messages.join("\n")
    }

    /// The directory of `name@version`, after downloading it into the package
    /// cache unless the registry confirms the copy there. Its registry must
    /// have been asked for the versions first.
    fn fetch(&mut self, registry_id: &str, name: &str, version: &str) -> Result<&Path, Failure> {
        let key = (registry_id.to_owned(), name.to_owned(), version.to_owned());
        if !self.fetched.contains_key(&key) {
            let package = self.download(registry_id, name, version)?;
            self.fetched.insert(key.clone(), package);
        }
        Ok(self.fetched[&key].path())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one fetch, from the published version to the checked archive"
    )]
    fn download(
        &self,
        registry_id: &str,
        name: &str,
        version: &str,
    ) -> Result<VerifiedRegistryPackage, Failure> {
        let (client, entries) = &self.published[&(registry_id.to_owned(), name.to_owned())];
        let Some(resolved) = resolver::entry_for_version(entries, version) else {
            return Err(self
                .no_matching_version(&[resolver::UnresolvedDep {
                    package: name.to_owned(),
                    requirements: vec![version.to_owned()],
                    registry: registry_id.to_owned(),
                    registry_selector: None,
                }])
                .into());
        };

        validate_registry_identity(name, version)?;
        verify_supplied_package_signatures(client, name, &resolved, self.allow_unsigned)?;
        let trusted = config::known_registry_keys(registry_id);
        let registry_key = trusted.as_ref().and_then(|keys| keys.first());
        eprint!("Fetching {name}@{version} from registry... ");
        if let Some(verified) = self.registry.verified_online_cache_entry(
            registry_id,
            name,
            version,
            &resolved.checksum,
            trusted.as_deref(),
        )? {
            eprintln!("confirmed cached");
            return Ok(VerifiedRegistryPackage {
                pinned: verified.pin,
                checksum: verified.tree_checksum,
            });
        }

        let Some(ref dl_url) = resolved.dl else {
            eprintln!("failed");
            return Err(format!(
                "registry did not provide a download URL for package `{name}` version `{version}`"
            )
            .into());
        };

        let tarball_data = match client.download_package_tarball(name, version, dl_url) {
            Ok(data) => data,
            Err(e) => {
                eprintln!("download failed");
                return Err(Failure::new(
                    Kind::from(&e),
                    format!("could not download package `{name}` version `{version}`: {e}"),
                ));
            }
        };

        let actual_checksum = tarball::checksum_bytes(&tarball_data);
        if actual_checksum != resolved.checksum {
            eprintln!("CHECKSUM MISMATCH");
            eprintln!("  error: tarball integrity check failed for {name}@{version}");
            eprintln!("  expected: {}", resolved.checksum);
            eprintln!("  actual:   {actual_checksum}");
            return Err(format!("tarball integrity check failed for {name}@{version}").into());
        }

        validate_downloaded_registry_manifest(&tarball_data, name)?;

        let lock_dir = self.registry.source_root(registry_id).join(".locks");
        std::fs::create_dir_all(&lock_dir).map_err(|error| {
            format!(
                "could not create package cache lock directory {}: {error}",
                lock_dir.display()
            )
        })?;
        let lock_path = lock_dir.join(format!("{name}-{version}.lock"));
        let lock_file = std::fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(&lock_path)
            .map_err(|error| {
                format!(
                    "could not open package cache lock {}: {error}",
                    lock_path.display()
                )
            })?;
        loop {
            match lock_file.lock() {
                Ok(()) => break,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => {}
                Err(error) => {
                    return Err(format!(
                        "could not acquire package cache lock {}: {error}",
                        lock_path.display()
                    )
                    .into());
                }
            }
        }
        if let Some(verified) = self.registry.verified_online_cache_entry(
            registry_id,
            name,
            version,
            &resolved.checksum,
            trusted.as_deref(),
        )? {
            eprintln!("confirmed cached");
            return Ok(VerifiedRegistryPackage {
                pinned: verified.pin,
                checksum: verified.tree_checksum,
            });
        }

        let target = self.registry.package_slot_for(registry_id, name, version);
        let staged = crate::atomic_fs::StagedDir::new(&target).map_err(|error| {
            format!(
                "could not stage cache entry for {name}@{version} at {}: {error}",
                target.display()
            )
        })?;
        if let Err(e) = tarball::unpack(&tarball_data, staged.path()) {
            eprintln!("unpack failed");
            return Err(format!("could not unpack {name}@{version}: {e}").into());
        }
        registry::Registry::write_cache_metadata(
            staged.path(),
            registry_id,
            name,
            version,
            &resolved.checksum,
            registry_key.map(String::as_str),
            &tarball_data,
        )?;
        let pinned = staged.publish_pinned(&target).map_err(|error| {
            format!(
                "could not publish cache entry for {name}@{version} at {}: {error}",
                target.display()
            )
        })?;
        let pinned = pinned.canonicalize().map_err(|error| {
            format!("could not canonicalize published cache entry for {name}@{version}: {error}")
        })?;
        let tree_checksum = checksum::compute_dir_checksum(pinned.path()).map_err(|error| {
            format!("could not verify published cache entry for {name}@{version}: {error}")
        })?;
        eprintln!("ok");
        Ok(VerifiedRegistryPackage {
            pinned,
            checksum: tree_checksum,
        })
    }
}

impl resolver::Packages for OnlinePackages<'_> {
    fn versions(
        &mut self,
        registry: &str,
        selector: Option<&str>,
        package: &str,
    ) -> Result<Vec<resolver::OfferedVersion>, resolver::ResolveError> {
        let kept = self.sources.kept(registry, package);
        let entries = self
            .published(registry, selector, package)
            .map_err(|failure| resolver::ResolveError::Registry(Box::new(failure)))?;
        Ok(entries
            .iter()
            .filter_map(|entry| {
                let version = semver::Version::parse(&entry.vers).ok()?;
                // The version to keep stays available after it was yanked.
                (!entry.yanked.is_yanked() || kept == Some(&version)).then(|| {
                    resolver::OfferedVersion {
                        version,
                        hew: entry.hew.clone(),
                    }
                })
            })
            .collect())
    }

    fn directory(
        &mut self,
        registry: &str,
        package: &str,
        version: &str,
    ) -> Result<PathBuf, resolver::ResolveError> {
        self.fetch(registry, package, version)
            .map(Path::to_path_buf)
            .map_err(|failure| resolver::ResolveError::Registry(Box::new(failure)))
    }
}

fn validate_downloaded_registry_manifest(data: &[u8], package: &str) -> Result<(), String> {
    let mut archive = tarball::open(data)
        .map_err(|error| format!("cannot inspect archive manifest for `{package}`: {error}"))?;
    let mut manifest_text = None;
    for entry in archive
        .entries()
        .map_err(|error| format!("cannot inspect archive for `{package}`: {error}"))?
    {
        let mut entry =
            entry.map_err(|error| format!("cannot inspect archive for `{package}`: {error}"))?;
        let path = entry
            .path()
            .map_err(|error| format!("cannot inspect archive for `{package}`: {error}"))?;
        let normalized = path
            .components()
            .filter_map(|component| match component {
                std::path::Component::Normal(part) => Some(part),
                std::path::Component::CurDir => None,
                _ => Some(component.as_os_str()),
            })
            .collect::<PathBuf>();
        if normalized != Path::new("hew.toml") {
            continue;
        }
        if manifest_text.is_some() {
            return Err(format!(
                "registry archive for `{package}` contains multiple hew.toml entries"
            ));
        }
        if !entry.header().entry_type().is_file() {
            return Err(format!(
                "registry archive for `{package}` has a non-file hew.toml entry"
            ));
        }
        if entry.size() > 1024 * 1024 {
            return Err(format!(
                "registry archive manifest for `{package}` exceeds 1 MiB"
            ));
        }
        let mut text = String::new();
        entry
            .read_to_string(&mut text)
            .map_err(|error| format!("cannot read archive manifest for `{package}`: {error}"))?;
        manifest_text = Some(text);
    }
    let text = manifest_text
        .ok_or_else(|| format!("registry archive for `{package}` is missing hew.toml"))?;
    let parsed = manifest::parse_manifest_text(&text)
        .map_err(|error| format!("invalid registry manifest for `{package}`: {error}"))?;
    resolver::validate_registry_manifest(package, &parsed).map_err(|error| error.to_string())
}

fn validate_registry_identity(name: &str, version: &str) -> Result<(), String> {
    if !is_valid_package_name(name) {
        return Err(invalid_package_name_message(name));
    }
    semver::Version::parse(version)
        .map(|_| ())
        .map_err(|error| format!("invalid registry version `{version}` for `{name}`: {error}"))
}

/// Verify an Ed25519 signature over a checksum by fetching the public key
/// from the registry. Fails closed when publisher or registry signatures are
/// missing unless `allow_unsigned` is `true`. Incomplete or invalid signatures
/// are always rejected.
pub(crate) fn verify_supplied_package_signatures(
    api_client: &client::RegistryClient,
    name: &str,
    entry: &resolver::ResolvedEntry,
    allow_unsigned: bool,
) -> Result<(), String> {
    let known_registry = api_client.known_registry_key().is_some();
    match (entry.sig.is_empty(), entry.key_fp.is_empty()) {
        // The official registry checks publisher signatures that this Hew
        // cannot read, and its counter-signature is required below.
        (true, true) if known_registry => {}
        (true, true) => {
            if !allow_unsigned {
                return Err(format!(
                    "package {name}@{} is unsigned; pass `--allow-unsigned` to `hew pkg install`, `hew update` or `hew pkg publish` to accept unsigned packages",
                    entry.version
                ));
            }
            eprintln!(
                "warning: installing unsigned package {name}@{} (--allow-unsigned)",
                entry.version
            );
        }
        (false, false) => {
            verify_package_signature(api_client, &entry.checksum, &entry.sig, &entry.key_fp)?;
        }
        _ => {
            return Err(format!(
                "incomplete publisher signature for {name}@{}",
                entry.version
            ))
        }
    }
    match (&entry.registry_sig, &entry.published_at) {
        (None, None) if known_registry => {
            return Err(format!(
                "{name}@{} has no counter-signature from the official registry, so its \
                 archive cannot be checked; choose a newer version",
                entry.version
            ))
        }
        (None, None) => {
            if !allow_unsigned {
                return Err(format!(
                    "package {name}@{} is missing a registry counter-signature; pass `--allow-unsigned` to `hew pkg install`, `hew update` or `hew pkg publish` to accept unsigned packages",
                    entry.version
                ));
            }
            eprintln!(
                "warning: package {name}@{} has no registry counter-signature (--allow-unsigned)",
                entry.version
            );
        }
        (Some(signature), Some(timestamp)) => {
            verify_registry_signature(api_client, entry, timestamp, signature)?;
        }
        _ => {
            return Err(format!(
                "incomplete registry signature for {name}@{}",
                entry.version
            ))
        }
    }
    Ok(())
}

/// Verify the publisher's checksum signature using the registered public key.
pub(crate) fn verify_package_signature(
    api_client: &client::RegistryClient,
    checksum: &str,
    signature: &str,
    key_fingerprint: &str,
) -> Result<(), String> {
    use base64::Engine as _;

    let key_record = api_client
        .get_public_key(key_fingerprint)
        .map_err(|e| format!("could not fetch signing key {key_fingerprint}: {e}"))?;

    if key_record.key_type != "ed25519" {
        return Err(format!(
            "unsupported signing key type `{}` for {key_fingerprint}",
            key_record.key_type
        ));
    }
    if key_record.fingerprint != key_fingerprint {
        return Err(format!(
            "signing key fingerprint mismatch: expected {key_fingerprint}, got {}",
            key_record.fingerprint
        ));
    }

    let pub_bytes = base64::engine::general_purpose::STANDARD
        .decode(&key_record.public_key)
        .map_err(|e| format!("invalid public key encoding: {e}"))?;

    let pub_arr: [u8; 32] = pub_bytes
        .try_into()
        .map_err(|_| "public key is not 32 bytes".to_string())?;

    let computed_fp = signing::compute_fingerprint(&pub_arr);
    if computed_fp != key_fingerprint {
        return Err(format!(
            "signing key material does not match fingerprint {key_fingerprint} (computed {computed_fp})"
        ));
    }

    signing::verify(checksum.as_bytes(), signature, &pub_arr)
        .map_err(|e| format!("signature invalid: {e}"))
}

/// Verify the registry's counter-signature over a published package.
fn verify_registry_signature(
    api_client: &client::RegistryClient,
    entry: &resolver::ResolvedEntry,
    published_at: &str,
    registry_sig: &str,
) -> Result<(), String> {
    let canonical = format!(
        "registry:v1:{}@{}:{}:{}:{published_at}",
        entry.registry_name, entry.version, entry.checksum, entry.sig
    );
    // A known key is the only one that counts, whatever the index names.
    let fingerprint = match api_client.known_registry_key() {
        Some(_) => None,
        None => entry.registry_key_fp.as_deref(),
    };
    verify_registry_message(api_client, &canonical, registry_sig, fingerprint)
}

pub(crate) fn verify_registry_message(
    api_client: &client::RegistryClient,
    canonical: &str,
    registry_sig: &str,
    key_fingerprint: Option<&str>,
) -> Result<(), String> {
    use base64::Engine as _;

    let (public_key, served_id) = if let Some(key) = api_client.known_registry_key() {
        (key.to_string(), None)
    } else {
        let served = api_client
            .get_registry_key()
            .map_err(|e| format!("could not fetch registry key: {e}"))?;
        if served.algorithm != "ed25519" {
            return Err(format!(
                "unsupported registry signing key algorithm `{}`",
                served.algorithm
            ));
        }
        (served.public_key, Some(served.key_id))
    };
    let pub_bytes = base64::engine::general_purpose::STANDARD
        .decode(&public_key)
        .map_err(|e| format!("invalid registry public key encoding: {e}"))?;

    let pub_arr: [u8; 32] = pub_bytes
        .try_into()
        .map_err(|_| "registry public key is not 32 bytes".to_string())?;
    let computed_fp = signing::compute_fingerprint(&pub_arr);
    let key_id = served_id.unwrap_or_else(|| computed_fp.clone());
    if key_id.starts_with("SHA256:") && key_id != computed_fp {
        return Err("registry signing key fingerprint mismatch".to_string());
    }
    if let Some(fingerprint) = key_fingerprint {
        let matches = if fingerprint.starts_with("SHA256:") {
            computed_fp == fingerprint
        } else {
            fingerprint == key_id
        };
        if !matches {
            return Err("registry signing key fingerprint mismatch".to_string());
        }
    }

    signing::verify(canonical.as_bytes(), registry_sig, &pub_arr)
        .map_err(|e| format!("registry signature invalid: {e}"))
}

fn cmd_publish(
    registry: &registry::Registry,
    registry_name: Option<&str>,
    flags: &PublishFlags,
    check_generation: &impl Fn(&Path) -> Result<(), String>,
) {
    let fail = |error: &publish::PublishError| -> ! {
        failure::exit(Kind::from(error), error);
    };
    let cwd = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));

    // Phase 1, offline: every member validates before anything is checked.
    let (workspace, selected) = publish_selection(&cwd, flags.workspace)
        .unwrap_or_else(|error| failure::exit(Kind::Manifest, error));
    let selected: Vec<&Path> = selected.iter().map(PathBuf::as_path).collect();
    let members = publish::plan(&workspace, &selected).unwrap_or_else(|error| fail(&error));
    if flags.workspace {
        println!(
            "workspace {}: {} package{}",
            workspace.root.display(),
            members.len(),
            if members.len() == 1 { "" } else { "s" }
        );
    }

    // Phase 2: install each member's dependencies (members from their
    // directories), then check and pack it.
    let cfg = load_config_or_exit();
    let sources = registry_sources_or_exit(&cfg, registry_name).with_workspace(&workspace);
    let install = InstallMode {
        lock: LockUse::Resolve,
        offline: flags.local,
        allow_unsigned: flags.allow_unsigned,
        write_lock: false,
        progress: Progress::Stdout,
    };
    let packages = pack_publish_members(
        &workspace,
        &members,
        registry,
        &sources,
        install,
        check_generation,
    )
    .unwrap_or_else(|error| error.exit());

    if flags.local {
        publish_local_packages(registry, &packages, flags.dry_run).unwrap_or_else(|e| fail(&e));
        return;
    }

    let native_archives: Vec<_> = flags
        .native_archives
        .iter()
        .map(|path| {
            let bytes = std::fs::read(path).map_err(|error| {
                publish::PublishError::Invalid(format!(
                    "cannot read native archive {}: {error}",
                    path.display()
                ))
            })?;
            publish::NativeArchive::from_bytes(bytes)
        })
        .collect::<Result<_, _>>()
        .unwrap_or_else(|error| fail(&error));
    let api_client = make_client(registry_name);
    let publication = publish::prepare_with_native(&api_client, &packages, &native_archives)
        .unwrap_or_else(|error| fail(&error));

    warn_of_unpublished_paths(&api_client, &packages);

    // Phases 3 to 5: query, authenticate if anything uploads, then upload and
    // read back in order. `make_client` validates a named registry first, so a
    // typo'd `--registry NAME` gets the unknown-registry diagnostic rather
    // than "not logged in".
    let mut credentials = publish::Fixed(Some(|| {
        let token = resolve_registry_token(&credentials::credentials_path(), registry_name)
            .map_err(|error| {
                publish::PublishError::Auth(match error {
                    credentials::CredentialError::NotLoggedIn => {
                        "not logged in; run `hew pkg login` to publish to a remote registry\n\
                         Use `hew pkg publish --local` to install this package into the local \
                         registry only."
                            .to_string()
                    }
                    credentials::CredentialError::Parse(_)
                    | credentials::CredentialError::Io(_) => error.to_string(),
                })
            })?;
        Ok(publish::Signer {
            keypair: load_publish_keypair()?,
            token,
        })
    }));
    let mut github_actions;
    let auth: &mut dyn publish::Auth = match flags.auth {
        PublishAuth::Credentials => &mut credentials,
        PublishAuth::GithubActions => {
            github_actions = crate::trusted::GithubActions::new(
                make_client(registry_name),
                crate::trusted::OidcEndpoint::from_env(),
            );
            &mut github_actions
        }
    };
    let mut tally = PublishTally::default();
    let result = publish::publish_prepared(
        api_client,
        &publication,
        flags.dry_run,
        auth,
        &std::thread::sleep,
        &mut |item, outcome| tally.report(item, outcome),
    );
    if flags.workspace {
        tally.summarize(flags.dry_run);
    }
    result.unwrap_or_else(|error| fail(&error));
}

/// Warn of a local package that `packages` build against and nobody else can
/// install yet, because the registry has no version that they accept.
fn warn_of_unpublished_paths(
    api_client: &client::RegistryClient,
    packages: &[publish::PackedPackage],
) {
    for package in packages {
        for (name, spec) in &package.manifest.dependencies {
            let local = matches!(spec, manifest::DepSpec::Table(table) if table.path.is_some());
            if !local || packages.iter().any(|package| package.name() == name) {
                continue;
            }
            let published = api_client.get_package(name).is_ok_and(|entries| {
                resolver::resolve_version_from_entries(&entries, spec.version_req())
                    .is_ok_and(|entry| entry.is_some())
            });
            if !published {
                eprintln!(
                    "warning: {} needs {name} `{}`, which the registry does not have yet; publish \
                     {name} too",
                    package.name(),
                    spec.version_req()
                );
            }
        }
    }
}

fn pack_publish_members(
    workspace: &crate::workspace::Workspace,
    members: &[&crate::workspace::Member],
    registry: &registry::Registry,
    sources: &resolver::RegistrySources,
    install: InstallMode,
    check_generation: &impl Fn(&Path) -> Result<(), String>,
) -> Result<Vec<publish::PackedPackage>, Failure> {
    let mut packages: Vec<publish::PackedPackage> = Vec::new();
    // Selected dependencies have already been packed in topological order.
    // A single-member publish also checks unselected siblings with the same packer.
    let mut sibling_archives = BTreeMap::new();
    for member in members {
        let local_sources = install_dependencies(
            &member.dir,
            &member.manifest,
            registry,
            sources,
            install,
            None,
        )
        .map_err(|mut error| {
            error.message = format!("{}: {}", member.name(), error.message);
            error
        })?;
        let package = publish::check_and_pack_with_dependencies(
            &member.dir,
            member.manifest.clone(),
            check_generation,
            &mut |input, dependency_root| {
                let Some(source) = local_sources.get(dependency_root) else {
                    return Ok(());
                };
                let Some(sibling) = workspace.members.iter().find(|item| &item.dir == source) else {
                    return Ok(());
                };
                let archive = if let Some(package) = packages.iter().find(|p| p.name() == sibling.name()) {
                    &package.archive
                } else {
                    match sibling_archives.entry(source.clone()) {
                        std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
                        std::collections::btree_map::Entry::Vacant(entry) => {
                            check_generation(source)?;
                            entry.insert(publish::pack(source, &sibling.manifest).map_err(|error| error.to_string())?)
                        }
                    }
                };
                let relative = input.strip_prefix(dependency_root).map_err(|error| error.to_string())?;
                if !archive.files.iter().any(|file| file == relative) {
                    return Err(format!(
                        "E_PUBLISH_MISSING_INPUT: compilation input `{}` is excluded from workspace dependency `{}`",
                        hew_compile::portable_path(relative), sibling.name()
                    ));
                }
                Ok(())
            },
        )
        .map_err(|error| Failure::new(Kind::Command, error))?;
        packages.push(package);
    }
    Ok(packages)
}

/// `hew pkg publish` switches that shape the run.
#[derive(Debug, Clone)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each field is one independent command-line switch"
)]
struct PublishFlags {
    local: bool,
    dry_run: bool,
    allow_unsigned: bool,
    workspace: bool,
    native_archives: Vec<PathBuf>,
    auth: PublishAuth,
}

/// The workspace a publish runs against and the member directories it
/// publishes: every member with `--workspace`, otherwise the package around
/// `cwd`, inside its enclosing workspace if it has one.
fn publish_selection(
    cwd: &Path,
    whole_workspace: bool,
) -> Result<(crate::workspace::Workspace, Vec<PathBuf>), String> {
    if whole_workspace {
        let root = crate::workspace::find_root(cwd).ok_or_else(|| {
            format!(
                "no hew.toml declaring [workspace] in {} or any parent directory",
                cwd.display()
            )
        })?;
        let workspace = crate::workspace::load(&root).map_err(|e| e.to_string())?;
        let selected = workspace.members.iter().map(|m| m.dir.clone()).collect();
        return Ok((workspace, selected));
    }
    let root = crate::project::find_package_root(cwd)
        .ok_or_else(|| format!("no hew.toml in {} or any parent directory", cwd.display()))?;
    let manifest_path = root.join(crate::project::MANIFEST_FILE);
    manifest::parse_manifest(&manifest_path).map_err(|error| match error {
        manifest::ManifestError::WorkspaceRoot => format!("{error} or use `--workspace`"),
        error => error.to_string(),
    })?;
    let workspace = match crate::workspace::find_enclosing(&root).map_err(|e| e.to_string())? {
        Some(workspace) => workspace,
        None => crate::workspace::Workspace::single(&root).map_err(|e| e.to_string())?,
    };
    let dir = root
        .canonicalize()
        .map_err(|e| format!("{}: {e}", root.display()))?;
    Ok((workspace, vec![dir]))
}

/// `--local`: install each package into the local registry only.
fn publish_local_packages(
    registry: &registry::Registry,
    packages: &[publish::PackedPackage],
    dry_run: bool,
) -> Result<(), publish::PublishError> {
    if dry_run {
        for package in packages {
            print_would_publish(package);
        }
        return Ok(());
    }
    let keypair = load_publish_keypair()?;
    for package in packages {
        let published = publish::publish_local_package(
            registry,
            package.name(),
            package.version(),
            &package.archive.data,
        )
        .map_err(|error| publish::PublishError::Invalid(error.to_string()))?;
        println!(
            "Published {}@{} to {} (local registry only — not published to a remote registry)",
            package.name(),
            package.version(),
            published.path().display()
        );
        println!("Checksum: {}", package.archive.checksum);
        println!(
            "Signature: {}",
            keypair.sign(package.archive.checksum.as_bytes())
        );
        println!("Key: {}", keypair.fingerprint());
    }
    Ok(())
}

fn print_would_publish(package: &publish::PackedPackage) {
    println!(
        "Would publish {}@{} ({} bytes)",
        package.name(),
        package.version(),
        package.archive.data.len()
    );
    println!("Checksum: {}", package.archive.checksum);
}

/// Prints each remote outcome as it is decided and counts them.
#[derive(Debug, Default)]
struct PublishTally {
    published: usize,
    skipped: usize,
}

impl PublishTally {
    fn report(&mut self, item: publish::PublicationItem<'_>, outcome: &publish::Outcome) {
        let native = match item {
            publish::PublicationItem::Native(archive) => {
                format!(" native {}", archive.descriptor().identity.target)
            }
            publish::PublicationItem::Source(_) => String::new(),
        };
        match outcome {
            publish::Outcome::WouldPublish => {
                self.published += 1;
                match item {
                    publish::PublicationItem::Source(package) => print_would_publish(package),
                    publish::PublicationItem::Native(_) => println!(
                        "Would publish {}@{}{native}\nChecksum: {}",
                        item.name(),
                        item.version(),
                        item.checksum()
                    ),
                }
            }
            publish::Outcome::Skipped(skip) => {
                self.skipped += 1;
                println!("Skipped {}@{}{native}: {skip}", item.name(), item.version());
            }
            publish::Outcome::Published {
                signature,
                key_fingerprint,
            } => {
                self.published += 1;
                println!(
                    "Published {}@{}{native} to registry",
                    item.name(),
                    item.version()
                );
                println!("Checksum: {}", item.checksum());
                println!("Signature: {signature}");
                println!("Key: {key_fingerprint}");
                println!(
                    "Verified: stored record, publisher and registry signatures, and served archive"
                );
            }
        }
    }

    fn summarize(&self, dry_run: bool) {
        let verb = if dry_run {
            "would publish"
        } else {
            "published"
        };
        println!("{verb} {}, skipped {}", self.published, self.skipped);
    }
}

fn load_publish_keypair() -> Result<signing::KeyPair, publish::PublishError> {
    signing::load_keypair(&signing::default_key_dir()).map_err(|error| {
        publish::PublishError::Auth(match error {
            signing::SignError::NoKey => {
                "no signing key found\nRun `hew pkg key generate` to create one.".to_string()
            }
            error => error.to_string(),
        })
    })
}

fn cmd_list(registry: &registry::Registry, format: FormatArgs) {
    let packages = registry.list_packages();
    if format.is_json() {
        let packages: Vec<_> = packages
            .iter()
            .map(|pkg| json!({"name": pkg.name, "version": pkg.version, "path": pkg.path}))
            .collect();
        let document = json!({
            "schema": "hew.packages/1",
            "registry": registry.root(),
            "packages": packages,
        });
        println!("{document}");
        return;
    }
    if packages.is_empty() {
        println!("No packages installed in global registry.");
    } else {
        println!("Installed packages in {}:", registry.root().display());
        for pkg in &packages {
            println!("  {}@{}  ({})", pkg.name, pkg.version, pkg.path.display());
        }
    }
}

struct SearchRequest<'a> {
    query: &'a str,
    category: Option<&'a str>,
    page: u32,
    per_page: u32,
}

fn cmd_search(
    request: &SearchRequest<'_>,
    registry: &registry::Registry,
    registry_name: Option<&str>,
    format: FormatArgs,
) {
    let SearchRequest {
        query,
        category,
        page,
        per_page,
    } = *request;
    let (source, result) = match make_client(registry_name).search(query, category, page, per_page)
    {
        Ok(result) => ("registry", result),
        Err(error) => {
            eprintln!("warning: remote search failed: {error}");
            eprintln!("Falling back to local search.");
            ("cache", search_cache(registry, query))
        }
    };
    if format.is_json() {
        let document = json!({
            "schema": "hew.package-search/1",
            "query": query,
            "source": source,
            "total": result.total,
            "page": page,
            "results": result.results,
        });
        println!("{document}");
        return;
    }
    if result.results.is_empty() {
        println!("No packages matching `{query}`.");
        return;
    }
    println!(
        "Packages matching `{query}` ({} total, page {page}):",
        result.total
    );
    for hit in &result.results {
        let version = hit.latest_version.as_deref().unwrap_or("?");
        let downloads = hit
            .downloads
            .map(|n| format!(" ({n} downloads)"))
            .unwrap_or_default();
        match hit.description.as_deref() {
            None | Some("") => println!("  {}@{version}{downloads}", hit.name),
            Some(description) => println!("  {}@{version} — {description}{downloads}", hit.name),
        }
    }
}

/// The installed packages whose name contains `query`, for when the registry
/// cannot be asked.
fn search_cache(registry: &registry::Registry, query: &str) -> client::SearchResult {
    let query = query.to_lowercase();
    let results: Vec<_> = registry
        .list_packages()
        .into_iter()
        .filter(|package| package.name.to_lowercase().contains(&query))
        .map(|package| client::SearchHit {
            name: package.name,
            description: None,
            latest_version: Some(package.version),
            downloads: None,
        })
        .collect();
    client::SearchResult {
        total: results.len(),
        results,
    }
}

/// Print info for `package` from a non-empty set of registry index entries,
/// picking the highest semver version. Shared by `cmd_info`'s named- and
/// default-registry branches so the two print identically apart from the
/// `source:` line.
/// `hew pkg info --format json` for a package only the local cache has.
fn print_cached_package_json(package: &str, installed: &[&registry::InstalledPackage]) {
    let mut versions: Vec<_> = installed
        .iter()
        .map(|p| (semver::Version::parse(&p.version).ok(), p))
        .collect();
    versions.sort_by(|(left, _), (right, _)| left.cmp(right));
    let newest = versions.last().map(|(_, package)| *package);
    let manifest = newest.and_then(|p| manifest::parse_manifest(&p.path.join("hew.toml")).ok());
    let dependencies: Vec<_> = manifest
        .iter()
        .flat_map(|m| &m.dependencies)
        .map(|(name, spec)| json!({"name": name, "requirement": spec.version_req()}))
        .collect();
    let document = json!({
        "schema": "hew.package/1",
        "name": package,
        "version": newest.map(|p| &p.version),
        "source": "cache",
        "description": manifest.as_ref().and_then(|m| m.package.description.as_ref()),
        "license": manifest.as_ref().and_then(|m| m.package.license.as_ref()),
        "dependencies": dependencies,
        "versions": versions.iter().map(|(_, p)| &p.version).collect::<Vec<_>>(),
    });
    println!("{document}");
}

fn print_remote_package_info(
    package: &str,
    entries: Vec<index::IndexEntry>,
    registry_name: Option<&str>,
    format: FormatArgs,
) {
    let mut versions: Vec<_> = entries
        .iter()
        .map(|entry| (semver::Version::parse(&entry.vers).ok(), entry.vers.clone()))
        .collect();
    versions.sort();
    let Some(latest) = entries.into_iter().max_by(|left, right| {
        let left_version =
            semver::Version::parse(&left.vers).unwrap_or_else(|_| semver::Version::new(0, 0, 0));
        let right_version =
            semver::Version::parse(&right.vers).unwrap_or_else(|_| semver::Version::new(0, 0, 0));
        left_version.cmp(&right_version)
    }) else {
        failure::exit(
            Kind::PackageNotFound,
            format!("package `{package}` not found in registry"),
        );
    };
    if format.is_json() {
        let dependencies: Vec<_> = latest
            .deps
            .iter()
            .map(|dep| json!({"name": dep.name, "requirement": dep.req}))
            .collect();
        let document = json!({
            "schema": "hew.package/1",
            "name": latest.name,
            "version": latest.vers,
            "source": "registry",
            "registry": registry_name,
            "checksum": latest.cksum,
            "dependencies": dependencies,
            "versions": versions.iter().map(|(_, version)| version).collect::<Vec<_>>(),
        });
        println!("{document}");
        return;
    }
    println!("{}@{}", latest.name, latest.vers);
    match registry_name {
        Some(name) => println!("  source: registry `{name}`"),
        None => println!("  source: default registry"),
    }
    println!("  checksum: {}", latest.cksum);
    if !latest.deps.is_empty() {
        println!("  dependencies:");
        for dep in latest.deps {
            println!("    {} {}", dep.name, dep.req);
        }
    }
}

fn cmd_info(
    package: &str,
    registry: &registry::Registry,
    registry_name: Option<&str>,
    format: FormatArgs,
) {
    if let Some(registry_name) = registry_name {
        let api_client = make_client(Some(registry_name));
        match api_client.get_package(package) {
            Ok(entries) if !entries.is_empty() => {
                print_remote_package_info(package, entries, Some(registry_name), format);
            }
            Ok(_) => {
                failure::exit(
                    Kind::PackageNotFound,
                    format!("package `{package}` not found in registry `{registry_name}`"),
                );
            }
            Err(e) => {
                failure::exit(Kind::from(&e), e);
            }
        }
        return;
    }

    // No `-r`: ask the default registry first, mirroring cmd_search's
    // client-first shape, and fall back to the local cache only when the
    // remote lookup itself fails (network, timeout, …) rather than
    // treating "not found remotely" and "registry unreachable" alike.
    let api_client = make_client(None);
    match api_client.get_package(package) {
        Ok(entries) if !entries.is_empty() => {
            print_remote_package_info(package, entries, None, format);
            return;
        }
        Ok(_) => {
            // Not found on the default registry: fall through to the
            // local cache below before giving up.
        }
        Err(e) => {
            eprintln!("warning: remote lookup failed: {e}");
            eprintln!("Falling back to local cache.");
        }
    }

    let packages = registry.list_packages();
    let versions: Vec<_> = packages.iter().filter(|p| p.name == package).collect();

    if versions.is_empty() {
        failure::exit(
            Kind::PackageNotFound,
            format!("package `{package}` not found in registry"),
        );
    }

    if format.is_json() {
        print_cached_package_json(package, &versions);
        return;
    }

    let latest = versions
        .iter()
        .filter_map(|p| {
            semver::Version::parse(&p.version)
                .ok()
                .map(|v| (v, &p.path))
        })
        .max_by(|(a, _), (b, _)| a.cmp(b));

    let Some((latest_ver, latest_path)) = latest else {
        let pkg = versions.last().unwrap();
        println!("{package}@{}", pkg.version);
        return;
    };

    let manifest_path = latest_path.join("hew.toml");
    if let Ok(m) = manifest::parse_manifest(&manifest_path) {
        println!("{}", m.package.name);
        println!("  version: {latest_ver}");
        if let Some(desc) = &m.package.description {
            println!("  description: {desc}");
        }
        if let Some(authors) = &m.package.authors {
            if !authors.is_empty() {
                println!("  authors: {}", authors.join(", "));
            }
        }
        if let Some(license) = &m.package.license {
            println!("  license: {license}");
        }
        if !m.dependencies.is_empty() {
            println!("  dependencies:");
            for (dep, spec) in &m.dependencies {
                println!("    {dep} = \"{}\"", spec.version_req());
            }
        }
    } else {
        println!("{package}@{latest_ver}");
    }

    if versions.len() > 1 {
        let mut all_vers: Vec<_> = versions
            .iter()
            .filter_map(|p| semver::Version::parse(&p.version).ok())
            .collect();
        all_vers.sort();
        let ver_strs: Vec<String> = all_vers.iter().map(ToString::to_string).collect();
        println!("  available versions: {}", ver_strs.join(", "));
    }
}

/// A dependency of the package, and what it depends on in turn.
struct TreeNode {
    name: String,
    requirement: String,
    /// `None` when no installed version satisfies the requirement.
    version: Option<String>,
    /// The local directory it is built from, relative to the package.
    path: Option<String>,
    dependencies: Vec<TreeNode>,
}

impl TreeNode {
    fn json(&self) -> serde_json::Value {
        json!({
            "name": self.name,
            "requirement": self.requirement,
            "version": self.version,
            "path": self.path,
            "dependencies": self.dependencies.iter().map(Self::json).collect::<Vec<_>>(),
        })
    }

    fn print(&self, indent: &str, last: bool) {
        let branch = if last { "└── " } else { "├── " };
        let resolved = self.version.as_ref().unwrap_or(&self.requirement);
        let source = self
            .path
            .as_ref()
            .map_or_else(String::new, |path| format!(" ({path})"));
        println!("{indent}{branch}{}@{resolved}{source}", self.name);
        let indent = format!("{indent}{}", if last { "    " } else { "│   " });
        for (index, node) in self.dependencies.iter().enumerate() {
            node.print(&indent, index + 1 == self.dependencies.len());
        }
    }
}

/// Reads the dependency tree of one package from its lock and what is
/// installed.
struct TreeReader<'a> {
    root: &'a Path,
    locked: Vec<lockfile::LockedPackage>,
    registry: &'a registry::Registry,
    /// The packages above the one being read, so that a cycle ends.
    above: Vec<String>,
}

impl TreeReader<'_> {
    fn nodes(&mut self, m: &manifest::HewManifest) -> Vec<TreeNode> {
        m.dependencies
            .iter()
            .map(|(name, spec)| self.node(name, spec.version_req()))
            .collect()
    }

    fn node(&mut self, name: &str, requirement: &str) -> TreeNode {
        // The lock knows path, workspace and named-registry packages too.
        let locked = self.locked.iter().find(|entry| entry.name == name);
        let path = locked.and_then(|entry| entry.path.clone());
        let version = locked.map(|entry| entry.version.clone()).or_else(|| {
            match resolver::resolve_version(name, requirement, self.registry) {
                Ok(version) => Some(version),
                Err(resolver::ResolveError::NoMatchingVersion { .. }) => None,
                Err(error) => failure::exit(
                    Kind::Dependencies,
                    format!("dependency {name}@{requirement}: {error}"),
                ),
            }
        });
        let manifest = crate::paths::package_link(&project_packages_path(self.root), name)
            .ok()
            .filter(|link| link.join("hew.toml").is_file())
            .unwrap_or_else(|| {
                self.registry.package_dir_for(
                    &config::default_registry_identity(),
                    name,
                    version.as_deref().unwrap_or(requirement),
                )
            })
            .join("hew.toml");
        let mut dependencies = Vec::new();
        if !self.above.iter().any(|above| above == name) {
            if let Ok(manifest) = manifest::parse_manifest(&manifest) {
                self.above.push(name.to_string());
                dependencies = self.nodes(&manifest);
                self.above.pop();
            }
        }
        TreeNode {
            name: name.to_string(),
            requirement: requirement.to_string(),
            version,
            path,
            dependencies,
        }
    }
}

fn cmd_tree(registry: &registry::Registry, format: FormatArgs) {
    let root = package_root_or_exit();
    let m = manifest_or_exit(&root.join("hew.toml"));
    let locked = lockfile::read_lockfile(&root.join(crate::project::LOCK_FILE))
        .map(|lock| lock.packages)
        .unwrap_or_default();
    let nodes = TreeReader {
        root: &root,
        locked,
        registry,
        above: Vec::new(),
    }
    .nodes(&m);

    if format.is_json() {
        let document = json!({
            "schema": "hew.tree/1",
            "name": m.package.name,
            "version": m.package.version,
            "dependencies": nodes.iter().map(TreeNode::json).collect::<Vec<_>>(),
        });
        println!("{document}");
        return;
    }

    println!("{} v{}", m.package.name, m.package.version);
    if nodes.is_empty() {
        println!("  (no dependencies)");
    }
    for (index, node) in nodes.iter().enumerate() {
        node.print("", index + 1 == nodes.len());
    }
}

/// Move the locked packages, or only `package`, to the newest versions that
/// the requirements admit. `hew.toml` stays as it is.
fn cmd_update(
    package: Option<&str>,
    registry: &registry::Registry,
    cfg: &config::PkgConfig,
    native_target: &str,
    allow_unsigned: bool,
) {
    let mut found = package.is_none();
    let mut changes = BTreeSet::new();
    for root in package_roots_or_exit() {
        let m = manifest_or_exit(&root.join(crate::project::MANIFEST_FILE));
        let before = locked_versions(&root);
        if let Some(package) = package {
            if !m.dependencies.contains_key(package) && !before.contains_key(package) {
                continue;
            }
            found = true;
        }
        let sources = workspace_sources(registry_sources_or_exit(cfg, None), &root)
            .unwrap_or_else(|error| failure::exit(Kind::Manifest, error));
        let sources = match package {
            Some(package) => keep_locked(sources, &root, Some(package)),
            None => sources,
        };
        let mode = InstallMode {
            lock: LockUse::Resolve,
            offline: false,
            allow_unsigned,
            write_lock: true,
            progress: Progress::Stderr,
        };
        install_dependencies(&root, &m, registry, &sources, mode, Some(native_target))
            .unwrap_or_else(|error| error.exit());
        changes.extend(lock_changes(&before, &locked_versions(&root)));
    }
    if let (Some(package), false) = (package, found) {
        failure::exit(
            Kind::PackageNotFound,
            format!("`{package}` is not a dependency"),
        );
    }
    if changes.is_empty() {
        println!("Everything is up to date.");
    }
    for change in changes {
        println!("{change}");
    }
}

/// The version of each package in the `hew.lock` in `root`; none without one.
fn locked_versions(root: &Path) -> BTreeMap<String, String> {
    lockfile::read_lockfile(&root.join(crate::project::LOCK_FILE))
        .map(|lock| {
            let packages = lock.packages.into_iter();
            packages.map(|entry| (entry.name, entry.version)).collect()
        })
        .unwrap_or_default()
}

fn lock_changes(
    before: &BTreeMap<String, String>,
    after: &BTreeMap<String, String>,
) -> Vec<String> {
    let moved = after
        .iter()
        .filter_map(|(name, new)| match before.get(name) {
            Some(old) if old == new => None,
            Some(old) => Some(format!("Updated {name} {old} \u{2192} {new}")),
            None => Some(format!("Added {name} {new}")),
        });
    let removed = before
        .iter()
        .filter(|(name, _)| !after.contains_key(*name))
        .map(|(name, old)| format!("Removed {name} {old}"));
    moved.chain(removed).collect()
}

fn cmd_remove(package: &str) {
    let cwd = package_root_or_exit();
    let manifest_path = cwd.join("hew.toml");

    match manifest::remove_dependency(&manifest_path, package) {
        Ok(true) => {
            let link = match crate::paths::package_link(&project_packages_path(&cwd), package) {
                Ok(link) => link,
                Err(e) => {
                    eprintln!("warning: could not remove local materialization for {package}: {e}");
                    println!("Removed {package} from hew.toml");
                    return;
                }
            };
            let packages = project_packages_path(&cwd);
            if let Some(outer) = crate::paths::linked_package_above(&packages, &link) {
                eprintln!(
                    "warning: left {} alone: it is inside {outer}, a path dependency's source",
                    link.display()
                );
            } else if std::fs::symlink_metadata(&link).is_ok() {
                if let Err(e) = crate::atomic_fs::remove_entry(&link) {
                    eprintln!("warning: could not remove {}: {e}", link.display());
                }
            }
            println!("Removed {package} from hew.toml");
        }
        Ok(false) => {
            failure::exit(
                Kind::PackageNotFound,
                format!("`{package}` is not a dependency"),
            );
        }
        Err(e) => {
            failure::exit(Kind::Manifest, e);
        }
    }
}

/// Collect every manifest-level problem: malformed package identity plus any
/// dependency requirement the registry cannot satisfy.
fn collect_manifest_issues(
    m: &manifest::HewManifest,
    root: &Path,
    registry: &registry::Registry,
    sources: &resolver::RegistrySources,
) -> Vec<String> {
    let mut issues = Vec::new();

    if let Err(issue) = crate::package_name::check_importable(&m.package.name) {
        issues.push(issue);
    }

    if semver::Version::parse(&m.package.version).is_err() {
        issues.push(format!(
            "invalid version `{}`: must be valid semver (e.g. 1.0.0)",
            m.package.version
        ));
    }

    if let Err(issue) = manifest::check_compiler_range(&m.package) {
        issues.push(issue);
    }

    if let Err(issue) = crate::native::check_crate_shape(root, m) {
        issues.push(issue);
    }

    let packages = project_packages_path(root);
    for (name, spec) in &m.dependencies {
        let req = spec.version_req();
        // The copy a build uses answers for a registry package; the package
        // cache need not still hold it.
        let from_registry = matches!(spec, manifest::DepSpec::Version(_))
            || matches!(spec, manifest::DepSpec::Table(table) if table.path.is_none());
        if from_registry
            && sources.workspace_member(name).is_none()
            && installed_package_admits(&packages, name, req)
        {
            continue;
        }
        if let Err(e) = resolver::resolve_dependency_from_root(
            &m.package.name,
            name,
            spec,
            root,
            registry,
            sources,
        ) {
            issues.push(format!("dependency {name}@{req}: {e}"));
        }
    }

    issues
}

/// A dependency in `hew pkg outdated`.
struct Listed<'a> {
    name: &'a str,
    requirement: &'a str,
    locked: Option<String>,
    /// The newest version that the requirement admits.
    compatible: Option<String>,
    latest: Option<String>,
    /// Where a local package is. It is always the one in its directory.
    path: Option<String>,
}

impl Listed<'_> {
    fn outdated(&self) -> bool {
        self.latest.is_some() && self.latest.as_ref() != self.current()
    }

    fn current(&self) -> Option<&String> {
        self.locked.as_ref().or(self.compatible.as_ref())
    }

    fn status(&self) -> String {
        if let Some(path) = &self.path {
            format!("local ({path})")
        } else if self.latest.is_none() {
            "not in the registry".to_owned()
        } else if self.compatible.is_some() && self.compatible.as_ref() != self.current() {
            format!("`hew update {}`", self.name)
        } else if self.outdated() {
            format!("newer than `{}` admits", self.requirement)
        } else {
            "up to date".to_owned()
        }
    }
}

fn cmd_outdated(format: FormatArgs) {
    let root = package_root_or_exit();
    let m = manifest_or_exit(&root.join(crate::project::MANIFEST_FILE));
    let members = workspace_sources(resolver::RegistrySources::default_source(), &root)
        .unwrap_or_else(|error| failure::exit(Kind::Manifest, error))
        .workspace_lock_paths(&root);
    let locked = locked_versions(&root);
    let rows: Vec<_> = m
        .dependencies
        .iter()
        .map(|(name, spec)| list_dependency(name, spec, &members, &locked))
        .collect::<Result<_, _>>()
        .unwrap_or_else(|error: Failure| error.exit());
    if format.is_json() {
        let dependencies: Vec<_> = rows
            .iter()
            .map(|row| {
                json!({
                    "name": row.name,
                    "requirement": row.requirement,
                    "locked": row.locked,
                    "compatible": row.compatible,
                    "latest": row.latest,
                    "outdated": row.outdated(),
                    "path": row.path,
                })
            })
            .collect();
        println!(
            "{}",
            json!({"schema": "hew.outdated/1", "dependencies": dependencies})
        );
        return;
    }
    if rows.is_empty() {
        println!("No dependencies.");
        return;
    }
    let width = rows
        .iter()
        .map(|row| row.name.len())
        .max()
        .unwrap_or(0)
        .max(7);
    println!(
        "{:<width$}  {:<11}  {:<10}  {:<10}  {:<10}  Status",
        "Package", "Requirement", "Locked", "Compatible", "Latest"
    );
    for row in &rows {
        let version = |version: &Option<String>| version.clone().unwrap_or_else(|| "-".to_owned());
        println!(
            "{:<width$}  {:<11}  {:<10}  {:<10}  {:<10}  {}",
            row.name,
            row.requirement,
            version(&row.locked),
            version(&row.compatible),
            version(&row.latest),
            row.status()
        );
    }
}

/// Look up the versions of the dependency `name`, in its registry unless it is
/// a local package.
fn list_dependency<'a>(
    name: &'a str,
    spec: &'a manifest::DepSpec,
    members: &BTreeMap<String, String>,
    locked: &BTreeMap<String, String>,
) -> Result<Listed<'a>, Failure> {
    let (path, registry) = match spec {
        manifest::DepSpec::Table(table) if table.path.is_some() => (table.path.clone(), None),
        manifest::DepSpec::Table(table) if table.registry.is_some() => {
            (None, table.registry.as_deref())
        }
        _ => (members.get(name).cloned(), None),
    };
    let mut row = Listed {
        name,
        requirement: spec.version_req(),
        locked: locked.get(name).cloned(),
        compatible: None,
        latest: None,
        path,
    };
    if row.path.is_some() {
        return Ok(row);
    }
    let entries = match make_client(registry).get_package(name) {
        Ok(entries) => entries,
        Err(error) if Kind::from(&error) == Kind::PackageNotFound => return Ok(row),
        Err(error) => return Err(Failure::new(Kind::from(&error), error)),
    };
    let newest = |requirement: &str| {
        // A version that excludes this compiler is no use to this project.
        resolver::resolve_version_from_entries(&entries, requirement)
            .ok()
            .flatten()
            .map(|entry| entry.version)
    };
    row.compatible = newest(row.requirement);
    row.latest = newest("*");
    Ok(row)
}

fn cmd_login() {
    let api_client = client::RegistryClient::new();
    let device = match api_client.login_device() {
        Ok(d) => d,
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    };

    println!("Open this URL in your browser:");
    println!("  {}", device.verification_uri);
    println!();
    println!("Enter code: {}", device.user_code);
    println!();
    println!("Waiting for authorization...");

    let interval = std::time::Duration::from_secs(device.interval.max(5));
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(device.expires_in);

    loop {
        std::thread::sleep(interval);
        if std::time::Instant::now() > deadline {
            failure::exit(Kind::Registry, "authorization timed out");
        }

        match api_client.login_token(&device.device_code) {
            Ok(resp) => {
                if let Some(token) = resp.token {
                    let cred_path = credentials::credentials_path();
                    if let Err(e) = credentials::update_default_credentials(
                        &cred_path,
                        credentials::Credentials {
                            token,
                            github_user: resp.github_user.clone(),
                        },
                    ) {
                        failure::exit(Kind::File, e);
                    }
                    let user = resp.github_user.as_deref().unwrap_or("unknown");
                    println!("Logged in as {user}");
                    return;
                }
                if resp.error.as_deref() != Some("authorization_pending") {
                    failure::exit(
                        Kind::Registry,
                        resp.error.unwrap_or_else(|| "unknown error".to_string()),
                    );
                }
            }
            Err(e) => {
                failure::exit(Kind::from(&e), e);
            }
        }
    }
}

fn cmd_logout() {
    let cred_path = credentials::credentials_path();
    if cred_path.exists() {
        if let Err(e) = std::fs::remove_file(&cred_path) {
            failure::exit(Kind::File, e);
        }
        println!("Logged out.");
    } else {
        println!("Not logged in.");
    }
}

fn cmd_key_generate() {
    let key_dir = signing::default_key_dir();
    let secret_path = key_dir.join("id_ed25519");

    if secret_path.exists() {
        Failure::new(Kind::Command, format!("key already exists at {}",
            secret_path.display())).help("run `hew pkg key register` to register it with the registry, or remove it first to generate another").exit();
    }

    let keypair = signing::KeyPair::generate();
    if let Err(e) = signing::save_keypair(&key_dir, &keypair) {
        failure::exit(Kind::File, e);
    }

    println!("Generated Ed25519 signing key:");
    println!("  Private: {}", secret_path.display());
    println!("  Public:  {}", key_dir.join("id_ed25519.pub").display());
    println!("  Fingerprint: {}", keypair.fingerprint());

    // Try to register the key with the registry. A generated key is usable
    // for local work without registration, so a failure here is reported and
    // recovered with `hew pkg key register` rather than losing the new key.
    let cred_path = credentials::credentials_path();
    if let Ok(token) = resolve_registry_token(&cred_path, None) {
        match register_signing_key(None, token, &keypair.public_key_base64()) {
            Ok(fp) => println!("Key registered with registry (fingerprint: {fp})"),
            Err(e) => {
                eprintln!("warning: could not register key with registry: {e}");
                eprintln!("Run `hew pkg key register` once the registry is reachable.");
            }
        }
    } else {
        println!("Run `hew pkg login`, then `hew pkg key register`, to register this key.");
    }
}

/// Send a public key to a registry's key endpoint.
///
/// The one path by which a signing key becomes known to a registry: `hew pkg key
/// generate` calls it for a key it just created, `hew pkg key register` calls it
/// for a key that already exists on disk.
fn register_signing_key(
    registry_name: Option<&str>,
    token: String,
    public_key_b64: &str,
) -> Result<String, client::ApiError> {
    let api_client = match registry_name {
        Some(name) => {
            let remote = resolve_named_registry_or_exit(name);
            client::RegistryClient::with_url(remote.api)
        }
        None => client::RegistryClient::new(),
    }
    .with_token(token);
    api_client.register_key(public_key_b64)
}

/// Register the signing key already on disk with the registry.
///
/// Publishing signs with `~/.hew/keys/id_ed25519`, and the registry rejects a
/// signature from a key it does not know; generating a new key instead would
/// invalidate every signature the old key made.
fn cmd_key_register(registry_name: Option<&str>) {
    let key_dir = signing::default_key_dir();
    let keypair = match signing::load_keypair(&key_dir) {
        Ok(kp) => kp,
        Err(e) => {
            failure::exit(Kind::File, e);
        }
    };

    if let Some(name) = registry_name {
        resolve_named_registry_or_exit(name);
    }
    let cred_path = credentials::credentials_path();
    let token = resolve_registry_token(&cred_path, registry_name).unwrap_or_else(|err| match err {
        credentials::CredentialError::NotLoggedIn => not_logged_in(),
        credentials::CredentialError::Parse(_) | credentials::CredentialError::Io(_) => {
            failure::exit(Kind::File, err)
        }
    });

    match register_signing_key(registry_name, token, &keypair.public_key_base64()) {
        Ok(fp) => println!("Key registered with registry (fingerprint: {fp})"),
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    }
}

fn cmd_key_list() {
    let key_dir = signing::default_key_dir();
    let pub_path = key_dir.join("id_ed25519.pub");

    if !pub_path.exists() {
        println!("No signing keys found.");
        println!("Run `hew pkg key generate` to create one.");
        return;
    }

    match signing::load_keypair(&key_dir) {
        Ok(kp) => {
            println!("Ed25519 signing key:");
            println!("  Path:        {}", key_dir.display());
            println!("  Fingerprint: {}", kp.fingerprint());
            println!("  Public key:  {}", kp.public_key_base64());
        }
        Err(e) => {
            failure::exit(Kind::File, e);
        }
    }
}

fn cmd_registry_key() {
    let api_client = client::RegistryClient::new();
    match api_client.get_registry_key() {
        Ok(key) => {
            println!("Registry signing key:");
            println!("  Key ID:     {}", key.key_id);
            println!("  Algorithm:  {}", key.algorithm);
            println!("  Public key: {}", key.public_key);
        }
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    }
}

fn cmd_key_info(fingerprint: &str) {
    let api_client = client::RegistryClient::new();
    match api_client.get_public_key(fingerprint) {
        Ok(key) => {
            println!("Signing key:");
            println!("  Fingerprint:  {}", key.fingerprint);
            println!("  Key type:     {}", key.key_type);
            println!("  Public key:   {}", key.public_key);
            println!("  GitHub user:  {}", key.github_user);
            println!("  GitHub ID:    {}", key.github_id);
        }
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    }
}

fn cmd_namespace_info(prefix: &str) {
    let api_client = client::RegistryClient::new();
    match api_client.get_namespace(prefix) {
        Ok(info) => {
            println!("Namespace `{}`:", info.prefix);
            println!("  Owner:  {}", info.owner);
            println!("  Source: {}", info.source);
        }
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    }
}

fn cmd_namespace_register(prefix: &str) {
    let cred_path = credentials::credentials_path();
    let Ok(token) = credentials::get_token(&cred_path) else {
        not_logged_in();
    };

    let api_client = client::RegistryClient::new().with_token(token);
    match api_client.register_namespace(prefix) {
        Ok(()) => println!("Registered namespace `{prefix}`"),
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    }
}

fn cmd_yank(version: &str, reason: Option<&str>, undo: bool) {
    let cwd = package_root_or_exit();
    let manifest_path = cwd.join("hew.toml");
    let m = manifest_or_exit(&manifest_path);

    let cred_path = credentials::credentials_path();
    let Ok(token) = credentials::get_token(&cred_path) else {
        not_logged_in();
    };

    let yanked = !undo;
    let api_client = client::RegistryClient::new().with_token(token);
    match api_client.yank(&m.package.name, version, yanked, reason) {
        Ok(()) => {
            if yanked {
                println!("Yanked {}@{}", m.package.name, version);
            } else {
                println!("Unyanked {}@{}", m.package.name, version);
            }
        }
        Err(e) => {
            failure::exit(Kind::from(&e), e);
        }
    }
}

fn cmd_deprecate(
    package: Option<&str>,
    message: Option<&str>,
    successor: Option<&str>,
    undo: bool,
) {
    let name = if let Some(pkg) = package {
        pkg.to_string()
    } else {
        manifest_or_exit(&package_root_or_exit().join("hew.toml"))
            .package
            .name
    };

    let cred_path = credentials::credentials_path();
    let Ok(token) = credentials::get_token(&cred_path) else {
        not_logged_in();
    };

    let api_client = client::RegistryClient::new().with_token(token);

    if undo {
        match api_client.set_deprecation(&name, false, None, None) {
            Ok(()) => println!("Undid deprecation of {name}"),
            Err(e) => {
                failure::exit(Kind::from(&e), e);
            }
        }
    } else {
        match api_client.deprecate(&name, message, successor) {
            Ok(()) => {
                print!("Deprecated {name}");
                if let Some(succ) = successor {
                    print!(" (successor: {succ})");
                }
                println!();
            }
            Err(e) => {
                failure::exit(Kind::from(&e), e);
            }
        }
    }
}

// ── index subcommand ────────────────────────────────────────────────────────

fn cmd_index_sync() {
    let index_dir = config::local_index_path();

    if index_dir.join(".git").exists() {
        eprintln!("Updating local index...");
        let status = std::process::Command::new("git")
            .args(["pull", "--ff-only"])
            .current_dir(&index_dir)
            .status();
        match status {
            Ok(s) if s.success() => eprintln!("Index updated."),
            Ok(s) => failure::exit(
                Kind::Registry,
                format!("git pull failed (exit {})", s.code().unwrap_or(-1)),
            ),
            Err(e) => {
                failure::exit(Kind::Registry, e);
            }
        }
    } else {
        eprintln!("Cloning registry index...");
        if let Some(parent) = index_dir.parent() {
            let _ = std::fs::create_dir_all(parent);
        }
        let status = std::process::Command::new("git")
            .args([
                "clone",
                "--depth=1",
                config::DEFAULT_REGISTRY_INDEX,
                &index_dir.to_string_lossy(),
            ])
            .status();
        match status {
            Ok(s) if s.success() => eprintln!("Index cloned to {}", index_dir.display()),
            Ok(s) => failure::exit(
                Kind::Registry,
                format!("git clone failed (exit {})", s.code().unwrap_or(-1)),
            ),
            Err(e) => {
                failure::exit(Kind::Registry, e);
            }
        }
    }

    if let Err(e) = index::validate_index_root(&index_dir) {
        failure::exit(Kind::Registry, e);
    }
}

fn cmd_index_resolve(package: &str, version_req: &str) {
    let index_dir = config::local_index_path();
    if !index_dir.exists() {
        Failure::new(Kind::File, "local index not found")
            .help("run `hew pkg index sync` first")
            .exit();
    }

    match index::resolve_from_index(&index_dir, package, version_req) {
        Ok(Some(entry)) => {
            println!("{} v{}", entry.name, entry.vers);
            println!("  checksum: {}", entry.cksum);
            if !entry.deps.is_empty() {
                println!("  dependencies:");
                for dep in &entry.deps {
                    println!("    {} {}", dep.name, dep.req);
                }
            }
        }
        Ok(None) => {
            failure::exit(
                Kind::PackageNotFound,
                format!("No version of {package} matches {version_req}"),
            );
        }
        Err(e) => {
            failure::exit(Kind::Command, e);
        }
    }
}

fn cmd_index_list(package: &str) {
    let index_dir = config::local_index_path();
    if !index_dir.exists() {
        Failure::new(Kind::File, "local index not found")
            .help("run `hew pkg index sync` first")
            .exit();
    }

    let deprecation_path = match index::checked_deprecation_path(package) {
        Ok(rel) => index_dir.join(rel),
        Err(error) => failure::exit(Kind::Usage, error),
    };
    if let Ok(content) = std::fs::read_to_string(&deprecation_path) {
        if let Ok(info) = serde_json::from_str::<index::DeprecationInfo>(&content) {
            if info.deprecated {
                eprint!("warning: {package} is deprecated");
                if let Some(ref msg) = info.message {
                    eprint!(" — {msg}");
                }
                if let Some(ref succ) = info.successor {
                    eprint!(" (use {succ} instead)");
                }
                eprintln!();
            }
        }
    }

    match index::read_index_entries(&index_dir, package) {
        Ok(entries) if entries.is_empty() => {
            failure::exit(
                Kind::PackageNotFound,
                format!("No entries found for {package}"),
            );
        }
        Ok(entries) => {
            println!("{package} — {} version(s):", entries.len());
            for entry in &entries {
                let status = if entry.yanked.is_tombstoned() {
                    " (tombstoned)"
                } else if entry.yanked.is_yanked() {
                    " (yanked)"
                } else {
                    ""
                };
                println!("  v{}{status}", entry.vers);
            }
        }
        Err(e) => {
            failure::exit(Kind::Command, e);
        }
    }
}

// ── helpers ──────────────────────────────────────────────────────────────────

fn project_packages_path(cwd: &Path) -> PathBuf {
    cwd.join(".hew").join("packages")
}

#[derive(Debug, Clone, Copy)]
enum LocalPackageMaterialization {
    Linked,
    Copied,
}

impl LocalPackageMaterialization {
    fn verb(self) -> &'static str {
        match self {
            Self::Linked => "linked",
            Self::Copied => "copied",
        }
    }
}

/// Link the path dependency at `target` into `link`. On Windows a junction
/// cannot reach a network share or live on a FAT or exFAT volume; there the
/// package is copied instead, so a project kept on a share still installs.
fn replace_local_package_materialization(
    link: &Path,
    target: &Path,
) -> std::io::Result<LocalPackageMaterialization> {
    match replace_local_package_link(link, target) {
        Ok(()) => Ok(LocalPackageMaterialization::Linked),
        #[cfg(windows)]
        Err(error) if error.kind() == std::io::ErrorKind::Unsupported => {
            replace_local_package_copy(link, target)?;
            Ok(LocalPackageMaterialization::Copied)
        }
        Err(error) => Err(error),
    }
}

fn replace_registry_package_copy_verified(
    destination: &Path,
    source: &Path,
    expected_checksum: &str,
) -> std::io::Result<LocalPackageMaterialization> {
    if !source.is_dir() {
        return Err(std::io::Error::new(
            std::io::ErrorKind::NotFound,
            format!("{} is not an installed package directory", source.display()),
        ));
    }
    let parent = destination.parent().ok_or_else(|| {
        std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            format!("{} has no parent directory", destination.display()),
        )
    })?;
    std::fs::create_dir_all(parent)?;
    let file_name = destination.file_name().ok_or_else(|| {
        std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            format!("{} has no final path component", destination.display()),
        )
    })?;
    if is_current_registry_copy(destination, source, expected_checksum) {
        return Ok(LocalPackageMaterialization::Copied);
    }
    let staged = unique_materialization_path(destination, "copy")?;
    if let Err(error) = copy_dir(source, &staged) {
        let _ = crate::atomic_fs::remove_entry(&staged);
        return Err(error);
    }
    let staged_checksum = checksum::compute_dir_checksum(&staged)?;
    if staged_checksum != expected_checksum {
        let _ = crate::atomic_fs::remove_entry(&staged);
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            format!(
                "copied registry package checksum mismatch for {}",
                file_name.to_string_lossy()
            ),
        ));
    }
    replace_directory_coherently(&staged, destination)?;
    let installed_checksum = checksum::compute_dir_checksum(destination)?;
    if installed_checksum != expected_checksum {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            format!(
                "materialized registry package checksum mismatch for {}",
                destination.display()
            ),
        ));
    }
    Ok(LocalPackageMaterialization::Copied)
}

/// Whether `destination` already holds the package at `source`. Replacing such
/// a copy would only delete its `target` folder, and with it the Rust code that
/// earlier builds compiled there.
fn is_current_registry_copy(destination: &Path, source: &Path, expected_checksum: &str) -> bool {
    // The checksum leaves out the registry's own files, which a build verifies.
    let same_file = |name: &str| {
        let read = |dir: &Path| match std::fs::read(dir.join(name)) {
            Ok(bytes) => Some(Some(bytes)),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Some(None),
            Err(_) => None,
        };
        read(source).is_some_and(|bytes| read(destination) == Some(bytes))
    };
    std::fs::symlink_metadata(destination).is_ok_and(|entry| entry.is_dir())
        && checksum::compute_dir_checksum(destination).is_ok_and(|sum| sum == expected_checksum)
        && same_file(crate::package_fs::CACHE_METADATA_FILE)
        && same_file(crate::package_fs::CACHE_ARCHIVE_FILE)
}

fn unique_materialization_path(path: &Path, purpose: &str) -> std::io::Result<PathBuf> {
    let name = path.file_name().ok_or_else(|| {
        std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            format!("{} has no final path component", path.display()),
        )
    })?;
    for counter in 0..100_u32 {
        let candidate = path.with_file_name(format!(
            ".{}.{}-{}-{counter}",
            name.to_string_lossy(),
            purpose,
            std::process::id()
        ));
        match std::fs::symlink_metadata(&candidate) {
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                return Ok(candidate);
            }
            Ok(_) => {}
            Err(error) => return Err(error),
        }
    }
    Err(std::io::Error::new(
        std::io::ErrorKind::AlreadyExists,
        format!("cannot allocate staging path for {}", path.display()),
    ))
}

fn replace_directory_coherently(staged: &Path, destination: &Path) -> std::io::Result<()> {
    match std::fs::symlink_metadata(destination) {
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            return std::fs::rename(staged, destination);
        }
        Err(error) => return Err(error),
        Ok(_) => {}
    }

    let backup = unique_materialization_path(destination, "previous")?;
    std::fs::rename(destination, &backup)?;
    if let Err(error) = std::fs::rename(staged, destination) {
        let rollback = std::fs::rename(&backup, destination);
        return match rollback {
            Ok(()) => Err(error),
            Err(rollback_error) => Err(std::io::Error::other(format!(
                "cannot install {}: {error}; rollback also failed: {rollback_error}",
                destination.display()
            ))),
        };
    }
    crate::atomic_fs::remove_entry(&backup)
}

/// Point `link` at the local package directory `target`. An earlier link
/// or copy there is replaced all at once or not at all: on failure the
/// previous entry is back in place. Only the link is ever removed, never
/// what it points to.
fn replace_local_package_link(link: &Path, target: &Path) -> std::io::Result<()> {
    let existing = std::fs::symlink_metadata(link);
    if let Ok(metadata) = &existing {
        if metadata.file_type().is_symlink()
            && std::fs::canonicalize(target)
                .is_ok_and(|target| std::fs::canonicalize(link).is_ok_and(|link| link == target))
        {
            return Ok(());
        }
    }
    let staged = unique_materialization_path(link, "link")?;
    crate::atomic_fs::create_dir_link(target, &staged)?;
    // Renaming a link over a link or file replaces it in one step on Unix.
    // Windows cannot rename over a directory, which a junction is, so the
    // old entry is moved aside first and restored if the swap fails.
    let replaced = match existing {
        #[cfg(unix)]
        Ok(metadata) if !metadata.is_dir() => std::fs::rename(&staged, link),
        _ => replace_directory_coherently(&staged, link),
    };
    if replaced.is_err() {
        let _ = crate::atomic_fs::remove_entry(&staged);
    }
    replaced
}

/// Copy the package at `target` into `link`, for a Windows volume that
/// cannot hold a junction. An earlier entry is replaced all at once or not
/// at all, and a link there is removed without touching what it points to.
#[cfg(windows)]
fn replace_local_package_copy(link: &Path, target: &Path) -> std::io::Result<()> {
    let staged = unique_materialization_path(link, "copy")?;
    let copied = copy_dir(target, &staged).and_then(|()| {
        if std::fs::symlink_metadata(link).is_ok() {
            replace_directory_coherently(&staged, link)
        } else {
            std::fs::rename(&staged, link)
        }
    });
    if copied.is_err() {
        let _ = crate::atomic_fs::remove_entry(&staged);
    }
    copied
}

/// Recursively copy the package tree at `src` to `dst`, skipping `.git`,
/// `target` and `.hew`. A symbolic link or junction is refused, as the package
/// checksum refuses one, so that a copy can be compared with its source.
///
/// # Errors
///
/// Returns an `std::io::Error` for a link, or when any file or directory
/// operation fails.
fn copy_dir(src: &Path, dst: &Path) -> std::io::Result<()> {
    std::fs::create_dir_all(dst)?;
    for entry in std::fs::read_dir(src)? {
        let entry = entry?;
        let name = entry.file_name();
        let name_str = name.to_string_lossy();
        if entry.file_type()?.is_symlink() {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                format!(
                    "{} is a link; a copied package holds only files and directories",
                    entry.path().display()
                ),
            ));
        }
        if package_fs::is_skipped_package_dir(&name_str) {
            continue;
        }
        let src_path = entry.path();
        let dst_path = dst.join(&name);
        if src_path.is_dir() {
            copy_dir(&src_path, &dst_path)?;
        } else {
            std::fs::copy(&src_path, &dst_path)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    #[test]
    fn a_dependency_path_is_rewritten_for_the_manifest() {
        for (below, path, expected) in [
            ("src", "../../util", "../util"),
            ("src/deep", "../vendor/util", "src/vendor/util"),
            ("src", "./util", "src/util"),
            ("src", "../../../far", "../../far"),
            ("src", "link/../util", "src/link/../util"),
        ] {
            assert_eq!(
                super::relative_from(std::path::Path::new(below), std::path::Path::new(path)),
                std::path::Path::new(expected),
                "{path} from {below}"
            );
        }
    }

    use super::*;
    use crate::publish::publish_local_package;

    /// A version as the official registry records it: a publisher signature that
    /// this Hew cannot read, and the registry's counter-signature.
    fn countersigned(registry: &signing::KeyPair) -> resolver::ResolvedEntry {
        let checksum = format!("sha256:{}", "1".repeat(64));
        let message = format!("registry:v1:alice/router@1.0.0:{checksum}::2027-01-01T00:00:00Z");
        resolver::ResolvedEntry {
            registry_name: "alice/router".to_string(),
            version: "1.0.0".to_string(),
            checksum,
            dl: None,
            sig: String::new(),
            key_fp: String::new(),
            registry_sig: Some(registry.sign(message.as_bytes())),
            registry_key_fp: None,
            published_at: Some("2027-01-01T00:00:00Z".to_string()),
        }
    }

    #[test]
    fn a_known_registry_key_is_required_and_never_fetched() {
        // Nothing listens here, so asking the registry for its key would fail.
        let nowhere = "http://127.0.0.1:1/api/v1";
        let registry = signing::KeyPair::generate();
        let client = client::RegistryClient::with_url(nowhere)
            .with_known_registry_key(registry.public_key_base64());
        let check = |entry: &resolver::ResolvedEntry| {
            verify_supplied_package_signatures(&client, "alice.router", entry, false)
        };
        let good = countersigned(&registry);
        check(&good).unwrap();

        let refused = |change: &dyn Fn(&mut resolver::ResolvedEntry), expected: &str| {
            let mut entry = countersigned(&registry);
            change(&mut entry);
            let error = check(&entry).unwrap_err();
            assert!(error.contains(expected), "{error}");
        };
        refused(
            &|entry| {
                entry.registry_sig = None;
                entry.published_at = None;
            },
            "alice.router@1.0.0 has no counter-signature from the official registry",
        );
        refused(&|entry| entry.registry_sig = None, "incomplete registry");
        let invalid = "registry signature invalid";
        refused(
            &|entry| entry.checksum = format!("sha256:{}", "2".repeat(64)),
            invalid,
        );
        refused(&|entry| entry.version = "1.0.1".to_string(), invalid);
        refused(
            &|entry| entry.registry_name = "alice/other".to_string(),
            invalid,
        );
        let other = signing::KeyPair::generate();
        refused(
            &|entry| entry.registry_sig = countersigned(&other).registry_sig,
            invalid,
        );
        let fingerprint = registry.fingerprint();
        let signature = registry.sign(b"m");
        verify_registry_message(&client, "m", &signature, Some(&fingerprint)).unwrap();
        assert!(
            verify_registry_message(&client, "m", &signature, Some(&other.fingerprint())).is_err()
        );

        // Any other registry: an unsigned version needs `--allow-unsigned`.
        let mut unsigned = good;
        unsigned.registry_sig = None;
        unsigned.published_at = None;
        let private = client::RegistryClient::with_url(nowhere);
        verify_supplied_package_signatures(&private, "alice.router", &unsigned, false).unwrap_err();
        verify_supplied_package_signatures(&private, "alice.router", &unsigned, true).unwrap();
    }

    #[test]
    fn the_official_registry_key_has_the_published_fingerprint() {
        use base64::Engine as _;
        let key = base64::engine::general_purpose::STANDARD
            .decode(config::OFFICIAL_REGISTRY_KEY)
            .unwrap();
        assert_eq!(
            signing::compute_fingerprint(&key),
            "SHA256:NR2yrof9/ZWkCWyhDODRU8Yvm9Lob/0yYVTdCKzMHb8"
        );
    }

    #[test]
    fn ensure_gitignore_entry_creates_file() {
        let dir = tempfile::tempdir().unwrap();
        ensure_gitignore_entry(dir.path(), ".hew/");
        let contents = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert!(contents.contains(".hew/"));
    }

    #[test]
    fn ensure_gitignore_entry_no_duplicate() {
        let dir = tempfile::tempdir().unwrap();
        ensure_gitignore_entry(dir.path(), ".hew/");
        ensure_gitignore_entry(dir.path(), ".hew/");
        let contents = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert_eq!(contents.matches(".hew/").count(), 1);
    }

    #[test]
    fn ensure_gitignore_entry_appends_to_existing() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join(".gitignore"), "target/\n").unwrap();
        ensure_gitignore_entry(dir.path(), ".hew/");
        let contents = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert!(contents.contains("target/"));
        assert!(contents.contains(".hew/"));
    }

    #[test]
    fn ensure_gitignore_entry_appends_after_missing_trailing_newline() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join(".gitignore"), "target/").unwrap();
        ensure_gitignore_entry(dir.path(), ".hew/");
        let contents = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert_eq!(contents, "target/\n.hew/\n");
    }

    #[test]
    fn ensure_gitignore_entry_matches_trimmed_existing_line() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join(".gitignore"), ".hew/   \n").unwrap();
        ensure_gitignore_entry(dir.path(), ".hew/");
        let contents = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert_eq!(contents.matches(".hew/").count(), 1);
    }

    #[test]
    fn ensure_gitignore_entry_leaves_non_utf8_file_untouched() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join(".gitignore");
        let original_bytes: &[u8] = b"target/\n\xff\xfe invalid utf8 \xc0\xc0\n";
        std::fs::write(&path, original_bytes).unwrap();
        ensure_gitignore_entry(dir.path(), ".hew/");
        let bytes_after = std::fs::read(&path).unwrap();
        assert_eq!(bytes_after, original_bytes);
    }

    #[test]
    fn copy_dir_copies_files() {
        let src = tempfile::tempdir().unwrap();
        let dst = tempfile::tempdir().unwrap();
        std::fs::write(
            src.path().join("hew.toml"),
            "[package]\nname=\"x\"\nversion=\"1\"\n",
        )
        .unwrap();
        std::fs::write(src.path().join("main.hew"), "// hello").unwrap();
        copy_dir(src.path(), dst.path()).unwrap();
        assert!(dst.path().join("hew.toml").exists());
        assert!(dst.path().join("main.hew").exists());
    }

    #[test]
    fn copy_dir_skips_git_and_target() {
        let src = tempfile::tempdir().unwrap();
        let dst = tempfile::tempdir().unwrap();
        std::fs::create_dir(src.path().join(".git")).unwrap();
        std::fs::create_dir(src.path().join("target")).unwrap();
        std::fs::write(
            src.path().join("hew.toml"),
            "[package]\nname=\"x\"\nversion=\"1\"\n",
        )
        .unwrap();
        copy_dir(src.path(), dst.path()).unwrap();
        assert!(!dst.path().join(".git").exists());
        assert!(!dst.path().join("target").exists());
        assert!(dst.path().join("hew.toml").exists());
    }

    /// The package checksum refuses a link, so a copy that followed one could
    /// never match its source.
    #[cfg(unix)]
    #[test]
    fn copy_dir_refuses_a_link() {
        let src = tempfile::tempdir().unwrap();
        let dst = tempfile::tempdir().unwrap();
        std::fs::write(src.path().join("real.hew"), "// real").unwrap();
        std::os::unix::fs::symlink(src.path().join("real.hew"), src.path().join("link.hew"))
            .unwrap();
        assert!(copy_dir(src.path(), &dst.path().join("copy")).is_err());
        assert!(checksum::compute_dir_checksum(src.path()).is_err());
    }

    fn local_package(version: &str) -> tempfile::TempDir {
        let src = tempfile::tempdir().unwrap();
        std::fs::write(
            src.path().join("hew.toml"),
            format!("[package]\nname=\"x\"\nversion=\"{version}\"\n"),
        )
        .unwrap();
        std::fs::write(src.path().join("x.hew"), version).unwrap();
        src
    }

    fn assert_linked(link: &Path, target: &Path) {
        assert!(std::fs::symlink_metadata(link)
            .unwrap()
            .file_type()
            .is_symlink());
        assert_eq!(
            std::fs::canonicalize(link).unwrap(),
            std::fs::canonicalize(target).unwrap()
        );
    }

    fn assert_intact(src: &Path, version: &str) {
        assert_eq!(std::fs::read_to_string(src.join("x.hew")).unwrap(), version);
        assert!(src.join("hew.toml").is_file());
    }

    #[test]
    fn reinstalling_a_path_dependency_replaces_only_the_link() {
        let first = local_package("0.1.0");
        let second = local_package("0.2.0");
        let project = tempfile::tempdir().unwrap();
        let packages = project.path().join(".hew").join("packages");
        let link = packages.join("x");

        // A copy left by an earlier install is replaced by a link.
        std::fs::create_dir_all(&link).unwrap();
        std::fs::write(link.join("stale.hew"), "old").unwrap();
        replace_local_package_link(&link, first.path()).unwrap();
        assert_linked(&link, first.path());
        assert!(!link.join("stale.hew").exists());

        replace_local_package_link(&link, first.path()).unwrap();
        replace_local_package_link(&link, second.path()).unwrap();
        assert_linked(&link, second.path());
        assert_intact(first.path(), "0.1.0");
        assert_intact(second.path(), "0.2.0");
        assert_eq!(
            std::fs::read_dir(&packages).unwrap().count(),
            1,
            "no staged or previous entry is left behind"
        );

        // A registry copy replaces the link, and uninstall removes it,
        // without reaching into the package it pointed to.
        let checksum = checksum::compute_dir_checksum(first.path()).unwrap();
        replace_registry_package_copy_verified(&link, first.path(), &checksum).unwrap();
        assert!(!std::fs::symlink_metadata(&link)
            .unwrap()
            .file_type()
            .is_symlink());
        assert_intact(first.path(), "0.1.0");
        replace_local_package_link(&link, second.path()).unwrap();
        crate::atomic_fs::remove_entry(&link).unwrap();
        assert!(std::fs::symlink_metadata(&link).is_err());
        assert_intact(second.path(), "0.2.0");
    }

    #[cfg(windows)]
    #[test]
    fn a_path_dependency_on_a_network_share_is_refused_before_linking() {
        let project = tempfile::tempdir().unwrap();
        let packages = project.path().join(".hew").join("packages");
        std::fs::create_dir_all(&packages).unwrap();
        let link = packages.join("x");
        for target in [
            r"\\server.invalid\share\x",
            r"\\?\UNC\server.invalid\share\x",
        ] {
            let error = replace_local_package_link(&link, Path::new(target)).unwrap_err();
            assert_eq!(error.kind(), std::io::ErrorKind::Unsupported, "{error}");
            assert!(
                error.to_string().contains("not on a local drive"),
                "{error}"
            );
        }
        assert_eq!(std::fs::read_dir(&packages).unwrap().count(), 0);
    }

    #[cfg(windows)]
    #[test]
    fn a_path_dependency_reached_through_a_share_is_copied() {
        let src = local_package("0.3.0");
        let canonical = std::fs::canonicalize(src.path()).unwrap();
        let canonical = canonical.to_string_lossy();
        let (drive, rest) = canonical
            .strip_prefix(r"\\?\")
            .and_then(|path| path.split_once(":\\"))
            .unwrap();
        // The same directory through the administrative share of its drive.
        let shared = PathBuf::from(format!(r"\\localhost\{drive}$\{rest}"));
        let project = tempfile::tempdir().unwrap();
        let packages = project.path().join(".hew").join("packages");
        std::fs::create_dir_all(&packages).unwrap();
        let link = packages.join("x");

        let materialized = replace_local_package_materialization(&link, &shared).unwrap();
        assert_eq!(materialized.verb(), "copied");
        assert!(!std::fs::symlink_metadata(&link)
            .unwrap()
            .file_type()
            .is_symlink());
        assert_intact(&link, "0.3.0");
    }

    #[cfg(windows)]
    #[test]
    fn a_copy_for_a_volume_without_junctions_replaces_only_the_link() {
        let first = local_package("0.1.0");
        let second = local_package("0.2.0");
        let project = tempfile::tempdir().unwrap();
        let packages = project.path().join(".hew").join("packages");
        std::fs::create_dir_all(&packages).unwrap();
        let link = packages.join("x");

        replace_local_package_link(&link, first.path()).unwrap();
        replace_local_package_copy(&link, second.path()).unwrap();
        assert!(!std::fs::symlink_metadata(&link)
            .unwrap()
            .file_type()
            .is_symlink());
        assert_intact(&link, "0.2.0");
        assert_intact(first.path(), "0.1.0");
        replace_local_package_copy(&link, first.path()).unwrap();
        assert_intact(&link, "0.1.0");
        assert_intact(second.path(), "0.2.0");
        assert_eq!(std::fs::read_dir(&packages).unwrap().count(), 1);
    }

    #[test]
    fn registry_materialization_is_a_verified_copy() {
        let src = tempfile::tempdir().unwrap();
        std::fs::write(
            src.path().join("hew.toml"),
            "[package]\nname=\"x\"\nversion=\"0.2.0\"\n",
        )
        .unwrap();
        std::fs::write(src.path().join("x.hew"), "verified").unwrap();
        let expected = checksum::compute_dir_checksum(src.path()).unwrap();

        let project = tempfile::tempdir().unwrap();
        let destination = project.path().join(".hew/packages/x");
        std::fs::create_dir_all(&destination).unwrap();
        std::fs::write(destination.join("stale.hew"), "old").unwrap();

        replace_registry_package_copy_verified(&destination, src.path(), &expected).unwrap();

        assert!(!std::fs::symlink_metadata(&destination)
            .unwrap()
            .file_type()
            .is_symlink());
        assert_eq!(
            checksum::compute_dir_checksum(&destination).unwrap(),
            expected
        );
        assert!(!destination.join("stale.hew").exists());
    }

    /// A package with a source file and the archive it came from, installed
    /// and then built: the package, the project, and the installed copy.
    fn built_registry_copy() -> (tempfile::TempDir, tempfile::TempDir, PathBuf) {
        let src = local_package("0.2.0");
        std::fs::write(src.path().join("x.hew"), "source").unwrap();
        std::fs::write(
            src.path().join(crate::package_fs::CACHE_ARCHIVE_FILE),
            "archive",
        )
        .unwrap();
        let project = tempfile::tempdir().unwrap();
        let destination = project.path().join(".hew/packages/x");
        install_registry_copy(&destination, src.path());
        std::fs::create_dir_all(destination.join("target")).unwrap();
        std::fs::write(destination.join("target/compiled"), "library").unwrap();
        (src, project, destination)
    }

    fn install_registry_copy(destination: &Path, source: &Path) {
        let expected = checksum::compute_dir_checksum(source).unwrap();
        replace_registry_package_copy_verified(destination, source, &expected).unwrap();
        for name in ["hew.toml", "x.hew", crate::package_fs::CACHE_ARCHIVE_FILE] {
            assert_eq!(
                std::fs::read(destination.join(name)).unwrap(),
                std::fs::read(source.join(name)).unwrap(),
                "{name}"
            );
        }
        assert_eq!(
            checksum::compute_dir_checksum(destination).unwrap(),
            expected
        );
    }

    #[test]
    fn an_unchanged_registry_copy_keeps_its_compiled_code() {
        let (src, _project, destination) = built_registry_copy();
        install_registry_copy(&destination, src.path());
        assert!(destination.join("target/compiled").is_file());
    }

    #[test]
    fn a_registry_copy_that_differs_is_replaced() {
        type Difference = (&'static str, fn(&Path));
        let differences: [Difference; 6] = [
            ("a changed source", |copy| {
                std::fs::write(copy.join("x.hew"), "edited").unwrap();
            }),
            ("a missing source", |copy| {
                std::fs::remove_file(copy.join("x.hew")).unwrap();
            }),
            ("an extra source", |copy| {
                std::fs::write(copy.join("extra.hew"), "extra").unwrap();
            }),
            ("a source only in the build's folder", |copy| {
                std::fs::rename(copy.join("x.hew"), copy.join("target/x.hew")).unwrap();
            }),
            ("a changed archive", |copy| {
                let archive = copy.join(crate::package_fs::CACHE_ARCHIVE_FILE);
                std::fs::write(archive, "edited").unwrap();
            }),
            ("a missing archive", |copy| {
                std::fs::remove_file(copy.join(crate::package_fs::CACHE_ARCHIVE_FILE)).unwrap();
            }),
        ];
        for (difference, make) in differences {
            let (src, _project, destination) = built_registry_copy();
            make(&destination);
            install_registry_copy(&destination, src.path());
            assert!(!destination.join("target").exists(), "{difference}");
            assert!(!destination.join("extra.hew").exists(), "{difference}");
        }
    }

    #[test]
    fn an_install_completes_one_that_was_interrupted() {
        // Stopped while copying: the earlier copy is in place, and half of the
        // new one is beside it.
        let (src, project, destination) = built_registry_copy();
        let packages = project.path().join(".hew/packages");
        let half = packages.join(".x.copy-1-0");
        std::fs::create_dir(&half).unwrap();
        std::fs::copy(src.path().join("hew.toml"), half.join("hew.toml")).unwrap();
        install_registry_copy(&destination, src.path());
        assert!(destination.join("target/compiled").is_file());

        // Stopped between the two renames: nothing is in place.
        std::fs::rename(&destination, packages.join(".x.previous-1-0")).unwrap();
        install_registry_copy(&destination, src.path());

        // Half of the files are in place.
        std::fs::remove_dir_all(&destination).unwrap();
        std::fs::rename(&half, &destination).unwrap();
        install_registry_copy(&destination, src.path());
    }

    #[test]
    fn registry_copy_mismatch_does_not_mutate_project() {
        let src = tempfile::tempdir().unwrap();
        std::fs::write(
            src.path().join("hew.toml"),
            "[package]\nname=\"x\"\nversion=\"0.2.0\"\n",
        )
        .unwrap();
        let project = tempfile::tempdir().unwrap();
        let destination = project.path().join(".hew/packages/x");
        std::fs::create_dir_all(&destination).unwrap();
        std::fs::write(destination.join("old.hew"), "old").unwrap();

        let error = replace_registry_package_copy_verified(
            &destination,
            src.path(),
            "sha256:0000000000000000000000000000000000000000000000000000000000000000",
        )
        .unwrap_err();

        assert_eq!(error.kind(), std::io::ErrorKind::InvalidData);
        assert_eq!(
            std::fs::read_to_string(destination.join("old.hew")).unwrap(),
            "old"
        );
    }

    #[test]
    fn publish_copies_to_registry() {
        let src = tempfile::tempdir().unwrap();
        std::fs::write(
            src.path().join("hew.toml"),
            "[package]\nname = \"mypkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(src.path().join("main.hew"), "// hello").unwrap();

        let reg_dir = tempfile::tempdir().unwrap();
        let reg = registry::Registry::with_root(reg_dir.path().to_path_buf());

        let m = manifest::parse_manifest(&src.path().join("hew.toml")).unwrap();
        let dest = reg.package_dir_for(
            &config::default_registry_identity(),
            &m.package.name,
            &m.package.version,
        );
        copy_dir(src.path(), &dest).unwrap();

        assert!(dest.join("hew.toml").exists());
        assert!(dest.join("main.hew").exists());
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "security regression keeps verification, concurrent swap, graph, and materialization in one proof"
    )]
    fn locked_resolution_and_materialization_keep_verified_generation_after_pointer_swap() {
        use std::sync::atomic::{AtomicBool, Ordering};
        use std::sync::{Arc, Barrier};

        let root = tempfile::tempdir().unwrap();
        let registry_root = root.path().join("registry");
        let registry = registry::Registry::with_root(registry_root.clone());
        let registry_id = config::default_registry_identity();
        let known_keys = config::known_registry_keys(&registry_id);
        let registry_key = known_keys.as_ref().and_then(|keys| keys.first());
        let source_root = registry.source_root(&registry_id);
        let package_root = source_root.join("foo");
        let generation_a = package_root.join(".1.0.0.generation-aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa");
        let generation_b = package_root.join(".1.0.0.generation-bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb");
        let bar = source_root.join("bar/1.0.0");
        std::fs::create_dir_all(&generation_a).unwrap();
        std::fs::create_dir_all(&generation_b).unwrap();
        std::fs::create_dir_all(&bar).unwrap();
        std::fs::write(
            generation_a.join("hew.toml"),
            "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n\n[dependencies]\nbar = \"1.0.0\"\n",
        )
        .unwrap();
        std::fs::write(generation_a.join("foo.hew"), "generation A").unwrap();
        std::fs::write(
            generation_b.join("hew.toml"),
            "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n\n[dependencies]\nbaz = \"1.0.0\"\n",
        )
        .unwrap();
        std::fs::write(generation_b.join("foo.hew"), "generation B").unwrap();
        std::fs::write(
            bar.join("hew.toml"),
            "[package]\nname = \"bar\"\nversion = \"1.0.0\"\n",
        )
        .unwrap();
        for (path, name) in [
            (&generation_a, "foo"),
            (&generation_b, "foo"),
            (&bar, "bar"),
        ] {
            let archive = tarball::pack(path, &[], &[]).unwrap();
            registry::Registry::write_cache_metadata(
                path,
                &registry_id,
                name,
                "1.0.0",
                &archive.checksum,
                registry_key.map(String::as_str),
                &archive.data,
            )
            .unwrap();
        }
        std::fs::write(
            package_root.join(".1.0.0.current"),
            format!("{}\n", generation_a.file_name().unwrap().to_string_lossy()),
        )
        .unwrap();
        std::fs::write(
            package_root.join(".1.0.0.generation-aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa.lease"),
            [],
        )
        .unwrap();
        std::fs::write(package_root.join(".1.0.0.slot.lock"), []).unwrap();

        let lockfile = lockfile::LockFile {
            packages: vec![
                lockfile::LockedPackage {
                    name: "foo".to_string(),
                    requirement: Some("1.0.0".to_string()),
                    version: "1.0.0".to_string(),
                    checksum: Some(checksum::compute_dir_checksum(&generation_a).unwrap()),
                    signature: None,
                    native: Vec::new(),
                    source: "registry".to_string(),
                    registry: Some(registry_id.clone()),
                    path: None,
                },
                lockfile::LockedPackage {
                    name: "bar".to_string(),
                    requirement: None,
                    version: "1.0.0".to_string(),
                    checksum: Some(checksum::compute_dir_checksum(&bar).unwrap()),
                    signature: None,
                    native: Vec::new(),
                    source: "registry".to_string(),
                    registry: Some(registry_id.clone()),
                    path: None,
                },
            ],
        };
        let pinned = verify_locked_registry_packages(&lockfile, &registry).unwrap();

        let ready = Arc::new(Barrier::new(2));
        let writer_ready = Arc::clone(&ready);
        let stop = Arc::new(AtomicBool::new(false));
        let writer_stop = Arc::clone(&stop);
        let pointer = package_root.join(".1.0.0.current");
        let generation_b_name = generation_b.file_name().unwrap().to_owned();
        let writer = std::thread::spawn(move || {
            let pointer_b = format!("{}\n", generation_b_name.to_string_lossy());
            crate::atomic_fs::write_atomic(&pointer, pointer_b.as_bytes(), 0o644).unwrap();
            writer_ready.wait();
            while !writer_stop.load(Ordering::Relaxed) {
                crate::atomic_fs::write_atomic(&pointer, pointer_b.as_bytes(), 0o644).unwrap();
                std::thread::yield_now();
            }
        });
        ready.wait();
        assert_eq!(
            registry.package_dir_for(&registry_id, "foo", "1.0.0"),
            generation_b
        );

        let project = root.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        std::fs::write(
            project.join("hew.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nfoo = \"1.0.0\"\n",
        )
        .unwrap();
        let manifest = manifest::parse_manifest(&project.join("hew.toml")).unwrap();
        let pinned_paths = pinned
            .iter()
            .map(|(identity, package)| (identity.clone(), package.path().to_path_buf()))
            .collect();
        let sources = resolver::RegistrySources::default_source();
        let resolved = resolver::resolve_all_pinned_with_sources(
            &manifest,
            &project,
            &registry,
            &sources,
            &pinned_paths,
        )
        .unwrap();
        assert!(resolved.contains_key("bar"));
        assert!(!resolved.contains_key("baz"));

        let link = project.join(".hew/packages/foo");
        let verified = pinned
            .get(&(registry_id, "foo".to_string(), "1.0.0".to_string()))
            .unwrap();
        replace_registry_package_copy_verified(&link, verified.path(), &verified.checksum).unwrap();
        assert_eq!(
            std::fs::read_to_string(link.join("foo.hew")).unwrap(),
            "generation A"
        );
        stop.store(true, Ordering::Relaxed);
        writer.join().unwrap();
    }

    /// `hew pkg publish --local` followed by `hew pkg install --locked` with a fixed
    /// (hand-written, checked-in-style) lockfile: the locally published
    /// package must resolve directly from `--locked` verification, with no
    /// registry contact and no lockfile rewrite.
    #[test]
    fn publish_local_then_install_locked_round_trips() {
        let root = tempfile::tempdir().unwrap();
        let registry = registry::Registry::with_root(root.path().join("registry"));
        let registry_id = config::default_registry_identity();

        // `hew pkg publish --local`: pack a tiny package and publish it into the
        // local registry only, exactly as `cmd_publish`'s `--local` branch does.
        let pkg_src = tempfile::tempdir().unwrap();
        std::fs::write(
            pkg_src.path().join("hew.toml"),
            "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n",
        )
        .unwrap();
        std::fs::write(
            pkg_src.path().join("foo.hew"),
            "pub fn value() -> i64 { 1 }\n",
        )
        .unwrap();
        let archive = tarball::pack(pkg_src.path(), &[], &[]).unwrap();
        let published = publish_local_package(&registry, "foo", "1.0.0", &archive.data).unwrap();
        assert!(published.path().join("hew.toml").is_file());
        // The publish lands in the namespaced slot `--locked` reads.
        assert_eq!(
            published.path(),
            registry.package_dir_for(&registry_id, "foo", "1.0.0")
        );

        // `hew pkg install --locked`: a fixed lockfile naming the just-published
        // package and its default-registry identity.
        let checksum = checksum::compute_dir_checksum(published.path()).unwrap();
        let lockfile = lockfile::LockFile {
            packages: vec![lockfile::LockedPackage {
                name: "foo".to_string(),
                requirement: Some("1.0.0".to_string()),
                version: "1.0.0".to_string(),
                checksum: Some(checksum),
                signature: None,
                native: Vec::new(),
                source: "local".to_string(),
                registry: Some(registry_id.clone()),
                path: None,
            }],
        };
        let pinned = verify_locked_registry_packages(&lockfile, &registry)
            .expect("--locked must resolve the locally published package directly");

        let project = tempfile::tempdir().unwrap();
        std::fs::write(
            project.path().join("hew.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nfoo = \"1.0.0\"\n",
        )
        .unwrap();
        let manifest = manifest::parse_manifest(&project.path().join("hew.toml")).unwrap();
        let pinned_paths = pinned
            .iter()
            .map(|(identity, package)| (identity.clone(), package.path().to_path_buf()))
            .collect();
        let sources = resolver::RegistrySources::default_source();
        let resolved = resolver::resolve_all_pinned_with_sources(
            &manifest,
            project.path(),
            &registry,
            &sources,
            &pinned_paths,
        )
        .unwrap();
        assert!(resolved.contains_key("foo"));

        let link = project.path().join(".hew/packages/foo");
        let verified = pinned
            .get(&(registry_id, "foo".to_string(), "1.0.0".to_string()))
            .unwrap();
        replace_registry_package_copy_verified(&link, verified.path(), &verified.checksum).unwrap();
        assert_eq!(
            std::fs::read_to_string(link.join("foo.hew")).unwrap(),
            "pub fn value() -> i64 { 1 }\n"
        );
    }

    /// A local publish must not silently overwrite a package the same slot
    /// already holds from a *verified* registry fetch (one
    /// `Registry::write_cache_metadata` populated) with different content:
    /// that would make a later `--offline`/`--locked` resolution trust a
    /// local test build as if it were the real registry's package. A local
    /// publish over a *prior local* publish (no cache metadata) still
    /// succeeds — that is routine local development, not a collision.
    #[test]
    fn publish_local_refuses_to_shadow_a_verified_registry_fetch() {
        let root = tempfile::tempdir().unwrap();
        let registry = registry::Registry::with_root(root.path().join("registry"));
        let registry_id = config::default_registry_identity();

        let pkg = |value: &str| {
            let src = tempfile::tempdir().unwrap();
            std::fs::write(
                src.path().join("hew.toml"),
                "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n",
            )
            .unwrap();
            std::fs::write(
                src.path().join("foo.hew"),
                format!("pub fn value() -> i64 {{ {value} }}\n"),
            )
            .unwrap();
            let archive = tarball::pack(src.path(), &[], &[]).unwrap();
            (src, archive)
        };

        // Seed the slot as a verified registry fetch would leave it: unpacked
        // content plus the cache metadata sidecar `write_cache_metadata` writes.
        let (_src, real) = pkg("1");
        let slot = registry.package_slot_for(&registry_id, "foo", "1.0.0");
        let staged = crate::atomic_fs::StagedDir::new(&slot).unwrap();
        tarball::unpack(&real.data, staged.path()).unwrap();
        let published = staged.publish_pinned(&slot).unwrap();
        registry::Registry::write_cache_metadata(
            published.path(),
            &registry_id,
            "foo",
            "1.0.0",
            &real.checksum,
            None,
            &real.data,
        )
        .unwrap();

        // A local publish with DIFFERENT content for the same name@version
        // must be refused, not silently overwrite the verified fetch.
        let (_src2, different) = pkg("2");
        let error = publish_local_package(&registry, "foo", "1.0.0", &different.data)
            .expect_err("must refuse to shadow a verified registry fetch");
        assert!(
            error.to_string().contains("verified registry fetch"),
            "unexpected error: {error}"
        );
        assert_eq!(
            std::fs::read_to_string(
                registry
                    .package_dir_for(&registry_id, "foo", "1.0.0")
                    .join("foo.hew")
            )
            .unwrap(),
            "pub fn value() -> i64 { 1 }\n",
            "the verified fetch must be untouched after the refused publish"
        );

        // A local publish with the SAME content is idempotent, not a collision.
        let (_src3, same) = pkg("1");
        publish_local_package(&registry, "foo", "1.0.0", &same.data)
            .expect("identical content is not a collision");

        // A local publish over a PRIOR LOCAL publish (no cache metadata) is
        // routine local development and must still succeed even when content
        // changes — matching `tests/package-install/run.sh`'s republish case.
        let bar_pkg = |value: &str| {
            let src = tempfile::tempdir().unwrap();
            std::fs::write(
                src.path().join("hew.toml"),
                "[package]\nname = \"bar\"\nversion = \"1.0.0\"\n",
            )
            .unwrap();
            std::fs::write(
                src.path().join("bar.hew"),
                format!("pub fn value() -> i64 {{ {value} }}\n"),
            )
            .unwrap();
            tarball::pack(src.path(), &[], &[]).unwrap()
        };
        publish_local_package(&registry, "bar", "1.0.0", &bar_pkg("1").data).unwrap();
        publish_local_package(&registry, "bar", "1.0.0", &bar_pkg("2").data)
            .expect("republishing over a prior local publish is not a collision");
        assert_eq!(
            std::fs::read_to_string(
                registry
                    .package_dir_for(&registry_id, "bar", "1.0.0")
                    .join("bar.hew")
            )
            .unwrap(),
            "pub fn value() -> i64 { 2 }\n"
        );
    }

    /// An idempotent same-content local publish over a *verified* registry
    /// fetch must not drop that fetch's cache metadata or retained archive.
    /// `StagedDir::publish_pinned` always swaps in a fresh generation holding
    /// only the unpacked tree, so a naive "checksums match, allow it" guard
    /// still restages and silently loses the metadata sidecar; a later
    /// different-content publish would then find `verified_tree_checksum ==
    /// None` and shadow the package the registry actually served.
    #[test]
    fn publish_local_idempotent_publish_preserves_verified_metadata() {
        let root = tempfile::tempdir().unwrap();
        let registry = registry::Registry::with_root(root.path().join("registry"));
        let registry_id = config::default_registry_identity();

        let pkg = |value: &str| {
            let src = tempfile::tempdir().unwrap();
            std::fs::write(
                src.path().join("hew.toml"),
                "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n",
            )
            .unwrap();
            std::fs::write(
                src.path().join("foo.hew"),
                format!("pub fn value() -> i64 {{ {value} }}\n"),
            )
            .unwrap();
            let archive = tarball::pack(src.path(), &[], &[]).unwrap();
            (src, archive)
        };

        // Seed the slot as a verified registry fetch would leave it: unpacked
        // content plus the cache metadata sidecar `write_cache_metadata` writes.
        let (_src, real) = pkg("1");
        let slot = registry.package_slot_for(&registry_id, "foo", "1.0.0");
        let staged = crate::atomic_fs::StagedDir::new(&slot).unwrap();
        tarball::unpack(&real.data, staged.path()).unwrap();
        let published = staged.publish_pinned(&slot).unwrap();
        registry::Registry::write_cache_metadata(
            published.path(),
            &registry_id,
            "foo",
            "1.0.0",
            &real.checksum,
            None,
            &real.data,
        )
        .unwrap();

        // A local publish with the SAME content is idempotent, not a collision.
        let (_src2, same) = pkg("1");
        publish_local_package(&registry, "foo", "1.0.0", &same.data)
            .expect("identical content is not a collision");

        // The idempotent publish must not have dropped the verified fetch's
        // cache metadata: the slot must still read back with the same tree
        // checksum, not silently downgraded to a plain, unverified local
        // publish that a later different-content publish could shadow.
        let expected_tree_checksum = crate::tarball::unpacked_tree_checksum(&real.data).unwrap();
        assert_eq!(
            registry::Registry::verified_tree_checksum(&registry.package_dir_for(
                &registry_id,
                "foo",
                "1.0.0"
            )),
            Some(expected_tree_checksum),
            "idempotent same-content publish must not disturb the verified metadata"
        );
        assert!(
            registry
                .verified_online_cache_entry(&registry_id, "foo", "1.0.0", &real.checksum, None)
                .unwrap()
                .is_some(),
            "the retained archive must also survive, or the next online install redownloads"
        );

        // With the verified metadata intact, a later local publish with
        // DIFFERENT content must still be refused — the guard the idempotent
        // path above must not have silently disarmed it.
        let (_src3, different_again) = pkg("3");
        let error = publish_local_package(&registry, "foo", "1.0.0", &different_again.data)
            .expect_err(
                "verified metadata surviving the idempotent publish must still guard the slot",
            );
        assert!(
            error.to_string().contains("verified registry fetch"),
            "unexpected error: {error}"
        );
    }

    #[test]
    fn locked_cache_from_wrong_registry_is_rejected() {
        let root = tempfile::tempdir().unwrap();
        let registry = registry::Registry::with_root(root.path().to_path_buf());
        let first = "https://registry-a.example/api/v1";
        let second = "https://registry-b.example/api/v1";
        let package = registry.package_dir_for(first, "foo", "1.0.0");
        std::fs::create_dir_all(&package).unwrap();
        std::fs::write(
            package.join("hew.toml"),
            "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n",
        )
        .unwrap();
        let checksum = checksum::compute_dir_checksum(&package).unwrap();
        let lockfile = lockfile::LockFile {
            packages: vec![lockfile::LockedPackage {
                name: "foo".to_string(),
                requirement: Some("1.0.0".to_string()),
                version: "1.0.0".to_string(),
                checksum: Some(checksum),
                signature: None,
                native: Vec::new(),
                source: "registry".to_string(),
                registry: Some(second.to_string()),
                path: None,
            }],
        };

        let error = verify_locked_registry_packages(&lockfile, &registry).unwrap_err();
        assert!(error.contains("missing from cache"), "{error}");
    }

    #[test]
    fn resolve_registry_token_default_registry_missing_is_not_logged_in() {
        let dir = tempfile::tempdir().unwrap();
        let cred_path = dir.path().join("credentials.toml");
        let result = resolve_registry_token(&cred_path, None);
        assert!(matches!(
            result,
            Err(credentials::CredentialError::NotLoggedIn)
        ));
    }

    #[test]
    fn resolve_registry_token_named_registry_requires_named_token() {
        let dir = tempfile::tempdir().unwrap();
        let cred_path = dir.path().join("credentials.toml");
        credentials::save_credentials(
            &cred_path,
            &credentials::CredentialsFile {
                registry: Some(credentials::Credentials {
                    token: "tok_default".to_string(),
                    github_user: None,
                }),
                registries: None,
            },
        )
        .unwrap();

        let result = resolve_registry_token(&cred_path, Some("testreg"));
        assert!(matches!(
            result,
            Err(credentials::CredentialError::NotLoggedIn)
        ));
    }

    #[test]
    fn resolve_registry_token_named_registry_returns_named_token() {
        let dir = tempfile::tempdir().unwrap();
        let cred_path = dir.path().join("credentials.toml");
        let mut registries = std::collections::BTreeMap::new();
        registries.insert(
            "testreg".to_string(),
            credentials::Credentials {
                token: "tok_testreg".to_string(),
                github_user: None,
            },
        );
        credentials::save_credentials(
            &cred_path,
            &credentials::CredentialsFile {
                registry: None,
                registries: Some(registries),
            },
        )
        .unwrap();

        let token = resolve_registry_token(&cred_path, Some("testreg")).unwrap();
        assert_eq!(token, "tok_testreg");
    }

    /// A corrupt `credentials.toml` must surface as `CredentialError::Parse`,
    /// not be collapsed into `NotLoggedIn` — the two point a user at
    /// different remedies (`hew pkg login` cannot fix a parse error, since
    /// `hew pkg login` also reads through this same file).
    #[test]
    fn resolve_registry_token_corrupt_credentials_file_is_parse_error() {
        let dir = tempfile::tempdir().unwrap();
        let cred_path = dir.path().join("credentials.toml");
        std::fs::write(&cred_path, "this is not valid toml {{{").unwrap();

        let result = resolve_registry_token(&cred_path, None);
        assert!(
            matches!(result, Err(credentials::CredentialError::Parse(_))),
            "expected Parse error, got {result:?}"
        );

        let result = resolve_registry_token(&cred_path, Some("testreg"));
        assert!(
            matches!(result, Err(credentials::CredentialError::Parse(_))),
            "expected Parse error, got {result:?}"
        );
    }

    // ── search tests ────────────────────────────────────────────────────

    fn setup_registry() -> (tempfile::TempDir, registry::Registry) {
        let dir = tempfile::tempdir().unwrap();
        let reg = registry::Registry::with_root(dir.path().to_path_buf());
        (dir, reg)
    }

    fn install_fake(registry: &registry::Registry, name: &str, version: &str) {
        let dir = registry.package_dir_for(&config::default_registry_identity(), name, version);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("hew.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"{version}\"\n"),
        )
        .unwrap();
    }

    fn install_fake_with_deps(
        registry: &registry::Registry,
        name: &str,
        version: &str,
        deps: &[(&str, &str)],
    ) {
        let dir = registry.package_dir_for(&config::default_registry_identity(), name, version);
        std::fs::create_dir_all(&dir).unwrap();
        let mut content =
            format!("[package]\nname = \"{name}\"\nversion = \"{version}\"\n\n[dependencies]\n");
        for (dep_name, dep_ver) in deps {
            use std::fmt::Write;
            let _ = writeln!(content, "\"{dep_name}\" = \"{dep_ver}\"");
        }
        std::fs::write(dir.join("hew.toml"), content).unwrap();
    }

    #[test]
    fn is_valid_package_name_accepts_simple() {
        assert!(is_valid_package_name("mypackage"));
        assert!(is_valid_package_name("my_package"));
        assert!(is_valid_package_name("std.net.http"));
    }

    #[test]
    fn is_valid_package_name_rejects_invalid() {
        assert!(!is_valid_package_name(""));
        assert!(!is_valid_package_name("my package"));
        assert!(!is_valid_package_name("my@package"));
        assert!(!is_valid_package_name("my:package")); // single colon
        assert!(!is_valid_package_name("my/package"));
        assert!(!is_valid_package_name("evil.../../../tmp/pwned"));
        assert!(!is_valid_package_name("evil./tmp/pwned"));
    }

    #[test]
    fn search_finds_matching_packages() {
        let (_dir, reg) = setup_registry();
        install_fake(&reg, "std.net.http", "1.0.0");
        install_fake(&reg, "std.net.websocket", "1.0.0");
        install_fake(&reg, "ecosystem.db.postgres", "1.0.0");

        let pkgs = reg.list_packages();
        let query_lower = "net";
        let matches: Vec<_> = pkgs
            .iter()
            .filter(|p| p.name.to_lowercase().contains(query_lower))
            .collect();
        assert_eq!(matches.len(), 2);
    }

    #[test]
    fn search_case_insensitive() {
        let (_dir, reg) = setup_registry();
        install_fake(&reg, "MyPackage", "1.0.0");

        let pkgs = reg.list_packages();
        let query_lower = "mypackage";
        let matches: Vec<_> = pkgs
            .iter()
            .filter(|p| p.name.to_lowercase().contains(query_lower))
            .collect();
        assert_eq!(matches.len(), 1);
    }

    #[test]
    fn tree_dep_resolution() {
        let (_dir, reg) = setup_registry();
        install_fake_with_deps(&reg, "std.net.http", "1.0.0", &[("hew.net.tcp", "1.0.0")]);
        install_fake(&reg, "hew.net.tcp", "1.0.0");

        let dep_toml = reg
            .package_dir_for(
                &config::default_registry_identity(),
                "std.net.http",
                "1.0.0",
            )
            .join("hew.toml");
        let dep_m = manifest::parse_manifest(&dep_toml).unwrap();
        assert_eq!(dep_m.dependencies.len(), 1);
        assert!(dep_m.dependencies.contains_key("hew.net.tcp"));
    }

    #[test]
    fn remove_dependency_from_manifest() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        manifest::write_default_manifest(&path, "myproject").unwrap();
        manifest::set_dependency(
            &path,
            "std.net.http",
            &manifest::DepSpec::Version("1.0".into()),
        )
        .unwrap();

        let removed = manifest::remove_dependency(&path, "std.net.http").unwrap();
        assert!(removed);

        let m = manifest::parse_manifest(&path).unwrap();
        assert!(!m.dependencies.contains_key("std.net.http"));
    }

    #[test]
    fn remove_nonexistent_dep_returns_false() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        manifest::write_default_manifest(&path, "myproject").unwrap();

        let removed = manifest::remove_dependency(&path, "nonexistent").unwrap();
        assert!(!removed);
    }

    #[test]
    fn check_valid_manifest() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        std::fs::write(
            &path,
            "[package]\nname = \"valid_pkg\"\nversion = \"1.0.0\"\n\n[dependencies]\n",
        )
        .unwrap();
        let m = manifest::parse_manifest(&path).unwrap();

        assert!(is_valid_package_name(&m.package.name));
        assert!(semver::Version::parse(&m.package.version).is_ok());
    }

    #[test]
    fn check_invalid_name() {
        assert!(!is_valid_package_name("bad name!"));
    }

    #[test]
    fn check_invalid_version() {
        assert!(semver::Version::parse("not.semver").is_err());
    }

    // ── init template tests ────────────────────────────────────────────

    #[test]
    fn init_bin_creates_main_hew() {
        let dir = tempfile::tempdir().unwrap();
        let manifest_path = dir.path().join("hew.toml");
        manifest::write_manifest_with_template(
            &manifest_path,
            "binproj",
            manifest::ManifestTemplate::Bin,
        )
        .unwrap();
        write_template_sources(dir.path(), "binproj", manifest::ManifestTemplate::Bin);
        write_init_gitignore(dir.path());

        assert!(dir.path().join("main.hew").exists());
        let src = std::fs::read_to_string(dir.path().join("main.hew")).unwrap();
        assert!(
            src.contains("fn main()"),
            "main.hew should contain fn main()"
        );
        assert!(
            src.contains("greeting(\"binproj\")"),
            "main.hew should greet with project name"
        );

        let m = manifest::parse_manifest(&manifest_path).unwrap();
        assert_eq!(
            m.package.description.as_deref(),
            Some("A Hew binary project")
        );

        let gi = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert!(gi.contains("target/"));
        assert!(gi.contains(".hew/"));
    }

    #[test]
    fn init_lib_creates_canonical_package_module() {
        let dir = tempfile::tempdir().unwrap();
        let manifest_path = dir.path().join("hew.toml");
        manifest::write_manifest_with_template(
            &manifest_path,
            "mylib",
            manifest::ManifestTemplate::Lib,
        )
        .unwrap();
        write_template_sources(dir.path(), "mylib", manifest::ManifestTemplate::Lib);
        write_init_gitignore(dir.path());

        assert!(
            !dir.path().join("main.hew").exists(),
            "lib should not create main.hew"
        );
        assert!(dir.path().join("mylib.hew").exists());
        let src = std::fs::read_to_string(dir.path().join("mylib.hew")).unwrap();
        assert!(src.contains("fn add("), "mylib.hew should contain fn add");

        let m = manifest::parse_manifest(&manifest_path).unwrap();
        assert_eq!(m.package.description.as_deref(), Some("A Hew library"));

        let gi = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert!(gi.contains("target/"));
        assert!(gi.contains(".hew/"));
    }

    #[test]
    fn init_actor_creates_main_hew_with_actor() {
        let dir = tempfile::tempdir().unwrap();
        let manifest_path = dir.path().join("hew.toml");
        manifest::write_manifest_with_template(
            &manifest_path,
            "actorproj",
            manifest::ManifestTemplate::Actor,
        )
        .unwrap();
        write_template_sources(dir.path(), "actorproj", manifest::ManifestTemplate::Actor);
        write_init_gitignore(dir.path());

        assert!(dir.path().join("main.hew").exists());
        let src = std::fs::read_to_string(dir.path().join("main.hew")).unwrap();
        assert!(
            src.contains("actor Counter"),
            "should contain actor definition"
        );
        assert!(
            src.contains("var count: i64"),
            "actor state field must use `var` — `receive fn increment` reassigns it, \
             and only a `var` field is mutable outside `init`"
        );
        assert!(
            !src.contains("self."),
            "actor template must not use legacy `self.` syntax"
        );
        assert!(
            src.contains("receive fn increment()"),
            "should contain receive handler"
        );
        assert!(src.contains("spawn Counter;"), "should contain spawn");

        let m = manifest::parse_manifest(&manifest_path).unwrap();
        assert_eq!(
            m.package.description.as_deref(),
            Some("A Hew actor project")
        );

        let gi = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert!(gi.contains("target/"));
        assert!(gi.contains(".hew/"));
    }

    #[test]
    fn init_does_not_overwrite_existing_source() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("main.hew"), "// existing").unwrap();
        write_template_sources(dir.path(), "proj", manifest::ManifestTemplate::Bin);
        let src = std::fs::read_to_string(dir.path().join("main.hew")).unwrap();
        assert_eq!(src, "// existing", "should not overwrite existing file");
    }

    #[test]
    fn init_follow_up_hint_matches_template() {
        let bin = manifest::ManifestTemplate::Bin;
        assert_eq!(
            init_follow_up_hint(bin, Path::new("proj")),
            "Next: `cd proj`, then `hew run`, then `hew test`"
        );
        assert_eq!(
            init_follow_up_hint(bin, Path::new("my proj")),
            "Next: `cd \"my proj\"`, then `hew run`, then `hew test`"
        );
        assert_eq!(
            init_follow_up_hint(manifest::ManifestTemplate::Lib, Path::new(".")),
            "Next: `hew test`"
        );
    }

    #[test]
    fn init_gitignore_appends_to_existing_without_entries() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join(".gitignore"), "*.o\n").unwrap();
        write_init_gitignore(dir.path());
        let gi = std::fs::read_to_string(dir.path().join(".gitignore")).unwrap();
        assert!(gi.contains("*.o"), "should keep existing entries");
        assert!(gi.contains(".hew/"), "should add .hew/");
        assert!(gi.contains("target/"), "should add target/");
    }

    // ── remove command tests ───────────────────────────────────────────

    #[test]
    fn remove_cleans_up_symlink_dir() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        manifest::write_default_manifest(&path, "myproject").unwrap();
        manifest::set_dependency(
            &path,
            "std.net.http",
            &manifest::DepSpec::Version("1.0".into()),
        )
        .unwrap();

        // Simulate installed package symlink directory.
        let pkg_dir = dir
            .path()
            .join(".hew")
            .join("packages")
            .join("std.net.http");
        std::fs::create_dir_all(&pkg_dir).unwrap();
        std::fs::write(pkg_dir.join("marker"), "x").unwrap();

        let removed = manifest::remove_dependency(&path, "std.net.http").unwrap();
        assert!(removed);
        let m = manifest::parse_manifest(&path).unwrap();
        assert!(!m.dependencies.contains_key("std.net.http"));
    }

    // ── check command tests ────────────────────────────────────────────

    #[test]
    fn downloaded_manifest_naming_native_lib_gets_the_removal_hint() {
        let manifest = "[package]\nname = \"acme.old\"\nversion = \"0.3.0\"\n\n\
                        [native]\ncrate = \".\"\nlib = \"acme_old\"\nkind = \"staticlib\"\n";
        let mut tar = tar::Builder::new(Vec::new());
        let mut header = tar::Header::new_gnu();
        header.set_size(manifest.len() as u64);
        header.set_mode(0o644);
        header.set_cksum();
        tar.append_data(&mut header, "hew.toml", manifest.as_bytes())
            .unwrap();
        let archive = zstd::encode_all(tar.into_inner().unwrap().as_slice(), 3).unwrap();

        let error = validate_downloaded_registry_manifest(&archive, "acme.old").unwrap_err();

        assert!(
            error.contains("E_INVALID_NATIVE: line 7: [native] `lib` is no longer read"),
            "{error}"
        );
    }

    #[test]
    fn check_resolves_workspace_siblings_from_their_directories() {
        let (_registry_dir, registry) = setup_registry();
        let root = tempfile::tempdir().unwrap();
        for (dir, manifest) in [
            ("a", "[package]\nname = \"a\"\nversion = \"1.0.0\"\n"),
            (
                "b",
                "[package]\nname = \"b\"\nversion = \"1.0.0\"\n[dependencies]\n\"a\" = \"1.0.0\"\n",
            ),
        ] {
            std::fs::create_dir_all(root.path().join(dir)).unwrap();
            std::fs::write(root.path().join(dir).join("hew.toml"), manifest).unwrap();
        }
        std::fs::write(
            root.path().join("hew.toml"),
            "[workspace]\nmembers = [\"a\", \"b\"]\n",
        )
        .unwrap();
        let member = root.path().join("b");
        let m = manifest::parse_manifest(&member.join("hew.toml")).unwrap();

        let sources =
            workspace_sources(resolver::RegistrySources::default_source(), &member).unwrap();
        assert!(collect_manifest_issues(&m, &member, &registry, &sources).is_empty());

        // Negative control: outside the workspace, `a` is an unpublished registry package.
        let issues = collect_manifest_issues(
            &m,
            &member,
            &registry,
            &resolver::RegistrySources::default_source(),
        );
        assert_eq!(issues.len(), 1, "{issues:?}");
    }

    #[test]
    fn check_detects_invalid_and_unimportable_names_in_manifest() {
        let (_registry_dir, registry) = setup_registry();
        let issues_for = |name: &str| {
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("hew.toml");
            std::fs::write(
                &path,
                format!("[package]\nname = \"{name}\"\nversion = \"1.0.0\"\n"),
            )
            .unwrap();
            let m = manifest::parse_manifest(&path).unwrap();
            collect_manifest_issues(
                &m,
                dir.path(),
                &registry,
                &resolver::RegistrySources::default_source(),
            )
        };
        assert!(issues_for("bad name!")[0].contains("only lowercase"));
        assert!(issues_for("acme.3d")[0].contains("segment `3d` cannot be written"));
        assert!(issues_for("acme.type").is_empty());
        assert!(issues_for("acme.three_d").is_empty());
    }

    #[test]
    fn check_detects_invalid_version_in_manifest() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        std::fs::write(
            &path,
            "[package]\nname = \"good_name\"\nversion = \"notvalid\"\n\n[dependencies]\n",
        )
        .unwrap();
        let m = manifest::parse_manifest(&path).unwrap();
        assert!(is_valid_package_name(&m.package.name));
        assert!(semver::Version::parse(&m.package.version).is_err());
    }

    #[test]
    fn check_valid_manifest_passes() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hew.toml");
        manifest::write_manifest_with_template(
            &path,
            "valid_project",
            manifest::ManifestTemplate::Bin,
        )
        .unwrap();
        let m = manifest::parse_manifest(&path).unwrap();
        assert!(is_valid_package_name(&m.package.name));
        assert!(semver::Version::parse(&m.package.version).is_ok());
    }

    fn spawn_json_server(
        responses: Vec<(String, String)>,
    ) -> (String, std::thread::JoinHandle<()>) {
        let server = tiny_http::Server::http("127.0.0.1:0").unwrap();
        let origin = format!("http://{}", server.server_addr());
        let handle = std::thread::spawn(move || {
            for request in server.incoming_requests().take(responses.len()) {
                let url = request.url().to_string();
                let body = responses
                    .iter()
                    .find(|(path, _)| *path == url)
                    .map_or_else(|| "{}".to_string(), |(_, b)| b.clone());
                let response = tiny_http::Response::from_string(body).with_header(
                    tiny_http::Header::from_bytes("Content-Type", "application/json").unwrap(),
                );
                let _ = request.respond(response);
            }
        });
        (origin, handle)
    }

    #[test]
    fn verify_package_signature_binds_key_type_and_fingerprint() {
        let kp = signing::KeyPair::generate();
        let other = signing::KeyPair::generate();
        let checksum = "sha256:abc";
        let sig = kp.sign(checksum.as_bytes());
        let fp = kp.fingerprint();
        let encoded_fp = client::percent_encode(&fp);
        let key_path = format!("/api/v1/keys/{encoded_fp}");

        // Wrong key_type
        let (origin, handle) = spawn_json_server(vec![(
            key_path.clone(),
            serde_json::json!({
                "fingerprint": fp,
                "public_key": kp.public_key_base64(),
                "key_type": "rsa",
                "github_user": "alice",
                "github_id": 1
            })
            .to_string(),
        )]);
        let api = client::RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_package_signature(&api, checksum, &sig, &fp).unwrap_err();
        assert!(err.contains("unsupported signing key type"), "{err}");
        handle.join().unwrap();

        // Server returns a different fingerprint record
        let (origin, handle) = spawn_json_server(vec![(
            key_path.clone(),
            serde_json::json!({
                "fingerprint": other.fingerprint(),
                "public_key": kp.public_key_base64(),
                "key_type": "ed25519",
                "github_user": "alice",
                "github_id": 1
            })
            .to_string(),
        )]);
        let api = client::RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_package_signature(&api, checksum, &sig, &fp).unwrap_err();
        assert!(err.contains("fingerprint mismatch"), "{err}");
        handle.join().unwrap();

        // Server lies about fingerprint and serves a different public key
        let forged_sig = other.sign(checksum.as_bytes());
        let (origin, handle) = spawn_json_server(vec![(
            key_path,
            serde_json::json!({
                "fingerprint": fp,
                "public_key": other.public_key_base64(),
                "key_type": "ed25519",
                "github_user": "alice",
                "github_id": 1
            })
            .to_string(),
        )]);
        let api = client::RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_package_signature(&api, checksum, &forged_sig, &fp).unwrap_err();
        assert!(err.contains("does not match fingerprint"), "{err}");
        handle.join().unwrap();
    }

    #[test]
    fn verify_registry_message_checks_algorithm_and_computed_fingerprint() {
        let kp = signing::KeyPair::generate();
        let other = signing::KeyPair::generate();
        let msg = "registry:v1:pkg@1.0.0:sha256:abc:ed25519:def:2026-01-01T00:00:00Z";
        let sig = other.sign(msg.as_bytes());

        // Unsupported algorithm
        let (origin, handle) = spawn_json_server(vec![(
            "/api/v1/registry-key".to_string(),
            serde_json::json!({
                "key_id": kp.fingerprint(),
                "public_key": other.public_key_base64(),
                "algorithm": "ecdsa"
            })
            .to_string(),
        )]);
        let api = client::RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_registry_message(&api, msg, &sig, Some(&kp.fingerprint())).unwrap_err();
        assert!(
            err.contains("unsupported registry signing key algorithm"),
            "{err}"
        );
        handle.join().unwrap();

        // Spoofed key_id matching requested SHA256 fingerprint while key material differs
        let (origin, handle) = spawn_json_server(vec![(
            "/api/v1/registry-key".to_string(),
            serde_json::json!({
                "key_id": kp.fingerprint(),
                "public_key": other.public_key_base64(),
                "algorithm": "ed25519"
            })
            .to_string(),
        )]);
        let api = client::RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_registry_message(&api, msg, &sig, Some(&kp.fingerprint())).unwrap_err();
        assert!(err.contains("fingerprint mismatch"), "{err}");
        handle.join().unwrap();
    }

    #[test]
    fn verify_supplied_package_signatures_fails_closed_unless_allowed() {
        let api = client::RegistryClient::with_url("http://127.0.0.1:9/api/v1");
        let unsigned = resolver::ResolvedEntry {
            registry_name: "acme.pkg".to_string(),
            version: "1.0.0".to_string(),
            checksum: "sha256:abc".to_string(),
            dl: None,
            sig: String::new(),
            key_fp: String::new(),
            registry_sig: None,
            registry_key_fp: None,
            published_at: None,
        };
        let err =
            verify_supplied_package_signatures(&api, "acme.pkg", &unsigned, false).unwrap_err();
        assert!(err.contains("--allow-unsigned"), "{err}");
        assert!(verify_supplied_package_signatures(&api, "acme.pkg", &unsigned, true).is_ok());

        let incomplete = resolver::ResolvedEntry {
            sig: "ed25519:00".to_string(),
            ..unsigned
        };
        assert!(verify_supplied_package_signatures(&api, "acme.pkg", &incomplete, true).is_err());
    }
}
