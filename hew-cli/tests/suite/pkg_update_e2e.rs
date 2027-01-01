//! What moves a locked version: `hew update` does, and an install or a change
//! to `hew.toml` moves only what it has to.

use crate::ed25519_key::Ed25519Key;
use crate::support;

use std::io::{Read as _, Write as _};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::{Arc, Mutex};
use std::thread::JoinHandle;

use hew_pkg::tarball::PackResult;
use support::hew_command;

const PUBLISHED_AT: &str = "2026-01-02T03:04:05Z";

struct Signers {
    publisher: Ed25519Key,
    registry: Ed25519Key,
}

impl Signers {
    fn new() -> Self {
        Self {
            publisher: Ed25519Key::new(1),
            registry: Ed25519Key::new(2),
        }
    }
}

struct Published {
    name: String,
    version: String,
    yanked: bool,
    signed: bool,
    archive: PackResult,
}

/// A registry on the loopback interface that packages can be added to.
struct Registry {
    address: SocketAddr,
    packages: Arc<Mutex<Vec<Published>>>,
    server: Option<JoinHandle<()>>,
}

impl Registry {
    fn start() -> Self {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let address = listener.local_addr().unwrap();
        let packages = Arc::new(Mutex::new(Vec::new()));
        let listed = Arc::clone(&packages);
        let signers = Arc::new(Signers::new());
        let server_signers = Arc::clone(&signers);
        let server = std::thread::spawn(move || {
            for stream in listener.incoming() {
                if !answer(
                    stream.unwrap(),
                    address,
                    &listed.lock().unwrap(),
                    &server_signers,
                ) {
                    break;
                }
            }
        });
        Self {
            address,
            packages,
            server: Some(server),
        }
    }

    fn publish(&self, name: &str, version: &str, dependencies: &str) {
        let tables = format!("\n[dependencies]\n{dependencies}");
        self.publish_source(name, version, &tables, "pub fn f() {}\n");
    }

    /// Publish a package whose manifest goes on with `manifest`.
    fn publish_source(&self, name: &str, version: &str, manifest: &str, code: &str) {
        let source = support::tempdir();
        std::fs::write(
            source.path().join("hew.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"{version}\"\n{manifest}"),
        )
        .unwrap();
        std::fs::write(source.path().join(format!("{name}.hew")), code).unwrap();
        self.packages.lock().unwrap().push(Published {
            name: name.to_owned(),
            version: version.to_owned(),
            yanked: false,
            signed: true,
            archive: hew_pkg::tarball::pack(source.path(), &[], &[]).unwrap(),
        });
    }

    fn remove_signature(&self, name: &str, version: &str) {
        for package in self.packages.lock().unwrap().iter_mut() {
            package.signed &= package.name != name || package.version != version;
        }
    }

    fn yank(&self, name: &str, version: &str) {
        for package in self.packages.lock().unwrap().iter_mut() {
            package.yanked |= package.name == name && package.version == version;
        }
    }
}

impl Drop for Registry {
    fn drop(&mut self) {
        // A connection without a request ends the server.
        drop(TcpStream::connect(self.address));
        if let Some(server) = self.server.take() {
            let _ = server.join();
        }
    }
}

/// Answer one request; `false` if the connection carried none.
fn answer(
    mut stream: TcpStream,
    address: SocketAddr,
    packages: &[Published],
    signers: &Signers,
) -> bool {
    let mut request = Vec::new();
    let mut buffer = [0_u8; 1024];
    while !request.windows(4).any(|end| end == b"\r\n\r\n") {
        match stream.read(&mut buffer) {
            Ok(0) | Err(_) => return false,
            Ok(read) => request.extend_from_slice(&buffer[..read]),
        }
    }
    let request = String::from_utf8_lossy(&request);
    let path = request.split_whitespace().nth(1).unwrap();
    let publisher_fp = signers.publisher.fingerprint();
    let (status, body) = if path.ends_with("/registry-key") {
        (
            "200 OK",
            serde_json::json!({
                "key_id": "fixture-registry",
                "public_key": signers.registry.public_key_base64(),
                "algorithm": "ed25519",
            })
            .to_string()
            .into_bytes(),
        )
    } else if path.contains("/keys/") {
        (
            "200 OK",
            serde_json::json!({
                "fingerprint": publisher_fp,
                "public_key": signers.publisher.public_key_base64(),
                "key_type": "ed25519",
                "github_user": "fixture",
                "github_id": 1,
            })
            .to_string()
            .into_bytes(),
        )
    } else {
        let archive = packages
            .iter()
            .find(|package| path == format!("/archives/{}-{}", package.name, package.version));
        let versions: Vec<_> = packages
            .iter()
            .filter(|package| path.ends_with(&format!("/packages/{}", package.name)))
            .map(|package| {
                let sig = signers.publisher.sign(package.archive.checksum.as_bytes());
                let canonical = format!(
                    "registry:v1:{}@{}:{}:{sig}:{PUBLISHED_AT}",
                    package.name, package.version, package.archive.checksum
                );
                let registry_sig = signers.registry.sign(canonical.as_bytes());
                if !package.signed {
                    return serde_json::json!({
                        "name": package.name,
                        "vers": package.version,
                        "yanked": package.yanked,
                        "cksum": package.archive.checksum,
                        "sig": "",
                        "key_fp": "",
                        "dl": format!("http://{address}/archives/{}-{}", package.name, package.version),
                    });
                }
                serde_json::json!({
                    "name": package.name,
                    "vers": package.version,
                    "yanked": package.yanked,
                    "cksum": package.archive.checksum,
                    "sig": sig,
                    "key_fp": publisher_fp,
                    "registry_sig": registry_sig,
                    "registry_key_fp": "fixture-registry",
                    "published_at": PUBLISHED_AT,
                    "dl": format!("http://{address}/archives/{}-{}", package.name, package.version),
                })
            })
            .collect();
        match archive {
            Some(package) => ("200 OK", package.archive.data.clone()),
            None if versions.is_empty() => ("404 Not Found", br#"{"error":"not found"}"#.to_vec()),
            None => (
                "200 OK",
                serde_json::json!({ "versions": versions })
                    .to_string()
                    .into_bytes(),
            ),
        }
    };
    write!(
        stream,
        "HTTP/1.1 {status}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
        body.len()
    )
    .and_then(|()| stream.write_all(&body))
    .unwrap();
    true
}

struct Project {
    root: tempfile::TempDir,
    registry: Registry,
}

impl Project {
    fn new(dependencies: &str) -> Self {
        let project = Self {
            root: support::tempdir(),
            registry: Registry::start(),
        };
        std::fs::create_dir(project.root.path().join("app")).unwrap();
        project.manifest(dependencies);
        std::fs::write(project.root.path().join("app/main.hew"), "fn main() {}\n").unwrap();
        project
    }

    fn manifest(&self, dependencies: &str) {
        std::fs::write(
            self.root.path().join("app/hew.toml"),
            format!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n{dependencies}"
            ),
        )
        .unwrap();
    }

    fn hew(&self, args: &[&str]) -> String {
        let output = self.run(args);
        support::assert_success(&output, &args.join(" "));
        String::from_utf8(output.stdout).unwrap()
    }

    fn run(&self, args: &[&str]) -> std::process::Output {
        let mut command = hew_command();
        command
            .args(args)
            .current_dir(self.root.path().join("app"))
            .env("HEW_HOME", self.root.path().join("home"))
            .env("HEW_REGISTRY", format!("http://{}", self.registry.address))
            .env("NO_PROXY", "127.0.0.1")
            .env_remove("HEW_FORMAT");
        support::run_bounded_command(command, format!("hew {}", args.join(" ")))
    }

    /// Each locked package and its version.
    fn locked(&self) -> Vec<String> {
        let lock = std::fs::read_to_string(self.root.path().join("app/hew.lock")).unwrap();
        let lock: toml::Table = toml::from_str(&lock).unwrap();
        let mut packages: Vec<_> = lock["package"]
            .as_array()
            .unwrap()
            .iter()
            .map(|package| {
                let text = |key: &str| package[key].as_str().unwrap().to_owned();
                format!("{} {}", text("name"), text("version"))
            })
            .collect();
        packages.sort();
        packages
    }
}

#[test]
fn only_an_update_moves_a_locked_version() {
    let project = Project::new("top = \"^1.0.0\"\n");
    project.registry.publish("base", "1.0.0", "");
    project
        .registry
        .publish("top", "1.0.0", "base = \"^1.0.0\"\n");
    project.hew(&["pkg", "install"]);
    assert_eq!(project.locked(), ["base 1.0.0", "top 1.0.0"]);

    project.registry.publish("base", "1.1.0", "");
    project
        .registry
        .publish("top", "1.1.0", "base = \"^1.0.0\"\n");
    project.registry.publish("top", "2.0.0", "");
    project.registry.publish("new", "0.3.0", "");
    project.registry.yank("base", "1.0.0");
    let added = project.hew(&["add", "new"]);
    assert_eq!(added, "Added new@^0.3.0 to hew.toml\n");
    project.hew(&["check"]);
    assert_eq!(project.locked(), ["base 1.0.0", "new 0.3.0", "top 1.0.0"]);
    project.hew(&["pkg", "install"]);
    assert_eq!(project.locked(), ["base 1.0.0", "new 0.3.0", "top 1.0.0"]);

    let listed = project.hew(&["pkg", "outdated", "--format", "json"]);
    let listed: serde_json::Value = serde_json::from_str(&listed).unwrap();
    assert_eq!(
        listed["dependencies"][1],
        serde_json::json!({
            "name": "top", "requirement": "^1.0.0", "locked": "1.0.0", "compatible": "1.1.0",
            "latest": "2.0.0", "outdated": true, "path": null,
        })
    );

    let manifest = std::fs::read(project.root.path().join("app/hew.toml")).unwrap();
    assert_eq!(
        project.hew(&["update", "top"]),
        "Updated top 1.0.0 \u{2192} 1.1.0\n"
    );
    assert_eq!(
        project.hew(&["update"]),
        "Updated base 1.0.0 \u{2192} 1.1.0\n"
    );
    assert_eq!(project.hew(&["update"]), "Everything is up to date.\n");
    let table = project.hew(&["pkg", "outdated"]);
    assert!(table.contains("newer than `^1.0.0` admits"), "{table}");
    assert_eq!(
        std::fs::read(project.root.path().join("app/hew.toml")).unwrap(),
        manifest
    );
}

#[test]
fn a_requirement_that_excludes_the_locked_version_moves_it() {
    let project = Project::new("base = \"^1.0.0\"\ntop = \"^1.0.0\"\n");
    project.registry.publish("base", "1.0.0", "");
    project.registry.publish("top", "1.0.0", "");
    project.hew(&["pkg", "install"]);
    project.registry.publish("base", "1.2.0", "");
    project.registry.publish("top", "1.1.0", "");
    project.manifest("base = \"^1.1.0\"\ntop = \"^1.0.0\"\n");
    project.hew(&["check"]);
    assert_eq!(project.locked(), ["base 1.2.0", "top 1.0.0"]);
}

#[test]
fn a_locked_unsigned_package_installs_once_it_is_accepted() {
    let project = Project::new("plain = \"^1.0.0\"\n");
    project.registry.publish("plain", "1.0.0", "");
    project.registry.remove_signature("plain", "1.0.0");
    project.hew(&["pkg", "install", "--allow-unsigned"]);

    // Another checkout has the lock file, but neither the cache nor the packages.
    let fresh_checkout = || {
        std::fs::remove_dir_all(project.root.path().join("home")).unwrap();
        std::fs::remove_dir_all(project.root.path().join("app/.hew")).unwrap();
    };
    fresh_checkout();
    let refused = project.run(&["pkg", "install", "--locked"]);
    assert!(!refused.status.success());
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(stderr.contains("--allow-unsigned"), "{stderr}");
    project.hew(&["pkg", "install", "--locked", "--allow-unsigned"]);
    project.hew(&["check"]);

    project.registry.publish("plain", "1.1.0", "");
    project.registry.remove_signature("plain", "1.1.0");
    assert!(!project.run(&["update"]).status.success());
    assert_eq!(
        project.hew(&["update", "--allow-unsigned"]),
        "Updated plain 1.0.0 \u{2192} 1.1.0\n"
    );

    let manifest = project.root.path().join("app/hew.toml");
    let text = std::fs::read_to_string(&manifest).unwrap().replace(
        "[dependencies]",
        "authors = [\"A\"]\ndescription = \"d\"\nlicense = \"MIT\"\n\n[dependencies]",
    );
    std::fs::write(&manifest, text).unwrap();
    let refused = project.run(&["pkg", "publish", "--dry-run"]);
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(stderr.contains("--allow-unsigned"), "{stderr}");
    project.hew(&["pkg", "publish", "--dry-run", "--allow-unsigned"]);
}

#[test]
fn an_error_inside_a_package_names_the_hew_it_was_made_for() {
    let project = Project::new("old = \"^1.0.0\"\n");
    project.registry.publish_source(
        "old",
        "1.0.0",
        "hew = \">=0.10.0\"\n",
        "pub fn f() -> i64 { true }\n",
    );
    std::fs::write(
        project.root.path().join("app/main.hew"),
        "import old;\n\nfn main() { println(old.f()); }\n",
    )
    .unwrap();
    project.hew(&["pkg", "install"]);
    let failed = project.run(&["check"]);
    assert!(!failed.status.success());
    let stderr = String::from_utf8_lossy(&failed.stderr);
    assert_eq!(
        stderr
            .matches("note: old 1.0.0 was made for Hew 0.10; this is Hew ")
            .count(),
        1,
        "{stderr}"
    );
}
