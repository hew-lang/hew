//! A cluster larger than one relay's former table could join, as processes.
//!
//! Every member seeds the first one, so that member relays each pair of the
//! others. The cluster must reach one full view of members and names, and
//! reach it again after the seed restarts: a restarted seed is a new session
//! that learns every member and name from scratch while the members still
//! refute having buried each other.
//!
//! The 64-node design bound of `HEW-DIST-SPEC.md` is covered without load by
//! the relay unit tests: that many unoptimized processes overload a CI runner.
//! Run by hand with `HEW_SCALE_NODES=<n>` to try another size.

#![cfg(target_os = "linux")]

mod support;

use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc::{channel, RecvTimeoutError, Sender};
use std::time::{Duration, Instant};

use support::{hew_binary, require_codegen};

const NODES: usize = 24;
/// A cold native compile of the fixture on the slowest runner.
const COMPILE_TIMEOUT: Duration = Duration::from_mins(4);
/// A hang guard, not a target.
const VIEW_TIMEOUT: Duration = Duration::from_mins(2);

/// A member's index and its latest `(alive, names)` view.
type View = (usize, (usize, usize));

struct Cluster {
    binary: PathBuf,
    credentials: tempfile::TempDir,
    port: u16,
    members: Vec<Child>,
    views: Vec<(usize, usize)>,
    report: Sender<View>,
    reports: std::sync::mpsc::Receiver<View>,
}

impl Cluster {
    fn start(binary: &Path, nodes: usize) -> Self {
        let names: Vec<String> = (0..nodes).map(|index| format!("n{index}")).collect();
        let roles: Vec<&str> = names.iter().map(String::as_str).collect();
        let credentials = support::distributed::credentials(&roles);
        // The seed needs a port that its members know and that it can bind
        // again after a restart.
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .and_then(|listener| listener.local_addr())
            .expect("choose the seed port")
            .port();
        let (report, reports) = channel();
        let mut cluster = Self {
            binary: binary.to_path_buf(),
            credentials,
            port,
            members: Vec::new(),
            views: vec![(0, 0); nodes],
            report,
            reports,
        };
        for index in 0..nodes {
            let member = cluster.spawn(index);
            cluster.members.push(member);
        }
        cluster
    }

    fn spawn(&self, index: usize) -> Child {
        let mut command = Command::new(&self.binary);
        command
            .env("HEW_DIST_ROLE", format!("n{index}"))
            .env("HEW_DIST_KX_DIR", self.credentials.path())
            .env_remove("HEW_DIST_SEED")
            .stdout(Stdio::piped())
            .stderr(Stdio::null());
        if index == 0 {
            command.env("HEW_DIST_LISTEN", format!("tcp://127.0.0.1:{}", self.port));
        } else {
            command
                .env("HEW_DIST_LISTEN", "tcp://127.0.0.1:0")
                .env("HEW_DIST_SEED", format!("tcp://127.0.0.1:{}", self.port));
        }
        let mut child = command
            .spawn()
            .unwrap_or_else(|error| panic!("spawn member {index}: {error}"));
        let stdout = child.stdout.take().expect("member stdout");
        let report = self.report.clone();
        std::thread::spawn(move || {
            for line in BufReader::new(stdout).lines().map_while(Result::ok) {
                let mut words = line.split(' ');
                if words.next() != Some("VIEW") {
                    continue;
                }
                let mut count = || words.next()?.parse::<usize>().ok();
                if let (Some(alive), Some(names)) = (count(), count()) {
                    let _ = report.send((index, (alive, names)));
                }
            }
        });
        child
    }

    /// Kill the seed, wait until every other member has lost it, and start it
    /// again on the same port with the same identity.
    fn restart_seed(&mut self) {
        self.members[0].kill().expect("kill the seed");
        self.members[0].wait().expect("reap the seed");
        self.views[0] = (0, 0);
        // Without its relay every member is alone once it buries the rest.
        self.wait_for("every member buries the rest", 1..self.views.len(), (1, 1));
        self.members[0] = self.spawn(0);
    }

    fn wait_for(&mut self, what: &str, members: std::ops::Range<usize>, want: (usize, usize)) {
        let deadline = Instant::now() + VIEW_TIMEOUT;
        while self.views[members.clone()].iter().any(|view| *view != want) {
            let left = deadline.saturating_duration_since(Instant::now());
            match self.reports.recv_timeout(left) {
                Ok((index, view)) => self.views[index] = view,
                Err(RecvTimeoutError::Timeout) => panic!(
                    "{what}: not reached in {VIEW_TIMEOUT:?}; (alive, names) per member: {:?}",
                    self.views
                ),
                Err(RecvTimeoutError::Disconnected) => unreachable!("the cluster holds a sender"),
            }
        }
    }
}

impl Drop for Cluster {
    fn drop(&mut self) {
        for member in &mut self.members {
            let _ = member.kill();
            let _ = member.wait();
        }
    }
}

#[test]
fn a_cluster_on_one_seed_forms_and_recovers_from_a_seed_restart() {
    require_codegen();
    let nodes = std::env::var("HEW_SCALE_NODES")
        .ok()
        .map_or(NODES, |nodes| nodes.parse().expect("HEW_SCALE_NODES"));
    let binary = support::distributed::compiled_fixture(
        &hew_binary(),
        "cluster_member",
        &[],
        COMPILE_TIMEOUT,
        |_| {},
    );
    let mut cluster = Cluster::start(&binary, nodes);
    let started = Instant::now();
    cluster.wait_for("the cluster forms", 0..nodes, (nodes, nodes));
    println!("formed in {:?}", started.elapsed());
    cluster.restart_seed();
    let started = Instant::now();
    cluster.wait_for("the cluster re-forms", 0..nodes, (nodes, nodes));
    println!("re-formed in {:?}", started.elapsed());
}
