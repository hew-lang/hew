//! Decides which open document is checked next.
//!
//! An edit makes the facts about its document, and about every document that
//! reads it, outdated. Each is checked again on its own, so a request waits
//! only for the documents its answer comes from. The document someone waits
//! for goes first, then edited ones, then those that depend on them.

use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, RwLock};
use std::time::Duration;

use dashmap::DashMap;
use hew_compile::SourceAnalysisBatch;
use tokio::sync::watch;
use tokio::task::JoinSet;
use tokio::time::Instant;
use tower_lsp_server::ls_types::{Diagnostic, MessageType, Uri as Url};
use tower_lsp_server::Client;

use super::analysis::{self, editor_options, editor_sources, published_diagnostics};
use super::test_runner::with_test_diagnostics;
use super::uri::source_file_key;
use super::{project_rename, DocumentState, HewLanguageServer, OpenDocument};

/// How long an edited document waits for the next keystroke before it is
/// checked, unless a request needs the answer now.
const EDIT_DELAY: Duration = Duration::from_millis(100);

/// How long the documents that read an edited one wait. They are not what the
/// user is typing in, so a short pause must not start checking all of them.
const DEPENDENT_DELAY: Duration = Duration::from_millis(250);

/// How soon a request needs its documents.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Need {
    /// Someone looks at the cursor until the answer comes.
    Now,
    /// The editor refreshes what it shows; typing may finish first.
    Soon,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Cause {
    /// The document's own text changed.
    Edit,
    /// Something the document reads changed.
    Dependency,
}

#[derive(Debug, Clone, Copy)]
struct Pending {
    revision: u64,
    cause: Cause,
    due: Instant,
}

/// The documents whose facts are outdated, and who waits for them.
#[derive(Debug, Default)]
pub(super) struct Schedule {
    pending: HashMap<Url, Pending>,
    waiting: HashMap<Url, Waiting>,
    /// The revision each running check started from.
    running: Vec<(Url, u64)>,
    last_revision: u64,
    worker: bool,
}

#[derive(Debug, Default, Clone, Copy)]
struct Waiting {
    now: usize,
    soon: usize,
}

#[derive(Debug, PartialEq, Eq)]
enum Next {
    Check(Url, u64, Cause),
    /// Nothing can start before this moment.
    At(Instant),
    /// Nothing can start before a running check ends or the schedule changes.
    Wait,
    Finished,
}

impl Schedule {
    fn mark(&mut self, uri: &Url, cause: Cause, now: Instant) {
        self.last_revision += 1;
        let edited = cause == Cause::Edit
            || self
                .pending
                .get(uri)
                .is_some_and(|pending| pending.cause == Cause::Edit);
        let (cause, delay) = if edited {
            (Cause::Edit, EDIT_DELAY)
        } else {
            (Cause::Dependency, DEPENDENT_DELAY)
        };
        self.pending.insert(
            uri.clone(),
            Pending {
                revision: self.last_revision,
                cause,
                due: now + delay,
            },
        );
    }

    fn is_current(&self, uri: &Url, revision: u64) -> bool {
        self.pending
            .get(uri)
            .is_some_and(|pending| pending.revision == revision)
    }

    /// Choose the check to start. An edit may start while the check it replaced
    /// still runs, so typing never waits for an answer nobody wants.
    fn next(&mut self, now: Instant, parallel: usize) -> Next {
        let ready = self
            .pending
            .iter()
            .filter(|(uri, pending)| {
                let mut running = self.running.iter().filter(|(running, _)| running == *uri);
                match (running.next(), running.next()) {
                    (None, _) => true,
                    (Some((_, revision)), None) => *revision != pending.revision,
                    _ => false,
                }
            })
            .map(|(uri, pending)| {
                let waiting = self.waiting.get(uri).copied().unwrap_or_default();
                let rank = match pending.cause {
                    _ if waiting.now > 0 => 0,
                    Cause::Edit => 1,
                    Cause::Dependency if waiting.soon > 0 => 2,
                    Cause::Dependency => 3,
                };
                let due = if rank == 0 { now } else { pending.due };
                (due > now, rank, pending.revision, due, uri, pending.cause)
            })
            // A free slot is for what the user waits for or edits.
            .filter(|(_, rank, ..)| {
                self.running.len() < if *rank < 2 { parallel + 1 } else { parallel }
            })
            .min_by_key(|(later, rank, revision, due, ..)| {
                if *later {
                    (true, 0, Some(*due), 0)
                } else {
                    (false, *rank, None, *revision)
                }
            });
        match ready {
            Some((false, _, revision, _, uri, cause)) => {
                let uri = uri.clone();
                self.running.push((uri.clone(), revision));
                Next::Check(uri, revision, cause)
            }
            Some((true, _, _, due, ..)) => Next::At(due),
            None if self.pending.is_empty() && self.running.is_empty() => Next::Finished,
            None => Next::Wait,
        }
    }
}

/// Everything a check needs apart from the connection that asked for it.
#[derive(Clone)]
struct Worker {
    client: Client,
    documents: Arc<DashMap<Url, DocumentState>>,
    open_documents: Arc<RwLock<HashMap<Url, OpenDocument>>>,
    open_generation: Arc<AtomicU64>,
    rename_analysis: Arc<Mutex<Option<project_rename::EditorCheck>>>,
    test_diagnostics: Arc<DashMap<Url, Vec<Diagnostic>>>,
    analysis_jobs: Arc<tokio::sync::Mutex<()>>,
    schedule: watch::Sender<Schedule>,
    dependencies: Arc<Mutex<Option<SourceAnalysisBatch>>>,
    extra_pkg_paths: Vec<std::path::PathBuf>,
    refresh_hints: bool,
    refresh_diagnostics: bool,
}

struct Checked {
    uri: Url,
    revision: u64,
    cause: Cause,
    /// `None` when an edit replaced the text before the check finished.
    document: Option<Box<DocumentState>>,
}

impl Worker {
    async fn run(self) {
        // Leave the editor and the rest of the machine room to work.
        let parallel =
            std::thread::available_parallelism().map_or(1, |cores| (cores.get() / 2).clamp(1, 4));
        let mut changes = self.schedule.subscribe();
        let mut checks = JoinSet::new();
        let mut started = HashMap::new();
        let mut dependents_changed = false;
        loop {
            changes.mark_unchanged();
            let mut next = Next::Wait;
            self.schedule.send_if_modified(|schedule| {
                next = schedule.next(Instant::now(), parallel);
                if next == Next::Finished {
                    schedule.worker = false;
                }
                false
            });
            match next {
                Next::Check(uri, revision, cause) => {
                    let key = (uri.clone(), revision);
                    if let Some(check) = self.prepare(uri, revision, cause).await {
                        started.insert(checks.spawn_blocking(check).id(), key);
                    } else {
                        self.release(&key, true);
                    }
                }
                Next::At(due) => {
                    tokio::select! {
                        () = tokio::time::sleep_until(due) => {}
                        _ = changes.changed() => {}
                        Some(finished) = checks.join_next_with_id() => {
                            dependents_changed |= self.finish(finished, &mut started).await;
                        }
                    }
                }
                Next::Wait => {
                    tokio::select! {
                        _ = changes.changed() => {}
                        Some(finished) = checks.join_next_with_id() => {
                            dependents_changed |= self.finish(finished, &mut started).await;
                        }
                    }
                }
                Next::Finished => {
                    self.refresh_views(dependents_changed);
                    return;
                }
            }
        }
    }

    /// Take the sources a check reads. Text that changes later makes the
    /// document outdated again, so the check itself runs without any lock.
    async fn prepare(
        &self,
        uri: Url,
        revision: u64,
        cause: Cause,
    ) -> Option<impl FnOnce() -> Checked + Send + 'static> {
        let _analysis = self.analysis_jobs.lock().await;
        let (sources, source, generation) = {
            let open = self.open_documents.read().ok()?;
            let source = match open.get(&uri) {
                Some(document) => document.source.clone(),
                None => self.documents.get(&uri)?.source.clone(),
            };
            let generation = self.open_generation.load(Ordering::Acquire);
            (editor_sources(&self.documents, &open), source, generation)
        };
        let mut batch = self
            .dependencies
            .lock()
            .ok()
            .as_deref()
            .and_then(Option::as_ref)
            .map_or_else(
                || {
                    SourceAnalysisBatch::new(editor_options(
                        hew_compile::SourceSet::new(),
                        &self.extra_pkg_paths,
                    ))
                },
                |batch| batch.for_documents(hew_compile::SourceSet::new()),
            )
            .for_documents(sources);
        let worker = self.clone();
        Some(move || {
            let superseded = || !worker.schedule.borrow().is_current(&uri, revision);
            let document = (!superseded())
                .then(|| batch.run_source_frontend(&source, &analysis::root_label(&uri)))
                .filter(|_| !superseded())
                .map(|state| {
                    if let Ok(mut dependencies) = worker.dependencies.lock() {
                        match dependencies.as_mut() {
                            Some(dependencies) => dependencies.retain_dependencies(&batch),
                            None => {
                                *dependencies =
                                    Some(batch.for_documents(hew_compile::SourceSet::new()));
                            }
                        }
                    }
                    if cause == Cause::Edit {
                        project_rename::EditorCheck::retain(
                            &worker.rename_analysis,
                            &state,
                            batch,
                            generation,
                        );
                    }
                    Box::new(analysis::finish_analysis(
                        &uri,
                        &source,
                        &worker.documents,
                        state,
                    ))
                });
            Checked {
                uri,
                revision,
                cause,
                document,
            }
        })
    }

    /// Install a finished check and show what it found. Returns whether an
    /// editor view of a document without a text change needs to be redrawn.
    async fn finish(
        &self,
        finished: Result<(tokio::task::Id, Checked), tokio::task::JoinError>,
        started: &mut HashMap<tokio::task::Id, (Url, u64)>,
    ) -> bool {
        let (id, checked) = match finished {
            Ok((id, checked)) => (id, Some(checked)),
            Err(error) => (error.id(), None),
        };
        let Some(key) = started.remove(&id) else {
            return false;
        };
        let Some(checked) = checked else {
            // Without its facts the document stays silent until its next edit,
            // rather than failing over and over.
            self.release(&key, true);
            self.client
                .log_message(
                    MessageType::ERROR,
                    format!("Checking {} failed inside the compiler", key.0.as_str()),
                )
                .await;
            return false;
        };
        let _analysis = self.analysis_jobs.lock().await;
        let current = self
            .schedule
            .borrow()
            .is_current(&checked.uri, checked.revision);
        let Some(document) = checked.document.filter(|_| current) else {
            self.release(&key, false);
            return false;
        };
        let mut shown = HashSet::from([checked.uri.clone()]);
        shown.extend(document.diagnostics_by_uri.keys().cloned());
        if let Some(previous) = self.documents.insert(checked.uri.clone(), *document) {
            shown.extend(previous.diagnostics_by_uri.into_keys());
        }
        self.release(&key, true);
        let outdated = self.schedule.borrow().pending.keys().cloned().collect();
        let published = published_diagnostics(&self.documents, shown, &outdated);
        for (uri, diagnostics) in with_test_diagnostics(published, &self.test_diagnostics) {
            self.client
                .publish_diagnostics(uri, diagnostics, None)
                .await;
        }
        checked.cause == Cause::Dependency
    }

    /// Give a check's slot back. `settled` also makes its document readable,
    /// unless it became outdated in the meantime.
    fn release(&self, (uri, revision): &(Url, u64), settled: bool) {
        self.schedule.send_modify(|schedule| {
            if let Some(slot) = schedule
                .running
                .iter()
                .position(|running| running.0 == *uri && running.1 == *revision)
            {
                schedule.running.swap_remove(slot);
            }
            if settled && schedule.is_current(uri, *revision) {
                schedule.pending.remove(uri);
            }
        });
    }

    /// An editor redraws the document it changed. Others need a request.
    fn refresh_views(&self, dependents_changed: bool) {
        let client = self.client.clone();
        let hints = self.refresh_hints && dependents_changed;
        let diagnostics = self.refresh_diagnostics;
        tokio::spawn(async move {
            tokio::join!(
                async {
                    if diagnostics {
                        let _ = client.workspace_diagnostic_refresh().await;
                    }
                },
                async {
                    if hints {
                        let _ = client.inlay_hint_refresh().await;
                    }
                },
            );
        });
    }
}

/// Counts a request among those waiting until it is answered or cancelled.
struct WaitingRequest<'a> {
    schedule: &'a watch::Sender<Schedule>,
    documents: Vec<Url>,
    need: Need,
}

impl<'a> WaitingRequest<'a> {
    fn new(schedule: &'a watch::Sender<Schedule>, documents: Vec<Url>, need: Need) -> Self {
        let waiting = Self {
            schedule,
            documents,
            need,
        };
        waiting.count(|count| *count += 1);
        waiting
    }

    fn count(&self, change: impl Fn(&mut usize)) {
        self.schedule.send_modify(|schedule| {
            for uri in &self.documents {
                let waiting = schedule.waiting.entry(uri.clone()).or_default();
                change(match self.need {
                    Need::Now => &mut waiting.now,
                    Need::Soon => &mut waiting.soon,
                });
                if waiting.now == 0 && waiting.soon == 0 {
                    schedule.waiting.remove(uri);
                }
            }
        });
    }
}

impl Drop for WaitingRequest<'_> {
    fn drop(&mut self) {
        self.count(|count| *count -= 1);
    }
}

impl HewLanguageServer {
    /// Have documents checked again. Callers hold `analysis_jobs`.
    pub(super) fn schedule_checks(&self, documents: impl IntoIterator<Item = Url>, cause: Cause) {
        let documents: Vec<_> = documents.into_iter().collect();
        if documents.is_empty() {
            return;
        }
        let mut start = false;
        self.schedule.send_modify(|schedule| {
            let now = Instant::now();
            for uri in &documents {
                schedule.mark(uri, cause, now);
            }
            start = !std::mem::replace(&mut schedule.worker, true);
        });
        if start {
            tokio::spawn(self.worker().run());
        }
    }

    /// Have an edited document checked, and every document that read other
    /// text for it. `was_on_disk` says that the new text is what the disk
    /// already had, so an import that failed before still fails.
    pub(super) fn text_changed(&self, uri: &Url, was_on_disk: bool) {
        self.forget_test_results(uri);
        *self.analysis_versions.entry(uri.clone()).or_insert(0) += 1;
        self.schedule_checks([uri.clone()], Cause::Edit);
        self.dependents_changed(uri, !was_on_disk);
    }

    /// Have the documents checked that read other text for `uri` than it has now.
    pub(super) fn dependents_changed(&self, uri: &Url, unresolved: bool) {
        let open_text = self.open_documents.read().ok().and_then(|open| {
            open.get(uri)
                .map(|document| document.source.clone())
                .or_else(|| self.context_source(uri).map(|(_, text)| text))
        });
        let current = analysis::current_fingerprint(uri, open_text.as_deref());
        let mut outdated: HashSet<_> =
            analysis::outdated_dependents(uri, current.as_deref(), unresolved, &self.documents)
                .into_iter()
                .collect();
        // A check that is still running may have read either text.
        let key = source_file_key(uri);
        outdated.extend(
            self.schedule
                .borrow()
                .running
                .iter()
                .map(|(running, _)| running)
                .filter(|running| *running != uri)
                .filter(|running| {
                    self.documents
                        .get(running)
                        .and_then(|document| {
                            Some(document.dependency_uris.as_ref()?.contains_key(&key))
                        })
                        .unwrap_or(true)
                })
                .cloned(),
        );
        self.schedule_checks(outdated, Cause::Dependency);
    }

    /// Drop a closed document's pending check, or one whose facts were just
    /// replaced. A running check then finds itself outdated.
    pub(super) fn unschedule(&self, uri: &Url) {
        self.schedule.send_modify(|schedule| {
            schedule.pending.remove(uri);
        });
    }

    /// The documents whose facts predate the text the editor shows.
    pub(super) fn outdated(&self) -> HashSet<Url> {
        self.schedule.borrow().pending.keys().cloned().collect()
    }

    fn worker(&self) -> Worker {
        Worker {
            client: self.client.clone(),
            documents: Arc::clone(&self.documents),
            open_documents: Arc::clone(&self.open_documents),
            open_generation: Arc::clone(&self.open_generation),
            rename_analysis: Arc::clone(&self.rename_analysis),
            test_diagnostics: Arc::clone(&self.test_diagnostics),
            analysis_jobs: Arc::clone(&self.analysis_jobs),
            schedule: self.schedule.clone(),
            dependencies: Arc::clone(&self.dependencies),
            extra_pkg_paths: self.extra_pkg_paths.clone(),
            refresh_hints: self.supports_inlay_refresh(),
            refresh_diagnostics: self
                .diagnostic_refresh_supported
                .read()
                .is_ok_and(|supported| *supported),
        }
    }

    /// Wait until the facts about one document match its text. The returned
    /// guard keeps every document as it is while the answer is read.
    pub(super) async fn checked(&self, uri: &Url, need: Need) -> tokio::sync::MutexGuard<'_, ()> {
        self.settled(need, |pending, _| pending == uri).await
    }

    /// [`Self::checked`] for an answer that can point into another document,
    /// whose text must then be the one the editor shows.
    pub(super) async fn checked_with_edits(
        &self,
        uri: &Url,
        need: Need,
    ) -> tokio::sync::MutexGuard<'_, ()> {
        self.settled(need, |pending, cause| {
            pending == uri || cause == Cause::Edit
        })
        .await
    }

    /// Wait for every document that is outdated now.
    pub(super) async fn all_checked(&self, need: Need) -> tokio::sync::MutexGuard<'_, ()> {
        self.settled(need, |_, _| true).await
    }

    async fn settled(
        &self,
        need: Need,
        concerns: impl Fn(&Url, Cause) -> bool,
    ) -> tokio::sync::MutexGuard<'_, ()> {
        let mut changes = self.schedule.subscribe();
        // An edit that arrives later in another document must not extend this
        // request.
        let documents: Vec<_> = changes
            .borrow_and_update()
            .pending
            .iter()
            .filter(|(uri, pending)| concerns(uri, pending.cause))
            .map(|(uri, _)| uri.clone())
            .collect();
        let _waiting = (!documents.is_empty())
            .then(|| WaitingRequest::new(&self.schedule, documents.clone(), need));
        loop {
            // The lock comes first, so nothing changes between the test and
            // the read. It is never held while waiting for the check itself.
            let analysis = self.analysis_jobs.lock().await;
            let settled = {
                let schedule = changes.borrow_and_update();
                !documents
                    .iter()
                    .any(|uri| schedule.pending.contains_key(uri))
            };
            if settled {
                return analysis;
            }
            drop(analysis);
            changes
                .changed()
                .await
                .expect("the server owns the schedule");
        }
    }
}

#[cfg(test)]
mod tests {
    use std::str::FromStr as _;

    use super::super::uri::FileUriExt as _;
    use super::*;

    fn uri(name: &str) -> Url {
        Url::from_str(&format!("file:///{name}.hew")).unwrap()
    }

    fn started(schedule: &mut Schedule, now: Instant) -> Vec<String> {
        std::iter::from_fn(|| match schedule.next(now, 4) {
            Next::Check(uri, ..) => Some(uri.as_str().replace("file:///", "")),
            _ => None,
        })
        .collect()
    }

    #[test]
    fn the_document_someone_waits_for_is_checked_first() {
        let now = Instant::now();
        let mut schedule = Schedule::default();
        schedule.mark(&uri("reader"), Cause::Dependency, now);
        schedule.mark(&uri("shown"), Cause::Dependency, now);
        schedule.mark(&uri("edited"), Cause::Edit, now);
        schedule.mark(&uri("open"), Cause::Dependency, now);
        schedule
            .waiting
            .insert(uri("open"), Waiting { now: 1, soon: 0 });
        schedule
            .waiting
            .insert(uri("shown"), Waiting { now: 0, soon: 1 });

        assert_eq!(
            schedule.next(now, 4),
            Next::Check(uri("open"), 4, Cause::Dependency)
        );
        assert_eq!(schedule.next(now, 4), Next::At(now + EDIT_DELAY));
        assert_eq!(
            started(&mut schedule, now + DEPENDENT_DELAY),
            ["edited.hew", "shown.hew", "reader.hew"]
        );
    }

    #[test]
    fn an_edit_starts_beside_one_check_it_replaced() {
        let now = Instant::now();
        let mut schedule = Schedule::default();
        let mut later = now;
        for expected in [1, 1, 0] {
            schedule.mark(&uri("edited"), Cause::Edit, later);
            later += EDIT_DELAY;
            assert_eq!(started(&mut schedule, later).len(), expected);
        }
        schedule.running.remove(0);
        assert_eq!(
            schedule.next(later, 4),
            Next::Check(uri("edited"), 3, Cause::Edit)
        );
    }

    #[test]
    fn dependents_leave_a_slot_for_the_next_edit() {
        let now = Instant::now();
        let mut schedule = Schedule::default();
        for name in ["a", "b", "c"] {
            schedule.mark(&uri(name), Cause::Dependency, now);
        }
        let now = now + DEPENDENT_DELAY;
        assert!(matches!(schedule.next(now, 1), Next::Check(..)));
        assert_eq!(schedule.next(now, 1), Next::Wait);
        schedule.mark(&uri("edited"), Cause::Edit, now);
        assert_eq!(
            schedule.next(now + EDIT_DELAY, 1),
            Next::Check(uri("edited"), 4, Cause::Edit)
        );
    }

    #[test]
    fn an_edited_document_stays_edited_when_a_dependency_changes_too() {
        let now = Instant::now();
        let mut schedule = Schedule::default();
        schedule.mark(&uri("edited"), Cause::Edit, now);
        schedule.mark(&uri("edited"), Cause::Dependency, now);
        assert_eq!(
            schedule.next(now + EDIT_DELAY, 1),
            Next::Check(uri("edited"), 2, Cause::Edit)
        );
    }

    #[tokio::test]
    async fn only_new_text_outdates_the_documents_that_read_a_file() {
        use tower_lsp_server::LanguageServer as _;

        let folder = analysis::tests::make_temp_workspace_dir(&[
            ("rates.hew", "pub fn rate() -> i64 { 2 }\n"),
            (
                "main.hew",
                "import rates;\nfn main() { let rate: i64 = rates.rate(); println(rate); }\n",
            ),
        ]);
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let file = |name: &str| Url::from_checked_file_path(folder.join(name)).unwrap();
        let (main, rates) = (file("main.hew"), file("rates.hew"));
        let open = |uri: &Url| {
            let text = std::fs::read_to_string(uri.to_checked_file_path().unwrap()).unwrap();
            serde_json::from_value(serde_json::json!({"textDocument": {
                "uri": uri, "languageId": "hew", "version": 1, "text": text,
            }}))
            .unwrap()
        };
        server.did_open(open(&main)).await;
        drop(server.all_checked(Need::Now).await);
        assert!(server.outdated().is_empty());

        server.did_open(open(&rates)).await;
        assert!(!server.outdated().contains(&main));
        server
            .did_change(
                serde_json::from_value(serde_json::json!({
                    "textDocument": {"uri": rates, "version": 2},
                    "contentChanges": [{"text": "pub fn rate() -> string { \"2\" }\n"}],
                }))
                .unwrap(),
            )
            .await;
        assert!(server.outdated().contains(&main));
        drop(server.all_checked(Need::Now).await);
        let errors = |uri: &Url| {
            let document = server.documents.get(uri).unwrap();
            document.diagnostics_by_uri.get(uri).map_or(0, Vec::len)
        };
        assert_eq!(errors(&main), 1);

        // Closing without saving returns its readers to the file on disk.
        server
            .did_close(
                serde_json::from_value(serde_json::json!({"textDocument": {"uri": rates}}))
                    .unwrap(),
            )
            .await;
        drop(server.all_checked(Need::Now).await);
        assert_eq!(errors(&main), 0);

        // An event for the text it already read changes nothing.
        server
            .did_change_watched_files(
                serde_json::from_value(serde_json::json!({"changes": [{"uri": rates, "type": 2}]}))
                    .unwrap(),
            )
            .await;
        assert!(server.outdated().is_empty());
        std::fs::remove_dir_all(folder).unwrap();
    }
}
