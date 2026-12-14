//! The typed control actor's component operations and consumed reply owners.

use std::collections::HashMap;
use std::ffi::c_void;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use tokio::sync::{Notify, OnceCell, RwLock};

use super::super::cache::{ArtifactCache, CacheKey};
use super::super::host::{Deployment, Error, Event, Host, PolicyLimit, Prepared, Snapshot, Status};
use super::native::{Api, Driver, Pointer, Worker};
use super::{format_digest, parse_digest, Receipt, Result};

pub(super) struct Control {
    pub host: Arc<Host>,
    pub cache: Arc<ArtifactCache>,
    pub jobs: Mutex<HashMap<String, Arc<ArtifactCache>>>,
    pub worker: Worker,
    pub handle: tokio::runtime::Handle,
    pub lifecycle: Mutex<Lifecycle>,
    pub drained: Notify,
    pub deployment: RwLock<Option<Deployment>>,
    pub prepared: Arc<Preparations>,
}

pub(super) enum Selection {
    Portable(Event),
    Native(Option<String>),
}

fn outcome(output: Option<String>) -> Vec<Value> {
    match output {
        None => vec![Value::Number(1), Value::Text(String::new())],
        Some(value) => vec![Value::Number(2), Value::Text(value)],
    }
}

// Only a digest lookup can request an upload. An oversized file on
// disk may be corrupt, so ask for the original without reading the file.
// The upload still has to pass the host's size, digest and validation checks.
fn needs_upload(error: &Error) -> bool {
    match error {
        Error::Cache(error) => matches!(
            error.kind(),
            std::io::ErrorKind::NotFound | std::io::ErrorKind::InvalidData
        ),
        Error::Refused(PolicyLimit::ComponentBytes) => true,
        _ => false,
    }
}

impl Control {
    fn identify(&self, bytes: &[u8]) -> Result<[u8; 32]> {
        self.host.policy().component(bytes.len())?;
        Ok(super::super::cache::digest(bytes))
    }

    async fn prepare(
        &self,
        cache: Arc<ArtifactCache>,
        digest: [u8; 32],
        bytes: Option<Vec<u8>>,
    ) -> std::result::Result<Prepared, Error> {
        let host = Arc::clone(&self.host);
        self.prepared
            .get(cache.key(digest), move || match &bytes {
                Some(bytes) => host.prepare_cached(&cache, bytes),
                None => host.restore(&cache, digest),
            })
            .await
    }

    async fn transform(self: &Arc<Self>, job: TransformJob) -> Result<Vec<Value>> {
        self.host
            .policy()
            .payload(&[job.event.source.len(), job.event.body.len()])?;
        if let Some(bytes) = &job.component {
            if self.identify(bytes)? != job.digest {
                return Err("job component does not match its requested digest".into());
            }
        }
        // An operator can pair an unqualified digest with trusted native
        // code. A contracted invocation promises the advertised component
        // limits, so it may never silently cross that execution boundary.
        let event = if job.portable_only {
            job.event
        } else {
            match self
                .worker
                .execute(move |driver| driver.filter(job.digest, job.event))
                .await?
            {
                Selection::Native(output) => return Ok(outcome(output)),
                Selection::Portable(event) => event,
            }
        };
        let supplied = job.component.is_some();
        let prepared = match self.prepare(job.cache, job.digest, job.component).await {
            Err(error) if !supplied && needs_upload(&error) => {
                return Ok(vec![Value::Number(0), Value::Text(String::new())]);
            }
            result => result?,
        };
        let deadline = self.host.policy().host_operation_timeout;
        Ok(outcome(
            self.host.transform(prepared, event, deadline).await?,
        ))
    }

    async fn replace(
        self: &Arc<Self>,
        digest: String,
        predecessor: u64,
        within_ms: u64,
    ) -> Result<Receipt> {
        let digest = parse_digest(&digest)?;
        let prepared = self.prepare(self.cache.clone(), digest, None).await?;
        let within = Duration::from_millis(within_ms);
        let active = self.deployment.read().await;
        if let Some(deployment) = active.as_ref() {
            let committed = deployment.replace(prepared, predecessor, within).await?;
            return Ok(Receipt {
                status: Status {
                    epoch: committed.epoch,
                    digest: committed.digest,
                },
                accepted: committed.snapshot.accepted,
            });
        }
        drop(active);
        let mut active = self.deployment.write().await;
        if active.is_some() || predecessor != 0 {
            return Err("deployment predecessor changed".into());
        }
        let deployment = tokio::time::timeout(
            within,
            self.host.activate(prepared, Snapshot { accepted: 0 }),
        )
        .await??;
        let status = deployment.status().await;
        *active = Some(deployment);
        Ok(Receipt {
            status,
            accepted: 0,
        })
    }

    async fn status(&self) -> Result<Status> {
        let active = self.deployment.read().await;
        match active.as_ref() {
            Some(deployment) => Ok(deployment.status().await),
            None => Ok(Status {
                epoch: 0,
                digest: [0; 32],
            }),
        }
    }

    async fn route(&self, expected: Option<Status>, event: Event) -> Result<Option<bool>> {
        let active = self.deployment.read().await;
        let deployment = active.as_ref().ok_or("no active deployment")?;
        let Some(expected) = expected else {
            return Ok(Some(deployment.route(event).await?));
        };
        match deployment.route_at(expected, event).await {
            Ok(accepted) => Ok(Some(accepted)),
            Err(super::super::host::Error::PredecessorChanged) => Ok(None),
            Err(error) => Err(error.into()),
        }
    }

    async fn preview(
        self: &Arc<Self>,
        digest: String,
        input: String,
        within_ms: u64,
    ) -> Result<String> {
        self.host.policy().payload(&[input.len()])?;
        let prepared = self
            .prepare(self.cache.clone(), parse_digest(&digest)?, None)
            .await?;
        let preview = serde_json::from_str(&input)?;
        let outcome = self
            .host
            .preview(prepared, preview, Duration::from_millis(within_ms))
            .await?;
        Ok(serde_json::to_string(&outcome)?)
    }

    pub async fn close(&self) -> Result<()> {
        {
            let mut lifecycle = self.lifecycle.lock().expect("control lifecycle poisoned");
            if lifecycle.closing {
                return Ok(());
            }
            lifecycle.closing = true;
        }
        loop {
            let notified = self.drained.notified();
            if self
                .lifecycle
                .lock()
                .expect("control lifecycle poisoned")
                .inflight
                == 0
            {
                break;
            }
            notified.await;
        }
        let native = self.worker.execute(Driver::close).await;
        let portable = if let Some(deployment) = self.deployment.write().await.take() {
            deployment.dispose().await?.map_err(Into::into)
        } else {
            Ok(())
        };
        native.and(portable)
    }

    fn dispatch<F, Fut>(self: Arc<Self>, replies: Replies, operation: F)
    where
        F: FnOnce(Arc<Self>) -> Fut + Send + 'static,
        Fut: std::future::Future<Output = Result<Vec<Value>>> + Send + 'static,
    {
        {
            let mut lifecycle = self.lifecycle.lock().expect("control lifecycle poisoned");
            if lifecycle.closing {
                drop(lifecycle);
                replies.finish(Err("component host closed".into()));
                return;
            }
            if lifecycle.inflight >= self.host.policy().max_control_operations {
                drop(lifecycle);
                replies.finish(Err(super::super::host::Error::Refused(
                    super::super::host::PolicyLimit::ControlOperations,
                )
                .into()));
                return;
            }
            lifecycle.inflight += 1;
        }
        let handle = self.handle.clone();
        let pending = Pending(Arc::clone(&self));
        handle.spawn(async move {
            replies.finish(operation(self).await);
            drop(pending);
        });
    }
}

type Slot = Arc<OnceCell<Prepared>>;

// Concurrent uploads and restores share one compilation per digest. Keep the
// map lock out of validation, disk I/O and waits on the same component.
#[derive(Default)]
pub(super) struct Preparations {
    entries: Mutex<HashMap<CacheKey, Slot>>,
}

impl Preparations {
    async fn get(
        self: &Arc<Self>,
        key: CacheKey,
        prepare: impl Fn() -> std::result::Result<Prepared, Error> + Send + 'static,
    ) -> std::result::Result<Prepared, Error> {
        let slot = {
            let mut entries = self.entries.lock().expect("prepared cache poisoned");
            Arc::clone(entries.entry(key).or_default())
        };
        let result = slot
            .get_or_try_init(|| async {
                let cache = Arc::clone(self);
                tokio::task::spawn_blocking(move || cache.with_eviction(prepare))
                    .await
                    .map_err(|error| Error::Engine(error.into()))?
            })
            .await
            .cloned();
        if result.is_err() {
            let mut entries = self.entries.lock().expect("prepared cache poisoned");
            // Release this caller's reference before unlocking. The last
            // failing waiter removes the slot unless a retry has filled it.
            drop(slot);
            if entries
                .get(&key)
                .is_some_and(|entry| Arc::strong_count(entry) == 1 && entry.get().is_none())
            {
                entries.remove(&key);
            }
        }
        result
    }

    fn with_eviction(
        &self,
        prepare: impl Fn() -> std::result::Result<Prepared, Error>,
    ) -> std::result::Result<Prepared, Error> {
        let mut remaining = self.entries.lock().expect("prepared cache poisoned").len();
        loop {
            match prepare() {
                Err(error @ Error::Refused(PolicyLimit::PreparedComponents)) if remaining > 0 => {
                    let mut entries = self.entries.lock().expect("prepared cache poisoned");
                    // A caller may still be acquiring the prepared owner. Live
                    // deployments and previews retain independent leases.
                    let unused = entries.iter().find_map(|(key, slot)| {
                        (Arc::strong_count(slot) == 1
                            && slot.get().is_some_and(Prepared::cache_exclusive))
                        .then_some(*key)
                    });
                    let Some(unused) = unused else {
                        return Err(error);
                    };
                    entries.remove(&unused);
                    remaining -= 1;
                }
                result => return result,
            }
        }
    }
}

#[derive(Default)]
pub(super) struct Lifecycle {
    closing: bool,
    inflight: usize,
}

struct Pending(Arc<Control>);
impl Drop for Pending {
    fn drop(&mut self) {
        self.0
            .lifecycle
            .lock()
            .expect("control lifecycle poisoned")
            .inflight -= 1;
        self.0.drained.notify_one();
    }
}

// A consumed capacity-one Sink is moved between the callback and native owner
// thread. Channel-backed endpoints explicitly support transfer between threads.
struct Replies {
    sinks: Vec<usize>,
    api: Api,
}

enum Value {
    Number(u64),
    Text(String),
}

impl Replies {
    fn new(control: &Control, sinks: &[Pointer]) -> Self {
        Self {
            sinks: sinks.iter().map(|sink| *sink as usize).collect(),
            api: control.worker.api,
        }
    }

    fn finish(mut self, result: Result<Vec<Value>>) {
        let sinks = std::mem::take(&mut self.sinks);
        let api = self.api;
        {
            let result = result.map(|values| {
                for (sink, value) in sinks[1..sinks.len() - 1].iter().zip(values) {
                    let sink = *sink as Pointer;
                    // SAFETY: each capacity-one endpoint has its sole writer here.
                    unsafe {
                        match value {
                            Value::Number(value) => {
                                (api.sink_write)(sink, (&raw const value).cast(), size_of::<u64>());
                            }
                            Value::Text(value) => {
                                (api.sink_write)(sink, value.as_ptr().cast(), value.len());
                            }
                        }
                    }
                }
            });
            let status: i64 = if let Err(error) = result {
                {
                    let text = error.to_string();
                    // SAFETY: last endpoint carries the independent error text.
                    unsafe {
                        (api.sink_write)(
                            *sinks.last().expect("error sink") as Pointer,
                            text.as_ptr().cast(),
                            text.len(),
                        );
                    }
                }
                1
            } else {
                0
            };
            // SAFETY: write completion after payload, then consume every endpoint.
            unsafe {
                (api.sink_write)(
                    sinks[0] as Pointer,
                    (&raw const status).cast(),
                    size_of::<i64>(),
                );
                for sink in sinks {
                    (api.sink_close)(sink as Pointer);
                }
            }
        }
    }
}

impl Drop for Replies {
    fn drop(&mut self) {
        let sinks = std::mem::take(&mut self.sinks);
        {
            for sink in sinks {
                // SAFETY: cancellation consumes the endpoints without a value.
                unsafe {
                    (self.api.sink_close)(sink as Pointer);
                }
            }
        }
    }
}

#[repr(C)]
struct Bytes {
    pointer: *const u8,
    offset: u32,
    length: u32,
}

#[repr(C)]
struct Callbacks {
    context: *const Control,
    prepare: unsafe extern "C" fn(*const Control, *const Bytes, Pointer, Pointer, Pointer),
    replace: unsafe extern "C" fn(
        *const Control,
        *const c_void,
        u64,
        u64,
        Pointer,
        Pointer,
        Pointer,
        Pointer,
        Pointer,
    ),
    status: unsafe extern "C" fn(*const Control, Pointer, Pointer, Pointer, Pointer),
    route: unsafe extern "C" fn(
        *const Control,
        bool,
        u64,
        *const c_void,
        *const c_void,
        *const c_void,
        Pointer,
        Pointer,
        Pointer,
    ),
    transform: unsafe extern "C" fn(
        *const Control,
        *const c_void,
        *const c_void,
        bool,
        bool,
        *const Bytes,
        *const c_void,
        *const c_void,
        Pointer,
        Pointer,
        Pointer,
        Pointer,
    ),
    preview: unsafe extern "C" fn(
        *const Control,
        *const c_void,
        *const c_void,
        u64,
        Pointer,
        Pointer,
        Pointer,
    ),
}

unsafe fn read_text(pointer: *const c_void, maximum: usize) -> Result<String> {
    // SAFETY: ordinary extern callback borrows a compiler-owned immutable string.
    unsafe {
        let bytes = hew_cabi::string::string_as_bytes(pointer.cast());
        if bytes.len() > maximum {
            return Err("component host refused oversized control input".into());
        }
        Ok(std::str::from_utf8(bytes)?.to_owned())
    }
}

unsafe fn context(pointer: *const Control) -> Arc<Control> {
    // SAFETY: Driver retains the context until its server actor has drained.
    unsafe {
        Arc::increment_strong_count(pointer);
        Arc::from_raw(pointer)
    }
}

unsafe fn read_component(bytes: *const Bytes, host: &Host) -> Result<Vec<u8>> {
    // SAFETY: bridge borrows this complete Bytes carrier for the callback.
    let bytes = unsafe { &*bytes };
    host.policy().component(bytes.length as usize)?;
    // SAFETY: the bridge borrows the immutable slice for this callback.
    let bytes = unsafe {
        if bytes.length == 0 {
            Vec::new()
        } else {
            std::slice::from_raw_parts(
                bytes.pointer.add(bytes.offset as usize),
                bytes.length as usize,
            )
            .to_vec()
        }
    };
    Ok(bytes)
}

unsafe extern "C" fn prepare(
    pointer: *const Control,
    bytes: *const Bytes,
    status: Pointer,
    digest: Pointer,
    error: Pointer,
) {
    // SAFETY: bridge borrows immutable inputs for this callback only.
    let control = unsafe { context(pointer) };
    let replies = Replies::new(&control, &[status, digest, error]);
    // SAFETY: the component is borrowed only until this callback returns.
    let bytes = unsafe { read_component(bytes, &control.host) };
    control.dispatch(replies, move |control| async move {
        let bytes = bytes?;
        let id = control.identify(&bytes)?;
        let prepared = control
            .prepare(control.cache.clone(), id, Some(bytes))
            .await?;
        Ok(vec![Value::Text(format_digest(prepared.digest()))])
    });
}

unsafe extern "C" fn replace(
    pointer: *const Control,
    digest: *const c_void,
    predecessor: u64,
    within_ms: u64,
    status: Pointer,
    epoch: Pointer,
    identity: Pointer,
    accepted: Pointer,
    error: Pointer,
) {
    // SAFETY: bridge retains the immutable input during this callback.
    let control = unsafe { context(pointer) };
    // SAFETY: bridge retains this immutable string during the callback.
    let digest = unsafe { read_text(digest, 64) };
    let replies = Replies::new(&control, &[status, epoch, identity, accepted, error]);
    control.dispatch(replies, move |control| async move {
        control
            .replace(digest?, predecessor, within_ms)
            .await
            .map(|receipt| {
                vec![
                    Value::Number(receipt.status.epoch),
                    Value::Text(format_digest(receipt.status.digest)),
                    Value::Number(receipt.accepted),
                ]
            })
    });
}

unsafe extern "C" fn status(
    pointer: *const Control,
    status: Pointer,
    epoch: Pointer,
    digest: Pointer,
    error: Pointer,
) {
    // SAFETY: Driver retains this context for the callback.
    let control = unsafe { context(pointer) };
    let replies = Replies::new(&control, &[status, epoch, digest, error]);
    control.dispatch(replies, move |control| async move {
        control.status().await.map(|status| {
            vec![
                Value::Number(status.epoch),
                Value::Text(format_digest(status.digest)),
            ]
        })
    });
}

unsafe extern "C" fn route(
    pointer: *const Control,
    guarded: bool,
    epoch: u64,
    digest: *const c_void,
    source: *const c_void,
    body: *const c_void,
    status: Pointer,
    accepted: Pointer,
    error: Pointer,
) {
    // SAFETY: Driver retains context; bridge borrows immutable input text.
    let control = unsafe { context(pointer) };
    // SAFETY: bridge retains the immutable texts until this callback returns.
    let inputs = unsafe {
        (|| -> Result<(Option<Status>, Event)> {
            let expected = if guarded {
                Some(Status {
                    epoch,
                    digest: parse_digest(&read_text(digest, 64)?)?,
                })
            } else {
                None
            };
            let limit = control.host.policy().max_payload_bytes;
            let event = Event {
                source: read_text(source, limit)?,
                body: read_text(body, limit)?,
            };
            Ok((expected, event))
        })()
    };
    let replies = Replies::new(&control, &[status, accepted, error]);
    control.dispatch(replies, move |control| async move {
        let (expected, event) = inputs?;
        let result = control.route(expected, event).await?;
        Ok(vec![Value::Number(result.map_or(2, u64::from))])
    });
}

struct TransformJob {
    portable_only: bool,
    cache: Arc<ArtifactCache>,
    digest: [u8; 32],
    component: Option<Vec<u8>>,
    event: Event,
}

unsafe extern "C" fn transform(
    pointer: *const Control,
    submitter: *const c_void,
    digest: *const c_void,
    portable_only: bool,
    supplied: bool,
    bytes: *const Bytes,
    source: *const c_void,
    body: *const c_void,
    status: Pointer,
    disposition: Pointer,
    output: Pointer,
    error: Pointer,
) {
    // SAFETY: the driver retains its context and all input values for this callback.
    let control = unsafe { context(pointer) };
    let replies = Replies::new(&control, &[status, disposition, output, error]);
    // SAFETY: copy the bounded inputs before dispatching the asynchronous work.
    let job = unsafe {
        (|| -> Result<TransformJob> {
            let limit = control.host.policy().max_payload_bytes;
            // Only the grant's actor supplies the authenticated identity.
            let identity = read_text(submitter, 64)?;
            let cache = control
                .jobs
                .lock()
                .map_err(|_| "job cache unavailable")?
                .get(&identity)
                .cloned()
                .ok_or("unknown job submitter")?;
            Ok(TransformJob {
                portable_only,
                cache,
                digest: parse_digest(&read_text(digest, 64)?)?,
                event: Event {
                    source: read_text(source, limit)?,
                    body: read_text(body, limit)?,
                },
                component: if supplied {
                    Some(read_component(bytes, &control.host)?)
                } else {
                    None
                },
            })
        })()
    };
    control.dispatch(replies, move |control| async move {
        control.transform(job?).await
    });
}

unsafe extern "C" fn preview(
    pointer: *const Control,
    digest: *const c_void,
    input: *const c_void,
    within_ms: u64,
    status: Pointer,
    outcome: Pointer,
    error: Pointer,
) {
    // SAFETY: Driver and the bridge retain this context and both immutable texts
    // until the synchronous callback has copied its local SDK inputs.
    let control = unsafe { context(pointer) };
    // SAFETY: bridge retains immutable inputs for this callback.
    let (digest, input) = unsafe {
        (
            read_text(digest, 64),
            read_text(input, control.host.policy().max_payload_bytes),
        )
    };
    let replies = Replies::new(&control, &[status, outcome, error]);
    control.dispatch(replies, move |control| async move {
        control
            .preview(digest?, input?, within_ms)
            .await
            .map(|outcome| vec![Value::Text(outcome)])
    });
}

pub(super) fn install(driver: &mut Driver, control: Arc<Control>) -> Result<()> {
    type Install = unsafe extern "C" fn(*const Callbacks);
    let callbacks = Callbacks {
        context: Arc::as_ptr(&control),
        prepare,
        replace,
        status,
        route,
        transform,
        preview,
    };
    // SAFETY: same-build SDK bridge copies this complete callback table.
    unsafe {
        driver.symbol::<Install>(b"live_control_install_v5")?(&raw const callbacks);
    }
    driver.context = Some(control);
    driver.start()
}

#[cfg(test)]
mod tests {
    use super::super::super::host::{HostPolicy, ServiceCall, Services};
    use super::*;

    struct NoServices;
    impl Services for NoServices {
        fn destination(&self, _: String) -> ServiceCall<Option<String>> {
            panic!("cache lifecycle must not issue services")
        }
        fn emit(&self, _: super::super::super::host::Delivery) -> ServiceCall<()> {
            panic!("cache lifecycle must not emit")
        }
    }

    #[tokio::test]
    async fn failed_preparations_do_not_retain_slots_for_missing_digests() {
        let entries = Arc::new(Preparations::default());
        let directory = tempfile::tempdir().unwrap();
        let cache = ArtifactCache::open(directory.path()).unwrap();
        for digest in [[1; 32], [2; 32]] {
            let key = cache.key(digest);
            let missing = || Err(Error::Cache(std::io::ErrorKind::NotFound.into()));
            let (a, b) = tokio::join!(entries.get(key, missing), entries.get(key, missing));
            assert!(matches!(a, Err(Error::Cache(_))));
            assert!(matches!(b, Err(Error::Cache(_))));
            assert!(entries.entries.lock().unwrap().is_empty());
        }
    }

    #[tokio::test]
    async fn policy_compiled_cache_evicts_unused_saves_without_releasing_live_roots() {
        let core = std::fs::read(
            std::env::var_os("HEW_LIVE_FOREIGN_COMPONENT")
                .expect("make test-live-component supplies the independent guest"),
        )
        .unwrap();
        let original = wit_component::ComponentEncoder::default()
            .module(&core)
            .unwrap()
            .adapter(
                "wasi_snapshot_preview1",
                wasi_preview1_component_adapter_provider::WASI_SNAPSHOT_PREVIEW1_REACTOR_ADAPTER,
            )
            .unwrap()
            .validate(true)
            .encode()
            .unwrap();
        let variant = |revision: u8| {
            let mut bytes = original.clone();
            // A valid custom section changes identity without changing code.
            bytes.extend_from_slice(&[0, 9, 7, b'v', b'e', b'r', b's', b'i', b'o', b'n', revision]);
            bytes
        };
        let host = Arc::new(
            Host::with_policy(
                Arc::new(NoServices),
                HostPolicy {
                    max_prepared_components: 2,
                    ..HostPolicy::default()
                },
            )
            .unwrap(),
        );
        let directory = tempfile::tempdir().unwrap();
        let cache = Arc::new(ArtifactCache::open(directory.path()).unwrap());
        let entries = Arc::new(Preparations::default());
        let save = |bytes: Vec<u8>| {
            let host = host.clone();
            let cache = cache.clone();
            entries.get(
                cache.key(super::super::super::cache::digest(&bytes)),
                move || host.prepare_cached(&cache, &bytes),
            )
        };
        let (one, two) = tokio::join!(save(variant(0)), save(variant(0)));
        let first = one.unwrap();
        let other = two.unwrap();
        assert_eq!(first.digest(), other.digest());
        // There must still be one of the two compiled slots available
        // while both callers hold their copy of the original.
        drop(save(variant(1)).await.unwrap());
        drop(other);
        let first_digest = first.digest();
        let key = cache.key(first_digest);
        let deployment = host
            .activate(first, Snapshot { accepted: 7 })
            .await
            .unwrap();
        for revision in 1..5 {
            let prepared = save(variant(revision)).await.unwrap();
            let committed = deployment
                .replace(prepared, u64::from(revision), Duration::from_secs(2))
                .await
                .unwrap();
            assert_eq!(committed.snapshot.accepted, 7);
            committed.retirement.await.unwrap().unwrap();
            tokio::task::yield_now().await;
            assert!(entries.entries.lock().unwrap().len() <= 2);
        }
        let held = save(variant(10)).await.unwrap();
        assert!(matches!(
            save(variant(11)).await,
            Err(Error::Refused(PolicyLimit::PreparedComponents))
        ));
        drop(held);
        drop(save(variant(11)).await.unwrap());
        assert!(!entries.entries.lock().unwrap().contains_key(&key));
        let restored = entries
            .get(key, move || host.restore(&cache, first_digest))
            .await
            .unwrap();
        let hit = entries
            .get(key, || panic!("restored component was recompiled"))
            .await
            .unwrap();
        assert_eq!(hit.digest(), first_digest);
        let committed = deployment
            .replace(restored, 5, Duration::from_secs(2))
            .await
            .unwrap();
        assert_eq!(committed.snapshot.accepted, 7);
        committed.retirement.await.unwrap().unwrap();
        deployment.dispose().await.unwrap().unwrap();
    }
}
