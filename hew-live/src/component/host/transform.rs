//! A fresh component instance with one request-local output and no production grants.

use std::sync::{Arc, Mutex};
use std::time::Duration;

use super::{
    Delivery, Error, Event, Host, IsolatedInstance, Prepared, ServiceCall, Services, Snapshot,
    Stage,
};

#[derive(Default)]
enum Output {
    #[default]
    Empty,
    Written(String),
    Refused,
}

struct ReturnValue {
    source: String,
    output: Mutex<Output>,
}

impl Services for ReturnValue {
    fn destination(&self, source: String) -> ServiceCall<Option<String>> {
        let allowed = source == self.source;
        Box::pin(async move { Ok(allowed.then_some(source)) })
    }

    fn emit(&self, message: Delivery) -> ServiceCall<()> {
        let mut current = self
            .output
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if message.destination != self.source || !matches!(*current, Output::Empty) {
            // The guest may catch a refused service call. Never publish an
            // earlier partial result after a second or misdirected write.
            *current = Output::Refused;
            return Box::pin(async { Err("expected one output for the submitted event".into()) });
        }
        *current = Output::Written(message.body);
        Box::pin(async { Ok(()) })
    }
}

// This host has no production destination. Each transform acquires its
// own return channel only for the duration of the invocation.
struct NoDelivery;

impl Services for NoDelivery {
    fn destination(&self, _: String) -> ServiceCall<Option<String>> {
        Box::pin(async { Err("no destination".into()) })
    }

    fn emit(&self, _: Delivery) -> ServiceCall<()> {
        Box::pin(async { Err("no delivery".into()) })
    }
}

impl Host {
    /// Create a job host without production services.
    ///
    /// # Errors
    /// Returns engine configuration failures.
    pub fn jobs() -> Result<Self, Error> {
        Self::new(Arc::new(NoDelivery))
    }

    /// Check imports and the typed router exports without running guest
    /// initialization, opening a destination or changing the job cache.
    ///
    /// # Errors
    /// Returns compilation, policy or component type errors.
    pub fn prepare_job(&self, bytes: &[u8]) -> Result<Prepared, Error> {
        let prepared = self.prepare(bytes)?;
        let (linker, _) = super::guest_linker(
            &self.engine,
            &self.services,
            Arc::new(std::sync::atomic::AtomicBool::new(false)),
            &self.policy,
            &self.budgets,
        )?;
        super::bindings::RouterPre::new(linker.instantiate_pre(&prepared.component)?)?;
        Ok(prepared)
    }

    /// The isolated execution contract offered by this processor. Capacity
    /// shared with other jobs is independent of the per-instance bounds.
    #[must_use]
    pub fn job_profile(&self) -> serde_json::Value {
        let policy = self.policy();
        serde_json::json!({
            "world": self.services.profile(),
            "input": "events.event",
            "output": "option<string>",
            "services": "return-only",
            "component_bytes": policy.max_component_bytes,
            "payload_bytes": policy.max_payload_bytes,
            "output_bytes": policy.max_output_bytes,
            "memory_bytes": policy.memory_bytes,
            "memories": policy.memories,
            "fuel": policy.fuel,
            "timeout_ms": policy.host_operation_timeout.as_millis(),
        })
    }

    // The native filter runs on the driver thread. Keep admission and
    // observation there until the synchronous call returns, even if the
    // requesting task has stopped waiting for the reply.
    pub(in crate::component) fn native_filter<E: From<Error>>(
        &self,
        code_id: &str,
        source_bytes: usize,
        call: impl FnOnce() -> Result<Option<String>, E>,
    ) -> Result<Option<String>, E> {
        let _admission = super::policy::reserve(&self.budgets.routes, super::PolicyLimit::Routes)?;
        let metadata = hew_observe_protocol::LiveExecution {
            deployment_id: super::next_identity()?,
            invocation_id: Some(super::next_identity()?),
            activation_epoch: 1,
            code_id: code_id.into(),
            phase: "admitted".into(),
            mode: "native_transform".into(),
            semantic_profile: self.services.profile().into(),
            coverage: "metadata_only".into(),
        };
        let mut observed =
            super::inspection::InvocationObservation::new(self.observer.clone(), metadata);
        let result = call().and_then(|output| {
            if let Some(body) = &output {
                super::policy::ServicesBudget::new(Arc::clone(&self.policy), &self.budgets)
                    .filter_output(source_bytes, body.len())
                    .map_err(Error::from)?;
            }
            Ok(output)
        });
        observed.finish(if result.is_ok() {
            "completed"
        } else {
            "faulted"
        });
        result
    }

    /// Run one portable router from empty state. The guest can only return
    /// its own event's output. A filtered input returns `None`. The result is
    /// released to the caller only after the isolated instance has drained.
    ///
    /// # Errors
    /// Returns admission, guest, protocol, deadline and disposal failures.
    pub async fn transform(
        &self,
        prepared: Prepared,
        event: Event,
        within: Duration,
    ) -> Result<Option<String>, Error> {
        self.policy
            .payload(&[event.source.len(), event.body.len()])?;
        let result = Arc::new(ReturnValue {
            source: event.source.clone(),
            output: Mutex::default(),
        });
        let isolated = self.isolated(result.clone(), "transform");
        let accepted = tokio::time::timeout(within, async {
            let deployment = isolated
                .activate(prepared, Snapshot { accepted: 0 })
                .await?;
            let _instance = IsolatedInstance(Arc::clone(&deployment.active.read().await.instance));
            let reply = deployment.route(event).await;
            let cleanup = deployment.dispose().await;
            let accepted = reply?;
            cleanup.map_err(|_| Error::Closed)??;
            Ok::<_, Error>(accepted)
        })
        .await
        .map_err(|_| Error::Expired(Stage::Transform))??;
        let mut output = result
            .output
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match (accepted, std::mem::take(&mut *output)) {
            (true, Output::Written(body)) => Ok(Some(body)),
            (false, Output::Empty) => Ok(None),
            _ => Err(Error::Guest(
                "transform must emit exactly one result when it accepts an event".into(),
            )),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn only_one_output_can_be_addressed_to_this_job() {
        let make_output = || ReturnValue {
            source: "one".into(),
            output: Mutex::default(),
        };
        let misdirected = make_output();
        let error = misdirected
            .emit(Delivery {
                destination: "other".into(),
                body: "misdirected".into(),
            })
            .await;
        assert!(error.is_err());
        assert!(matches!(
            *misdirected.output.lock().unwrap(),
            Output::Refused
        ));
        let output = make_output();
        assert!(output.destination("other".into()).await.unwrap().is_none());
        let write = |destination: &str| {
            output.emit(Delivery {
                destination: destination.into(),
                body: "ok".into(),
            })
        };
        write("one").await.unwrap();
        assert!(write("one").await.is_err());
        assert!(matches!(*output.output.lock().unwrap(), Output::Refused));
        assert!(write("one").await.is_err());
    }
}
