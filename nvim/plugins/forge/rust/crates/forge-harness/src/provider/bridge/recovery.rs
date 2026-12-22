//! Recover owners whose native work could not be collected normally.

use super::*;
use crate::provider::session_execution::SessionExecution;
use std::time::Duration;

/// Leave time for escalation and observation drain within the restart deadline.
const RETIREMENT_DEADLINE: Duration = Duration::from_secs(10);
const TERMINATION_DEADLINE: Duration = Duration::from_secs(20);

impl ProviderBridge {
    /// Retire only the invocation's captured owner while its provider generation is pinned.
    pub(crate) async fn retire_interrupted_owner(
        &self,
        owner: &ThreadOwner,
        engine: &SessionExecution,
    ) -> Result<(), ProviderError> {
        // The unanswered interrupt can still hold the execution driver. Revoke its
        // dispatch before closing the binding, independently of native escalation.
        engine.begin_forced_stop();
        let primary = match tokio::time::timeout(
            RETIREMENT_DEADLINE,
            self.session_close_owner(owner),
        )
        .await
        {
            Ok(Ok(_)) => return Ok(()),
            Ok(Err(error)) => error,
            Err(_) => close_timeout(),
        };
        let recovery = self.recover_failed_retirement(owner, None, &primary);
        let secondary = match tokio::time::timeout(TERMINATION_DEADLINE, recovery).await {
            Ok(Ok(_)) => return Ok(()),
            Ok(Err(error)) => error,
            Err(_) => close_timeout(),
        };
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![secondary],
        })
    }

    /// Collect the exact opening of a fenced owner whose orderly retirement failed.
    pub(crate) async fn collect_retired_opening(
        &self,
        owner: &ThreadOwner,
    ) -> Result<bool, ProviderError> {
        let _admission = self.provider_shared().await;
        let _owner = self
            .owner_exclusive(ProviderOperation::ThreadClose, owner, None)
            .await?;
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(false);
        };
        if !host.closing.load(std::sync::atomic::Ordering::Acquire)
            || host.initialized.get().is_some()
            || host.open_operation.pending_id().is_none()
        {
            return Ok(false);
        }
        self.terminate_opening(owner, &host).await
    }

    async fn terminate_opening(
        &self,
        owner: &ThreadOwner,
        host: &HostSession,
    ) -> Result<bool, ProviderError> {
        let processes = host.process_scope.as_ref().map(|scope| scope.stop());
        let native = async {
            let Some(opening) = host.open_operation.pending_id() else {
                return Ok(false);
            };
            let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
            let span = self.operation_span(Some(&context), Some(owner), None, "terminate_opening");
            if recover_opening(
                self.binding_collection.adapter().as_ref(),
                context,
                owner,
                &opening,
            )
            .instrument(span)
            .await?
            {
                host.open_operation.release_stopped(&opening);
                return Ok(true);
            }
            Ok::<_, ProviderError>(false)
        }
        .await;
        let (collected, failure) = match native {
            Ok(collected) => (collected, None),
            Err(error) => (false, Some(error)),
        };
        combined(
            failure
                .into_iter()
                .chain(processes.and_then(Result::err).map(process_scope_failure))
                .collect(),
        )?;
        Ok(collected)
    }

    /// Escalate failed retirement without taking locks that the stuck operation may hold.
    /// Keep the host routable until the owner has drained its retained observations.
    pub(super) async fn recover_failed_retirement(
        &self,
        owner: &ThreadOwner,
        engine: Option<&SessionExecution>,
        primary: &(dyn std::fmt::Display + Sync),
    ) -> Result<Option<BindingId>, ProviderError> {
        if let Some(engine) = engine {
            engine.begin_forced_stop();
        }
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(None);
        };
        // Only provider-wide collection can resolve a binding claimed by two owners.
        if host
            .initialized
            .get()
            .is_some_and(|bound| self.binding_collection.ambiguous(&bound.binding.id))
        {
            return Err(ProviderError::Observation(
                forge_provider_api::ObservationFailure::ownership_conflict(),
            ));
        }
        host.forced_termination
            .get_or_try_init(|| async {
                let session_id = owner.session_id();
                tracing::warn!(
                    target: "forge::record", event_name = "provider.termination.requested",
                    %session_id, error = %primary,
                );
                let result = self.terminate_native(owner, &host).await;
                tracing::info!(
                    target: "forge::record", event_name = "provider.termination.finished",
                    %session_id, succeeded = result.is_ok(),
                );
                result
            })
            .await
            .cloned()
    }

    async fn terminate_native(
        &self,
        owner: &ThreadOwner,
        host: &HostSession,
    ) -> Result<Option<BindingId>, ProviderError> {
        host.closing
            .store(true, std::sync::atomic::Ordering::Release);
        host.open_operation.cancel();
        let Some(bound) = host.initialized.get() else {
            host.changed.notify_waiters();
            self.terminate_opening(owner, host).await?;
            return Ok(None);
        };
        bound
            .retiring
            .store(true, std::sync::atomic::Ordering::Release);
        // The owner has committed Stop. Keep events already forwarded for ordered settlement.
        let forwarded = host
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .forwarded();
        bound.relay_stop.send_replace(Some(forwarded));
        // Revoke in-flight dispatch before waiting on adapter teardown. A request still
        // preparing its send must be cancelled even if the adapter cannot terminate.
        if let Ok(invocations) = host.invocations.try_lock() {
            for invocation in invocations.values() {
                invocation.cancel();
            }
        }
        host.changed.notify_waiters();
        let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
        if let Some(scope) = &host.process_scope {
            scope.close_admission();
        }
        let span = self.operation_span(
            Some(&context),
            Some(owner),
            Some(&bound.binding.id),
            "terminate",
        );
        let terminate = self
            .binding_collection
            .adapter()
            .thread_terminate(context, &bound.binding.id);
        let (native, processes) = tokio::join!(
            biased;
            trace(ProviderOperation::ThreadClose, terminate).instrument(span),
            async { host.process_scope.as_ref().map(|scope| scope.stop()) },
        );
        combined(
            native
                .err()
                .into_iter()
                .chain(processes.and_then(Result::err).map(process_scope_failure))
                .collect(),
        )?;
        if let Ok(mut retired) = bound.retired.try_lock() {
            *retired = true;
        }
        Ok(Some(bound.binding.id.clone()))
    }

    /// Forget an exclusively held owner after failed retirement and confirmed termination.
    pub(crate) async fn recover_uncollected_owner(
        &self,
        owner: &ThreadOwner,
        engine: Option<&SessionExecution>,
        primary: &(dyn std::fmt::Display + Sync),
    ) -> Result<(), ProviderError> {
        let retired_binding = self
            .recover_failed_retirement(owner, engine, primary)
            .await?;
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(());
        };
        if host.initialized.get().is_none() {
            self.session_close_owner(owner).await?;
            return Ok(());
        }
        if let Some(scope) = &host.process_scope {
            scope.finish().map_err(process_scope_failure)?;
        }
        self.sessions.lock().await.remove(owner);
        if let Some(bound) = host.initialized.get() {
            bound
                .relay_stop
                .send_replace(Some(bound.registrations.watermark()));
            if let Ok(mut relay) = bound.relay.try_lock()
                && let Some(task) = relay.take()
            {
                task.abort();
            }
        }
        self.binding_collection
            .record_retired(owner, retired_binding);
        Ok(())
    }
}

fn close_timeout() -> ProviderError {
    ProviderError::failure(ProviderOperation::ThreadClose, ProviderFailureKind::Timeout)
}

/// Release only the provisional operation whose open failed before yielding a binding.
pub(in crate::provider) async fn recover_opening(
    adapter: &dyn forge_provider_api::provider::Provider,
    context: forge_provider_api::OperationContext,
    owner: &ThreadOwner,
    opening: &forge_provider_api::OperationId,
) -> Result<bool, ProviderError> {
    let thread = owner.thread_id();
    let terminate = adapter.thread_terminate_opening(context, &thread, opening);
    trace(ProviderOperation::ThreadClose, terminate).await
}
