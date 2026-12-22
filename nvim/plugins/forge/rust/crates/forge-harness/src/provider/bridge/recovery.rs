//! Recover owners whose native work could not be collected normally.

use super::*;
use crate::provider::session_execution::SessionExecution;
use std::time::Duration;

/// Leave time for escalation and observation drain within the restart deadline.
const RETIREMENT_DEADLINE: Duration = Duration::from_secs(10);
const TERMINATION_DEADLINE: Duration = Duration::from_secs(20);

impl ProviderBridge {
    /// Close the captured owner first. Escalate failed collection to its entire instance.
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

    /// Escalate only if graceful retirement left native work uncollected.
    pub(crate) async fn recover_retained_owner(
        &self,
        owner: &ThreadOwner,
        primary: &ProviderError,
    ) -> Result<bool, ProviderError> {
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(false);
        };
        if !host.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Ok(false);
        }
        let retained = match host.initialized.get() {
            Some(bound) => !*bound.retired.lock().await,
            None => host.open_operation.pending_id().is_some(),
        };
        if !retained {
            return Ok(false);
        }
        self.recover_failed_retirement(owner, None, primary).await?;
        Ok(true)
    }

    /// Fence this owner before escalating to the registry. Other owners of the same
    /// instance learn of invalidation through their event streams.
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
        host.closing
            .store(true, std::sync::atomic::Ordering::Release);
        host.open_operation.cancel();
        if let Ok(invocations) = host.invocations.try_lock() {
            for invocation in invocations.values() {
                invocation.cancel();
            }
        }
        let binding = host.initialized.get().map(|bound| {
            bound
                .retiring
                .store(true, std::sync::atomic::Ordering::Release);
            let forwarded = host
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .forwarded();
            bound.relay_stop.send_replace(Some(forwarded));
            bound.binding.id.clone()
        });
        host.changed.notify_waiters();
        let session_id = owner.session_id();
        tracing::warn!(target: "forge::record", event_name = "provider.termination.requested",
            %session_id, error = %primary);
        let result = recover_instance(&self.instance).await;
        tracing::info!(target: "forge::record", event_name = "provider.termination.finished",
            %session_id, succeeded = result.is_ok());
        result?;
        self.binding_collection.confirm_collection();
        Ok(binding)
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

/// Use a fresh shutdown context because the operation that failed may have expired.
pub(in crate::provider) async fn recover_instance(
    instance: &forge_provider_api::registry::ProviderLease,
) -> Result<(), ProviderError> {
    let context = OperationControl::fresh(ProviderOperation::Shutdown)?.context();
    let recovery =
        forge_provider_api::registry::ProviderInstanceRegistry::recover(instance, context);
    trace(ProviderOperation::Shutdown, recovery).await
}
