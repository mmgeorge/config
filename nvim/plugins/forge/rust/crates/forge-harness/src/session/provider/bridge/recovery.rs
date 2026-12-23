//! Recover owners whose native work could not be collected normally.

use super::*;
use crate::session::provider::session_execution::ThreadExecution;
use std::time::Duration;

/// Bound session closure independently of instance shutdown.
pub(super) const SESSION_CLOSE_DEADLINE: Duration = Duration::from_secs(10);

impl Provider {
    /// Close the captured owner first. Escalate failed collection to its entire instance.
    pub(crate) async fn retire_interrupted_owner(
        &self,
        owner: &ThreadOwner,
        engine: &ThreadExecution,
    ) -> Result<(), ProviderError> {
        // The unanswered interrupt can still hold the execution driver. Revoke its
        // dispatch before closing the binding, independently of native escalation.
        engine.begin_forced_stop();
        let primary = match self.close_owner_before_shutdown(owner).await {
            Ok(_) => return Ok(()),
            Err(error) => error,
        };
        match self.recover_retained_owner(owner, &primary).await {
            Ok(true) => Ok(()),
            Ok(false) => Err(primary),
            Err(secondary) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }

    /// Give the affected session a bounded opportunity to close before shutting down its instance.
    pub(in crate::session::provider) async fn close_owner_before_shutdown(
        &self,
        owner: &ThreadOwner,
    ) -> Result<Option<BindingId>, ProviderError> {
        if self.session_lost() {
            self.await_disposal().await?;
        }
        tokio::time::timeout(SESSION_CLOSE_DEADLINE, self.session_close_owner(owner))
            .await
            .map_err(|_| {
                ProviderError::failure(ProviderOperation::ThreadClose, ProviderFailureKind::Timeout)
            })?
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
        let native_retained = match host.initialized.get() {
            Some(bound) => !bound
                .lifetime
                .retired
                .try_lock()
                .is_ok_and(|retired| *retired),
            None => host.open_operation.pending_id().is_some(),
        };
        if !native_retained
            && host
                .process_scope
                .as_ref()
                .is_none_or(|scope| scope.finish().is_ok())
        {
            return Ok(false);
        }
        self.shutdown_retained_instance(owner, primary).await?;
        Ok(true)
    }

    /// Fence this owner before escalating to the registry. Other owners of the same
    /// instance learn of invalidation through their event streams.
    async fn shutdown_retained_instance(
        &self,
        owner: &ThreadOwner,
        primary: &ProviderError,
    ) -> Result<(), ProviderError> {
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(());
        };
        host.closing
            .store(true, std::sync::atomic::Ordering::Release);
        host.open_operation.cancel();
        if let Ok(invocations) = host.invocations.try_lock() {
            for invocation in invocations.values() {
                invocation.cancel();
            }
        }
        if let Some(bound) = host.initialized.get() {
            bound
                .lifetime
                .retiring
                .store(true, std::sync::atomic::Ordering::Release);
            let forwarded = host
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .forwarded();
            bound.relay_stop.send_replace(Some(forwarded));
        }
        host.changed.notify_waiters();
        let session_id = owner.session_id();
        tracing::warn!(target: "forge::record", event_name = "provider.shutdown.requested",
            %session_id, error = %primary);
        let result = shutdown_instance(self.binding_collection.lease()).await;
        tracing::info!(target: "forge::record", event_name = "provider.shutdown.finished",
            %session_id, succeeded = result.is_ok());
        result?;
        self.binding_collection.confirm_collection();
        Ok(())
    }

    /// Forget an exclusively held owner after failed retirement and confirmed instance shutdown.
    pub(crate) async fn recover_uncollected_owner(
        &self,
        owner: &ThreadOwner,
        engine: Option<&ThreadExecution>,
        primary: &ProviderError,
    ) -> Result<(), ProviderError> {
        if let Some(engine) = engine {
            engine.begin_forced_stop();
        }
        if !self.recover_retained_owner(owner, primary).await? {
            self.close_owner_before_shutdown(owner).await?;
            return Ok(());
        }
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(());
        };
        let Some(bound) = host.initialized.get() else {
            self.close_owner_before_shutdown(owner).await?;
            return Ok(());
        };
        if let Some(scope) = &host.process_scope {
            scope.finish().map_err(process_scope_failure)?;
        }
        self.sessions.lock().await.remove(owner);
        bound
            .relay_stop
            .send_replace(Some(bound.registrations.watermark()));
        if let Ok(mut relay) = bound.relay.try_lock()
            && let Some(task) = relay.take()
        {
            task.abort();
        }
        self.binding_collection
            .record_retired(owner, bound.binding.id.clone());
        Ok(())
    }
}

/// Use a fresh shutdown context because the operation that failed may have expired.
pub(in crate::session::provider) async fn shutdown_instance(
    instance: &forge_provider_api::registry::ProviderLease,
) -> Result<(), ProviderError> {
    if instance.invalidated() {
        return instance.confirm_recovery().await;
    }
    let context = OperationControl::fresh(ProviderOperation::Shutdown)?.context();
    trace(
        ProviderOperation::Shutdown,
        instance.shutdown_instance(context),
    )
    .await
}
