//! Keep one identity registry and retained completion per native operation.

use forge_provider_api::retained_operation::{IdentityRegistry, Store};
use forge_provider_api::session::{BindingId, InputAcceptance};
use forge_provider_api::usage::ProviderUsage;
use forge_provider_api::{OperationId, ProviderError};
use forge_provider_runtime::error::combine_errors;
use std::sync::Arc;
use tokio::sync::{Mutex, Notify};

/// Retain one operation's immutable completion across dropped and repeated awaits.
pub(super) struct OperationRecord<T> {
    pub(super) result: Mutex<Option<Result<T, ProviderError>>>,
    ready: Notify,
}

impl<T: Clone> OperationRecord<T> {
    /// Create pending result storage before native mutation can begin.
    pub(super) fn new() -> Self {
        Self {
            result: Mutex::new(None),
            ready: Notify::new(),
        }
    }
    /// Publish one final result before waking every retrying observer.
    pub(super) async fn complete(&self, result: Result<T, ProviderError>) {
        *self.result.lock().await = Some(result);
        self.ready.notify_waiters();
    }
    /// Observe the retained operation without becoming its execution owner.
    pub(super) async fn wait(&self) -> Result<T, ProviderError> {
        loop {
            let ready = self.ready.notified();
            if let Some(result) = self.result.lock().await.clone() {
                return result;
            }
            ready.await;
        }
    }
}

/// Retain the provider's complete typed operation namespace independently of observers.
pub(super) struct AcpOperations {
    identities: Arc<IdentityRegistry>,
    pub(super) open:
        Store<forge_provider_api::SessionRequestIdentity, forge_provider_api::OpenedSession>,
    pub(super) configure: Store<
        (BindingId, forge_provider_api::SessionConfiguration),
        forge_provider_api::ConfiguredSession,
    >,
    pub(super) fork:
        Store<forge_provider_api::SessionForkRequest, forge_provider_api::ProviderForkResult>,
    pub(super) compact: Store<
        (BindingId, forge_provider_api::CompactionRequest),
        forge_provider_api::CompactionResult,
    >,
    pub(super) close: Store<BindingId, ()>,
    pub(super) terminate_binding: Store<BindingId, ()>,
    pub(super) cancel: Store<
        (BindingId, forge_provider_api::CancelRequest),
        forge_provider_api::TurnInterruptResult,
    >,
    pub(super) submit:
        Store<(BindingId, forge_provider_api::PromptRequestIdentity), InputAcceptance>,
    pub(super) steer: Store<
        (BindingId, forge_provider_api::SteeringRequestIdentity),
        forge_provider_api::SteeringAcceptance,
    >,
    pub(super) retract: Store<
        (BindingId, forge_provider_api::InputRetractRequest),
        forge_provider_api::InputRetractOutcome,
    >,
    pub(super) shutdown: Store<(), ()>,
    pub(super) usage: Store<BindingId, Option<ProviderUsage>>,
    pub(super) models:
        Store<forge_provider_api::catalog::QueryContext, Vec<forge_provider_api::ProviderModel>>,
    pub(super) agents: Store<
        forge_provider_api::catalog::QueryContext,
        Option<Vec<forge_provider_api::catalog::AgentDefinition>>,
    >,
    pub(super) mcp: Store<
        forge_provider_api::catalog::McpQuery,
        Vec<forge_provider_api::catalog::McpDefinition>,
    >,
    pub(super) terminals: Store<BindingId, forge_provider_api::terminal::TerminalInventory>,
    pub(super) terminate: Store<(BindingId, forge_provider_api::terminal::TerminalId), ()>,
}

impl AcpOperations {
    /// Create typed stores sharing one immutable operation identity ledger.
    pub(super) fn new() -> Self {
        let identities = Arc::new(IdentityRegistry::new());
        Self {
            open: Store::registered(identities.clone()),
            configure: Store::registered(identities.clone()),
            fork: Store::registered(identities.clone()),
            compact: Store::registered(identities.clone()),
            close: Store::registered(identities.clone()),
            terminate_binding: Store::registered(identities.clone()),
            cancel: Store::registered(identities.clone()),
            submit: Store::registered(identities.clone()),
            steer: Store::registered(identities.clone()),
            retract: Store::registered(identities.clone()),
            shutdown: Store::registered(identities.clone()),
            models: Store::registered(identities.clone()),
            usage: Store::registered(identities.clone()),
            agents: Store::registered(identities.clone()),
            mcp: Store::registered(identities.clone()),
            terminals: Store::registered(identities.clone()),
            terminate: Store::registered(identities.clone()),
            identities,
        }
    }

    /// Close provider-wide operation admission while preserving retained exact replays.
    pub(super) fn close_admission(&self) {
        self.identities.close_admission();
    }

    /// Join operation workers after native producers stop, excluding the owning shutdown operation.
    pub(super) async fn join_all_except(&self, id: &OperationId) -> Result<(), ProviderError> {
        let mut failures = Vec::new();
        if let Err(error) = self.open.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.configure.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.fork.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.compact.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.close.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.terminate_binding.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.cancel.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.submit.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.steer.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.retract.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.models.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.usage.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.agents.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.mcp.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.terminals.join_all_except(id).await {
            failures.push(error);
        }
        if let Err(error) = self.terminate.join_all_except(id).await {
            failures.push(error);
        }
        if failures.is_empty() {
            Ok(())
        } else {
            Err(combine_errors(failures))
        }
    }
}
