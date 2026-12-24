//! Retain native operation identities and outcomes independently of observers.

use crate::error::combine_errors;
use forge_provider_api::{
    BindingId, CancelRequest, CompactionRequest, CompactionResult, ConfiguredSession,
    InputAcceptance, InputRetractOutcome, InputRetractRequest, OpenedSession, OperationId,
    PromptRequestIdentity, ProviderError, ProviderForkResult, ProviderModel, SessionConfiguration,
    SessionForkRequest, SessionRequestIdentity, SteeringAcceptance, SteeringRequestIdentity,
    ThreadRewindRequest, TurnInterruptResult,
    catalog::{AgentDefinition, McpDefinition, McpQuery, QueryContext, SkillDefinition},
    provider::TemporaryGenerationOperations,
    retained_operation::{IdentityRegistry, Store},
    terminal::{TerminalId, TerminalInventory},
    usage::ProviderUsage,
};
use std::sync::Arc;

/// Retain typed results in one identity namespace, including adapter-specific stores.
pub struct Operations {
    identities: Arc<IdentityRegistry>,
    /// Transfer the opened binding's sole stream once.
    pub open: Store<SessionRequestIdentity, OpenedSession>,
    /// Retain configuration transaction outcomes.
    pub configure: Store<(BindingId, SessionConfiguration), ConfiguredSession>,
    /// Retain target disposition without creating another fork on retry.
    pub fork: Store<SessionForkRequest, ProviderForkResult>,
    /// Retain correlated compaction evidence.
    pub compact: Store<(BindingId, CompactionRequest), CompactionResult>,
    /// Retain binding collection and cleanup outcomes.
    pub close: Store<BindingId, ()>,
    /// Retain exact invocation interruption and settlement.
    pub cancel: Store<(BindingId, CancelRequest), TurnInterruptResult>,
    /// Retain initial input acceptance.
    pub submit: Store<(BindingId, PromptRequestIdentity), InputAcceptance>,
    /// Retain steering acceptance for the exact invocation.
    pub steer: Store<(BindingId, SteeringRequestIdentity), SteeringAcceptance>,
    /// Retain the original submission's retraction disposition.
    pub retract: Store<(BindingId, InputRetractRequest), InputRetractOutcome>,
    /// Retain the settled history rewind disposition.
    pub rewind: Store<(BindingId, ThreadRewindRequest), ()>,
    /// Retain provider-wide shutdown independently of ordinary workers.
    pub shutdown: Store<(), ()>,
    /// Retain model choices.
    pub models: Store<QueryContext, Vec<ProviderModel>>,
    /// Retain available agent definitions.
    pub agents: Store<QueryContext, Option<Vec<AgentDefinition>>>,
    /// Retain available skill definitions.
    pub skills: Store<QueryContext, Vec<SkillDefinition>>,
    /// Retain usage read outcomes.
    pub usage: Store<BindingId, Option<ProviderUsage>>,
    /// Retain MCP query outcomes.
    pub mcp: Store<McpQuery, Vec<McpDefinition>>,
    /// Retain binding-scoped terminal inventories.
    pub terminals: Store<BindingId, TerminalInventory>,
    /// Retain exact terminal termination outcomes.
    pub terminate: Store<(BindingId, TerminalId), ()>,
}

impl Operations {
    /// Initialize operation ledgers before native work starts.
    pub fn new() -> Self {
        let identities = Arc::new(IdentityRegistry::new());
        Self {
            open: Store::registered(identities.clone()),
            configure: Store::registered(identities.clone()),
            fork: Store::registered(identities.clone()),
            compact: Store::registered(identities.clone()),
            close: Store::registered(identities.clone()),
            cancel: Store::registered(identities.clone()),
            submit: Store::registered(identities.clone()),
            steer: Store::registered(identities.clone()),
            retract: Store::registered(identities.clone()),
            rewind: Store::registered(identities.clone()),
            shutdown: Store::registered(identities.clone()),
            models: Store::registered(identities.clone()),
            agents: Store::registered(identities.clone()),
            skills: Store::registered(identities.clone()),
            usage: Store::registered(identities.clone()),
            mcp: Store::registered(identities.clone()),
            terminals: Store::registered(identities.clone()),
            terminate: Store::registered(identities.clone()),
            identities,
        }
    }

    /// Put an adapter-specific store in the same identity and admission namespace.
    pub fn store<Payload, Output>(&self) -> Store<Payload, Output>
    where
        Payload: Eq + Send + Sync + 'static,
        Output: Send + 'static,
    {
        Store::registered(self.identities.clone())
    }

    /// Close ordinary admission while permitting exact retries.
    pub fn close_admission(&self) {
        self.identities.close_admission();
    }

    /// Join ordinary workers and their cleanup after native producers have stopped.
    pub async fn join_all_except(&self, id: &OperationId) -> Result<(), ProviderError> {
        collect([
            self.open.join_all_except(id).await,
            self.configure.join_all_except(id).await,
            self.fork.join_all_except(id).await,
            self.compact.join_all_except(id).await,
            self.close.join_all_except(id).await,
            self.cancel.join_all_except(id).await,
            self.submit.join_all_except(id).await,
            self.steer.join_all_except(id).await,
            self.retract.join_all_except(id).await,
            self.rewind.join_all_except(id).await,
            self.models.join_all_except(id).await,
            self.agents.join_all_except(id).await,
            self.skills.join_all_except(id).await,
            self.usage.join_all_except(id).await,
            self.mcp.join_all_except(id).await,
            self.terminals.join_all_except(id).await,
            self.terminate.join_all_except(id).await,
        ])
    }

    /// Release private utility records once their workers and cleanup have joined.
    pub async fn release_utility(
        &self,
        operations: &TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        let (open, models, submit, close) = tokio::join!(
            self.open
                .release_utility_operation(operations.open.as_ref()),
            self.models
                .release_utility_operation(operations.models.as_ref()),
            self.submit
                .release_utility_operation(operations.submit.as_ref()),
            self.close
                .release_utility_operation(operations.close.as_ref()),
        );
        collect([open, models, submit, close])
    }
}

impl Default for Operations {
    fn default() -> Self {
        Self::new()
    }
}

fn collect(
    results: impl IntoIterator<Item = Result<(), ProviderError>>,
) -> Result<(), ProviderError> {
    let failures = results
        .into_iter()
        .filter_map(Result::err)
        .collect::<Vec<_>>();
    if failures.is_empty() {
        return Ok(());
    }
    Err(combine_errors(failures))
}
