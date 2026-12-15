//! Admit provider scope through the owner of the effective request and submission.
use super::admitted_input::AdmittedTurnInput;
use crate::error::Result;
use crate::{
    provider::ProviderRequest,
    storage::{PromptId, SqliteStore, writer::HistoryWriter},
};
pub(super) use forge_harness_storage::admission::{
    ExchangeAdmission, allocate_exchange, allocate_turn,
};
use forge_provider_api::{ExchangeId, InvocationScope};
use rusqlite::{Connection, TransactionBehavior};

impl SqliteStore {
    /// Commit the effective request and return its exact provider scope after commit.
    pub(crate) fn admit_provider_scope(
        &mut self,
        request: &ProviderRequest,
        provider: &str,
        exchange_id: ExchangeId,
        prompt_id: Option<PromptId>,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = allocate_scope(
            &transaction,
            request,
            provider,
            exchange_id,
            prompt_id,
            requested_at_ms,
        )?;
        transaction.commit()?;
        Ok(scope)
    }

    /// Allocate a native successor without retaining the broker or history writer across dispatch.
    pub(crate) fn admit_provider_successor(
        root: &std::path::Path,
        request: ProviderRequest,
        provider: String,
        exchange_id: ExchangeId,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        HistoryWriter::for_root(root)?
            .commit(move |transaction| {
                allocate_scope(
                    transaction,
                    &request,
                    &provider,
                    exchange_id,
                    None,
                    requested_at_ms,
                )
                .map_err(forge_harness_storage::StorageError::from)
            })
            .map_err(crate::HarnessError::from)
    }
}

fn allocate_scope(
    transaction: &Connection,
    request: &ProviderRequest,
    provider: &str,
    exchange_id: ExchangeId,
    prompt_id: Option<PromptId>,
    requested_at_ms: i64,
) -> Result<InvocationScope> {
    let owner = request.owner()?;
    let input = AdmittedTurnInput {
        authored_prompt_id: prompt_id.or_else(|| request.input.authored_prompt_id()),
        input_id: request
            .submission
            .as_ref()
            .map(|submission| submission.record())
            .transpose()?
            .and_then(|record| record.input_message_id),
        requested_service_tier: Some(request.service_tier),
    };
    let turn_id = allocate_turn(
        transaction,
        &exchange_id,
        provider,
        (!request.effort.is_empty()).then_some(request.effort.as_str()),
        requested_at_ms,
        &input,
    )?;
    Ok(InvocationScope {
        thread_id: owner.thread_id(),
        exchange_id,
        turn_id,
    })
}

#[cfg(test)]
pub(in crate::storage) use forge_harness_storage::identity::read_id;
pub(in crate::storage) use forge_harness_storage::identity::row_id;

/// Admit an ordinarily addressed turn for a fixture that supplies its expected scope.
#[cfg(test)]
pub(in crate::storage) fn seed_turn_request(
    connection: &Connection,
    scope: &InvocationScope,
    now: i64,
) -> Result<()> {
    use crate::provider::ScopeOwner;
    let owner = scope.owner();
    let turn = super::turn::TurnOwner {
        session_id: owner.session_id().as_str(),
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    super::turn::fixture::admit(connection, turn, now)
}

/// Allocate a fixture's ordinary provider turn and preserve its authored input.
#[cfg(test)]
pub(in crate::storage) fn allocate_fixture_turn(
    connection: &Connection,
    exchange: &crate::exchange::Exchange,
    now_ms: i64,
) -> Result<InvocationScope> {
    let owner = crate::provider::ThreadOwner::new(
        exchange.session_id.clone().into(),
        forge_provider_api::agent::AgentId::new(exchange.agent_id.clone())?,
    )?;
    let exchange_id = ExchangeId::from(exchange.id.clone());
    let input = AdmittedTurnInput::default();
    let turn_id = allocate_turn(connection, &exchange_id, "mock", None, now_ms, &input)?;
    Ok(InvocationScope {
        thread_id: owner.into(),
        exchange_id,
        turn_id,
    })
}
