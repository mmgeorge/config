//! Persist the selected input before handing a turn to the provider.
use crate::error::Result;
use crate::{
    history::{PromptId, HistoryStore, writer::HistoryWriter},
    session::provider::ProviderRequest,
};
use forge_history::exchange::start::{TurnInput, allocate_turn};
use forge_provider_api::{ExchangeId, InvocationScope};
#[cfg(test)]
use rusqlite::Connection;
use rusqlite::TransactionBehavior;

impl HistoryStore {
    /// Allocate the initial turn ID in an immediate transaction before starting native work.
    pub(crate) fn record_provider_turn(
        &mut self,
        request: &ProviderRequest,
        provider: &str,
        exchange_id: ExchangeId,
        prompt_id: Option<PromptId>,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        let thread_id = request.thread()?.thread_id();
        let input_id = request.submission.as_ref()
            .map(|submission| submission.record())
            .transpose()?
            .and_then(|record| record.input_message_id.clone());
        let input = turn_input(request, prompt_id, input_id);
        let transaction = self.connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let turn_id = allocate_turn(
            &transaction,
            &exchange_id,
            provider,
            (!request.effort.is_empty()).then_some(request.effort.as_str()),
            requested_at_ms,
            &input,
        )?;
        transaction.commit()?;
        Ok(InvocationScope { thread_id, exchange_id, turn_id })
    }

    /// Record a continuation through the session writer without retaining the provider request.
    pub(crate) fn record_provider_continuation(
        root: &std::path::Path,
        request: &ProviderRequest,
        provider: String,
        exchange_id: ExchangeId,
        input_id: Option<String>,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        let thread_id = request.thread()?.thread_id();
        let effort = (!request.effort.is_empty()).then(|| request.effort.clone());
        let input = turn_input(request, None, input_id);
        HistoryWriter::for_root(root)?
            .commit(move |transaction| {
                let turn_id = allocate_turn(
                    transaction,
                    &exchange_id,
                    &provider,
                    effort.as_deref(),
                    requested_at_ms,
                    &input,
                )?;
                Ok(InvocationScope { thread_id, exchange_id, turn_id })
            })
            .map_err(crate::HarnessError::from)
    }
}

fn turn_input(
    request: &ProviderRequest,
    prompt_id: Option<PromptId>,
    input_id: Option<String>,
) -> TurnInput {
    TurnInput {
        prompt_id: prompt_id.or_else(|| request.input.prompt_id()),
        input_id,
        requested_service_tier: Some(request.service_tier),
    }
}

/// Seed the exact turn described by a fixture's scope.
#[cfg(test)]
pub(in crate::history) fn seed_turn_request(
    connection: &Connection,
    scope: &InvocationScope,
    now: i64,
) -> Result<()> {
    use crate::session::provider::ThreadScope;
    let thread = scope.thread();
    let turn = super::turn::TurnKey {
        session_id: thread.session_id().as_str(),
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    super::turn::fixture::admit(connection, turn, now)
}

/// Allocate a fixture's ordinary provider turn and preserve its authored input.
#[cfg(test)]
pub(in crate::history) fn allocate_fixture_turn(
    connection: &Connection,
    exchange: &crate::session::Exchange,
    now_ms: i64,
) -> Result<InvocationScope> {
    let thread = crate::session::provider::ThreadIdentity::new(
        exchange.session_id.clone().into(),
        forge_provider_api::agent::AgentId::new(exchange.agent_id.clone())?,
    )?;
    let exchange_id = ExchangeId::from(exchange.id.clone());
    let input = TurnInput::default();
    let turn_id = allocate_turn(connection, &exchange_id, "mock", None, now_ms, &input)?;
    Ok(InvocationScope {
        thread_id: thread.into(),
        exchange_id,
        turn_id,
    })
}
