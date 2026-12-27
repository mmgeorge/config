use crate::error::{Result, bail, ensure};
use crate::history::HistoryStore;
use crate::session::provider::{EventScope, ProviderRequest, submission::Submission};
use forge_exchange::{Exchange, ExchangeChange, PreparedInput};
use forge_history::{exchange::start::TurnInput, turn::TurnKey};
use forge_provider_api::{ExchangeId, InvocationScope, ProviderEvent, TurnAddress, TurnEvent};

/// Admit a fixture's native turn for tests that exercise its storage separately.
pub(crate) fn start(
    store: &mut HistoryStore,
    exchange: &mut Exchange,
    scope: &EventScope,
    event: &ProviderEvent,
) -> Result<()> {
    let ProviderEvent::Turn {
        thread_id,
        turn_id,
        event: TurnEvent::Started(start),
    } = event
    else {
        bail!("expected a native turn start")
    };
    let invocation = scope.invocation().expect("fixture invocation");
    let address = TurnAddress {
        scope: invocation.clone(),
        thread_id: thread_id.clone(),
        turn_id: turn_id.clone(),
    };
    let change =
        exchange
            .edit(invocation)?
            .apply_start(&address, start, None, |record, edit| {
                crate::history::turn_start::stage_started_turn(store, &record.id, edit.started_at_ms, std::iter::empty());
                Ok::<_, crate::HarnessError>((true, false))
            })?;
    ensure!(
        matches!(change, ExchangeChange::Started { .. }),
        "fixture turn did not start"
    );
    Ok(())
}

/// Allocate an indexed provider turn from a fixture's prepared request.
pub(crate) fn allocate_turn(
    store: &mut HistoryStore,
    request: &ProviderRequest,
    provider: &str,
    exchange_id: ExchangeId,
    requested_at_ms: i64,
) -> Result<InvocationScope> {
    let thread_id = request.thread()?.thread_id();
    let record = request
        .submission
        .as_ref()
        .map(|submission| submission.record())
        .transpose()?;
    let turn_id = crate::history::turn_start::record_provider_turn(
        store,
        &exchange_id,
        provider,
        (!request.effort.is_empty()).then_some(request.effort.as_str()),
        requested_at_ms,
        &TurnInput {
            prompt_id: request.input.prompt_id(),
            input_id: record.and_then(|record| record.input_message_id.clone()),
            requested_service_tier: Some(request.service_tier),
        },
    )?;
    Ok(InvocationScope {
        thread_id,
        exchange_id,
        turn_id,
    })
}

/// Seed the accepted steer used by an inspection or late acknowledgement fixture.
pub(crate) fn save_steer(
    store: &mut HistoryStore,
    exchange: &Exchange,
    scope: &InvocationScope,
    submission: &Submission,
    prepared: &PreparedInput,
    now_ms: i64,
) -> Result<()> {
    let prompt = prepared.prompt(exchange);
    store.save_accepted_input(
        TurnKey {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: scope.turn_id.as_str(),
        },
        &prompt.id,
        submission.record()?.prompt_id(),
        submission.receipt_id(),
        prompt.consumption.is_consumed(),
        prepared.display_at_ms(exchange, now_ms),
    )
}
