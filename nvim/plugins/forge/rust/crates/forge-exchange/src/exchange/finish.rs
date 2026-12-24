use crate::{
    Exchange, ExchangeClock, ExchangeCollection, ExchangeNode, ExchangeOutcome, ExchangePhase,
    InputConsumption,
    content::{MessageEntrySettlement, ToolSettlement},
    error::Result,
    metrics::ActivityBeforeSettlement,
    source_sequence::SourcePosition,
    turn::{TurnFinishUndo, TurnOutcome, TurnState},
};

struct FinishUndo {
    phase: ExchangePhase,
    clock: ExchangeClock,
    waiting: bool,
    activity: ActivityBeforeSettlement,
    entry: MessageEntrySettlement,
    turns: Vec<SettledTurn>,
    tools: ToolSettlement,
    collection: Option<ExchangeCollection>,
    inputs: Vec<(SourcePosition, InputConsumption)>,
}

impl FinishUndo {
    fn stage(exchange: &mut Exchange, outcome: ExchangeOutcome, now_ms: i64) -> Result<Self> {
        // Settle turns before freezing the clock used to finish their tools.
        let entry = exchange.message_entry_settlement();
        let mut turns = Vec::new();
        settle_turns(exchange, outcome, now_ms, Some(&mut turns))?;
        let tools = exchange.stage_tool_settlement(now_ms);
        let collection = exchange.collection.take();
        let mut inputs = Vec::new();
        exchange.settle_inputs(|position, consumption| inputs.push((position, consumption)));

        let clock = exchange.clock;
        exchange.clock.pause(now_ms);
        let activity = exchange.metrics.stage_settlement(exchange.elapsed(now_ms));
        let phase = exchange.phase.clone();
        let waiting = exchange.awaiting_input();
        exchange.phase.complete(outcome, now_ms);
        exchange.set_awaiting_input(false);
        Ok(Self {
            phase,
            clock,
            waiting,
            activity,
            entry,
            turns,
            tools,
            collection,
            inputs,
        })
    }

    fn restore(self, exchange: &mut Exchange) {
        exchange.collection = self.collection;
        exchange.phase = self.phase;
        exchange.clock = self.clock;
        exchange.set_awaiting_input(self.waiting);
        exchange.metrics.restore_activity(self.activity);
        for (position, consumption) in self.inputs {
            let ExchangeNode::ExchangeInput { prompt } = &mut exchange.node_list[position.handle]
            else {
                unreachable!("settlement retained the input's position");
            };
            prompt.consumption = consumption;
            exchange.content_index.awaiting_input.insert(position);
        }
        exchange.restore_tool_settlement(self.tools);
        for turn in self.turns.into_iter().rev() {
            exchange.turn[turn.index].restore_finish(turn.previous);
            for id in turn.streaming {
                exchange.refresh_message_entry(turn.index, &id);
            }
        }
        exchange.restore_message_entry_settlement(self.entry);
    }
}

struct SettledTurn {
    index: usize,
    streaming: Vec<String>,
    previous: TurnFinishUndo,
}

/// Commit a finished exchange and restore its previous in-memory state if persistence fails.
pub(super) fn commit<T, E: From<crate::ExchangeError>>(
    exchange: &mut Exchange,
    outcome: ExchangeOutcome,
    now_ms: i64,
    save: impl FnOnce(&Exchange) -> Result<T, E>,
) -> Result<T, E> {
    let undo = if exchange.is_finished() {
        crate::error::ensure!(
            exchange.state() == outcome.state(),
            "completed exchange outcome cannot change"
        );
        None
    } else {
        Some(FinishUndo::stage(exchange, outcome, now_ms)?)
    };
    let retry = exchange.provider_retry.take();
    let result = save(exchange);
    if result.is_err() {
        exchange.provider_retry = retry;
        if let Some(undo) = undo {
            undo.restore(exchange);
        }
    }
    result
}

/// Settle running turns when their native terminal result will not arrive.
pub(super) fn settle_running_turns(
    exchange: &mut Exchange,
    outcome: ExchangeOutcome,
    now_ms: i64,
) -> Result<()> {
    settle_turns(exchange, outcome, now_ms, None)
}

fn settle_turns(
    exchange: &mut Exchange,
    outcome: ExchangeOutcome,
    now_ms: i64,
    mut undo: Option<&mut Vec<SettledTurn>>,
) -> Result<()> {
    for index in 0..exchange.turn.len() {
        let turn = &mut exchange.turn[index];
        if turn.state() != TurnState::Running {
            continue;
        }
        let outcome = interrupted_turn_outcome(outcome)?;
        let streaming: Vec<_> = turn.streaming_message_ids().map(str::to_owned).collect();
        let previous = if undo.is_some() {
            Some(turn.stage_finish(outcome, now_ms))
        } else {
            turn.finish(outcome, now_ms)?;
            None
        };
        for id in &streaming {
            exchange.refresh_message_entry(index, id);
        }
        if let Some((undo, previous)) = undo.as_deref_mut().zip(previous) {
            undo.push(SettledTurn {
                index,
                streaming,
                previous,
            });
        }
    }
    Ok(())
}

fn interrupted_turn_outcome(outcome: ExchangeOutcome) -> Result<TurnOutcome> {
    use forge_provider_api::{
        FailureDisposition, ProviderErrorKind, ProviderOperation, ProviderOperationError,
        ProviderPhase, turn::RetryDecision,
    };

    match outcome {
        ExchangeOutcome::Cancelled | ExchangeOutcome::Interrupted => Ok(TurnOutcome::Interrupted),
        ExchangeOutcome::Failed => Ok(TurnOutcome::Failed {
            error: ProviderOperationError::new(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Unknown,
            )
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain),
            retry: RetryDecision::NotAllowed,
        }),
        ExchangeOutcome::Complete | ExchangeOutcome::Unknown => {
            crate::error::bail!("exchange completion requires settled provider turns")
        }
    }
}
