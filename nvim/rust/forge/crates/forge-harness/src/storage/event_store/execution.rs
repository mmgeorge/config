use anyhow::{Context, Result, ensure};
use forge_provider_api::{CompactionState, DeliveryAttemptId, InvocationScope};
use rusqlite::{Connection, TransactionBehavior};
use std::sync::Arc;

use crate::{
    exchange::{
        Exchange, MessageAppend, MessageUpdate, NativeTurnStart, TerminalTurn, command::InputId,
    },
    input::InputRoute,
    provider::{
        ScopeOwner,
        submission::{Submission, SubmissionState},
    },
    storage::{SqliteStore, writer::HistoryWriter},
    turn::{MessageDelivery, MessageState, TurnState},
};

use super::{
    compaction, item, lineage,
    message::{BodyVersion, MessageOwner, NativeEchoOpening, Opening, Placement},
    prompt,
    tool::{ToolFinish, ToolOwner},
    turn::{TurnFinish, TurnOwner, TurnTiming},
    usage,
};

/// Record one message observation accepted by the owning exchange.
///
/// A late classification or authoritative replacement keeps the opening position.
/// Retain a native echo and its caller's input acceptance in the same transaction.
pub(in crate::storage) fn commit_message(
    connection: &Connection,
    exchange: &Exchange,
    occurred_at_ms: i64,
    update: &MessageUpdate,
) -> Result<()> {
    let (address, native_item) = update.address();
    let turn = TurnOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
        turn_id: address.scope.turn_id.as_str(),
    };
    ensure!(
        address.scope.exchange_id.as_str() == exchange.id,
        "message belongs to a different exchange"
    );
    if let MessageUpdate::Appended(append) = update {
        return commit_message_append(connection, &exchange.session_id, occurred_at_ms, append);
    }
    let message = exchange
        .turn_by_address(address)
        .and_then(|turn| turn.provider_message(native_item))
        .context("accepted message has no current owner")?;
    let owner = MessageOwner {
        turn,
        item_id: message.id(),
    };
    if matches!(update, MessageUpdate::Started(_)) {
        let opening = Opening {
            native_item_id: native_item.clone(),
            kind: message.kind(),
            classification: message.classification(),
            pending_check_ids: message.pending_check_results.clone(),
            body: BodyVersion {
                byte_end: message.text().len(),
            },
        };
        if let Some(submission_id) = message.submission_id() {
            owner.open_native_echo(
                connection,
                occurred_at_ms,
                &NativeEchoOpening {
                    message: opening,
                    submission_id: submission_id.clone(),
                },
                message.text(),
            )?;
            return Ok(());
        }
        let placement = match message.delivery() {
            MessageDelivery::Commentary => Placement::Commentary,
            MessageDelivery::Final | MessageDelivery::Unknown => Placement::Message,
        };
        owner.open(
            connection,
            occurred_at_ms,
            placement,
            &opening,
            message.text(),
        )?;
        return Ok(());
    }
    let previous = update
        .durable_predecessor()
        .context("message update has no predecessor")?;
    let body = owner.body(connection, i64::MAX)?;
    ensure!(
        body.byte_end == previous.bytes,
        "message update changed its retained body extent"
    );
    match update {
        MessageUpdate::Classified(_) => {
            let role = message
                .role()
                .context("accepted classification has no positive role")?;
            owner.classify(
                connection,
                occurred_at_ms,
                role,
                &message.pending_check_results,
            )?;
        }
        MessageUpdate::Completed(_) => {
            if previous.replace_text {
                owner.replace(connection, occurred_at_ms, &body, message.text())?;
            }
            owner.finish(connection, occurred_at_ms, message.state())?;
        }
        MessageUpdate::Started(_) | MessageUpdate::Appended(_) => {
            unreachable!("message admission and append returned")
        }
    }
    Ok(())
}

/// Retain a positive provider start under the attempt committed before dispatch.
pub(in crate::storage) fn commit_native_start(
    connection: &Connection,
    session_id: &str,
    start: &NativeTurnStart,
    access_label: Option<&str>,
) -> Result<()> {
    let scope = &start.address.scope;
    let owner = TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    let started_at_ms = start.observation.started_at_ms;
    if let Some(native_turn_id) = &start.observation.native_turn_id {
        owner.resolve(connection, started_at_ms, native_turn_id)?;
    }
    let observed_duration_ms = owner
        .timing(connection)?
        .and_then(|(_, timing)| timing.observed_duration_ms);
    owner.observe_timing(
        connection,
        started_at_ms,
        TurnTiming {
            native_started_at_ms: Some(started_at_ms),
            observed_duration_ms,
            access_label: access_label.map(str::to_owned),
        },
    )?;
    Ok(())
}

/// Commit the prepared terminal edits before publishing the turn's fork cutoff.
///
/// The caller owns the write transaction and rolls it back on error. Native
/// addresses route live callbacks, while the invocation's local turn ID names
/// the durable request. This path settles an executing turn.
pub(in crate::storage) fn commit_terminal(
    connection: &Connection,
    session_id: &str,
    terminal: &TerminalTurn,
) -> Result<i64> {
    ensure!(
        !connection.is_autocommit(),
        "terminal turn requires a transaction"
    );
    let turn = &terminal.turn;
    ensure!(
        turn.previous_state == TurnState::Running,
        "terminal turn is already settled"
    );
    let owner = TurnOwner {
        session_id,
        exchange_id: turn.address.scope.exchange_id.as_str(),
        turn_id: turn.address.scope.turn_id.as_str(),
    };
    let result = turn.completed.result();
    let completed_at_ms = result.completed_at_ms();
    let observed_duration_ms = owner
        .timing(connection)?
        .and_then(|(_, timing)| timing.observed_duration_ms)
        .or_else(|| {
            let duration = completed_at_ms.checked_sub(turn.started_at_ms)?;
            u64::try_from(duration).ok()
        });
    let finish = TurnFinish {
        outcome: result.outcome(),
        checkpoint_id: result.checkpoint_id().cloned(),
        observed_duration_ms,
        reported_duration_ms: turn.reported_duration_ms,
        cause: None,
    };
    if let Some(previous) = lineage::turn_finish(connection, owner.turn_id)? {
        ensure!(
            previous.session_id == owner.session_id
                && previous.exchange_id == owner.exchange_id
                && previous.occurred_at_ms == completed_at_ms
                && previous.details.as_ref() == Some(&finish)
                && owner.collection(connection)?.as_ref() == Some(&turn.completed),
            "native completion conflicts with the retained turn boundary"
        );
        return Ok(previous.event_id);
    }

    // Settle every visible dependency before assigning the cutoff event ID.
    commit_collection(connection, owner, terminal)?;
    super::exchange::runtime::release_turn_tools(
        connection,
        super::exchange::ExchangeOwner {
            session_id,
            exchange_id: owner.exchange_id,
        },
        terminal,
        completed_at_ms,
    )?;
    owner.finish(connection, completed_at_ms, &finish)
}

fn commit_collection(
    connection: &Connection,
    owner: TurnOwner<'_>,
    terminal: &TerminalTurn,
) -> Result<()> {
    let turn = &terminal.turn;
    let completed_at_ms = turn.completed.result().completed_at_ms();
    for (_, _, report) in terminal.usage.records() {
        usage::retain(connection, owner, report, terminal.elapsed_ms)?;
    }
    for edit in turn.streaming_messages() {
        let message = MessageOwner {
            turn: owner,
            item_id: &edit.id,
        };
        message.verify_streaming(connection, edit)?;
        if let Some(role) = edit.settled_role {
            message.classify(connection, completed_at_ms, role, &[])?;
        }
        message.finish(connection, completed_at_ms, MessageState::Interrupted)?;
    }
    for edit in &terminal.tool_finishes {
        ensure!(
            edit.call.turn == turn.address,
            "terminal tool changed its turn owner"
        );
        let retained = item::resolve(connection, owner, &edit.call.item_id)?
            .filter(|item| item.class == item::Class::Tool)
            .context("terminal tool has no retained opening")?;
        let tool = ToolOwner {
            turn: owner,
            item_id: &retained.id,
        };
        let observed_duration_ms = edit
            .completed_active_ms
            .zip(edit.started_active_ms)
            .and_then(|(completed, started)| completed.checked_sub(started))
            .or(tool.observed_duration(connection)?);
        tool.finish(
            connection,
            edit.completed_at_ms.unwrap_or(completed_at_ms),
            &ToolFinish {
                outcome: edit.outcome.clone(),
                observed_duration_ms,
                cause: None,
            },
        )?;
    }
    for edit in &terminal.compactions {
        let predecessor = &edit.previous;
        let previous = compaction::get(
            connection,
            owner.session_id,
            &predecessor.thread_id,
            &predecessor.id,
            i64::MAX,
        )?
        .context("terminal compaction has no retained opening")?;
        let mut expected = predecessor.clone();
        expected.result.summary_content = None;
        ensure!(
            previous.exchange_id.as_deref() == Some(owner.exchange_id)
                && previous.compaction == expected
                && expected.state == CompactionState::Running,
            "terminal compaction changed its retained predecessor"
        );
        expected.state = CompactionState::Unconfirmed;
        expected.completed_at_ms = Some(edit.completed_at_ms);
        compaction::retain(
            connection,
            compaction::Scope {
                session_id: owner.session_id,
                exchange_id: Some(owner.exchange_id),
                turn_id: Some(owner.turn_id),
            },
            expected,
            edit.completed_at_ms,
        )?;
    }
    owner.retain_collection(connection, &turn.completed)
}

impl SqliteStore {
    pub(in crate::storage) fn commit_event_late_collection(
        &mut self,
        session_id: &str,
        terminal: &TerminalTurn,
    ) -> Result<crate::storage::SettledTerminal> {
        use crate::storage::SettledTerminal;

        let owner = super::turn::addressed_owner(session_id, &terminal.turn.address)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(finish) = owner.retained_finish(&transaction)? else {
            return Ok(SettledTerminal::Unresolved);
        };
        if let Some(previous) = owner.collection(&transaction)? {
            ensure!(
                previous == terminal.turn.completed,
                "collected turn result cannot change"
            );
            return Ok(SettledTerminal::Duplicate);
        }
        let result = terminal.turn.completed.result();
        ensure!(
            finish.outcome == result.outcome(),
            "late collection changed the turn outcome"
        );
        ensure!(
            finish
                .checkpoint_id
                .as_ref()
                .is_none_or(|checkpoint| result.checkpoint_id() == Some(checkpoint)),
            "late collection changed the retained fork checkpoint"
        );
        ensure!(
            terminal.turn.streaming_messages().next().is_none() && terminal.compactions.is_empty(),
            "settled turn retains unresolved message or compaction work"
        );
        commit_collection(&transaction, owner, terminal)?;
        if !terminal.tool_finishes.is_empty() {
            super::exchange_summary::refresh_closed(
                &transaction,
                super::exchange::ExchangeOwner {
                    session_id,
                    exchange_id: owner.exchange_id,
                },
            )?;
        } else if terminal.usage.records().next().is_some() {
            super::exchange_summary::refresh_parent(&transaction, owner.exchange_id)?;
        }
        transaction.commit()?;
        Ok(SettledTerminal::Committed {
            exchange_id: owner.exchange_id.to_owned(),
        })
    }

    /// Commit an accepted message transition on the owning history connection.
    pub(in crate::storage) fn event_save_message(
        &mut self,
        exchange: &Exchange,
        update: &MessageUpdate,
    ) -> Result<()> {
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        commit_message(
            &transaction,
            exchange,
            crate::provider::retry::now_ms(),
            update,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit the admitted turn and bind its prepared input before provider dispatch.
    pub(crate) async fn persist_provider_turn_request(
        root: &std::path::Path,
        scope: InvocationScope,
        submission: Arc<Submission>,
        attempt_id: DeliveryAttemptId,
        occurred_at_ms: i64,
    ) -> Result<()> {
        if crate::storage::state::VERSION != super::schema::HISTORY_SCHEMA.version {
            return Ok(());
        }
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            HistoryWriter::for_root(&root)?.commit(move |transaction| {
                let owner = scope.owner();
                let session_id = owner.session_id();
                let record = submission.record()?;
                ensure!(
                    record.request.owner()? == owner
                        && record.attempt_id == attempt_id
                        && matches!(record.delivery, SubmissionState::Prepared),
                    "turn dispatch has no prepared receipt for this owner"
                );
                let turn = TurnOwner {
                    session_id: session_id.as_str(),
                    exchange_id: scope.exchange_id.as_str(),
                    turn_id: scope.turn_id.as_str(),
                };
                turn.request(transaction, occurred_at_ms)?;
                super::exchange::resume::bind_dispatch(transaction, turn, &record, occurred_at_ms)?;
                if let Some(input_id) = record
                    .input_message_id
                    .as_deref()
                    .filter(|_| record.is_user_input() && record.task_receipt.is_none())
                {
                    let input_id = InputId::new(input_id)?;
                    let key = prompt::PromptKey {
                        session_id,
                        id: &input_id,
                    };
                    if let Some(retained) = key.get(transaction)? {
                        let route = retained
                            .delivery()
                            .map_or(InputRoute::Turn, |delivery| delivery.route);
                        key.transition(
                            transaction,
                            prompt::Transition::Send {
                                exchange_id: &scope.exchange_id,
                                delivery: prompt::Delivery {
                                    route,
                                    receipt: Some(submission.receipt_id().clone()),
                                },
                            },
                        )?;
                    } else {
                        ensure!(
                            Self::bind_event_generated_dispatch(
                                transaction,
                                &scope,
                                &record,
                                input_id.as_str()
                            )?,
                            "turn dispatch has no saved input"
                        );
                    }
                }
                Ok(())
            })
        })
        .await?
    }

    /// Settle a dispatched request for which the adapter proved non-consumption and collection.
    pub(crate) async fn persist_unconsumed_turn(
        root: &std::path::Path,
        scope: InvocationScope,
        failure: forge_provider_api::ProviderFailure,
        occurred_at_ms: i64,
    ) -> Result<()> {
        if crate::storage::state::VERSION != super::schema::HISTORY_SCHEMA.version {
            return Ok(());
        }
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            HistoryWriter::for_root(&root)?.commit(move |transaction| {
                let owner = scope.owner();
                let turn = TurnOwner {
                    session_id: owner.session_id().as_str(),
                    exchange_id: scope.exchange_id.as_str(),
                    turn_id: scope.turn_id.as_str(),
                };
                if let Some(finish) = lineage::turn_finish(transaction, turn.turn_id)? {
                    ensure!(
                        finish.session_id == turn.session_id
                            && finish.exchange_id == turn.exchange_id,
                        "non-consumption evidence belongs to a different turn owner"
                    );
                    return Ok(());
                }
                let observed_duration_ms = turn
                    .timing(transaction)?
                    .and_then(|(_, timing)| timing.observed_duration_ms);
                turn.finish(
                    transaction,
                    occurred_at_ms,
                    &TurnFinish {
                        outcome: forge_provider_api::turn::TurnOutcome::Failed {
                            error: failure,
                            retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                        },
                        checkpoint_id: None,
                        observed_duration_ms,
                        reported_duration_ms: None,
                        cause: None,
                    },
                )?;
                Ok(())
            })
        })
        .await?
    }
}

/// Append the live message's exact accepted range under the original local turn.
pub(in crate::storage) fn commit_message_append(
    connection: &Connection,
    session_id: &str,
    occurred_at_ms: i64,
    append: &MessageAppend,
) -> Result<()> {
    let scope = &append.turn.scope;
    let turn = TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    MessageOwner {
        turn,
        item_id: &append.message_id,
    }
    .append(connection, occurred_at_ms, append.offset, &append.text)?;
    Ok(())
}

#[cfg(test)]
mod tests;
