#[cfg(test)]
use crate::clock::{Clock as _, SystemClock};
use crate::error::Result;
#[cfg(test)]
use crate::error::{Context, ensure};
#[cfg(test)]
use crate::session::{Exchange, MessageUpdate, NativeTurnStart, TerminalTurn};
use crate::{
    history::{SqliteStore, writer::HistoryWriter},
    session::provider::ScopeOwner,
};
#[cfg(test)]
use forge_exchange::turn::TurnState;
use forge_provider_api::InvocationScope;
#[cfg(test)]
use rusqlite::{Connection, TransactionBehavior};

use super::turn::{TurnFinish, TurnOwner};
#[cfg(test)]
use super::{compaction, message::MessageOwner, tool::ToolOwner, usage};

/// Record one message observation accepted by the owning exchange.
///
/// A late classification or authoritative replacement keeps the opening position.
/// Retain a native echo and its caller's input acceptance in the same transaction.
#[cfg(test)]
pub(in crate::history) fn commit_message(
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
        address.scope.exchange_id.as_str() == exchange.id
            && address.scope.owner().session_id().as_str() == exchange.session_id,
        "message belongs to a different exchange owner"
    );
    if matches!(update, MessageUpdate::Appended(_)) {
        return Ok(());
    }
    let accepted_turn = exchange
        .turn_by_address(address)
        .context("accepted message has no current turn")?;
    let message = accepted_turn
        .provider_message(native_item)
        .context("accepted message has no current item")?;
    let owner = MessageOwner {
        turn,
        item_id: message.id(),
    };
    if matches!(update, MessageUpdate::Started(_)) {
        return owner
            .open_entity(connection, message)
            .map_err(crate::HarnessError::from);
    }
    let previous = update
        .durable_predecessor()
        .context("message update has no predecessor")?;
    let waits_for_check = !message.pending_check_results.is_empty()
        && exchange
            .content_node(&format!("{}:content:{}", accepted_turn.id(), message.id()))
            .is_some_and(|node| exchange.awaits_check_result(node, message));
    owner
        .update_entity(
            connection,
            occurred_at_ms,
            previous,
            message,
            waits_for_check,
        )
        .map_err(crate::HarnessError::from)
}

/// Retain a positive provider start under the attempt committed before dispatch.
#[cfg(test)]
pub(in crate::history) fn commit_native_start(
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
    super::turn::record::start(
        connection,
        owner,
        started_at_ms,
        start.observation.native_turn_id.as_ref(),
        access_label,
    )?;
    super::activity::write::mark_restarted_compactions(
        connection,
        super::admission::row_id(owner.exchange_id)?,
        started_at_ms,
    )
    .map_err(crate::HarnessError::from)
}

/// Commit the prepared terminal facts and confirmed native boundary together.
///
/// The caller owns the write transaction and rolls it back on error. Native
/// addresses route live callbacks, while the invocation's local turn ID names
/// the durable request. This path settles an executing turn.
#[cfg(test)]
pub(in crate::history) fn commit_terminal(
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
    let observed_duration_ms = completed_at_ms
        .checked_sub(turn.started_at_ms)
        .and_then(|duration| u64::try_from(duration).ok());
    let finish = TurnFinish {
        outcome: result.outcome(),
        checkpoint_id: result.checkpoint_id().cloned(),
        observed_duration_ms,
        reported_duration_ms: turn.reported_duration_ms,
        cause: None,
    };
    ensure!(
        super::turn::record::settle(
            connection,
            owner,
            completed_at_ms,
            Some(&turn.completed),
            &finish
        )?,
        "native completion lost its admitted turn"
    );

    // Commit the owned terminal facts before the caller publishes this transition.

    forge_history::turn::metadata::record_model_activity(connection, owner, terminal)?;
    super::turn::retain_terminal_notice(owner, connection, completed_at_ms, &finish)?;
    usage::commit_completion(connection, owner, terminal)?;
    for edit in turn.streaming_messages() {
        MessageOwner {
            turn: owner,
            item_id: &edit.id,
        }
        .finish_entity(connection, completed_at_ms, edit)?;
    }
    for edit in &terminal.tool_finishes {
        ensure!(
            edit.call.turn == turn.address,
            "terminal tool changed its turn owner"
        );
        ToolOwner {
            display: super::tool::DISPLAY,
            turn: owner,
            item_id: edit.call.item_id.as_str(),
        }
        .finish_turn(connection, completed_at_ms, edit)?;
    }
    for edit in &terminal.compactions {
        let previous = &edit.previous;
        let mut settled = previous.clone();
        edit.settle(&mut settled, result.outcome());
        compaction::settle_running(
            connection,
            compaction::Scope {
                capture: compaction::capture,
                session_id: owner.session_id,
                exchange_id: Some(owner.exchange_id),
                turn_id: Some(owner.turn_id),
            },
            previous,
            &settled,
            edit.completed_at_ms,
        )?;
    }

    forge_history::turn::metadata::close_elapsed(connection, owner, terminal)
        .map_err(crate::HarnessError::from)
}

impl SqliteStore {
    #[cfg(test)]
    pub(in crate::history) fn commit_event_late_collection(
        &mut self,
        exchange: &Exchange,
        terminal: &TerminalTurn,
    ) -> Result<crate::history::SettledTerminal> {
        use crate::history::SettledTerminal;

        let session_id = &exchange.session_id;
        let owner = super::turn::addressed_owner(session_id, &terminal.turn.address)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some((_, finish)) = super::turn::record::retained_finish(&transaction, owner)? else {
            return Ok(SettledTerminal::Unresolved);
        };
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
        if super::turn::record::completion_matches(&transaction, owner, &terminal.turn.completed)? {
            return Ok(SettledTerminal::Duplicate);
        }
        ensure!(
            terminal.turn.streaming_messages().next().is_none() && terminal.compactions.is_empty(),
            "settled turn retains unresolved message or compaction work"
        );
        ensure!(
            commit_retained_terminal(&transaction, session_id, terminal)?,
            "late collection conflicts with the original terminal facts"
        );
        if exchange.is_finished() {
            super::exchange_summary::update_resident_terminal(&transaction, exchange, terminal)?;
        }
        transaction.commit()?;
        Ok(SettledTerminal::Committed {
            exchange_id: owner.exchange_id.to_owned(),
        })
    }

    /// Commit an accepted message transition before publishing the new item.
    #[cfg(test)]
    pub(in crate::history) fn event_save_message(
        &mut self,
        exchange: &Exchange,
        update: &MessageUpdate,
    ) -> Result<()> {
        let observed_at_ms = SystemClock.now_ms();
        self.writer()?
            .commit_borrowed(
                crate::history::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    commit_message(transaction, exchange, observed_at_ms, update)
                        .map_err(forge_history::StorageError::from)
                },
            )
            .map_err(crate::HarnessError::from)
    }

    /// Settle a dispatched request for which the adapter proved non-consumption and collection.
    pub(crate) async fn persist_unconsumed_turn(
        root: &std::path::Path,
        scope: InvocationScope,
        failure: forge_provider_api::ProviderFailure,
        occurred_at_ms: i64,
    ) -> Result<()> {
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            HistoryWriter::for_root(&root)?.commit(move |transaction| {
                let owner = scope.owner();
                let turn = TurnOwner {
                    session_id: owner.session_id().as_str(),
                    exchange_id: scope.exchange_id.as_str(),
                    turn_id: scope.turn_id.as_str(),
                };
                let changed = super::turn::record::settle(
                    transaction,
                    turn,
                    occurred_at_ms,
                    None,
                    &TurnFinish {
                        outcome: forge_provider_api::turn::TurnOutcome::Failed {
                            error: failure,
                            retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                        },
                        checkpoint_id: None,
                        observed_duration_ms: None,
                        reported_duration_ms: None,
                        cause: None,
                    },
                )?;
                forge_history::ensure!(
                    changed || super::turn::record::retained_finish(transaction, turn)?.is_some(),
                    "non-consumption evidence has no admitted turn"
                );
                Ok(())
            })
        })
        .await?
        .map_err(crate::HarnessError::from)
    }
}

/// Admit a retained native receipt against the exact settled predecessor.
#[cfg(test)]
fn commit_retained_terminal(
    connection: &Connection,
    session_id: &str,
    terminal: &TerminalTurn,
) -> Result<bool> {
    let owner = super::turn::addressed_owner(session_id, &terminal.turn.address)?;
    if !super::turn::record::retain_late_completion(connection, owner, &terminal.turn)? {
        return Ok(false);
    }
    usage::commit_completion(connection, owner, terminal)?;
    for edit in &terminal.tool_finishes {
        ensure!(
            edit.call.turn == terminal.turn.address,
            "late terminal tool changed its turn owner"
        );
        ToolOwner {
            display: super::tool::DISPLAY,
            turn: owner,
            item_id: edit.call.item_id.as_str(),
        }
        .retain_late_finish(connection, edit)?;
    }
    Ok(true)
}

/// Write a late resident receipt and its prepared summary measurements together.
#[cfg(test)]
pub(in crate::history) fn commit_resident_retained_terminal(
    connection: &Connection,
    exchange: &Exchange,
    terminal: &TerminalTurn,
) -> Result<bool> {
    if !commit_retained_terminal(connection, &exchange.session_id, terminal)? {
        return Ok(false);
    }
    // A resident child still collecting its native receipt contributes through its
    // assigning exchange's normal close. Closed children use the addressed path.
    if exchange.is_finished() {
        super::exchange_summary::update_resident_terminal(connection, exchange, terminal)?;
    }
    Ok(true)
}
