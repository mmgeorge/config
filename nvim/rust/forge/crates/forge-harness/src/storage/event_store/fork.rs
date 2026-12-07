use anyhow::{Context, Result, ensure};
use forge_provider_api::CheckpointId;
use rusqlite::{Connection, OptionalExtension, params};

use crate::session::ProviderForkPoint;

use super::{
    lineage::{self, ForkSelection, TurnFinish},
    session::{self, ForkLineage, ForkState, SessionRow},
};

/// Select the head turn or the last settled turn of an explicitly retained exchange.
pub(super) enum Boundary<'target> {
    Latest,
    Exchange(&'target str),
}

/// An adapter-resolved checkpoint in the selected source conversation.
///
/// This is only needed for an older inherited turn whose checkpoint originally belonged
/// to an ancestor. The finish identity binds the translation to one immutable boundary.
pub(super) struct ResolvedInheritedCheckpoint<'checkpoint> {
    pub(super) finish_event_id: i64,
    pub(super) source_thread_id: &'checkpoint str,
    pub(super) checkpoint_id: &'checkpoint CheckpointId,
}

/// Identify one inherited boundary that needs proof from the selected native conversation.
pub(crate) struct InheritedForkCandidate {
    pub(crate) finish_event_id: i64,
    pub(crate) provider_session_id: forge_provider_api::ProviderSessionId,
    pub(crate) checkpoint: CheckpointId,
}

/// Read the candidate without reserving a native connection or changing the source.
pub(super) fn inherited_candidate(
    connection: &Connection,
    source_id: &str,
    exchange_id: &str,
    configured_provider: &str,
) -> Result<Option<InheritedForkCandidate>> {
    let Some(source) = session::get(connection, source_id)? else {
        return Ok(None);
    };
    if source.provider != configured_provider
        || source.fork.as_ref().is_none_or(|fork| fork.state.is_some())
    {
        return Ok(None);
    }
    let Some(finish) = lineage::settled_turn_at(connection, source_id, exchange_id)? else {
        return Ok(None);
    };
    if finish.session_id == source_id || is_inherited_head(connection, &source, &finish)? {
        return Ok(None);
    }
    let Some(provider_session_id) = source.provider_thread_id else {
        return Ok(None);
    };
    let Some(checkpoint) = finish.details.and_then(|details| details.checkpoint_id) else {
        return Ok(None);
    };
    Ok(Some(InheritedForkCandidate {
        finish_event_id: finish.event_id,
        provider_session_id: provider_session_id.try_into()?,
        checkpoint,
    }))
}

/// Admit a child from committed history in the caller's immediate write transaction.
///
/// The caller checks provider capability and managed child activity before admission.
/// This operation writes the child row with its source and boundary. It never reads text or tool output.
/// Roll back the transaction if any part fails.
pub(super) fn admit(
    transaction: &Connection,
    source_id: &str,
    mut child: SessionRow,
    boundary: Boundary<'_>,
    inherited: Option<ResolvedInheritedCheckpoint<'_>>,
) -> Result<SessionRow> {
    ensure!(
        !transaction.is_autocommit(),
        "fork admission requires a write transaction"
    );
    let source = session::get(transaction, source_id)?.context("fork source is unavailable")?;
    ensure!(
        source.fork.as_ref().is_none_or(|fork| fork.state.is_none()),
        "fork source is still preparing"
    );
    ensure!(
        source.provider == child.provider && source.workspace_path == child.workspace_path,
        "fork child and source disagree on provider or workspace"
    );
    ensure!(
        !child.deleted && child.fork.is_none(),
        "fork child already has a history boundary"
    );

    let selected = match boundary {
        Boundary::Latest => lineage::latest_fork_selection(transaction, source_id)?,
        Boundary::Exchange(exchange_id) => {
            let finish = lineage::settled_turn_at(transaction, source_id, exchange_id)?
                .with_context(|| format!("exchange {exchange_id} has no settled turn"))?;
            ForkSelection::Settled(finish)
        }
    };
    let (event_id, state) = match selected {
        ForkSelection::NoProviderWork => (None, None),
        ForkSelection::ExchangeWithoutTurn(exchange_id) => {
            anyhow::bail!("newest exchange {exchange_id} has no provider turn");
        }
        ForkSelection::Pending(request) => {
            ensure!(
                request.session_id == source_id,
                "inherited turn has no finish at the fork boundary"
            );
            (
                None,
                Some(ForkState::WaitingForTurn {
                    turn_id: request.turn_id,
                }),
            )
        }
        ForkSelection::Settled(finish) => {
            let point = native_point(transaction, &source, &finish, inherited)?;
            (Some(finish.event_id), Some(ForkState::Preparing { point }))
        }
    };
    child.fork = Some(ForkLineage {
        parent_id: source_id.to_owned(),
        event_id,
        state,
    });
    child.task = None;
    child.provider_thread_id = None;
    session::create(transaction, &child)?;
    Ok(child)
}

/// Advance an admitted child after its selected turn settles.
///
/// A second call after publication returns the published state. A later turn in the
/// source never participates in this lookup. Provider execution happens after commit.
pub(super) fn advance_waiting(
    transaction: &Connection,
    child_id: &str,
    now_ms: i64,
) -> Result<SessionRow> {
    ensure!(
        !transaction.is_autocommit(),
        "fork advancement requires a write transaction"
    );
    let child = session::get(transaction, child_id)?.context("fork child is unavailable")?;
    let Some(ForkLineage {
        parent_id,
        state: Some(ForkState::WaitingForTurn { turn_id }),
        ..
    }) = &child.fork
    else {
        return Ok(child);
    };
    let Some(finish) = lineage::turn_finish(transaction, turn_id)? else {
        return Ok(child);
    };
    ensure!(
        &finish.session_id == parent_id,
        "pending fork's selected turn belongs to a different session"
    );
    // Deletion hides the source from new requests. An admitted child still owns its pin.
    let source_thread: Option<String> = transaction
        .query_row(
            "SELECT provider_thread_id FROM session WHERE id = ?1",
            [parent_id],
            |row| row.get(0),
        )
        .optional()?
        .flatten();
    let failure = if finish
        .details
        .as_ref()
        .is_none_or(|details| details.checkpoint_id.is_none())
    {
        Some("selected turn settled without a usable native checkpoint")
    } else if source_thread.is_none() {
        Some("fork source has no available native conversation")
    } else {
        None
    };
    if let Some(failure) = failure {
        session::fail_pending_fork(transaction, child_id, turn_id, failure.to_owned(), now_ms)?;
    } else {
        let source_thread = source_thread
            .as_deref()
            .context("fork source identity is missing")?;
        session::publish_fork_cutoff(transaction, child_id, turn_id, source_thread, now_ms)?;
    }
    session::get(transaction, child_id)?.context("advanced fork child is unavailable")
}

fn native_point(
    transaction: &Connection,
    source: &SessionRow,
    finish: &TurnFinish,
    inherited: Option<ResolvedInheritedCheckpoint<'_>>,
) -> Result<ProviderForkPoint> {
    let source_thread_id = source
        .provider_thread_id
        .as_deref()
        .context("fork source has no native conversation")?;
    let checkpoint_id = if finish.session_id == source.id {
        let checkpoint = finish
            .details
            .as_ref()
            .and_then(|details| details.checkpoint_id.as_ref())
            .context("selected turn has no usable native checkpoint")?;
        Some(checkpoint.as_str().to_owned())
    } else if is_inherited_head(transaction, source, finish)? {
        // Fork the current native conversation only while its head is still the inherited turn.
        None
    } else {
        let mapped = inherited
            .filter(|mapped| {
                mapped.finish_event_id == finish.event_id
                    && mapped.source_thread_id == source_thread_id
            })
            .context("inherited checkpoint is unavailable in the selected native conversation")?;
        Some(mapped.checkpoint_id.as_str().to_owned())
    };
    Ok(ProviderForkPoint {
        provider_session_id: Some(source_thread_id.to_owned()),
        checkpoint_id,
    })
}

fn is_inherited_head(
    connection: &Connection,
    source: &SessionRow,
    finish: &TurnFinish,
) -> Result<bool> {
    Ok(
        source.fork.as_ref().and_then(|fork| fork.event_id) == Some(finish.event_id)
            && matches!(lineage::latest_fork_selection(connection, &source.id)?, ForkSelection::Settled(head) if head.event_id == finish.event_id),
    )
}

#[cfg(test)]
mod tests {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    use rusqlite::Connection;

    use super::super::turn::{TurnFinish, TurnOwner};
    use super::*;
    use crate::storage::test::session as fixture_session;

    #[test]
    fn admission_pins_the_latest_running_turn_and_resumes_from_its_finish() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        let mut source = fixture_session("source", "/workspace");
        source.provider_session_id = Some("native-source".to_owned());
        session::create(&transaction, &SessionRow::from_session(&source, None))?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'running');
             INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
             VALUES ('source', 'exchange', 'exchange_opened', 1);",
        )?;
        let previous = TurnOwner {
            session_id: "source",
            exchange_id: "exchange",
            turn_id: "previous",
        };
        let selected = TurnOwner {
            turn_id: "selected",
            ..previous
        };
        let later = TurnOwner {
            turn_id: "later",
            ..previous
        };
        let mut finish = TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: Some(CheckpointId::new("previous-checkpoint")?),
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        };
        previous.request(&transaction, 2)?;
        previous.finish(&transaction, 3, &finish)?;
        selected.request(&transaction, 4)?;
        let before = transaction.total_changes();
        let child = SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        let child = admit(&transaction, "source", child, Boundary::Latest, None)?;
        assert_eq!(transaction.total_changes() - before, 1);
        let expected = ForkState::WaitingForTurn {
            turn_id: "selected".to_owned(),
        };
        assert_eq!(
            child.fork.and_then(|fork| fork.state),
            Some(expected.clone())
        );
        transaction.commit()?;

        let transaction = connection.transaction()?;
        let waiting = advance_waiting(&transaction, "child", 5)?;
        assert_eq!(waiting.fork.and_then(|fork| fork.state), Some(expected));
        finish.checkpoint_id = Some(CheckpointId::new("selected-checkpoint")?);
        let event_id = selected.finish(&transaction, 6, &finish)?;
        later.request(&transaction, 7)?;
        finish.checkpoint_id = Some(CheckpointId::new("later-checkpoint")?);
        later.finish(&transaction, 8, &finish)?;
        session::mark_deleted(&transaction, "source", 8)?;
        transaction.commit()?;

        let transaction = connection.transaction()?;
        let child = advance_waiting(&transaction, "child", 9)?;
        let fork = child.fork.context("child lost its fork boundary")?;
        assert_eq!(fork.event_id, Some(event_id));
        assert_eq!(
            fork.state,
            Some(ForkState::Preparing {
                point: ProviderForkPoint {
                    provider_session_id: Some("native-source".to_owned()),
                    checkpoint_id: Some("selected-checkpoint".to_owned()),
                },
            })
        );
        assert_eq!(
            lineage::visible_ranges(&transaction, "child")?[1].through_event_id,
            event_id
        );
        transaction.commit()?;
        Ok(())
    }
}
