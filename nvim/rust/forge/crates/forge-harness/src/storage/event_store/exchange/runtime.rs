use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::{
    exchange::{
        Exchange, ExchangeClock, ExchangeOpening, ExchangeOutcome, ExchangeState,
        HistoryDisposition, command::InputId,
    },
    session::HarnessSession,
    storage::{ExchangeCloseIntent, PromptId, SqliteStore},
};

use super::super::{
    admission::{self, ExchangeAdmission, row_id},
    question,
    state_code::StateCode,
    turn::InterruptionCause,
};
use super::{ExchangeOwner, Opening, OpeningInput};

/// Keep the terminal decision available while its checkpoint is captured.
pub(in crate::storage::event_store) fn write_close_intent(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    intent: &ExchangeCloseIntent,
) -> Result<()> {
    super::require_transaction(connection)?;
    let updated = connection.execute(
        "UPDATE exchange SET close_intent_json = ?3
         WHERE id = ?1 AND session_id = ?2 AND state IN (?4, ?5)
           AND (close_intent_json IS NULL
                OR json_extract(close_intent_json, '$.outcome') = json_extract(?3, '$.outcome')
                OR ?6 = ?7
                OR (?6 = ?8 AND close_cause = 'stopped'))",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            serde_json::to_string(intent)?,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
            StateCode(intent.outcome),
            StateCode(ExchangeOutcome::Failed),
            StateCode(ExchangeOutcome::Cancelled),
        ],
    )?;
    ensure!(updated == 1, "exchange has no compatible closing boundary");
    Ok(())
}

/// Set the accepted Stop or owner-loss cause on the open exchange it applies to.
pub(in crate::storage::event_store) fn write_close_cause(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cause: InterruptionCause,
) -> Result<()> {
    super::require_transaction(connection)?;
    let cause = match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    };
    let updated = connection.execute(
        "UPDATE exchange SET close_cause = ?3
         WHERE id = ?1 AND session_id = ?2 AND state IN (?4, ?5)
           AND (close_cause IS NULL OR close_cause = ?3)",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            cause,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
        ],
    )?;
    ensure!(
        updated == 1,
        "exchange has no compatible interruption cause"
    );
    Ok(())
}

/// Commit the terminal exchange row after its related facts have been staged.
pub(in crate::storage::event_store) fn write_close(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    intent: &ExchangeCloseIntent,
    closing_checkpoint_id: Option<&str>,
) -> Result<()> {
    super::require_transaction(connection)?;
    let outcome = match intent.outcome {
        ExchangeOutcome::Complete => "complete",
        ExchangeOutcome::Failed => "failed",
        ExchangeOutcome::Cancelled => "cancelled",
        ExchangeOutcome::Interrupted => "interrupted",
    };
    let updated = connection.execute(
        "UPDATE exchange SET state = ?3, closed_at_ms = ?4, closing_checkpoint_id = ?5,
            close_intent_json = NULL
         WHERE id = ?1 AND session_id = ?2 AND state IN (?6, ?7)
           AND (json_extract(close_intent_json, '$.outcome') = ?8
                OR (close_intent_json IS NULL AND ?5 IS NULL))",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            StateCode(intent.outcome),
            intent.occurred_at_ms,
            closing_checkpoint_id,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
            outcome,
        ],
    )?;
    ensure!(updated == 1, "exchange has no matching close decision");
    Ok(())
}

impl SqliteStore {
    /// Record an accepted Stop and the elapsed time observed by its live owner.
    pub(crate) fn save_resident_stop_cause(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        elapsed_ms: u64,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(session_id.to_owned()),
            |transaction| {
                let owner = ExchangeOwner {
                    session_id,
                    exchange_id,
                };
                write_close_cause(transaction, owner, InterruptionCause::Stopped)?;
                retain_observed_elapsed(transaction, owner, elapsed_ms)
            },
        )
    }

    pub(in crate::storage) fn event_next_exchange_ordinal(&self, session_id: &str) -> Result<u64> {
        super::next_opening_ordinal(&self.connection, session_id)
    }

    /// Keep a collected exchange open and retain the interruption before resuming it.
    pub(crate) fn save_event_restart_pause(
        &mut self,
        exchange: &Exchange,
        _previous_clock: ExchangeClock,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Running
                && exchange.disposition() == HistoryDisposition::Current
                && exchange.execution_started_at_ms().is_none(),
            "restart pause lost its resident exchange predecessor"
        );
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::stop::interrupt_unsettled_execution(transaction, exchange, now_ms, None)?;
                super::super::message::entity::retire_replaced_responses(
                    transaction,
                    row_id(&exchange.id)?,
                )?;
                let owner = ExchangeOwner {
                    session_id: &exchange.session_id,
                    exchange_id: &exchange.id,
                };
                transaction.execute(
                    "UPDATE exchange SET close_intent_json = NULL
                    WHERE id = ?1 AND session_id = ?2 AND state = ?3 AND close_cause IS NULL",
                    params![
                        row_id(owner.exchange_id)?,
                        owner.session_id,
                        StateCode(ExchangeState::Running)
                    ],
                )?;
                retain_observed_elapsed(transaction, owner, exchange.elapsed(now_ms))
            },
        )
    }

    /// Commit a task-owned close, leaving transient wait state on the resident exchange.
    pub(in crate::storage) fn write_event_task_exchange(
        connection: &Connection,
        session: &str,
        exchange: &Exchange,
        _now: i64,
    ) -> Result<()> {
        ensure!(
            exchange.session_id == session
                && exchange.agent_id == crate::session::HarnessSession::primary_agent_id(session)
                && exchange.disposition() == HistoryDisposition::Current,
            "task exchange belongs to another owner or was retired"
        );
        if exchange.is_finished() {
            Self::write_event_exchange_close(connection, exchange)?;
        }
        Self::write_event_check_setup(connection, exchange)
    }

    /// Persist the setup hint together with its opening or clarification decision.
    pub(in crate::storage) fn write_event_check_setup(
        connection: &Connection,
        exchange: &Exchange,
    ) -> Result<()> {
        use crate::checks::CheckSetupState;

        let setup = match exchange.check_setup {
            Some(CheckSetupState::Discovery) => "discovery",
            Some(CheckSetupState::Reviewed) => "reviewed",
            None => return Ok(()),
        };
        super::require_transaction(connection)?;
        let changed = connection.execute(
            "UPDATE exchange SET check_setup = ?3
             WHERE session_id = ?1 AND id = ?2 AND retracted_at_ms IS NULL
               AND (check_setup IS NULL OR check_setup = ?3 OR (check_setup = 'discovery' AND ?3 = 'reviewed'))",
            params![exchange.session_id, row_id(&exchange.id)?, setup],
        )?;
        ensure!(changed == 1, "check setup lost its exchange predecessor");
        Ok(())
    }

    /// Admit a root exchange whose ID the fixture has already assigned.
    #[cfg(test)]
    pub(crate) fn save_event_exchange_opening(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange.agent_id == HarnessSession::primary_agent_id(&exchange.session_id),
            "exchange must belong to its session's own runtime"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        open_admission(&transaction, exchange)?;
        transaction.commit()?;
        self.publish_resident_exchange_membership(exchange)
    }

    /// Allocate and commit a staged exchange with the saved prompt and authorizing revision.
    pub(crate) fn save_allocated_exchange_opening(
        &mut self,
        exchange: &mut Exchange,
        prompt_id: Option<PromptId>,
        review_decision: Option<&str>,
    ) -> Result<()> {
        ensure!(
            exchange.agent_id == HarnessSession::primary_agent_id(&exchange.session_id),
            "exchange must belong to its session's own runtime"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prompt_id = prompt_id.map(|id| id.get().to_string());
        let text = Some(exchange.prompt.as_str());
        let input_id = exchange
            .input_message_id
            .as_deref()
            .map(InputId::new)
            .transpose()?;
        let opening = opening_facts(exchange, prompt_id)?;
        let answers = opening_answers(&opening)?
            .into_iter()
            .map(|(id, message)| {
                let source = crate::question::answer_opening_source(
                    &self.data_root,
                    &exchange.session_id,
                    &id,
                    message,
                )?;
                Ok((id, message, row_id(&source)?))
            })
            .collect::<Result<Vec<_>>>()?;
        let question_id = answers
            .first()
            .map(|(id, _, _)| question::display::stored_id(&exchange.session_id, id));
        let exchange_id = admission::allocate_exchange(
            &transaction,
            ExchangeAdmission {
                session_id: &exchange.session_id,
                opened_at_ms: exchange.created_at_ms,
                opening: &opening,
                text,
                input_id: input_id.as_ref(),
                question_id: question_id.as_deref(),
                assigning_exchange_id: None,
            },
        )?;
        let ordinal = u64::try_from(admission::row_id(exchange_id.as_str())?)?;
        let previous_id = std::mem::replace(&mut exchange.id, exchange_id.to_string());
        let previous_ordinal = std::mem::replace(&mut exchange.ordinal, ordinal);
        let write = (|| {
            Self::write_event_check_setup(&transaction, exchange)?;
            super::super::usage::retain_baseline(&transaction, exchange)?;
            for (id, message_id, source_exchange) in answers {
                question::display::bind_answer_opening(
                    &transaction,
                    &exchange.session_id,
                    &id,
                    message_id,
                    source_exchange,
                    admission::row_id(exchange_id.as_str())?,
                )?;
            }
            if let Some(decision) = review_decision {
                Self::event_plan_anchor_revision(&transaction, exchange, decision)?;
            }
            transaction.commit()?;
            Ok(())
        })();
        if let Err(error) = write {
            exchange.id = previous_id;
            exchange.ordinal = previous_ordinal;
            return Err(error);
        }
        self.publish_resident_exchange_membership(exchange)
    }

    /// Freeze the owned execution boundary before capturing its closing workspace state.
    pub(crate) fn save_event_finalization(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| write_finalization(transaction, exchange, now_ms),
        )
    }

    /// Record the collected foreground's failure before its checkpoint or terminal publication.
    pub(crate) fn save_event_foreground_failure(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::super::tool::timeout::retain(transaction, exchange)?;
                super::stop::settle_failed_execution(transaction, exchange, now_ms)?;
                if let Some(inbox) = writer.pending(&exchange.session_id) {
                    for id in inbox.pending_steer_ids(&exchange.id) {
                        transaction.remove_pending(&exchange.session_id, &id)?;
                    }
                }
                match exchange.state() {
                    ExchangeState::Finalizing => write_finalization(transaction, exchange, now_ms),
                    ExchangeState::Failed | ExchangeState::Cancelled => {
                        Self::write_event_exchange_close(transaction, exchange)
                    }
                    _ => anyhow::bail!("foreground failure must be finalizing or settled"),
                }
            },
        )
    }

    /// Complete a finalization that has no workspace checkpoint to publish.
    pub(crate) fn save_event_exchange_close(&mut self, exchange: &Exchange) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| Self::write_event_exchange_close(transaction, exchange),
        )?;
        self.publish_checkpoint_exchange(exchange)
    }

    /// Close an exchange inside the same transaction that records the closing checkpoint.
    pub(in crate::storage) fn write_event_exchange_close(
        connection: &Connection,
        exchange: &Exchange,
    ) -> Result<()> {
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let outcome = ExchangeOutcome::try_from(exchange.state())?;
        let completed_at_ms = exchange
            .completed_at_ms()
            .context("exchange close has no completion time")?;
        ensure!(
            exchange
                .turn
                .iter()
                .all(|turn| matches!(turn.state(), crate::turn::TurnState::Finished { .. })),
            "exchange {} has an unsettled resident turn",
            owner.exchange_id,
        );
        let intent = ExchangeCloseIntent {
            outcome,
            occurred_at_ms: completed_at_ms,
        };
        if outcome == ExchangeOutcome::Cancelled && exchange.cancellation_requested {
            write_close_cause(connection, owner, InterruptionCause::Stopped)?;
        }
        if outcome == ExchangeOutcome::Failed
            || (outcome == ExchangeOutcome::Cancelled && exchange.cancellation_requested)
        {
            write_close_intent(connection, owner, &intent)?;
        }
        write_close(
            connection,
            owner,
            &intent,
            exchange.checkpoint_after.as_deref(),
        )?;
        connection.execute(
            "UPDATE exchange SET observed_elapsed_ms = ?3, close_diagnostic = COALESCE(?4, close_diagnostic)
             WHERE id = ?1 AND session_id = ?2",
            params![
                row_id(owner.exchange_id)?,
                owner.session_id,
                i64::try_from(exchange.elapsed(completed_at_ms))?,
                exchange.finalization_error,
            ],
        )?;
        super::super::checklist::commit_checklist(connection, exchange)?;
        super::super::usage::commit_resident_usage(connection, exchange)?;
        super::super::exchange_summary::write_resident(connection, exchange)
    }
}

fn write_finalization(connection: &Connection, exchange: &Exchange, now_ms: i64) -> Result<()> {
    let outcome = exchange
        .finalization_outcome()
        .context("finalization has no outcome")?;
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    write_close_intent(
        connection,
        owner,
        &ExchangeCloseIntent {
            outcome,
            occurred_at_ms: now_ms,
        },
    )
}

/// Retain elapsed time in the transaction that commits the owning activity.
pub(in crate::storage::event_store) fn retain_observed_elapsed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    elapsed_ms: u64,
) -> Result<()> {
    super::require_transaction(connection)?;
    let updated = connection.execute(
        "UPDATE exchange SET observed_elapsed_ms = max(observed_elapsed_ms, ?3)
         WHERE id = ?1 AND session_id = ?2",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            i64::try_from(elapsed_ms)?
        ],
    )?;
    ensure!(updated == 1, "elapsed observation lost its exchange owner");
    Ok(())
}

impl SqliteStore {
    /// Read the exchange IDs that own unresolved required questions for this session.
    pub(in crate::storage) fn event_waiting_exchanges(&self, session: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| {
            let mut statement = self.connection.prepare_cached(
                "SELECT question.exchange_id FROM exchange
                 JOIN question ON question.exchange_id = exchange.id
                 WHERE exchange.session_id = ?1 AND question.delivery IS NOT NULL
                   AND question.state = 0 AND question.requirement = ?2
                 ORDER BY question.display_at_ms, question.question_set_id, question.ordinal, question.id",
            )?;
            let rows = statement.query_map(
                params![session, StateCode(crate::question::QuestionRequirement::Required)],
                |row| admission::read_id(row, 0),
            )?;
            Ok(rows.collect::<rusqlite::Result<_>>()?)
        })
    }
}

#[cfg(test)]
fn open_admission(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let opening = opening_facts(exchange, None)?;
    let input_id = exchange
        .input_message_id
        .as_deref()
        .map(InputId::new)
        .transpose()?;
    let allocated = admission::allocate_exchange(
        connection,
        ExchangeAdmission {
            session_id: &exchange.session_id,
            opened_at_ms: exchange.created_at_ms,
            opening: &opening,
            text: Some(&exchange.prompt),
            input_id: input_id.as_ref(),
            question_id: None,
            assigning_exchange_id: None,
        },
    )?;
    ensure!(
        allocated.as_str() == exchange.id,
        "allocated exchange {allocated} did not match expected {}",
        exchange.id
    );
    SqliteStore::write_event_check_setup(connection, exchange)?;
    super::super::usage::retain_baseline(connection, exchange)
}

fn opening_facts(exchange: &Exchange, prompt_id: Option<String>) -> Result<Opening> {
    Ok(Opening {
        ordinal: exchange.ordinal,
        state: exchange.state(),
        prompt_id,
        approval_mode: exchange.approval_mode,
        access_label: exchange.opening_access_label.clone(),
        input: match &exchange.opening {
            ExchangeOpening::User {
                content: crate::input::UserInputContent::UserText { .. },
            } => OpeningInput::UserText,
            ExchangeOpening::User { content } => OpeningInput::Generated {
                content: content.clone(),
            },
            ExchangeOpening::TaskStarted { start } => OpeningInput::TaskStarted {
                start: start.clone(),
            },
            ExchangeOpening::TaskContinuation { reason } => OpeningInput::TaskContinuation {
                reason: reason.clone(),
            },
            ExchangeOpening::NativeAgent => anyhow::bail!("native child cannot open an exchange"),
        },
    })
}

fn opening_answers(opening: &Opening) -> Result<Vec<(crate::question::QuestionId, &str)>> {
    let OpeningInput::Generated { content } = &opening.input else {
        return Ok(Vec::new());
    };
    content
        .question_replies()
        .iter()
        .filter(|response| {
            matches!(
                response.reply.response,
                forge_provider_api::QuestionReplyResponse::Answer { .. }
            )
        })
        .map(|response| {
            let question =
                crate::question::QuestionId::try_from(response.reply.question_id.clone())?;
            Ok((question, response.reply.message_id.as_str()))
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use forge_provider_api::{
        ProviderEvent, ProviderFailure, ProviderFailureKind, ProviderOperation, TurnEvent,
        turn::{RetryDecision, TurnOutcome, TurnStarted},
    };

    use crate::{
        session::SessionStore,
        storage::test::{running_exchange, seed_event_turn_request, session},
    };

    use super::super::super::lineage;
    use super::super::super::turn::{TurnFinish, TurnOwner};
    use super::*;

    #[test]
    fn resident_close_preserves_open_neighbors_and_issues_no_selects() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let mut connection = Connection::open_in_memory()?;
        super::super::super::schema::initialize_current(&mut connection)?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('session', '.', '', 0, 'mock', '{}', 0, 0, 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'session', 1, 10, 0), (2, 'session', 0, 14, 0);",
        )?;
        let owner = ExchangeOwner {
            session_id: "session",
            exchange_id: "1",
        };
        let mut exchange = running_exchange(owner.exchange_id);
        exchange.cancellation_requested = true;
        exchange.finish(ExchangeOutcome::Cancelled, 20)?;
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let transaction = connection.transaction()?;
        SqliteStore::write_event_exchange_close(&transaction, &exchange)?;
        transaction.commit()?;
        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let stopped = connection.query_row(
            "SELECT state, close_cause, closed_at_ms, close_intent_json FROM exchange WHERE id = 1",
            [],
            |row| {
                Ok((
                    row.get::<_, i64>(0)?,
                    row.get::<_, String>(1)?,
                    row.get::<_, i64>(2)?,
                    row.get::<_, Option<String>>(3)?,
                ))
            },
        )?;
        assert_eq!(stopped, (5, "stopped".to_owned(), 20, None));
        let queued = connection.query_row(
            "SELECT state, closed_at_ms FROM exchange WHERE id = 2",
            [],
            |row| Ok((row.get::<_, i64>(0)?, row.get::<_, Option<i64>>(1)?)),
        )?;
        assert_eq!(queued, (0, None));
        Ok(())
    }

    #[test]
    fn provider_error_message_closes_requested_work_without_fabricating_a_start() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("session", "workspace"))?;
        let mut exchange = running_exchange("failed");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let rejected = crate::storage::test::indexed_turn_address(&exchange, "1");
        let uncertain = crate::storage::test::indexed_turn_address(&exchange, "2");
        seed_event_turn_request(&store, &rejected.scope, 2)?;
        let rejected_id = rejected.scope.turn_id.as_str();
        let rejected_owner = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: rejected_id,
        };
        let rejected_finish = TurnFinish {
            outcome: TurnOutcome::Failed {
                error: ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ),
                retry: RetryDecision::NotAllowed,
            },
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        };
        let transaction = store.connection.transaction()?;
        assert!(super::super::super::turn::record::settle(
            &transaction,
            rejected_owner,
            3,
            None,
            &rejected_finish,
        )?);
        transaction.commit()?;
        seed_event_turn_request(&store, &uncertain.scope, 4)?;

        exchange.finalization_error = Some("provider state unavailable Ω\nretry later".into());
        exchange.finish(ExchangeOutcome::Failed, 5)?;
        store.save_event_foreground_failure(&exchange, 5)?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("failed exchange disappeared")?;
        assert_eq!(saved.state(), ExchangeState::Failed);
        assert_eq!(saved.finalization_error, exchange.finalization_error);
        assert!(saved.turn.is_empty());
        assert!(saved.checkpoint_before.is_none() && saved.checkpoint_after.is_none());
        let original = lineage::turn_finish(store.connection(), rejected_id)?
            .context("rejected turn finish was lost")?;
        assert_eq!(original.details, rejected_finish);
        let finish = lineage::turn_finish(store.connection(), uncertain.scope.turn_id.as_str())?
            .context("uncertain turn was not settled")?;
        assert_eq!(finish.details.outcome, TurnOutcome::Interrupted);

        drop(store);
        let reopened = SqliteStore::open(root.path())?;
        reopened.connection().flush_prepared_statement_cache();
        reopened.connection().authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read { table_name: "session_event", .. } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let metadata = reopened
            .load_exchange_metadata(&exchange.id)?
            .context("missing reopened failed exchange")?;
        assert_eq!(metadata.finalization_error, exchange.finalization_error);
        Ok(())
    }

    #[test]
    fn foreground_failure_persists_a_collected_start_before_checkpoint_capture() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("session", "workspace"))?;
        let mut exchange = running_exchange("failed");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        seed_event_turn_request(&store, &address.scope, 2)?;
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(3)),
                },
                3,
                Vec::new(),
            )?
            .turn_start
            .context("provider start was not admitted")?;
        store.save_native_turn_start(&exchange, &start, &[])?;

        exchange.begin_finalization(ExchangeOutcome::Failed, 5)?;
        exchange.settle_running_turns(ExchangeOutcome::Failed, 5)?;
        store.save_event_foreground_failure(&exchange, 5)?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("finalizing exchange disappeared")?;
        assert_eq!(saved.finalization_outcome(), Some(ExchangeOutcome::Failed));
        assert_eq!(saved.turn[0].state(), exchange.turn[0].state());
        assert_eq!(saved.turn[0].completed_at_ms(), Some(5));
        assert!(saved.checkpoint_after.is_none());
        Ok(())
    }
}
