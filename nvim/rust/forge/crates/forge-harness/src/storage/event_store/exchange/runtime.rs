use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{
        Exchange, ExchangeClock, ExchangeCollection, ExchangeOpening, ExchangeOutcome,
        ExchangeState, HistoryDisposition, command::InputId,
    },
    session::HarnessSession,
    storage::{PromptId, SqliteStore},
};

use super::super::{
    admission::{self, ExchangeAdmission},
    checkpoint, content, delegation, lineage, question, recovery,
};
use super::{ExchangeOwner, Finalization, Opening, OpeningInput, OpeningText};

/// Retain the exchange clock and collection state known at one observation.
#[derive(serde::Deserialize, serde::Serialize)]
pub(in crate::storage::event_store) struct ClockObservation {
    /// Clock at this observation, before any later time accrues.
    pub(in crate::storage::event_store) clock: crate::exchange::ExchangeClock,
    /// Whether the owner already accepted a cancellation.
    pub(in crate::storage::event_store) cancellation_requested: bool,
    pub(super) collection: Option<ExchangeCollection>,
    pub(super) occupancy: super::wait::Occupancy,
}

impl ClockObservation {
    /// Report observed active time without counting the interval since the observation.
    pub(in crate::storage::event_store) fn observed_elapsed_ms(&self) -> u64 {
        self.clock
            .duration_ms()
            .max(self.occupancy.observed_elapsed_ms())
    }

    pub(in crate::storage::event_store) fn observe_background_tool(
        &mut self,
        previous_generation: Option<u64>,
        running: bool,
        elapsed_ms: u64,
    ) -> Result<Option<u64>> {
        self.occupancy
            .observe_background_tool(previous_generation, running, elapsed_ms)
    }
}

impl SqliteStore {
    pub(in crate::storage) fn event_next_exchange_ordinal(&self, session_id: &str) -> Result<u64> {
        super::next_opening_ordinal(&self.connection, session_id)
    }

    /// Keep a collected exchange open and retain the interruption before resuming it.
    pub(crate) fn save_event_restart_pause(
        &mut self,
        exchange: &Exchange,
        previous_clock: ExchangeClock,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let retained = clock_observation(&transaction, owner, i64::MAX)?
            .context("restart pause has no durable clock")?;
        // The recovered native result can reach the foreground before the collection label.
        let collection_matches = retained.collection == exchange.collection
            || matches!(
                (retained.collection, exchange.collection),
                (
                    Some(ExchangeCollection::Pending | ExchangeCollection::TimedOut),
                    Some(ExchangeCollection::Settling)
                )
            );
        ensure!(
            exchange.state() == ExchangeState::Running
                && owner.state(&transaction)? == ExchangeState::Running
                && owner.disposition(&transaction, i64::MAX)? == HistoryDisposition::Current
                && retained.clock == previous_clock
                && collection_matches
                && retained.cancellation_requested == exchange.cancellation_requested
                && exchange.execution_started_at_ms().is_none(),
            "restart pause lost its exchange predecessor"
        );

        // The interrupted turn can be observed independently of the resumed exchange.
        retained
            .occupancy
            .record_restart(&transaction, owner, now_ms)?;
        Self::write_event_exchange_clock(&transaction, exchange, now_ms)?;
        super::stop::interrupt_unsettled_execution(&transaction, exchange, now_ms, None)?;
        transaction.commit()?;
        writer.publish_commit();
        Ok(())
    }

    pub(in crate::storage) fn save_event_exchange_clock(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::write_event_exchange_clock(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(())
    }

    pub(in crate::storage) fn save_event_exchange_collection(
        &mut self,
        exchange: &Exchange,
        next: Option<ExchangeCollection>,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous =
            exchange_clock_details(&transaction, &exchange.session_id, &exchange.id, i64::MAX)?;
        let retained: Option<ClockObservation> =
            previous.as_deref().map(serde_json::from_str).transpose()?;
        ensure!(
            retained.and_then(|retained| retained.collection) == exchange.collection,
            "durable exchange collection changed before acknowledgement"
        );
        write_clock(&transaction, exchange, next, now_ms, previous.as_deref())?;
        transaction.commit()?;
        Ok(())
    }

    /// Keep an addressed clock observation in the same transaction as its execution boundary.
    pub(in crate::storage) fn write_event_exchange_clock(
        connection: &Connection,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "exchange clock requires a transaction"
        );
        let previous =
            exchange_clock_details(connection, &exchange.session_id, &exchange.id, i64::MAX)?;
        write_clock(
            connection,
            exchange,
            exchange.collection,
            now_ms,
            previous.as_deref(),
        )
    }

    pub(in crate::storage) fn write_event_task_exchange(
        connection: &Connection,
        session: &str,
        exchange: &Exchange,
        now: i64,
    ) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "task exchange effect requires a write transaction"
        );
        ensure!(
            exchange.session_id == session
                && exchange.agent_id == crate::session::HarnessSession::primary_agent_id(session),
            "task exchange belongs to another owner"
        );
        let owner = ExchangeOwner {
            session_id: session,
            exchange_id: &exchange.id,
        };
        let state = owner.state(connection)?;
        ensure!(
            owner.disposition(connection, i64::MAX)?
                == crate::exchange::HistoryDisposition::Current,
            "task exchange was already retired"
        );
        if state != exchange.state() {
            ensure!(
                state == ExchangeState::Running && exchange.is_finished(),
                "task exchange state changed before commit"
            );
            return Self::write_event_exchange_close(connection, exchange);
        }
        let previous = task_wait(connection, owner, i64::MAX)?;
        let waiting = TaskWait {
            awaiting_input: exchange.awaiting_input(),
            check_setup: exchange.check_setup,
        };
        if previous.as_ref().unwrap_or(&TaskWait::default()) != &waiting {
            let details = serde_json::to_string(&waiting)?;
            owner.append(
                connection,
                "exchange_task_wait_changed",
                now,
                Some(&details),
                None,
            )?;
        }
        Ok(())
    }

    /// Admit a new root exchange and its transcript introduction on the event store.
    pub(crate) fn save_event_exchange_opening(&mut self, exchange: &Exchange) -> Result<()> {
        self.save_event_exchange_admission(exchange, None)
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
        let text = if let Some(prompt_id) = prompt_id.as_deref() {
            let stream = format!("prompt:{prompt_id}");
            let stored =
                content::read_bytes(&transaction, &stream, 0, exchange.prompt.len().max(1))?;
            if stored.total == exchange.prompt.len() && stored.content == exchange.prompt.as_bytes()
            {
                Some(OpeningText::AuthoredPrompt)
            } else {
                Some(OpeningText::Dispatched(&exchange.prompt))
            }
        } else {
            Some(OpeningText::Dispatched(&exchange.prompt))
        };
        let input_id = exchange
            .input_message_id
            .as_deref()
            .map(InputId::new)
            .transpose()?;
        let opening = opening_facts(exchange, prompt_id)?;
        let answers = opening_answers(&opening)?;
        let question_id = answers
            .first()
            .map(|(id, _)| question::display::stored_id(&exchange.session_id, id));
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
        let previous_id = std::mem::replace(&mut exchange.id, exchange_id.to_string());
        let write = (|| {
            write_opening_dependencies(&transaction, exchange, opening.prompt_id.is_some())?;
            for (id, message_id) in answers {
                question::display::bind_answer_opening(
                    &transaction,
                    &exchange.session_id,
                    &id,
                    message_id,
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
            return Err(error);
        }
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(false))
    }

    /// Commit an exchange opening and any review decision that authorized it.
    pub(in crate::storage) fn save_event_exchange_admission(
        &mut self,
        exchange: &Exchange,
        review_decision: Option<&str>,
    ) -> Result<()> {
        self.commit_event_exchange_admission(exchange, review_decision)
    }

    fn commit_event_exchange_admission(
        &mut self,
        exchange: &Exchange,
        review_decision: Option<&str>,
    ) -> Result<()> {
        ensure!(
            exchange.agent_id == HarnessSession::primary_agent_id(&exchange.session_id),
            "exchange must belong to its session's own runtime"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        open_admission(&transaction, exchange)?;
        if let Some(decision) = review_decision {
            Self::event_plan_anchor_revision(&transaction, exchange, decision)?;
        }
        transaction.commit()?;
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(false))
    }

    /// Freeze the owned execution boundary before capturing its closing workspace state.
    pub(crate) fn save_event_finalization(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        write_finalization(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Record the collected foreground's failure before its checkpoint or terminal publication.
    pub(crate) fn save_event_foreground_failure(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        super::super::tool::timeout::retain(&transaction, exchange, now_ms)?;
        super::stop::settle_failed_execution(&transaction, exchange, now_ms)?;
        match exchange.state() {
            ExchangeState::Finalizing => write_finalization(&transaction, exchange, now_ms)?,
            ExchangeState::Failed | ExchangeState::Cancelled => {
                Self::write_event_exchange_close(&transaction, exchange)?;
            }
            _ => anyhow::bail!("foreground failure must be finalizing or settled"),
        }
        transaction.commit()?;
        writer.publish_commit();
        Ok(())
    }

    /// Complete a finalization that has no workspace checkpoint to publish.
    pub(crate) fn save_event_exchange_close(&mut self, exchange: &Exchange) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::write_event_exchange_close(&transaction, exchange)?;
        transaction.commit()?;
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
        let closing = checkpoint::closing_in_cycle(connection, owner, i64::MAX)?;
        ensure!(
            closing
                .as_ref()
                .map(|capture| capture.checkpoint_id.as_str())
                == exchange.checkpoint_after.as_deref(),
            "exchange close has no matching closing checkpoint evidence"
        );
        let finish = retained_finish(connection, owner, exchange)?;
        let cause = if outcome == ExchangeOutcome::Interrupted {
            owner
                .finalization_cause(connection)?
                .or_else(|| finish.and_then(|finish| finish.details?.cause))
        } else {
            None
        };
        if outcome == ExchangeOutcome::Cancelled && exchange.cancellation_requested {
            // Graceful shutdown closes through ordinary finalization after collecting the children.
            delegation::retire_stopped_assignments(connection, owner, completed_at_ms)?;
        } else if outcome == ExchangeOutcome::Complete {
            delegation::carry_stopped_reports(connection, owner, completed_at_ms)?;
        } else if outcome == ExchangeOutcome::Failed {
            delegation::retire_failed_reports(connection, owner, completed_at_ms)?;
        }
        let outstanding = recovery::outstanding(connection, owner.session_id)?;
        ensure!(
            outstanding
                .turns
                .iter()
                .all(|turn| turn.owner().exchange_id != owner.exchange_id),
            "exchange {} has an unsettled turn request",
            owner.exchange_id
        );
        Self::write_event_exchange_clock(connection, exchange, completed_at_ms)?;
        owner.close_with_finalization(
            connection,
            completed_at_ms,
            Finalization {
                outcome,
                cause,
                finalization_error: exchange.finalization_error.clone(),
            },
            outstanding.pending_work(),
            Some(exchange),
        )?;
        Ok(())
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
    retained_finish(connection, owner, exchange)?;
    SqliteStore::write_event_exchange_clock(connection, exchange, now_ms)?;
    owner.record_finalization(
        connection,
        now_ms,
        Finalization {
            outcome,
            cause: None,
            finalization_error: exchange.finalization_error.clone(),
        },
    )?;
    Ok(())
}

/// Restore clock and collection observations through the inclusive history boundary.
pub(in crate::storage::event_store) fn restore_clock(
    connection: &Connection,
    exchange: &mut Exchange,
    cutoff: i64,
) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    if let Some(observation) = clock_observation(connection, owner, cutoff)? {
        exchange.clock = observation.clock;
        exchange.cancellation_requested = observation.cancellation_requested;
        exchange.collection = observation.collection;
        restore_background_occupancy(connection, exchange, &observation.occupancy, cutoff)?;
        observation.occupancy.restore(&mut exchange.metrics);
    }
    Ok(())
}

fn restore_background_occupancy(
    connection: &Connection,
    exchange: &mut Exchange,
    occupancy: &super::wait::Occupancy,
    cutoff: i64,
) -> Result<()> {
    let mut released = Vec::new();
    for (turn_id, tool, execution) in exchange.tool_history_records() {
        if !execution.is_running_background(tool)
            || exchange
                .turn_by_address(&execution.address)
                .is_none_or(|turn| turn.state() == crate::turn::TurnState::Running)
        {
            continue;
        }
        let call = crate::turn::ToolAddress {
            turn: execution.address.clone(),
            item_id: execution.item_id.clone(),
        };
        let generation = super::super::tool::runtime::background_occupancy_generation(
            connection,
            &exchange.session_id,
            &call,
            cutoff,
        )?;
        if !occupancy.contains_background_tool(generation) {
            released.push(crate::exchange::ExchangeMetrics::tool_blocker_id(
                turn_id, &tool.id,
            ));
        }
    }
    let elapsed = exchange.metrics.observed_elapsed_ms;
    for blocker in released {
        exchange.metrics.block(blocker, false, elapsed);
    }
    Ok(())
}

/// Seek the last committed clock observation through the transcript cutoff.
pub(in crate::storage::event_store) fn clock_observation(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<ClockObservation>> {
    Ok(
        exchange_clock_details(connection, owner.session_id, owner.exchange_id, cutoff)?
            .as_deref()
            .map(serde_json::from_str)
            .transpose()?,
    )
}

/// Freeze an ownerless exchange at the last observed elapsed time.
pub(in crate::storage::event_store) fn pause_detached_exchange(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    now_ms: i64,
) -> Result<()> {
    let Some(previous) =
        exchange_clock_details(connection, owner.session_id, owner.exchange_id, i64::MAX)?
    else {
        return Ok(());
    };
    let mut observation: ClockObservation = serde_json::from_str(&previous)?;
    if observation.clock.started_at_ms().is_some() {
        observation.clock = crate::exchange::ExchangeClock::Paused {
            elapsed_ms: observation.observed_elapsed_ms(),
        };
        observation.occupancy.user_wait_resume = false;
    }
    append_clock(connection, owner, now_ms, &observation, Some(&previous))
}

/// Advance the measured elapsed time without replacing the exchange's retained lifecycle state.
pub(in crate::storage::event_store) fn advance_observed_elapsed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    elapsed_ms: u64,
    occurred_at_ms: i64,
) -> Result<()> {
    let previous =
        exchange_clock_details(connection, owner.session_id, owner.exchange_id, i64::MAX)?
            .context("exchange has no retained clock")?;
    let mut observation: ClockObservation = serde_json::from_str(&previous)?;
    observation.occupancy.observe_elapsed(elapsed_ms);
    append_clock(
        connection,
        owner,
        occurred_at_ms,
        &observation,
        Some(&previous),
    )
}

fn write_clock(
    connection: &Connection,
    exchange: &Exchange,
    collection: Option<ExchangeCollection>,
    now_ms: i64,
    previous: Option<&str>,
) -> Result<()> {
    let mut observation = ClockObservation {
        clock: exchange.clock,
        cancellation_requested: exchange.cancellation_requested,
        collection,
        occupancy: super::wait::Occupancy::from(&exchange.metrics),
    };
    if let Some(previous) = previous {
        let previous: ClockObservation = serde_json::from_str(previous)?;
        observation
            .occupancy
            .preserve_tool_generation(&previous.occupancy);
    }
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    append_clock(connection, owner, now_ms, &observation, previous)
}

/// Apply a terminal release before the turn's cutoff fixes its timing.
pub(in crate::storage::event_store) fn release_turn_tools(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    terminal: &crate::exchange::TerminalTurn,
    completed_at_ms: i64,
) -> Result<()> {
    let previous =
        exchange_clock_details(connection, owner.session_id, owner.exchange_id, i64::MAX)?;
    if let Some(previous) = previous.as_deref() {
        let mut observation: ClockObservation = serde_json::from_str(previous)?;
        observation
            .occupancy
            .release_tools(terminal.tool_blockers.len(), terminal.elapsed_ms)?;
        append_clock(
            connection,
            owner,
            completed_at_ms,
            &observation,
            Some(previous),
        )?;
    }
    Ok(())
}

fn append_clock(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    now_ms: i64,
    observation: &ClockObservation,
    previous: Option<&str>,
) -> Result<()> {
    let details = serde_json::to_string(observation)?;
    if previous != Some(details.as_str()) {
        owner.append(
            connection,
            "exchange_clock_changed",
            now_ms,
            Some(&details),
            None,
        )?;
    }
    Ok(())
}

pub(in crate::storage::event_store) fn retain_clock_observation(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    now_ms: i64,
    observation: &ClockObservation,
) -> Result<()> {
    let previous =
        exchange_clock_details(connection, owner.session_id, owner.exchange_id, i64::MAX)?;
    append_clock(connection, owner, now_ms, observation, previous.as_deref())
}

fn exchange_clock_details(
    connection: &Connection,
    session: &str,
    exchange: &str,
    cutoff: i64,
) -> Result<Option<String>> {
    Ok(connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = 'exchange_clock_changed' AND event_id <= ?3 ORDER BY event_id DESC LIMIT 1",
            params![session, exchange, cutoff],
            |row| row.get(0),
        )
        .optional()?)
}

#[derive(Default, PartialEq, serde::Deserialize, serde::Serialize)]
pub(super) struct TaskWait {
    pub(super) awaiting_input: bool,
    pub(super) check_setup: Option<crate::checks::CheckSetupState>,
}

/// Get the task's latest wait state through an inclusive history boundary.
pub(super) fn task_wait(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<TaskWait>> {
    let details: Option<String> = connection.query_row(
        "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
           AND kind = 'exchange_task_wait_changed' AND event_id <= ?3 ORDER BY event_id DESC LIMIT 1",
        params![owner.session_id, owner.exchange_id, cutoff], |row| row.get(0),
    ).optional()?;
    Ok(details.as_deref().map(serde_json::from_str).transpose()?)
}

impl SqliteStore {
    /// Read open question gates from the local resume boundary without replaying inherited work.
    pub(in crate::storage) fn event_waiting_exchanges(&self, session: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| {
            let close = super::latest_local_close(&self.connection, session)?;
            Ok(
                question::recover(&self.connection, session, close.as_ref())?
                    .into_iter()
                    .filter(|question| {
                        question.opening.requirement
                            == crate::question::QuestionRequirement::Required
                    })
                    .map(|question| question.exchange_id)
                    .collect(),
            )
        })
    }
}

pub(in crate::storage::event_store) fn open(
    connection: &Connection,
    exchange: &Exchange,
) -> Result<()> {
    open_admission(connection, exchange)
}

fn open_admission(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let opening = opening_facts(exchange, None)?;
    owner.open_with_prompt(
        connection,
        exchange.created_at_ms,
        &opening,
        Some(OpeningText::Dispatched(&exchange.prompt)),
    )?;
    connection.execute(
        "UPDATE exchange SET opening_input_id = ?2 WHERE id = ?1",
        params![admission::row_id(&exchange.id)?, exchange.input_message_id],
    )?;
    write_opening_dependencies(connection, exchange, false)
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

fn write_opening_dependencies(
    connection: &Connection,
    exchange: &Exchange,
    has_authored_prompt: bool,
) -> Result<()> {
    SqliteStore::write_event_exchange_clock(connection, exchange, exchange.created_at_ms)?;
    if !has_authored_prompt && let Some(input) = exchange.input_message_id.as_deref() {
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms)
             SELECT ?1, ?2, ?3, 'exchange_generated_input', ?4 WHERE NOT EXISTS (
               SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND kind = 'exchange_generated_input'
             )",
            params![
                exchange.session_id,
                exchange.id,
                input,
                exchange.created_at_ms
            ],
        )?;
    }
    super::super::usage::retain_baseline(connection, exchange)?;
    Ok(())
}

fn retained_finish(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    exchange: &Exchange,
) -> Result<Option<lineage::TurnFinish>> {
    let Some(turn) = exchange.turn.last() else {
        return Ok(None);
    };
    let scope = &turn.provider().scope;
    let finish = lineage::turn_finish(connection, scope.turn_id.as_str())?
        .context("exchange settlement has no retained turn finish")?;
    ensure!(
        finish.session_id == owner.session_id
            && finish.exchange_id == owner.exchange_id
            && turn.completed_at_ms() == Some(finish.occurred_at_ms),
        "exchange settlement lost its durable turn predecessor"
    );
    Ok(Some(finish))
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

    use super::super::super::turn::{TurnFinish, TurnOwner};
    use super::*;

    #[test]
    fn foreground_failure_closes_requested_work_without_fabricating_a_start() -> Result<()> {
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
        let rejected_event = rejected_owner.finish(&transaction, 3, &rejected_finish)?;
        transaction.commit()?;
        seed_event_turn_request(&store, &uncertain.scope, 4)?;

        exchange.finalization_error = Some("provider state unavailable".into());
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
        assert_eq!(original.event_id, rejected_event);
        assert_eq!(original.details.as_ref(), Some(&rejected_finish));
        let finish = lineage::turn_finish(store.connection(), uncertain.scope.turn_id.as_str())?
            .context("uncertain turn was not settled")?;
        assert_eq!(
            finish
                .details
                .context("turn finish has no evidence")?
                .outcome,
            TurnOutcome::Interrupted
        );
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
        store.save_native_turn_start(&exchange, &start)?;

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
