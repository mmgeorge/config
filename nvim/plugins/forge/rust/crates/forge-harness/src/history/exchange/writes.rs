use crate::error::{Result, ensure};
use forge_exchange::{input::InputId, question::QuestionId, turn::TurnState};
use rusqlite::{Connection, TransactionBehavior};

use crate::{
    history::{PromptId, SettledChild, HistoryStore},
    session::{
        Exchange, ExchangeOpening, ExchangeOutcome, ExchangeState,
        HistoryDisposition,
    },
};

use super::super::{
    question,
    question_cache,
    turn::InterruptionCause,
};
use super::{ExchangeKey, Opening, OpeningInput};

use forge_history::{
    exchange::{
        lifecycle::{self, write_finalization},
        start::{ExchangeOrigin, NewExchange, allocate_exchange},
        stop::settle_unfinished_foreground,
    },
    identity::row_id,
    message,
};
pub(in crate::history) use forge_history::exchange::lifecycle::{
    save_elapsed_time, write_close_cause, write_close_intent,
};

impl HistoryStore {
    pub(crate) fn stage_diff_revisions(
        &mut self,
        pinned: forge_exchange::change::PinnedDiffRevisions,
    ) {
        self.pending_settlements
            .entry(pinned.exchange_id)
            .or_default()
            .pinned_diff = Some((pinned.stream_id, pinned.revisions));
    }

    /// Record an accepted Stop and the elapsed time observed by its live owner.
    pub(crate) fn save_stop_cause(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        elapsed_ms: u64,
    ) -> Result<()> {
        let writer = self.writer()?;
        writer
            .commit_borrowed(
                crate::history::writer::WriteScope::Session(session_id.to_owned()),
                |transaction| {
                    let exchange_key = ExchangeKey {
                        session_id,
                        exchange_id,
                    };
                    write_close_cause(transaction, exchange_key, InterruptionCause::Stopped)?;
                    save_elapsed_time(transaction, exchange_key, elapsed_ms)
                },
            )
            .map_err(crate::HarnessError::from)
    }

    /// Load the latest interaction ordinal for one session.
    pub fn next_exchange_ordinal(&self, session_id: &str) -> Result<u64> {
        super::next_opening_ordinal(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Keep a collected exchange open and retain the interruption before resuming it.
    pub(crate) fn save_restart_pause(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Running
                && exchange.disposition() == HistoryDisposition::Current
                && exchange.execution_started_at_ms().is_none(),
            "restart pause lost its previous exchange"
        );
        let writer = self.writer()?;
        let payload = crate::history::PendingSettlement::payload(
            self.pending_settlements.get(&exchange.id),
            &[],
        );
        writer
            .commit_borrowed(
                crate::history::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::super::settlement::write_settled_exchange_contents(
                        transaction,
                        &self.objects,
                        exchange,
                        &payload,
                    )
                    .map_err(forge_history::StorageError::from)?;
                    settle_unfinished_foreground(transaction, &exchange.id, now_ms)?;
                    message::retire_replaced_responses(
                        transaction,
                        row_id(&exchange.id)?,
                    )?;
                    let exchange_key = ExchangeKey {
                        session_id: &exchange.session_id,
                        exchange_id: &exchange.id,
                    };
                    lifecycle::clear_restart_intent(transaction, exchange_key)?;
                    save_elapsed_time(transaction, exchange_key, exchange.elapsed(now_ms))
                },
            )
            .map_err(crate::HarnessError::from)?;
        self.pending_settlements.remove(&exchange.id);
        Ok(())
    }

    /// Commit a task-owned close, leaving transient wait state on the exchange.
    pub(in crate::history) fn write_task_exchange(
        connection: &Connection,
        session_caches: &crate::history::session_cache::SessionCacheRegistry,
        objects: &crate::history::objects::ObjectStore,
        session: &str,
        exchange: &Exchange,
        payload: &super::super::SettlementPayload<'_>,
        _now: i64,
    ) -> Result<()> {
        ensure!(
            exchange.session_id == session
                && exchange.agent_id == forge_thread_identity::primary_agent_id(session)
                && exchange.disposition() == HistoryDisposition::Current,
            "task exchange belongs to another owner or was retired"
        );
        if exchange.is_finished() {
            Self::write_exchange(
                connection, session_caches, objects, exchange, payload,
            )?;
        }
        Self::write_event_check_setup(connection, exchange)
    }

    /// Persist the setup hint together with its opening or clarification decision.
    pub(in crate::history) fn write_event_check_setup(
        connection: &Connection,
        exchange: &Exchange,
    ) -> Result<()> {
        lifecycle::write_event_check_setup(connection, exchange).map_err(crate::HarnessError::from)
    }

    /// Admit a root exchange whose ID the fixture has already assigned.
    #[cfg(test)]
    pub(crate) fn save_exchange_opening(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
            "exchange must belong to its session's own runtime"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        insert_exchange(&transaction, exchange)?;
        transaction.commit()?;
        self.publish_exchange_membership(exchange)
    }

    /// Allocate and commit a staged exchange with the saved prompt and authorizing revision.
    pub(crate) fn save_allocated_exchange_opening(
        &mut self,
        exchange: &mut Exchange,
        prompt_id: Option<PromptId>,
        review_decision: Option<&str>,
    ) -> Result<()> {
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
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
        let pending_inputs = input_id.as_ref().and_then(|_| {
            super::super::writer::HistoryWriter::started(&self.data_root)
                .and_then(|writer| writer.pending(&exchange.session_id))
        });
        let opening = opening_facts(exchange, prompt_id)?;
        let answers = opening_answers(&opening)?
            .into_iter()
            .map(|(id, message)| {
                let source = question_cache::answer_opening_source(
                    &self.session_caches,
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
        let detached;
        let origin = match self.exchange_origin.as_ref() {
            Some((session_id, origin)) if session_id == &exchange.session_id => origin,
            _ => {
                detached = ExchangeOrigin::load(&transaction, &exchange.session_id)?;
                &detached
            }
        };
        let exchange_id = allocate_exchange(
            &transaction,
            NewExchange {
                origin,
                session_id: &exchange.session_id,
                opened_at_ms: exchange.created_at_ms,
                opening: &opening,
                text,
                input_id: input_id.as_ref(),
                question_id: question_id.as_deref(),
            },
        )?;
        let ordinal = u64::try_from(row_id(exchange_id.as_str())?)?;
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
                    row_id(exchange_id.as_str())?,
                )?;
            }
            if let Some(decision) = review_decision {
                Self::anchor_plan_revision(&transaction, exchange, decision)?;
            }
            transaction.commit()?;
            Ok(())
        })();
        if let Err(error) = write {
            exchange.id = previous_id;
            exchange.ordinal = previous_ordinal;
            return Err(error);
        }
        if let (Some(pending_inputs), Some(input)) = (pending_inputs, input_id.as_ref()) {
            pending_inputs.remove_view(input.as_str());
        }
        if let Some((session_id, origin)) = &mut self.exchange_origin
            && session_id == &exchange.session_id
        {
            origin.previous_workspace = None;
        }
        self.publish_exchange_membership(exchange)
    }

    /// Freeze the owned execution boundary before capturing its closing workspace state.
    pub(crate) fn begin_exchange_close(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.writer()?;
        writer
            .commit_borrowed(
                crate::history::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| write_finalization(transaction, exchange, now_ms),
            )
            .map_err(crate::HarnessError::from)
    }

    /// Save a failed foreground exchange and its child agents.
    pub(crate) fn save_foreground_failure(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
        children: &[SettledChild],
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.writer()?;
        let payload = crate::history::PendingSettlement::payload(
            self.pending_settlements.get(&exchange.id),
            children,
        );
        writer
            .commit_borrowed(
                crate::history::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::super::settlement::write_settled_exchange_contents(
                        transaction,
                        &self.objects,
                        exchange,
                        &payload,
                    )
                    .map_err(forge_history::StorageError::from)?;
                    if let Some(turn) = exchange
                        .turn
                        .last()
                        .filter(|turn| turn.completed().is_none())
                    {
                        forge_history::ensure!(
                            matches!(turn.state(), TurnState::Finished { .. }),
                            "foreground failure still owns a running turn"
                        );
                        forge_history::ensure!(
                            turn.completed_at_ms().is_some(),
                            "settled turn has no completion time"
                        );
                    }
                    settle_unfinished_foreground(transaction, &exchange.id, now_ms)?;
                    if let Some(pending_inputs) = writer.pending(&exchange.session_id) {
                        for id in pending_inputs.steering_ids(&exchange.id) {
                            transaction.remove_pending(&exchange.session_id, &id)?;
                        }
                    }
                    match exchange.state() {
                        ExchangeState::Finalizing => {
                            write_finalization(transaction, exchange, now_ms)
                        }
                        ExchangeState::Failed | ExchangeState::Cancelled => {
                            Self::finish_exchange(
                                transaction,
                                &self.session_caches,
                                exchange,
                            )
                            .map_err(forge_history::StorageError::from)
                        }
                        _ => {
                            forge_history::bail!("foreground failure must be finalizing or settled")
                        }
                    }
                },
            )
            .map_err(crate::HarnessError::from)?;
        self.pending_settlements.remove(&exchange.id);
        Ok(())
    }

    /// Close the exchange and commit its turns, items and child agents.
    pub(crate) fn save_exchange_close(
        &mut self,
        exchange: &Exchange,
        children: &[SettledChild],
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.writer()?;
        let payload = crate::history::PendingSettlement::payload(
            self.pending_settlements.get(&exchange.id),
            children,
        );
        writer.commit_borrowed(
            crate::history::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                Self::write_exchange(
                    transaction,
                    &self.session_caches,
                    &self.objects,
                    exchange,
                    &payload,
                )
                .map_err(forge_history::StorageError::from)
            },
        )?;
        self.pending_settlements.remove(&exchange.id);
        self.publish_exchange_membership(exchange)
    }

    /// Close an exchange inside the same transaction that records its contents and closing checkpoint.
    pub(in crate::history) fn write_exchange(
        connection: &Connection,
        session_caches: &crate::history::session_cache::SessionCacheRegistry,
        objects: &crate::history::objects::ObjectStore,
        exchange: &Exchange,
        payload: &super::super::SettlementPayload<'_>,
    ) -> Result<()> {
        super::super::settlement::write_settled_exchange_contents(
            connection, objects, exchange, payload,
        )?;
        Self::finish_exchange(connection, session_caches, exchange)
    }

    /// Close an exchange after its root and child entity rows are already written in `connection`.
    pub(in crate::history) fn finish_exchange(
        connection: &Connection,
        session_caches: &crate::history::session_cache::SessionCacheRegistry,
        exchange: &Exchange,
    ) -> Result<()> {
        let outcome = ExchangeOutcome::try_from(exchange.state())?;
        if exchange.checkpoint_after.is_some()
            && outcome == ExchangeOutcome::Complete
            && let Some(completed_at_ms) = exchange.completed_at_ms()
        {
            write_close_intent(
                connection,
                ExchangeKey {
                    session_id: &exchange.session_id,
                    exchange_id: &exchange.id,
                },
                &crate::history::ExchangeCloseIntent {
                    outcome: ExchangeOutcome::Complete,
                    occurred_at_ms: completed_at_ms,
                },
            )?;
        }
        lifecycle::close_exchange(connection, exchange)?;
        super::super::usage::commit_turn_usage(connection, exchange)?;
        forge_history::context_growth::write_turn_context(connection, exchange)?;
        if outcome == ExchangeOutcome::Interrupted {
            return Ok(());
        }
        let workflow = question_cache::workflow_summary_counts(
            session_caches, &exchange.session_id, &exchange.id,
        )?;
        let edits = exchange
            .checkpoint_diff_text
            .as_deref()
            .map(super::super::checkpoint::summarize_patch);
        forge_history::exchange_summary::write_closed(connection, exchange, outcome, workflow, edits)
            .map_err(crate::HarnessError::from)
    }
}

#[cfg(test)]
fn insert_exchange(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let opening = opening_facts(exchange, None)?;
    let input_id = exchange
        .input_message_id
        .as_deref()
        .map(InputId::new)
        .transpose()?;
    let allocated = allocate_exchange(
        connection,
        NewExchange {
            origin: &ExchangeOrigin::load(connection, &exchange.session_id)?,
            session_id: &exchange.session_id,
            opened_at_ms: exchange.created_at_ms,
            opening: &opening,
            text: Some(&exchange.prompt),
            input_id: input_id.as_ref(),
            question_id: None,
        },
    )?;
    ensure!(
        allocated.as_str() == exchange.id,
        "allocated exchange {allocated} did not match expected {}",
        exchange.id
    );
    HistoryStore::write_event_check_setup(connection, exchange)?;
    super::super::usage::retain_baseline(connection, exchange).map_err(crate::HarnessError::from)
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
                content: crate::session::input::UserInputContent::UserText { .. },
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
            ExchangeOpening::NativeAgent => {
                crate::error::bail!("native child cannot open an exchange")
            }
        },
    })
}

fn opening_answers(opening: &Opening) -> Result<Vec<(QuestionId, &str)>> {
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
            let question = QuestionId::try_from(response.reply.question_id.clone())?;
            Ok((question, response.reply.message_id.as_str()))
        })
        .collect()
}
