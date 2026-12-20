use crate::error::{Result, ensure};
use rusqlite::{Connection, TransactionBehavior};

use crate::{
    exchange::{
        Exchange, ExchangeClock, ExchangeOpening, ExchangeOutcome, ExchangeState,
        HistoryDisposition, command::InputId,
    },
    storage::{PromptId, SettledObservedChild, SqliteStore},
};

use super::super::{
    admission::{self, ExchangeAdmission, row_id},
    question,
    turn::InterruptionCause,
};
use super::{ExchangeOwner, Opening, OpeningInput};

use forge_harness_storage::exchange::lifecycle::{self, write_finalization};
pub(in crate::storage::event_store) use forge_harness_storage::exchange::lifecycle::{
    retain_observed_elapsed, write_close_cause, write_close_intent,
};

impl SqliteStore {
    pub(crate) fn stage_diff_revisions(
        &mut self,
        pinned: crate::buffer::linked_diff::PinnedDiffRevisions,
    ) {
        self.deferred_diff_revisions
            .insert(pinned.exchange_id, (pinned.stream_id, pinned.revisions));
    }

    pub(in crate::storage) fn settlement_payload<'a>(
        &'a self,
        exchange_id: &str,
        observed_children: &'a [SettledObservedChild<'a>],
    ) -> super::super::SettlementPayload<'a> {
        super::super::SettlementPayload {
            observed_children,
            deferred_steers: self
                .deferred_steers
                .get(exchange_id)
                .map(Vec::as_slice)
                .unwrap_or(&[]),
            restarted_compaction_at: self.restarted_compactions.get(exchange_id).copied(),
            diff_revisions: self
                .deferred_diff_revisions
                .get(exchange_id)
                .map(|(stream, revisions)| (stream.as_str(), revisions)),
        }
    }

    pub(in crate::storage) fn clear_deferred_settlement(&mut self, exchange_id: &str) {
        self.deferred_steers.remove(exchange_id);
        self.restarted_compactions.remove(exchange_id);
        self.deferred_diff_revisions.remove(exchange_id);
    }

    /// Record an accepted Stop and the elapsed time observed by its live owner.
    pub(crate) fn save_resident_stop_cause(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        elapsed_ms: u64,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?;
        writer
            .commit_borrowed(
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
            .map_err(crate::HarnessError::from)
    }

    pub(in crate::storage) fn event_next_exchange_ordinal(&self, session_id: &str) -> Result<u64> {
        super::next_opening_ordinal(&self.connection, session_id).map_err(crate::HarnessError::from)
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
        let payload = self.settlement_payload(&exchange.id, &[]);
        writer
            .commit_borrowed(
                crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::super::settlement::write_settled_exchange_contents(
                        transaction,
                        &self.objects,
                        exchange,
                        &payload,
                    )
                    .map_err(forge_harness_storage::StorageError::from)?;
                    super::stop::interrupt_unsettled_execution(
                        transaction,
                        exchange,
                        now_ms,
                        None,
                    )?;
                    super::super::message::entity::retire_replaced_responses(
                        transaction,
                        row_id(&exchange.id)?,
                    )?;
                    let owner = ExchangeOwner {
                        session_id: &exchange.session_id,
                        exchange_id: &exchange.id,
                    };
                    lifecycle::clear_restart_intent(transaction, owner)?;
                    retain_observed_elapsed(transaction, owner, exchange.elapsed(now_ms))
                },
            )
            .map_err(crate::HarnessError::from)?;
        self.clear_deferred_settlement(&exchange.id);
        Ok(())
    }

    /// Commit a task-owned close, leaving transient wait state on the resident exchange.
    pub(in crate::storage) fn write_event_task_exchange(
        connection: &Connection,
        root: &std::path::Path,
        objects: &crate::storage::objects::ObjectStore,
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
            Self::write_event_exchange_close_with_settlement(
                connection, root, objects, exchange, payload,
            )?;
        }
        Self::write_event_check_setup(connection, exchange)
    }

    /// Persist the setup hint together with its opening or clarification decision.
    pub(in crate::storage) fn write_event_check_setup(
        connection: &Connection,
        exchange: &Exchange,
    ) -> Result<()> {
        lifecycle::write_event_check_setup(connection, exchange).map_err(crate::HarnessError::from)
    }

    /// Admit a root exchange whose ID the fixture has already assigned.
    #[cfg(test)]
    pub(crate) fn save_event_exchange_opening(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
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
        let inbox = input_id.as_ref().and_then(|_| {
            super::super::super::writer::HistoryWriter::started(&self.data_root)
                .and_then(|writer| writer.pending(&exchange.session_id))
        });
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
        let detached;
        let origin = match self.owner_origin.as_ref() {
            Some((owner, origin)) if owner == &exchange.session_id => origin,
            _ => {
                detached = admission::ExchangeOrigin::load(&transaction, &exchange.session_id)?;
                &detached
            }
        };
        let exchange_id = admission::allocate_exchange(
            &transaction,
            ExchangeAdmission {
                origin,
                session_id: &exchange.session_id,
                opened_at_ms: exchange.created_at_ms,
                opening: &opening,
                text,
                input_id: input_id.as_ref(),
                question_id: question_id.as_deref(),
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
        if let (Some(inbox), Some(input)) = (inbox, input_id.as_ref()) {
            inbox.remove_view(input.as_str());
        }
        if let Some((owner, origin)) = &mut self.owner_origin
            && owner == &exchange.session_id
        {
            origin.previous_workspace = None;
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
        writer
            .commit_borrowed(
                crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| write_finalization(transaction, exchange, now_ms),
            )
            .map_err(crate::HarnessError::from)
    }

    /// Record the collected foreground's failure together with its observed children.
    pub(crate) fn save_event_foreground_failure_with_children(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
        observed_children: &[SettledObservedChild<'_>],
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        let payload = self.settlement_payload(&exchange.id, observed_children);
        writer
            .commit_borrowed(
                crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::super::settlement::write_settled_exchange_contents(
                        transaction,
                        &self.objects,
                        exchange,
                        &payload,
                    )
                    .map_err(forge_harness_storage::StorageError::from)?;
                    super::super::tool::timeout::retain(transaction, exchange)?;
                    super::stop::settle_failed_execution(transaction, exchange, now_ms)?;
                    if let Some(inbox) = writer.pending(&exchange.session_id) {
                        for id in inbox.pending_steer_ids(&exchange.id) {
                            transaction.remove_pending(&exchange.session_id, &id)?;
                        }
                    }
                    match exchange.state() {
                        ExchangeState::Finalizing => {
                            write_finalization(transaction, exchange, now_ms)
                        }
                        ExchangeState::Failed | ExchangeState::Cancelled => {
                            Self::write_event_exchange_close_tail(
                                transaction,
                                &self.data_root,
                                exchange,
                            )
                            .map_err(forge_harness_storage::StorageError::from)
                        }
                        _ => forge_harness_storage::bail!(
                            "foreground failure must be finalizing or settled"
                        ),
                    }
                },
            )
            .map_err(crate::HarnessError::from)?;
        self.clear_deferred_settlement(&exchange.id);
        Ok(())
    }

    /// Complete a finalization that has no workspace checkpoint to publish.
    pub(crate) fn save_event_exchange_close(&mut self, exchange: &Exchange) -> Result<()> {
        self.save_event_exchange_close_with_children(exchange, &[])
    }

    /// Complete a finalization together with all in-memory turns, items, and observed children.
    pub(crate) fn save_event_exchange_close_with_children(
        &mut self,
        exchange: &Exchange,
        observed_children: &[SettledObservedChild<'_>],
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        let payload = self.settlement_payload(&exchange.id, observed_children);
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                Self::write_event_exchange_close_with_settlement(
                    transaction,
                    &self.data_root,
                    &self.objects,
                    exchange,
                    &payload,
                )
                .map_err(forge_harness_storage::StorageError::from)
            },
        )?;
        self.clear_deferred_settlement(&exchange.id);
        self.publish_checkpoint_exchange(exchange)
    }

    /// Close an exchange inside the same transaction that records its contents and closing checkpoint.
    pub(in crate::storage) fn write_event_exchange_close_with_settlement(
        connection: &Connection,
        root: &std::path::Path,
        objects: &crate::storage::objects::ObjectStore,
        exchange: &Exchange,
        payload: &super::super::SettlementPayload<'_>,
    ) -> Result<()> {
        super::super::settlement::write_settled_exchange_contents(
            connection, objects, exchange, payload,
        )?;
        Self::write_event_exchange_close_tail(connection, root, exchange)
    }

    /// Close an exchange after its root and child entity rows are already written in `connection`.
    pub(in crate::storage) fn write_event_exchange_close_tail(
        connection: &Connection,
        root: &std::path::Path,
        exchange: &Exchange,
    ) -> Result<()> {
        if exchange.checkpoint_after.is_some()
            && ExchangeOutcome::try_from(exchange.state())? == ExchangeOutcome::Complete
            && let Some(completed_at_ms) = exchange.completed_at_ms()
        {
            write_close_intent(
                connection,
                ExchangeOwner {
                    session_id: &exchange.session_id,
                    exchange_id: &exchange.id,
                },
                &crate::storage::ExchangeCloseIntent {
                    outcome: ExchangeOutcome::Complete,
                    occurred_at_ms: completed_at_ms,
                },
            )?;
        }
        lifecycle::close_resident(connection, exchange)?;
        super::super::usage::commit_resident_usage(connection, exchange)?;
        super::super::exchange_summary::write_resident(connection, root, exchange)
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
            origin: &admission::ExchangeOrigin::load(connection, &exchange.session_id)?,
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
    SqliteStore::write_event_check_setup(connection, exchange)?;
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
            ExchangeOpening::NativeAgent => {
                crate::error::bail!("native child cannot open an exchange")
            }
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
