use std::{collections::HashSet, path::Path, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{DeliveryAttemptId, InvocationScope, SubmissionId};
use rusqlite::{Connection, params};

use crate::attachment::{Attachment, AttachmentSelection, PromptDraft};
use crate::broker::{Clock, SystemClock};
use crate::exchange::command::{CommandFailure, InputId};
use crate::input::{InputDelivery, InputMessage, InputPurpose, InputRoute, InputSnapshot};
use crate::provider::{
    SessionId, ThreadOwner,
    session_execution::AcceptedInputDelivery,
    submission::{Submission, SubmissionRecord, SubmissionState, SubmissionStore},
};
use crate::storage::{
    SqliteStore, database::EVENT_HISTORY_ACTIVE, objects::ObjectStore, writer::HistoryWriter,
};

use super::{
    PromptKey, State, Transition,
    queue::{AdmissionResult, PromptQueue},
};
use crate::storage::event_store::{
    artifact,
    steering::{self, AcceptedPrompt, ConfirmedSteering},
    turn::TurnOwner,
};

impl SqliteStore {
    /// Select canonical prompt persistence only after the event history schema has opened.
    pub(crate) fn uses_event_prompts(connection: &Connection) -> Result<bool> {
        let version: u32 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
        Ok(version == super::super::schema::HISTORY_SCHEMA.version)
    }

    /// Check durable acceptance using the original prompt, exchange and native receipt.
    pub(crate) fn has_event_prompt_acceptance(
        connection: &Connection,
        session: &str,
        exchange: &str,
        prompt_id: &str,
        receipt: &SubmissionId,
    ) -> Result<bool> {
        steering::accepted(connection, session, exchange, prompt_id, receipt)
    }

    /// Load a retained prompt's receipt and model-consumption state for this exact invocation.
    pub(crate) fn event_prompt_consumption(
        connection: &Connection,
        scope: &InvocationScope,
        prompt_id: &InputId,
        receipt: &SubmissionId,
    ) -> Result<Option<crate::exchange::InputConsumption>> {
        let owner = ThreadOwner::from_thread_id(&scope.thread_id)?;
        steering::consumption(
            connection,
            owner.session_id().as_str(),
            scope,
            prompt_id,
            receipt,
        )
    }

    /// Load the exact provider receipt that owns a canonical input observation.
    pub(crate) fn event_prompt_receipt(
        root: &Path,
        receipt: &SubmissionId,
    ) -> Result<SubmissionRecord> {
        let trace = Arc::new(crate::trace::TraceStore::open(root)?);
        SubmissionStore::open(root, trace)?
            .submission(receipt.as_str())?
            .record()
    }

    /// Bind a queued steer to its authenticated turn before the adapter dispatches.
    ///
    /// A failed claim leaves the prior delivery state intact and prevents the adapter call.
    pub(crate) async fn persist_provider_steering_claim(
        root: &Path,
        scope: InvocationScope,
        submission: Arc<Submission>,
        attempt_id: DeliveryAttemptId,
    ) -> Result<()> {
        if !EVENT_HISTORY_ACTIVE {
            return Ok(());
        }
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            HistoryWriter::for_root(&root)?.commit(move |transaction| {
                let record = submission.record()?;
                let Some(id) = record
                    .input_message_id
                    .as_deref()
                    .filter(|_| record.is_user_input())
                else {
                    return Ok(());
                };
                let id = InputId::new(id)?;
                let owner = ThreadOwner::from_thread_id(&scope.thread_id)?;
                let session_id = owner.session_id();
                ensure!(
                    record.request.owner()? == owner,
                    "steering receipt crosses sessions"
                );
                let key = PromptKey {
                    session_id,
                    id: &id,
                };
                ensure!(
                    record.attempt_id == attempt_id
                        && matches!(record.delivery, SubmissionState::Prepared)
                        && record.steering_target()
                            == Some((&scope, AcceptedInputDelivery::Steering)),
                    "steering receipt has no prepared target for this turn"
                );
                let active: bool = transaction.query_row(
                    "SELECT EXISTS(
                         SELECT 1 FROM session_event
                         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                           AND kind = 'turn_requested'
                     ) AND NOT EXISTS(
                         SELECT 1 FROM session_event WHERE turn_id = ?3 AND kind = 'turn_finished'
                     )",
                    (
                        session_id.as_str(),
                        scope.exchange_id.as_str(),
                        scope.turn_id.as_str(),
                    ),
                    |row| row.get(0),
                )?;
                ensure!(active, "steering turn is no longer active");
                if key.get(transaction)?.is_none() {
                    ensure!(
                        Self::bind_event_generated_dispatch(
                            transaction,
                            &scope,
                            &record,
                            id.as_str()
                        )?,
                        "steering dispatch has no saved input"
                    );
                    return Ok(());
                }
                key.transition(
                    transaction,
                    Transition::Send {
                        exchange_id: &scope.exchange_id,
                        delivery: super::Delivery {
                            route: InputRoute::Steering,
                            receipt: Some(submission.receipt_id().clone()),
                        },
                    },
                )
            })
        })
        .await?
    }

    /// Retain acceptance under the normalized invocation that owns the provider receipt.
    ///
    /// A completed native item can prove consumption before the acknowledgement arrives.
    /// A late observation retains its own event without consuming a newer queue attempt.
    pub(crate) fn retain_event_prompt_acceptance(
        connection: &Connection,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        prompt_id: &InputId,
        consumption_observed: bool,
        now_ms: i64,
    ) -> Result<()> {
        Self::retain_event_prompt_acceptance_at(
            connection,
            scope,
            record,
            prompt_id,
            consumption_observed,
            None,
            now_ms,
        )
    }

    pub(in crate::storage) fn retain_event_prompt_acceptance_at(
        connection: &Connection,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        prompt_id: &InputId,
        consumption_observed: bool,
        dispatch: Option<steering::DispatchSource>,
        now_ms: i64,
    ) -> Result<()> {
        let owner = ThreadOwner::from_thread_id(&scope.thread_id)?;
        let session_id = owner.session_id();
        ensure!(
            record.request.owner()? == owner
                && record.input_message_id.as_deref() == Some(prompt_id.as_str())
                && record.is_user_input(),
            "prompt receipt belongs to another input or invocation owner",
        );
        ensure!(
            matches!(record.delivery, SubmissionState::Accepted { .. })
                || consumption_observed
                    && matches!(record.delivery, SubmissionState::Sending { .. }),
            "prompt receipt has no provider acceptance",
        );
        let key = PromptKey {
            session_id,
            id: prompt_id,
        };
        let prompt = key
            .get(connection)?
            .context("acceptance has no submitted prompt")?;
        let receipt = SubmissionId::try_from(record.id.as_str())?;
        let actual_delivery = if let Some((invocation, delivery)) = record.steering_target() {
            ensure!(
                invocation == scope,
                "prompt receipt belongs to another invocation"
            );
            delivery
        } else {
            let opening_turn: bool = connection.query_row(
                "SELECT EXISTS (
                    SELECT 1 FROM session_event AS opening
                    WHERE opening.session_id = ?1 AND opening.exchange_id = ?2
                    AND opening.kind = 'exchange_opened' AND json_extract(opening.details, '$.prompt_id') = ?3
                    AND ?4 = (SELECT requested.turn_id FROM session_event AS requested
                        WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
                        AND requested.kind = 'turn_requested' ORDER BY requested.event_id LIMIT 1)
                )",
                (session_id.as_str(), scope.exchange_id.as_str(), prompt_id.as_str(), scope.turn_id.as_str()),
                |row| row.get(0),
            )?;
            let bound_receipt: bool = connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                 AND kind = 'prompt_dispatch_bound' AND item_id = ?4
                 AND json_extract(details, '$.prompt_id') = ?5)",
                (
                    session_id.as_str(),
                    scope.exchange_id.as_str(),
                    scope.turn_id.as_str(),
                    receipt.as_str(),
                    prompt_id.as_str(),
                ),
                |row| row.get(0),
            )?;
            ensure!(
                opening_turn
                    && (bound_receipt
                        || prompt.exchange_id.as_ref() == Some(&scope.exchange_id)
                            && prompt
                                .delivery()
                                .and_then(|delivery| delivery.receipt.as_ref())
                                == Some(&receipt)),
                "opening prompt receipt has no bound initial invocation",
            );
            AcceptedInputDelivery::TurnPrompt
        };
        let turn = TurnOwner {
            session_id: session_id.as_str(),
            exchange_id: scope.exchange_id.as_str(),
            turn_id: scope.turn_id.as_str(),
        };
        let text = record.request.input.text();
        AcceptedPrompt {
            turn,
            prompt_id,
            receipt: &receipt,
            delivery: actual_delivery,
            authored_stream: &prompt.body_stream_id,
        }
        .retain(connection, now_ms, &text)?;

        let visible_follow_up = match actual_delivery {
            AcceptedInputDelivery::Steering => consumption_observed,
            AcceptedInputDelivery::TurnPrompt if dispatch.is_some() => {
                let opening_prompt: bool = connection.query_row(
                    "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                     AND kind = 'exchange_opened' AND json_extract(details, '$.prompt_id') = ?3)",
                    (session_id.as_str(), scope.exchange_id.as_str(), prompt_id.as_str()),
                    |row| row.get(0),
                )?;
                !opening_prompt
            }
            AcceptedInputDelivery::TurnPrompt => false,
        };
        if visible_follow_up
            && steering::restart(
                connection,
                super::super::exchange::ExchangeOwner {
                    session_id: session_id.as_str(),
                    exchange_id: scope.exchange_id.as_str(),
                },
                receipt.as_str(),
                i64::MAX,
            )?
            .is_none()
        {
            ConfirmedSteering {
                turn,
                prompt_id,
                receipt: &receipt,
                dispatch,
            }
            .retain(connection, now_ms, &text)?;
        } else if actual_delivery == AcceptedInputDelivery::Steering
            && turn.retained_finish(connection)?.is_some()
        {
            steering::retain_unconfirmed(connection, turn, now_ms)?;
        }
        if prompt.state == State::Sending
            && (actual_delivery != AcceptedInputDelivery::TurnPrompt
                || !record.has_steering_target()
                || dispatch.is_some())
            && prompt.exchange_id.as_ref() == Some(&scope.exchange_id)
            && let Some(delivery) = prompt.delivery()
            && delivery.receipt.as_ref() == Some(&receipt)
        {
            key.transition(
                connection,
                Transition::Accept {
                    exchange_id: &scope.exchange_id,
                    route: delivery.route,
                    receipt,
                },
            )?;
        }
        Ok(())
    }

    /// Settle provider acceptance during queue publication or recovery, without claiming a read.
    pub(crate) fn settle_event_prompt_receipt(
        connection: &Connection,
        recovery_root: Option<&Path>,
        exchange_id: &forge_provider_api::ExchangeId,
        record: &SubmissionRecord,
        id: &InputId,
        now_ms: i64,
    ) -> Result<()> {
        let scope = if let Some((scope, _)) = record.steering_target() {
            scope.clone()
        } else {
            let turn_id: String = connection.query_row(
                "SELECT turn_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND kind = 'turn_requested' ORDER BY event_id LIMIT 1",
                (&record.request.harness_session_id, exchange_id.as_str()),
                |row| row.get(0),
            )?;
            InvocationScope {
                thread_id: record.request.owner()?.into(),
                exchange_id: exchange_id.clone(),
                turn_id: forge_provider_api::TurnId::new(turn_id)?,
            }
        };
        ensure!(
            scope.exchange_id == *exchange_id,
            "accepted receipt changed exchanges"
        );
        if let Some(root) = recovery_root {
            Self::restore_event_prompt_acceptance(connection, root, &scope, record, id, now_ms)
        } else {
            Self::retain_event_prompt_acceptance(connection, &scope, record, id, false, now_ms)
        }
    }

    /// Recover the source edit when a journalled dispatch reached the provider before the owner committed it.
    pub(crate) fn restore_event_prompt_acceptance(
        connection: &Connection,
        root: &Path,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        id: &InputId,
        now_ms: i64,
    ) -> Result<()> {
        let mut dispatch = None;
        if record.steering_target() == Some((scope, AcceptedInputDelivery::TurnPrompt)) {
            let owner = ThreadOwner::from_thread_id(&scope.thread_id)?;
            ensure!(
                record.request.owner()? == owner
                    && record.input_message_id.as_deref() == Some(id.as_str())
                    && record.is_user_input(),
                "recovered dispatch belongs to another prompt or owner"
            );
            let retained: bool = connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_event WHERE item_id = ?1
                  AND session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4 AND kind = 'steering_confirmed')",
                params![record.id, owner.session_id().as_str(), scope.exchange_id.as_str(), scope.turn_id.as_str()],
                |row| row.get(0),
            )?;
            if !retained {
                let requested: bool = connection.query_row(
                    "SELECT EXISTS(SELECT 1 FROM session_event WHERE turn_id = ?1 AND session_id = ?2
                     AND exchange_id = ?3 AND kind = 'turn_requested')",
                    params![scope.turn_id.as_str(), owner.session_id().as_str(), scope.exchange_id.as_str()],
                    |row| row.get(0),
                )?;
                ensure!(requested, "recovered dispatch has no original invocation");
                let exchange = super::super::exchange::hydrate::load_through(
                    connection,
                    scope.exchange_id.as_str(),
                    Some(root),
                    true,
                    i64::MAX,
                )?
                .context("recovered dispatch lost its exchange")?;
                ensure!(
                    exchange.session_id == owner.session_id().as_str(),
                    "recovered dispatch crossed owners"
                );
                let prepared = exchange.prepare_recovered_dispatch(
                    scope,
                    id.as_str().to_owned(),
                    SubmissionId::try_from(record.id.as_str())?,
                    record.request.input.text(),
                    now_ms,
                )?;
                if let Some(edit) = exchange.accepted_input_source_edit(&prepared) {
                    dispatch = Some(steering::dispatch_source(
                        connection,
                        &exchange,
                        scope,
                        edit,
                        prepared.prompt(&exchange).follow_up_at_ms,
                    )?);
                }
            }
        }
        Self::retain_event_prompt_acceptance_at(
            connection, scope, record, id, false, dispatch, now_ms,
        )
    }

    /// Recover this owner's queue without loading legacy snapshot or operation tables.
    pub(crate) fn load_event_prompt_queue(
        connection: &Connection,
        root: &Path,
        session: &str,
        owner_revision: u64,
        submissions: &Arc<SubmissionStore>,
    ) -> Result<InputSnapshot> {
        let session_id = SessionId::from(session);
        let queue = PromptQueue {
            connection,
            session_id: &session_id,
        };
        queue.restore(
            submissions,
            owner_revision,
            |artifact_id, selection_id, name| {
                editor_attachment(
                    connection,
                    &event_objects(root)?,
                    artifact_id,
                    selection_id,
                    name,
                )
            },
            |accepted| {
                Self::settle_event_prompt_receipt(
                    connection,
                    Some(root),
                    accepted.exchange_id,
                    accepted.receipt,
                    accepted.input_id,
                    SystemClock.now_ms(),
                )
            },
        )
    }

    /// Recover the exact delivery draft of a steer already transferred to an exchange.
    pub(crate) fn load_event_steer_draft(
        connection: &Connection,
        root: &Path,
        session: &str,
        id: &str,
    ) -> Result<InputMessage> {
        let prompt = super::by_id(connection, &InputId::new(id)?)?
            .context("replacement steer has no retained prompt")?;
        ensure!(
            prompt.session_id.as_str() == session,
            "replacement steer crosses sessions"
        );
        let objects = event_objects(root)?;
        let draft = super::queue::composer_draft(
            prompt.delivery_draft(connection)?,
            |artifact, selection, name| {
                editor_attachment(connection, &objects, artifact, selection, name)
            },
        )?;
        Ok(InputMessage::queued(crate::input::InputDraft {
            id: id.to_owned(),
            text: draft.text,
            purpose: InputPurpose::User,
            intent: crate::input::InputIntent::Auto,
            attachments: draft
                .attachments
                .into_iter()
                .map(serde_json::to_value)
                .collect::<serde_json::Result<_>>()?,
            config: None,
        }))
    }

    /// Save a recoverable prompt before its live owner applies the ordered command.
    pub(crate) fn stage_event_prompt(
        connection: &Connection,
        root: &Path,
        session: &str,
        message: &InputMessage,
    ) -> Result<bool> {
        if Self::event_prompt_is_replay(connection, root, session, message)? {
            return Ok(false);
        }
        let ordinal: i64 = connection.query_row(
            "SELECT COALESCE(MAX(ordinal), -1) FROM prompt WHERE session_id = ?1
             AND state IN ('queued', 'sending', 'failed')",
            [session],
            |row| row.get(0),
        )?;
        let ordinal = u64::try_from(
            ordinal
                .checked_add(1)
                .context("prompt queue ordinal exhausted")?,
        )?;
        let session_id = SessionId::from(session);
        let queue = PromptQueue {
            connection,
            session_id: &session_id,
        };
        Ok(
            queue.admit(message, message.authored_draft(), ordinal, |file| {
                register_attachment(connection, root, file)
            })? == AdmissionResult::Inserted,
        )
    }

    /// Persist the current authored entries and delivery changes inside the owner's transaction.
    ///
    /// Generated inputs belong to their delivery writer. The exchange writer binds a prepared
    /// user claim to its exchange before the adapter can send it.
    pub(crate) fn save_event_prompt_queue(
        connection: &Connection,
        root: &Path,
        session: &str,
        snapshot: &InputSnapshot,
        edited_ids: &HashSet<&str>,
        authored: Option<(&str, &PromptDraft)>,
        removed: &HashSet<&str>,
    ) -> Result<()> {
        let session_id = SessionId::from(session);
        let queue = PromptQueue {
            connection,
            session_id: &session_id,
        };
        let prompts: Vec<_> = snapshot
            .messages
            .iter()
            .filter(|message| matches!(message.purpose, InputPurpose::User))
            .collect();
        let retained: HashSet<_> = prompts.iter().map(|message| message.id.as_str()).collect();
        for (ordinal, message) in prompts.into_iter().enumerate() {
            let id = InputId::new(&message.id)?;
            let key = PromptKey {
                session_id: &session_id,
                id: &id,
            };
            let Some(saved) = key.get(connection)? else {
                let draft = authored
                    .filter(|(input, _)| *input == message.id.as_str())
                    .map(|(_, draft)| draft);
                ensure!(
                    queue.admit(message, draft, u64::try_from(ordinal)?, |file| {
                        register_attachment(connection, root, file)
                    })? == AdmissionResult::Inserted,
                    "prompt was concurrently admitted",
                );
                continue;
            };
            if saved.state == State::Accepted && message.delivery() == InputDelivery::Accepted {
                continue;
            }
            ensure!(
                !matches!(saved.state, State::Removed | State::RecallOnly),
                "settled prompt cannot reenter the queue"
            );
            if edited_ids.contains(message.id.as_str()) {
                queue.edit(message, |file| register_attachment(connection, root, file))?;
            } else if message.delivery() == InputDelivery::Delivering && saved.exchange_id.is_none()
            {
                // Receipt preparation precedes the exchange opening and turn request.
                if let Some(receipt) = message.submission_id() {
                    let receipt = SubmissionId::try_from(receipt)?;
                    let record = Self::event_prompt_receipt(root, &receipt)?;
                    ensure!(
                        record.request.harness_session_id == session
                            && record.input_message_id.as_deref() == Some(id.as_str())
                            && record.is_user_input(),
                        "prepared submission belongs to another prompt"
                    );
                    ensure!(
                        matches!(
                            record.delivery,
                            SubmissionState::Prepared | SubmissionState::Cancelled
                        ),
                        "dispatched prompt requires an exchange"
                    );
                }
            } else {
                if message.delivery() == InputDelivery::Accepted {
                    let receipt = SubmissionId::try_from(
                        message
                            .submission_id()
                            .context("accepted prompt has no receipt")?,
                    )?;
                    let exchange_id = saved
                        .exchange_id
                        .as_ref()
                        .context("accepted prompt has no exchange")?;
                    let record = Self::event_prompt_receipt(root, &receipt)?;
                    if record
                        .steering_target()
                        .is_some_and(|(_, delivery)| delivery == AcceptedInputDelivery::TurnPrompt)
                        || !steering::accepted(
                            connection,
                            session,
                            exchange_id.as_str(),
                            id.as_str(),
                            &receipt,
                        )?
                    {
                        Self::settle_event_prompt_receipt(
                            connection,
                            None,
                            exchange_id,
                            &record,
                            &id,
                            SystemClock.now_ms(),
                        )?;
                        continue;
                    }
                }
                queue.record_delivery(message, saved.exchange_id.as_ref())?;
                if matches!(
                    message.delivery(),
                    InputDelivery::Delivering | InputDelivery::Unknown
                ) && message.route() == Some(crate::input::InputRoute::Turn)
                    && let Some(receipt) = message.submission_id()
                    && let Some(exchange) = saved.exchange_id.as_ref()
                {
                    bind_opening_receipt(connection, session, exchange.as_str(), &id, receipt)?;
                }
            }
            if message.delivery() != InputDelivery::Accepted {
                key.set_queue_order(connection, u64::try_from(ordinal)?, Some(&message.intent))?;
            }
        }
        // A prompt can already be durable while its command is still outside the live queue.
        // Only a mutation that owned the entry can remove it.
        for id in removed.difference(&retained) {
            let id = InputId::new(*id)?;
            let key = PromptKey {
                session_id: &session_id,
                id: &id,
            };
            let Some(saved) = key.get(connection)?.filter(|saved| {
                matches!(saved.state, State::Queued | State::Sending | State::Failed)
            }) else {
                continue;
            };
            let receipt = saved
                .delivery()
                .and_then(|delivery| delivery.receipt.as_ref());
            if saved.state == State::Sending
                && let Some(receipt) = receipt
            {
                let record = Self::event_prompt_receipt(root, receipt)?;
                if matches!(record.delivery, SubmissionState::Accepted { .. }) {
                    let exchange = saved
                        .exchange_id
                        .as_ref()
                        .context("accepted prompt has no exchange")?;
                    Self::settle_event_prompt_receipt(
                        connection,
                        None,
                        exchange,
                        &record,
                        &id,
                        SystemClock.now_ms(),
                    )?;
                    continue;
                }
            }
            queue.remove(&id, receipt)?;
        }
        Ok(())
    }

    /// Match a retry against the original admission before the owner mutates its live queue.
    pub(crate) fn event_prompt_is_replay(
        connection: &Connection,
        root: &Path,
        session: &str,
        message: &InputMessage,
    ) -> Result<bool> {
        let id = InputId::new(&message.id)?;
        let Some(saved) = super::by_id(connection, &id)? else {
            return Ok(false);
        };
        ensure!(
            saved.session_id.as_str() == session,
            crate::input::InputRejection::AlreadySubmitted,
        );
        let content =
            super::queue::admission_content(message, message.authored_draft(), |selected| {
                let attachment = selection_metadata(&event_objects(root)?, selected)
                    .map_err(|_| CommandFailure::AttachmentUnavailable)?;
                Ok(attachment.object_id().to_owned())
            })?;
        let fingerprint = super::admission_fingerprint(
            &content.draft,
            &message.intent,
            &content.submission,
            content.delivery_attachments.as_deref(),
        )?;
        ensure!(
            saved
                .submission
                .is_some_and(|submission| submission.original_fingerprint == fingerprint),
            crate::input::InputRejection::AlreadySubmitted,
        );
        Ok(true)
    }

    /// Check whether this session already committed removal of the named prompt.
    pub(crate) fn event_prompt_is_removed(
        connection: &Connection,
        session: &str,
        id: &str,
    ) -> Result<bool> {
        let session_id = SessionId::from(session);
        let id = InputId::new(id)?;
        Ok(PromptKey {
            session_id: &session_id,
            id: &id,
        }
        .get(connection)?
        .is_some_and(|prompt| prompt.state == State::Removed))
    }

    /// Retain an authored draft that never enters the delivery queue.
    pub(in crate::storage) fn remember_event_prompt(
        &mut self,
        session: &str,
        draft: &PromptDraft,
    ) -> Result<()> {
        let session_id = SessionId::from(session);
        let input_id = InputId::new(uuid::Uuid::new_v4().to_string())?;
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        PromptQueue {
            connection: &transaction,
            session_id: &session_id,
        }
        .remember(&input_id, draft, |file| {
            register_attachment_in(&transaction, &self.objects, file)
        })?;
        Ok(transaction.commit()?)
    }

    /// Project globally ordered recall without opening any attachment bytes.
    pub(in crate::storage) fn list_event_prompts(&self) -> Result<Vec<PromptDraft>> {
        self.recall_event_prompts(None, usize::MAX)
            .map(|entries| entries.into_iter().map(|(_, draft)| draft).collect())
    }

    /// Read one prompt and its attachment metadata through an exclusive global recall cursor.
    pub(crate) fn recall_event_prompt(
        &self,
        before: Option<i64>,
    ) -> Result<Option<(i64, PromptDraft)>> {
        ensure!(
            self.uses_event_history(),
            "indexed prompt recall is unavailable"
        );
        self.read_snapshot(|| Ok(self.recall_event_prompts(before, 1)?.pop()))
    }

    fn recall_event_prompts(
        &self,
        before: Option<i64>,
        limit: usize,
    ) -> Result<Vec<(i64, PromptDraft)>> {
        super::queue::recall(
            &self.connection,
            before,
            limit,
            |artifact, selection, name| {
                editor_attachment(&self.connection, &self.objects, artifact, selection, name)
            },
        )
    }
}

fn bind_opening_receipt(
    connection: &Connection,
    session: &str,
    exchange: &str,
    input: &InputId,
    receipt: &str,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         SELECT session_id, exchange_id, turn_id, ?4, 'prompt_dispatch_bound', ?5, json_object('prompt_id', ?3)
         FROM session_event AS requested WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = 'turn_requested' AND event_id = (
             SELECT min(event_id) FROM session_event WHERE exchange_id = ?2 AND kind = 'turn_requested'
         )
         AND EXISTS (SELECT 1 FROM session_event WHERE exchange_id = ?2 AND kind = 'exchange_opened'
                     AND json_extract(details, '$.prompt_id') = ?3)
         AND NOT EXISTS (SELECT 1 FROM session_event WHERE turn_id = requested.turn_id
                         AND kind = 'prompt_dispatch_bound' AND item_id = ?4)",
        (session, exchange, input.as_str(), receipt, SystemClock.now_ms()),
    )?;
    Ok(())
}

fn register_attachment(
    connection: &Connection,
    root: &Path,
    selected: &AttachmentSelection,
) -> Result<String> {
    register_attachment_in(connection, &event_objects(root)?, selected)
}

fn register_attachment_in(
    connection: &Connection,
    objects: &ObjectStore,
    selected: &AttachmentSelection,
) -> Result<String> {
    let attachment =
        selection_metadata(objects, selected).map_err(|_| CommandFailure::AttachmentUnavailable)?;
    let object_key = attachment.object_id();
    let metadata = objects
        .path(object_key)?
        .metadata()
        .map_err(|_| CommandFailure::AttachmentUnavailable)?;
    ensure!(metadata.is_file(), CommandFailure::AttachmentUnavailable);
    artifact::artifact_insert(
        connection,
        &artifact::Artifact {
            id: object_key.to_owned(),
            storage_kind: artifact::StorageKind::Object,
            object_key: object_key.to_owned(),
            byte_length: metadata.len(),
        },
    )?;
    Ok(object_key.to_owned())
}

fn editor_attachment(
    connection: &Connection,
    objects: &ObjectStore,
    artifact_id: &str,
    selection_id: &str,
    name: &str,
) -> Result<(String, String)> {
    let retained = artifact::artifact_get(connection, artifact_id)?
        .context("prompt attachment artifact is missing")?;
    let attachment = Attachment::load_metadata(objects, selection_id)?;
    let selected = attachment.selection(0)?;
    ensure!(
        retained.storage_kind == artifact::StorageKind::Object
            && retained.object_key == attachment.object_id()
            && selected.name == name,
        "retained prompt attachment does not match its artifact",
    );
    Ok((selected.id, selected.media_type))
}

/// Materialize attached files from the prompt's immutable delivery references.
pub(in crate::storage::event_store) fn adoption_attachments(
    connection: &Connection,
    root: Option<&Path>,
    attachment: Vec<super::Attachment>,
) -> Result<Vec<crate::attachment::InputAttachment>> {
    if attachment.is_empty() {
        return Ok(Vec::new());
    }
    let root = root.context("adopted steering attachments require their history root")?;
    let objects = event_objects(root)?;
    let draft = super::queue::composer_draft(
        super::Draft {
            text: String::new(),
            attachments: attachment,
        },
        |artifact_id, selection_id, name| {
            editor_attachment(connection, &objects, artifact_id, selection_id, name)
        },
    )?;
    crate::attachment::resolve_selections_in(
        root,
        super::super::schema::HISTORY_SCHEMA.version,
        draft.attachments,
    )
}

fn selection_metadata(objects: &ObjectStore, selected: &AttachmentSelection) -> Result<Attachment> {
    let attachment = Attachment::load_metadata(objects, &selected.id)?;
    let metadata = attachment.selection(0)?;
    ensure!(
        metadata.name == selected.name && metadata.media_type == selected.media_type,
        "attachment selection does not match retained metadata",
    );
    Ok(attachment)
}

fn event_objects(root: &Path) -> Result<ObjectStore> {
    ObjectStore::open_version(root, super::super::schema::HISTORY_SCHEMA.version)
}
