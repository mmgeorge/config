use std::{path::Path, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{DeliveryAttemptId, InvocationScope, SubmissionId};
use rusqlite::{Connection, OptionalExtension, params};

use crate::attachment::PromptDraft;
use crate::broker::{Clock, SystemClock};
use crate::exchange::command::InputId;
use crate::input::{InputMessage, InputPurpose};
use crate::provider::{
    SessionId, ThreadOwner,
    session_execution::AcceptedInputDelivery,
    submission::{SendAttemptState, Submission, SubmissionRecord, SubmissionStore},
};
use crate::storage::{SqliteStore, writer::HistoryWriter};

use crate::storage::event_store::{
    authored_prompt, content,
    steering::{self, AcceptedPrompt, ConfirmedSteering, InputObservation},
    turn::TurnOwner,
};

impl SqliteStore {
    /// Check durable acceptance with the retained admission addressed by this live attempt.
    pub(crate) fn has_event_prompt_acceptance(
        connection: &Connection,
        session: &str,
        scope: &InvocationScope,
        prompt_id: &str,
        record: &SubmissionRecord,
    ) -> Result<bool> {
        steering::accepted(
            connection,
            InputObservation {
                turn: TurnOwner {
                    session_id: session,
                    exchange_id: scope.exchange_id.as_str(),
                    turn_id: scope.turn_id.as_str(),
                },
                input_id: prompt_id,
                steer_admission_event_id: record.steering_admission_event_id(),
            },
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
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            let record = submission.record()?;
            let claimed_attempt = attempt_id.clone();
            let admission_event_id =
                HistoryWriter::for_root(&root)?.commit(move |transaction| {
                    let Some(id) = record
                        .input_message_id
                        .as_deref()
                        .filter(|_| record.is_user_input())
                    else {
                        return Ok(None);
                    };
                    let id = InputId::new(id)?;
                    let owner = ThreadOwner::from_thread_id(&scope.thread_id)?;
                    let session_id = owner.session_id();
                    ensure!(
                        record.request.owner()? == owner,
                        "steering receipt crosses sessions"
                    );
                    if let Some(admission_event_id) = record.steering_admission_event_id() {
                        return Ok(Some(admission_event_id));
                    }
                    ensure!(
                        record.attempt_id == claimed_attempt
                            && matches!(record.delivery, SendAttemptState::Prepared)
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
                    use forge_provider_api::forge::TurnKind;
                    if !matches!(
                        record.request.input.turn().kind(),
                        TurnKind::UserMessage { .. } | TurnKind::PlanDiscussion { .. }
                    ) {
                        ensure!(
                            Self::bind_event_generated_dispatch(
                                transaction,
                                &scope,
                                &record,
                                id.as_str()
                            )?,
                            "steering dispatch has no saved input"
                        );
                    }
                    crate::storage::event_store::admitted_input::admit_steering(
                        transaction,
                        &scope,
                        id.as_str(),
                        SystemClock.now_ms(),
                        &record.request.input,
                    )
                    .map(Some)
                })?;
            if let Some(admission_event_id) = admission_event_id {
                submission.bind_steering_admission(&attempt_id, admission_event_id)?;
            }
            Ok(())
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
            matches!(record.delivery, SendAttemptState::Accepted { .. })
                || consumption_observed
                    && (matches!(record.delivery, SendAttemptState::Sending { .. })
                        || record.retired_for_stop()
                            && matches!(record.delivery, SendAttemptState::Discarded)),
            "prompt receipt has no provider acceptance",
        );
        let actual_delivery = if let Some((invocation, delivery)) = record.steering_target() {
            ensure!(
                invocation == scope,
                "prompt receipt belongs to another invocation"
            );
            delivery
        } else {
            let opening_turn: bool = connection.query_row(
                "SELECT EXISTS (
                    SELECT 1 FROM exchange AS opening
                    WHERE opening.session_id = ?1 AND opening.id = ?2
                    AND opening.opening_input_id = ?3
                    AND ?4 = (SELECT requested.turn_id FROM session_event AS requested
                        WHERE requested.session_id = opening.session_id
                          AND requested.exchange_id = opening.id
                        AND requested.kind = 'turn_requested' ORDER BY requested.event_id LIMIT 1)
                )",
                (
                    session_id.as_str(),
                    super::super::admission::row_id(scope.exchange_id.as_str())?,
                    prompt_id.as_str(),
                    super::super::admission::row_id(scope.turn_id.as_str())?,
                ),
                |row| row.get(0),
            )?;
            ensure!(
                opening_turn,
                "opening prompt acceptance has no admitted initial invocation",
            );
            AcceptedInputDelivery::TurnPrompt
        };
        let turn = TurnOwner {
            session_id: session_id.as_str(),
            exchange_id: scope.exchange_id.as_str(),
            turn_id: scope.turn_id.as_str(),
        };
        let input = InputObservation {
            turn,
            input_id: prompt_id.as_str(),
            steer_admission_event_id: record.steering_admission_event_id(),
        };
        ensure!(
            actual_delivery != AcceptedInputDelivery::Steering
                || input.steer_admission_event_id.is_some(),
            "steering observation has no admitted source"
        );
        let text = record.request.input.text();
        AcceptedPrompt {
            input,
            delivery: actual_delivery,
        }
        .retain(connection, now_ms)?;

        let show_prompt = match actual_delivery {
            AcceptedInputDelivery::Steering => consumption_observed,
            AcceptedInputDelivery::TurnPrompt if dispatch.is_some() => {
                let opening_prompt: bool = connection.query_row(
                    "SELECT EXISTS(SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2
                     AND opening_input_id = ?3)",
                    (
                        session_id.as_str(),
                        scope.exchange_id.as_str(),
                        prompt_id.as_str(),
                    ),
                    |row| row.get(0),
                )?;
                !opening_prompt
            }
            AcceptedInputDelivery::TurnPrompt => false,
        };
        if show_prompt
            && !steering::restart_consumed(
                connection,
                super::super::exchange::ExchangeOwner {
                    session_id: session_id.as_str(),
                    exchange_id: scope.exchange_id.as_str(),
                },
                prompt_id.as_str(),
                i64::MAX,
            )?
        {
            ConfirmedSteering { input, dispatch }.retain(connection, now_ms, &text)?;
        } else if actual_delivery == AcceptedInputDelivery::Steering
            && turn.retained_finish(connection)?.is_some()
        {
            steering::retain_unconfirmed(connection, turn, now_ms)?;
        }
        Ok(())
    }

    /// Recover the exact input transferred to a parked exchange.
    pub(crate) fn load_event_steer_draft(
        connection: &Connection,
        session: &str,
        id: &str,
    ) -> Result<InputMessage> {
        let (details, stream): (String, String) = connection
            .query_row(
                "SELECT details, stream_id FROM session_event
             WHERE session_id = ?1 AND kind = 'steering_adopted'
               AND json_extract(details, '$.prompt_id') = ?2
             ORDER BY event_id DESC LIMIT 1",
                params![session, id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?
            .context("replacement steer has no admitted input")?;
        let adoption: steering::Adoption<'_> = serde_json::from_str(&details)?;
        let text = content::read_characters(connection, &stream, 0, usize::MAX)?.content;
        let mut message = InputMessage::queued(crate::input::InputDraft {
            id: id.to_owned(),
            text,
            purpose: InputPurpose::User,
            intent: crate::input::InputIntent::Auto,
            attachments: adoption
                .attachments
                .into_iter()
                .map(serde_json::to_value)
                .collect::<serde_json::Result<_>>()?,
            config: None,
        });
        message.bind_prompt(authored_prompt::PromptId::new(adoption.authored_prompt_id)?);
        Ok(message)
    }

    /// Save a composer draft for recall independently of queue ownership.
    pub(in crate::storage) fn remember_event_prompt(
        &mut self,
        session: &str,
        draft: &PromptDraft,
    ) -> Result<()> {
        let session_id = SessionId::from(session);
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let workspace: String = transaction.query_row(
            "SELECT workspace_path FROM session WHERE id = ?1",
            [session],
            |row| row.get(0),
        )?;
        authored_prompt::insert(
            &transaction,
            &session_id,
            Path::new(&workspace),
            draft,
            authored_prompt::RecallEligibility::Submitted,
        )?;
        Ok(transaction.commit()?)
    }

    /// Read retained user submissions in recall order.
    pub(in crate::storage) fn list_event_prompts(&self) -> Result<Vec<PromptDraft>> {
        let mut drafts = Vec::new();
        let mut cursor = None;
        while let Some((id, draft)) = authored_prompt::recall(&self.connection, cursor)? {
            cursor = Some(id.get());
            drafts.push(draft);
        }
        Ok(drafts)
    }

    /// Read one retained submission using the global exclusive recall cursor.
    pub(crate) fn recall_event_prompt(
        &self,
        before: Option<i64>,
    ) -> Result<Option<(i64, PromptDraft)>> {
        self.read_snapshot(|| {
            Ok(authored_prompt::recall(&self.connection, before)?
                .map(|(id, draft)| (id.get(), draft)))
        })
    }
}
