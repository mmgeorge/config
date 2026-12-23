use crate::error::{Context, Result};
use rusqlite::{Connection, TransactionBehavior};

use super::SqliteStore;
use crate::session::planning::PlanElicitation;

/// Prepare an authored reply against the destination captured by the transaction.
pub(crate) type PreparePlanAnswer<'a> = dyn Fn(
        &mut crate::session::planning::PlanQuestionAnswerRequest,
        &str,
        &str,
    ) -> Result<(), crate::session::planning::PlanQuestionAnswerError>
    + 'a;

/// Carry the exchange identities affected by task question retirement.
#[derive(Default)]
pub(in crate::history) struct RetiredTaskQuestions {
    pub(in crate::history) exchanges: std::collections::BTreeSet<String>,
    pub(in crate::history) interactions: std::collections::BTreeSet<String>,
}

impl SqliteStore {
    /// Read only the waiting question fields used by an execution snapshot.
    pub(crate) fn latest_exchange_elicitation(
        &self,
        session: &str,
    ) -> Result<Option<(String, PlanElicitation)>> {
        let Some(admission) = self.resident_admission(session)? else {
            return Ok(None);
        };
        self.read_snapshot(|| {
            for id in admission.open_exchange_ids()? {
                if let Some((_, elicitation)) =
                    forge_history::question::interaction::active(&self.connection, session, &id)?
                {
                    return Ok(Some((id, elicitation)));
                }
            }
            Ok(None)
        })
    }

    /// Persist an interaction's owned decision set before acknowledging its presentation.
    pub(crate) fn save_interaction_question(
        &mut self,
        exchange: &crate::session::Exchange,
        now: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let elicitation = exchange
            .elicitation()
            .context("interaction has no decision set")?;
        let committed = crate::session::questions::prepare_interaction_questions(
            &self.data_root,
            &exchange.session_id,
            [(exchange.id.as_str(), Some(elicitation.clone()))],
        )?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        super::event_questions::interaction::save(
            &transaction,
            &exchange.session_id,
            &exchange.id,
            elicitation,
            now,
        )?;
        transaction.commit()?;
        if let Some(committed) = committed {
            committed.publish();
        }
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(true))
    }

    /// Persist withdrawal or continuation at the owning interaction's question boundary.
    pub(crate) fn settle_interaction_question(
        &mut self,
        exchange: &crate::session::Exchange,
        withdrawal: Option<&str>,
        now: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let committed = crate::session::questions::prepare_interaction_questions(
            &self.data_root,
            &exchange.session_id,
            [(exchange.id.as_str(), None)],
        )?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(reason) = withdrawal {
            super::event_questions::interaction::retire(
                &transaction,
                &exchange.session_id,
                &exchange.id,
                reason,
                now,
            )?;
        } else {
            crate::error::ensure!(
                super::event_questions::interaction::consume(
                    &transaction,
                    &exchange.session_id,
                    &exchange.id,
                    now
                )?,
                "interaction no longer has an active decision set"
            );
            Self::write_event_check_setup(&transaction, exchange)?;
        }
        transaction.commit()?;
        if let Some(committed) = committed {
            committed.publish();
        }
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(false))
    }

    /// Verify the detached answer and its current task against the prepared native input.
    pub(in crate::history) fn verify_required_answer_continuation(
        connection: &Connection,
        session_id: &str,
        exchange_id: &str,
        expected: &crate::session::questions::QuestionRecord,
        submission: &crate::session::provider::submission::SubmissionRecord,
    ) -> Result<()> {
        use crate::session::questions::{
            QuestionDelivery, QuestionMessageKind, QuestionRequirement, QuestionResolution,
        };
        use crate::session::tasks::{Task, TaskStatus};
        use forge_provider_api::{QuestionReplyResponse, forge::TurnKind};

        crate::error::ensure!(
            !connection.is_autocommit(),
            "required answer validation requires an admission transaction"
        );
        let current = super::event_questions::record(connection, session_id, &expected.id)?
            .context("required answer is missing from its originating session")?;
        let QuestionResolution::Answered { message_id, .. } = &current.resolution else {
            crate::error::bail!("required answer is no longer resolved");
        };
        let QuestionResolution::Answered {
            message_id: expected_message,
            ..
        } = &expected.resolution
        else {
            crate::error::bail!("required answer was unresolved when admitted");
        };
        let reply = match submission.request.input.turn().kind() {
            TurnKind::QuestionResponse { response } => Some(response),
            TurnKind::QuestionBatch { responses } => responses.first(),
            _ => None,
        }
        .context("required answer continuation has no prepared question reply")?;
        let message = current
            .discussion
            .iter()
            .find(|message| {
                message.id == *message_id && message.kind == QuestionMessageKind::Answer
            })
            .context("required answer lost its retained message")?;
        crate::error::ensure!(
            current.exchange_id == exchange_id
                && current.exchange_id == expected.exchange_id
                && current.task_id == expected.task_id
                && current.requirement == QuestionRequirement::Required
                && current.delivery == QuestionDelivery::ToolResult
                && current.content.revision == expected.content.revision
                && message_id == expected_message
                && reply.question_id == current.id.as_str()
                && reply.revision == current.content.revision
                && reply.message_id == *message_id
                && reply.question == current.content.question
                && matches!(&reply.response, QuestionReplyResponse::Answer { answer, .. } if answer == &message.text),
            "required answer authority changed before dispatch"
        );
        let cancelled =
            forge_history::question::exchange_stopped(connection, session_id, exchange_id)?;
        crate::error::ensure!(!cancelled, "required answer's exchange was cancelled");
        let task: Option<Task> = Self::event_task_payload(connection, session_id)?
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        crate::error::ensure!(
            task.as_ref().map(|task| task.id.as_str()) == current.task_id.as_deref()
                && task.as_ref().is_none_or(|task| task.entry_accepted()
                    && matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)),
            "required answer task is no longer active"
        );
        Ok(())
    }

    /// Commit a validated decision only from its session owner's event boundary.
    pub(crate) fn commit_question_answer(
        &mut self,
        permit: &crate::session::QuestionUpdatePermit<'_>,
        request: &crate::session::planning::PlanQuestionAnswerRequest,
        prepare: &PreparePlanAnswer<'_>,
    ) -> std::result::Result<
        crate::session::planning::PlanQuestionAnswerCommit,
        crate::session::planning::PlanQuestionAnswerError,
    > {
        use crate::session::planning::PlanQuestionAnswerError;
        let session_id = permit.session();
        let admission = self
            .session_admission(session_id)
            .map_err(PlanQuestionAnswerError::State)?;
        admission
            .with_task_mutation(|| {
                Ok(self.commit_question_answer_locked(session_id, request, prepare))
            })
            .map_err(PlanQuestionAnswerError::State)?
    }

    /// Couple the answer, dependent task snapshot, and immutable retry receipt in one transaction.
    fn commit_question_answer_locked(
        &mut self,
        session_id: &str,
        request: &crate::session::planning::PlanQuestionAnswerRequest,
        prepare: &PreparePlanAnswer<'_>,
    ) -> std::result::Result<
        crate::session::planning::PlanQuestionAnswerCommit,
        crate::session::planning::PlanQuestionAnswerError,
    > {
        use crate::session::planning::PlanQuestionAnswerError;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        {
            let files = crate::session::planning::PlanFileStore::new(
                &self.data_root,
                std::path::PathBuf::new(),
            )
            .map_err(PlanQuestionAnswerError::State)?;
            let result = super::event_questions::answer_plan(
                &transaction,
                &files,
                session_id,
                request,
                prepare,
            )?;
            let committed = result
                .committed_interaction()
                .map(|(exchange, elicitation)| {
                    crate::session::questions::prepare_interaction_questions(
                        &self.data_root,
                        session_id,
                        [(exchange, Some(elicitation.clone()))],
                    )
                })
                .transpose()
                .map_err(PlanQuestionAnswerError::State)?
                .flatten();
            transaction.commit()?;
            if let Some(committed) = committed {
                committed.publish();
            }
            self.publish_admission(session_id)
                .map_err(PlanQuestionAnswerError::State)?;
            Ok(result)
        }
    }

    /// Submit a typed answer through the same validated transaction used by owner events.
    #[cfg(test)]
    pub(crate) fn answer_question_command(
        &mut self,
        session_id: &str,
        request: &crate::session::planning::question_answer::AnswerPlanQuestion,
    ) -> Result<crate::session::planning::PlanQuestionAnswerCommit> {
        let request =
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?;
        let permit = crate::session::QuestionUpdatePermit::for_test(session_id);
        let data_root = self.data_root.clone();
        Ok(
            self.commit_question_answer(&permit, &request, &|answer, workspace, provider| {
                answer.prepare_prompt(
                    forge_provider_fixtures::catalog(),
                    &data_root,
                    workspace,
                    session_id,
                    provider,
                )
            })?,
        )
    }
}

pub(super) fn apply_plan_response(
    elicitation: &mut PlanElicitation,
    request: &crate::session::planning::PlanQuestionAnswerRequest,
) -> std::result::Result<(), crate::session::planning::PlanQuestionAnswerError> {
    use crate::session::planning::PlanQuestionAnswerError;
    if elicitation.question_set.id != request.set_id() || elicitation.revision != request.revision()
    {
        return Err(PlanQuestionAnswerError::Changed);
    }
    let question_id = request.question_id();
    let order = request.answer_order();
    if order.is_some_and(|(writer, sequence)| {
        elicitation
            .answer_order
            .get(question_id)
            .is_some_and(|(previous_writer, previous)| {
                previous_writer == writer && previous >= sequence
            })
    }) {
        return Ok(());
    }
    elicitation
        .answer(question_id, request.response().clone())
        .map_err(|error| PlanQuestionAnswerError::InvalidAnswer(error.into()))?;
    if let Some(order) = order {
        elicitation
            .answer_order
            .insert(question_id.into(), order.clone());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::planning::{
        PlanQuestion, PlanQuestionOption, PlanQuestionOwner, PlanQuestionResponse, PlanQuestionSet,
        question_answer::{AnswerPlanQuestion, PlanQuestionTarget},
    };

    #[test]
    fn answer_receipt_is_atomic_and_preserves_newer_answers() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "workspace"))?;
        let questions =
            crate::session::questions::QuestionController::open(root.path(), "session")?;
        assert!(questions.latest_interaction().is_none());

        let mut exchange = super::super::test::running_exchange("1");
        {
            store.save_event_exchange_opening(&exchange)?;
        }
        exchange.set_awaiting_input(true);
        exchange.set_elicitation(Some(PlanElicitation::new(PlanQuestionSet {
            id: "set".into(),
            questions: vec![PlanQuestion {
                id: "question".into(),
                header: "Choice".into(),
                question: "Which?".into(),
                options: vec![PlanQuestionOption {
                    label: "First".into(),
                    description: "First choice".into(),
                    recommended: true,
                }],
                allow_freeform: true,
            }],
        })));
        {
            store.save_interaction_question(&exchange, 31)?;
        }
        assert_eq!(questions.latest_interaction().unwrap().0, exchange.id);
        exchange.finish(crate::session::ExchangeOutcome::Complete, 32)?;
        {
            store.save_event_exchange_close(&exchange)?;
        }
        let request = AnswerPlanQuestion {
            operation_id: "answer".into(),
            target: PlanQuestionTarget {
                owner: PlanQuestionOwner::Interaction,
                id: "1".into(),
                set_id: "set".into(),
                revision: 1,
            },
            question_id: "question".into(),
            response: PlanQuestionResponse::Selected {
                option: "First".into(),
                feedback: None,
            },
            attachments: Vec::new(),
            answer_order: None,
        };
        store.connection.execute_batch({
            "CREATE TEMP TRIGGER fail_receipt BEFORE INSERT ON command_receipt
             WHEN NEW.command_id = 'plan-question-answer:answer' BEGIN SELECT RAISE(ABORT,'receipt failed'); END;"
        })?;
        let failure = store
            .answer_question_command("session", &request)
            .err()
            .context("receipt trigger did not fire")?;
        assert!(
            crate::history::distinct_cause_message(&failure).contains("receipt failed"),
            "{failure}"
        );
        assert!(
            store
                .load_exchange("1")?
                .unwrap()
                .elicitation()
                .unwrap()
                .answer
                .is_empty()
        );
        assert!(
            questions
                .interaction(&exchange.id)
                .unwrap()
                .answer
                .is_empty()
        );
        store
            .connection
            .execute_batch("DROP TRIGGER fail_receipt")?;
        let result = store
            .answer_question_command("session", &request)?
            .active_elicitation()
            .clone();
        let mut newer = request.clone();
        newer.operation_id = "newer".into();
        newer.answer_order = Some(("writer".into(), 2));
        newer.response = PlanQuestionResponse::Other {
            text: "Newer answer".into(),
        };
        store.answer_question_command("session", &newer)?;
        let mut delayed = request.clone();
        delayed.operation_id = "delayed".into();
        delayed.answer_order = Some(("writer".into(), 1));
        let latest = store.answer_question_command("session", &delayed)?;
        let (_, latest) = latest
            .committed_interaction()
            .context("missing current interaction")?;
        assert_eq!(latest.answer[0].response, newer.response);
        {
            let failure = store.save_interaction_question(&exchange, 33).unwrap_err();
            assert!(
                crate::history::distinct_cause_message(&failure)
                    .contains("interaction question revision changed")
            );
        }
        let retained = store
            .load_exchange("1")?
            .context("answer lost its original owner")?;
        let answers = &retained
            .elicitation()
            .context("answer lost its decision set")?
            .answer;
        assert_eq!(answers.len(), 1);
        assert!(matches!(
            &answers[0].response, crate::session::planning::PlanQuestionResponse::Other { text }
            if text == "Newer answer"
        ));
        let mut reopened = SqliteStore::open(root.path())?;
        assert_eq!(
            reopened
                .answer_question_command("session", &request)?
                .active_elicitation()
                .clone(),
            result
        );
        assert!(matches!(
            &questions.interaction(&exchange.id).unwrap().answer[0].response,
            crate::session::planning::PlanQuestionResponse::Other { text } if text == "Newer answer"
        ));
        let mut changed = request.clone();
        changed.response = PlanQuestionResponse::Other {
            text: "Different".into(),
        };
        assert!(
            reopened
                .answer_question_command("session", &changed)
                .is_err()
        );
        exchange.set_elicitation(None);
        exchange.set_awaiting_input(false);
        store.settle_interaction_question(&exchange, None, 34)?;
        assert_eq!(
            reopened
                .answer_question_command("session", &request)?
                .active_elicitation()
                .clone(),
            result
        );
        assert!(questions.latest_interaction().is_none());
        let mut stale = request;
        stale.operation_id = "late".into();
        assert!(reopened.answer_question_command("session", &stale).is_err());
        Ok(())
    }
}
