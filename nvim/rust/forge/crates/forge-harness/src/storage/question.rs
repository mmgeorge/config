use anyhow::{Context, Result};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde_json::{Value, json};

use super::SqliteStore;
use crate::plan::PlanElicitation;

const REVIEW_ELICITATION_PATH: &str = "$.review.elicitation";

pub(super) fn preserve_answers(
    transaction: &rusqlite::Connection,
    table: &str,
    id: &str,
    encoded: String,
) -> Result<String> {
    let source_withdrawals = if table == "exchange_record"
        && transaction.query_row(
            "SELECT coalesce(json_extract(?1,'$.order_format'),0)=1",
            [&encoded],
            |row| row.get::<_, bool>(0),
        )? {
        super::history_order::withdrawals(transaction, id)?
    } else {
        Vec::new()
    };
    // Most streaming writes have no question state to merge. Inspect only the
    // stored question fields before allocating two complete exchange JSON trees.
    // Keep the existing merge path whenever answers or withdrawals may exist.
    if table == "exchange_record" {
        let needs_merge: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND (
                json_type(payload,'$.elicitation')='object'
                OR json_type(payload,'$.review.elicitation')='object'
                OR EXISTS(SELECT 1 FROM json_each(payload,'$.node_list')
                    WHERE json_extract(value,'$.kind')='question_withdrawn')))",
            [id],
            |row| row.get(0),
        )?;
        if !needs_merge && source_withdrawals.is_empty() {
            return Ok(encoded);
        }
    }
    let mut incoming: Value = serde_json::from_str(&encoded)?;
    let stored: Option<String> = transaction
        .query_row(
            &format!("SELECT payload FROM {table} WHERE id=?1"),
            [id],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(stored) = stored {
        preserve_withdrawals(table, &mut incoming, &serde_json::from_str(&stored)?)?;
    }
    for withdrawal in &source_withdrawals {
        clear_withdrawn_elicitation(&mut incoming, withdrawal);
    }
    for (pointer, path) in [
        ("/elicitation", "$.elicitation"),
        ("/review/elicitation", REVIEW_ELICITATION_PATH),
    ] {
        let Some(proposed) = incoming
            .pointer_mut(pointer)
            .filter(|value| value.is_object())
        else {
            continue;
        };
        let stored: Option<String> = transaction
            .query_row(
                &format!("SELECT json_extract(payload,?2) FROM {table} WHERE id=?1"),
                params![id, path],
                |row| row.get(0),
            )
            .optional()?
            .flatten();
        let Some(stored) = stored else { continue };
        let stored: Value = serde_json::from_str(&stored)?;
        if stored.pointer("/question_set/id") == proposed.pointer("/question_set/id")
            && stored["revision"] == proposed["revision"]
            && stored["answer_revision"].as_u64().unwrap_or(0)
                > proposed["answer_revision"].as_u64().unwrap_or(0)
        {
            *proposed = stored;
        }
    }
    Ok(serde_json::to_string(&incoming)?)
}

fn preserve_withdrawals(table: &str, incoming: &mut Value, stored: &Value) -> Result<()> {
    if table == "exchange_record" {
        for withdrawal in stored["node_list"]
            .as_array()
            .into_iter()
            .flatten()
            .filter(|node| node["kind"] == "question_withdrawn")
        {
            clear_withdrawn_elicitation(incoming, withdrawal);
            if incoming["order_format"] == 1 {
                continue;
            }
            let nodes = incoming["node_list"]
                .as_array_mut()
                .context("exchange source nodes are missing")?;
            if !nodes.iter().any(|node| node["id"] == withdrawal["id"]) {
                nodes.push(withdrawal.clone());
            }
        }
    } else if table == "plan_record" {
        let withdrawn: Vec<_> = stored["question_ledger"]["resolution"]
            .as_array()
            .into_iter()
            .flatten()
            .filter(|resolution| resolution["kind"] == "withdrawn")
            .cloned()
            .collect();
        for pointer in ["/elicitation", "/review/elicitation"] {
            let retired = incoming
                .pointer(pointer)
                .and_then(|elicitation| elicitation["question_set"]["questions"].as_array())
                .is_some_and(|questions| {
                    questions.iter().any(|question| {
                        withdrawn
                            .iter()
                            .any(|resolution| resolution["question_id"] == question["id"])
                    })
                });
            if retired {
                if pointer == "/elicitation" {
                    incoming["elicitation"] = Value::Null;
                    if incoming["state"] == "awaiting_input" {
                        incoming["state"] = stored["state"].clone();
                    }
                } else {
                    incoming["review"] = Value::Null;
                }
            }
        }
        if !withdrawn.is_empty() {
            if incoming["question_ledger"].is_null() {
                incoming["question_ledger"] = json!({"resolution":[]});
            }
            if incoming["question_ledger"]["resolution"].is_null() {
                incoming["question_ledger"]["resolution"] = json!([]);
            }
            let resolution = incoming["question_ledger"]["resolution"]
                .as_array_mut()
                .context("plan question resolutions are missing")?;
            for withdrawal in withdrawn {
                if let Some(existing) = resolution
                    .iter_mut()
                    .find(|item| item["question_id"] == withdrawal["question_id"])
                {
                    *existing = withdrawal;
                } else {
                    resolution.push(withdrawal);
                }
            }
        }
    }
    Ok(())
}

fn clear_withdrawn_elicitation(incoming: &mut Value, withdrawal: &Value) {
    if incoming["elicitation"]["question_set"]["id"] == withdrawal["question"]["id"] {
        incoming["elicitation"] = Value::Null;
        incoming["awaiting_input"] = json!(false);
        incoming["check_setup"] = Value::Null;
    }
}

pub(super) fn retire_task_questions(
    transaction: &rusqlite::Transaction<'_>,
    session_id: &str,
    previous: Option<&crate::task::Task>,
    now_ms: i64,
) -> Result<()> {
    let reason = "The task was replaced or cleared";
    let mut statement = transaction.prepare("SELECT id,payload FROM exchange_record WHERE session_id=?1 AND agent_id=?2 AND (json_extract(payload,'$.awaiting_input')=1 OR json_type(payload,'$.elicitation')='object')")?;
    let pending = statement
        .query_map(
            params![
                session_id,
                crate::session::HarnessSession::primary_agent_id(session_id)
            ],
            |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)),
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    drop(statement);
    for (id, payload) in pending {
        let mut exchange: Value = super::decode(&payload)?;
        if let Some(question) = exchange
            .pointer("/elicitation/question_set")
            .filter(|question| question.is_object())
            .cloned()
        {
            let answer = exchange["elicitation"]
                .get("answer")
                .cloned()
                .unwrap_or_else(|| json!([]));
            let withdrawal = format!(
                "{id}:withdrawn:{}",
                question["id"]
                    .as_str()
                    .context("pending question identity is missing")?
            );
            let node = json!({"kind":"question_withdrawn","id":withdrawal,"question":question,"answer":answer,"reason":reason});
            if exchange["order_format"] == 1 {
                super::history_order::append_withdrawal(transaction, &id, &withdrawal, &node)?;
            } else {
                let nodes = exchange["node_list"]
                    .as_array_mut()
                    .context("pending exchange source nodes are missing")?;
                if !nodes.iter().any(|node| node["id"] == withdrawal) {
                    nodes.push(node);
                }
            }
        }
        exchange["awaiting_input"] = json!(false);
        exchange["elicitation"] = Value::Null;
        exchange["check_setup"] = Value::Null;
        transaction.execute(
            "UPDATE exchange_record SET payload=?2 WHERE id=?1",
            params![id, super::encode(&exchange)?],
        )?;
    }
    let plan_id = previous.and_then(|task| match &task.workflow {
        crate::task::WorkflowSnapshot::Plan { plan } => Some(plan.artifact.id.as_str()),
        crate::task::WorkflowSnapshot::Implement { execution } => {
            Some(execution.record.plan_id.as_str())
        }
        crate::task::WorkflowSnapshot::Goal { .. } => None,
    });
    let Some(plan_id) = plan_id else {
        return Ok(());
    };
    let Some(mut plan): Option<crate::plan::PlanRecord> =
        super::task::read_record(transaction, "plan_record", plan_id)?
    else {
        return Ok(());
    };
    let mut question = Vec::new();
    if let Some(elicitation) = plan.elicitation.take() {
        question.push(elicitation);
    }
    if let Some(acceptance) = plan.review.take() {
        question.push(acceptance.elicitation);
    }
    // A set whose every question already has an answer was resolved, not withdrawn.
    // Acceptance clears such a review, and retiring it would record a false withdrawal.
    question.retain(|elicitation| {
        elicitation.question_set.questions.iter().any(|item| {
            !elicitation
                .answer
                .iter()
                .any(|answer| answer.question_id == item.id)
        })
    });
    if question.is_empty() {
        return Ok(());
    }
    if plan.state == crate::plan::PlanState::AwaitingInput {
        plan.state = crate::plan::PlanState::Cancelled;
    }
    plan.updated_at_ms = now_ms;
    let latest: Option<String> = transaction.query_row("SELECT payload FROM exchange_record WHERE session_id=?1 AND agent_id=?2 ORDER BY ordinal DESC LIMIT 1", params![session_id,crate::session::HarnessSession::primary_agent_id(session_id)],|row|row.get(0)).optional()?;
    let anchor = latest
        .map(|payload| -> Result<_> {
            let exchange = super::history_message::decode(transaction, &payload)?;
            Ok(crate::plan::ExchangeAnchor::capture(&exchange))
        })
        .transpose()?;
    for elicitation in question {
        let question = elicitation.question_set;
        for item in &question.questions {
            plan.question_ledger.resolve(item, None, now_ms);
            if let Some(resolution) =
                plan.question_ledger
                    .resolution
                    .iter_mut()
                    .find(|resolution| {
                        resolution.question_id == item.id
                            && resolution.kind == crate::plan::PlanQuestionResolutionKind::Withdrawn
                    })
            {
                resolution.response = elicitation
                    .answer
                    .iter()
                    .find(|answer| answer.question_id == item.id)
                    .map(|answer| answer.response.clone());
            }
        }
        let lifecycle = crate::plan::PlanLifecycleRecord {
            id: format!("{plan_id}:withdrawn:{}", question.id),
            session_id: session_id.into(),
            plan_id: plan_id.into(),
            title: plan.title.clone(),
            anchor: anchor.clone(),
            kind: crate::plan::PlanLifecycleKind::QuestionWithdrawn,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: None,
            annotation: Vec::new(),
            question: Some(question),
            answer: Some(reason.into()),
            created_at_ms: now_ms,
        };
        let mut payload = serde_json::to_value(&lifecycle)?;
        payload["schema_version"] = json!(crate::plan::PLAN_SCHEMA_VERSION);
        transaction.execute("INSERT INTO plan_lifecycle_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO NOTHING",params![lifecycle.id,session_id,super::encode(&payload)?])?;
    }
    let mut payload = serde_json::to_value(&plan)?;
    payload["schema_version"] = json!(crate::plan::PLAN_SCHEMA_VERSION);
    transaction.execute(
        "UPDATE plan_record SET payload=?2 WHERE id=?1",
        params![plan.id, super::encode(&payload)?],
    )?;
    Ok(())
}

impl SqliteStore {
    /// Persist an interaction's owned decision set before acknowledging its presentation.
    pub(crate) fn save_interaction_question(
        &mut self,
        exchange: &crate::exchange::Exchange,
        now: i64,
    ) -> Result<()> {
        if !self.uses_event_history() {
            return self.save_exchange(exchange);
        }
        self.verify_committed_exchange(exchange)?;
        let elicitation = exchange
            .elicitation()
            .context("interaction has no decision set")?;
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
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(true))
    }

    /// Persist withdrawal or continuation at the owning interaction's question boundary.
    pub(crate) fn settle_interaction_question(
        &mut self,
        exchange: &crate::exchange::Exchange,
        withdrawal: Option<&str>,
        now: i64,
    ) -> Result<()> {
        if !self.uses_event_history() {
            return self.save_exchange(exchange);
        }
        self.verify_committed_exchange(exchange)?;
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
            anyhow::ensure!(
                super::event_questions::interaction::consume(
                    &transaction,
                    &exchange.session_id,
                    &exchange.id,
                    now
                )?,
                "interaction no longer has an active decision set"
            );
        }
        transaction.commit()?;
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(false))
    }

    /// Verify the detached answer and its current task against the prepared native input.
    pub(in crate::storage) fn verify_required_answer_continuation(
        connection: &Connection,
        session_id: &str,
        exchange_id: &str,
        expected: &crate::question::QuestionRecord,
        submission: &crate::provider::submission::SubmissionRecord,
    ) -> Result<()> {
        use crate::question::{
            QuestionDelivery, QuestionMessageKind, QuestionRequirement, QuestionResolution,
        };
        use crate::task::{Task, TaskStatus};
        use forge_provider_api::{QuestionReplyResponse, forge::TurnKind};

        anyhow::ensure!(
            !connection.is_autocommit(),
            "required answer validation requires an admission transaction"
        );
        let current =
            super::event_questions::record(connection, session_id, &expected.id, i64::MAX)?
                .context("required answer is missing from its originating session")?;
        let QuestionResolution::Answered { message_id, .. } = &current.resolution else {
            anyhow::bail!("required answer is no longer resolved");
        };
        let QuestionResolution::Answered {
            message_id: expected_message,
            ..
        } = &expected.resolution
        else {
            anyhow::bail!("required answer was unresolved when admitted");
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
        anyhow::ensure!(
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
        let cancelled: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event
             WHERE session_id = ?1 AND kind = 'question_runtime_fact'
               AND json_extract(details, '$.kind') = 'execution_cancelled'
               AND json_extract(details, '$.exchange_id') = ?2)",
            params![session_id, exchange_id],
            |row| row.get(0),
        )?;
        anyhow::ensure!(!cancelled, "required answer's exchange was cancelled");
        let task: Option<Task> = Self::event_task_payload(connection, session_id)?
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        anyhow::ensure!(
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
        permit: &crate::exchange::QuestionUpdatePermit<'_>,
        request: &crate::plan::PlanQuestionAnswerRequest,
    ) -> std::result::Result<
        crate::plan::PlanQuestionAnswerCommit,
        crate::plan::PlanQuestionAnswerError,
    > {
        use crate::plan::PlanQuestionAnswerError;
        let session_id = permit.session();
        let admission = self
            .session_admission(session_id)
            .map_err(PlanQuestionAnswerError::State)?;
        admission
            .with_task_mutation(|| Ok(self.commit_question_answer_locked(session_id, request)))
            .map_err(PlanQuestionAnswerError::State)?
    }

    /// Couple the answer, dependent task snapshot, and immutable retry receipt in one transaction.
    fn commit_question_answer_locked(
        &mut self,
        session_id: &str,
        request: &crate::plan::PlanQuestionAnswerRequest,
    ) -> std::result::Result<
        crate::plan::PlanQuestionAnswerCommit,
        crate::plan::PlanQuestionAnswerError,
    > {
        use crate::plan::{PlanQuestionAnswerCommit, PlanQuestionAnswerError, PlanQuestionOwner};
        let identity = request.operation_id();
        let source = request.source_id();
        let encoded = request.encode_receipt()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if super::event_questions::enabled(&transaction)? {
            let files = crate::plan::PlanFileStore::new(&self.data_root, std::path::PathBuf::new())
                .map_err(PlanQuestionAnswerError::State)?;
            let result =
                super::event_questions::answer_plan(&transaction, &files, session_id, request)?;
            transaction.commit()?;
            self.publish_admission(session_id)
                .map_err(PlanQuestionAnswerError::State)?;
            return Ok(result);
        }
        let previous: Option<(String, String)> = transaction
            .query_row(
                "SELECT request,result FROM command_receipt WHERE session_id=?1 AND id=?2",
                params![session_id, identity],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        if let Some((previous, result)) = previous {
            if previous != encoded {
                return Err(PlanQuestionAnswerError::IdentityConflict);
            }
            let result = PlanQuestionAnswerCommit::recover(request, &result)?;
            crate::exchange::SessionPublications::retain_plan_answer(
                &transaction,
                session_id,
                request,
                &result,
            )
            .map_err(|error| PlanQuestionAnswerError::State(error.into()))?;
            transaction.commit()?;
            return Ok(result);
        }

        // Validate captured source and question revisions before changing either owner record.
        let (table, pointer, condition) = match request.owner() {
            PlanQuestionOwner::Interaction => (
                "exchange_record",
                "$.elicitation",
                "json_extract(payload,'$.awaiting_input')=1",
            ),
            PlanQuestionOwner::Plan => (
                "plan_record",
                "$.elicitation",
                "json_extract(payload,'$.state')='awaiting_input'",
            ),
            PlanQuestionOwner::PlanReview => (
                "plan_record",
                REVIEW_ELICITATION_PATH,
                "json_extract(payload,'$.state')='awaiting_review'",
            ),
        };
        let text: Option<String> = transaction.query_row(
            &format!("SELECT json_extract(payload,?3) FROM {table} WHERE session_id=?1 AND id=?2 AND {condition}"),
            params![session_id, source, pointer], |row| row.get(0),
        ).optional()?.flatten();
        let mut elicitation: PlanElicitation =
            serde_json::from_str(&text.ok_or(PlanQuestionAnswerError::TargetMissing)?)?;
        if matches!(request.owner(), PlanQuestionOwner::PlanReview) {
            elicitation.require_review_confirmation();
        }
        apply_plan_response(&mut elicitation, request)?;
        transaction.execute(
            &format!("UPDATE {table} SET payload=json_set(payload,?3,json(?4)) WHERE session_id=?1 AND id=?2"),
            params![session_id, source, pointer, serde_json::to_string(&elicitation)?],
        )?;
        if !matches!(request.owner(), PlanQuestionOwner::Interaction) {
            let plan: crate::plan::PlanRecord =
                super::task::read_record(&transaction, table, source)
                    .map_err(PlanQuestionAnswerError::State)?
                    .ok_or(PlanQuestionAnswerError::TargetMissing)?;
            let active: Option<String> = transaction.query_row(
                "SELECT json_extract(payload,'$.session.active_task') FROM session_record WHERE id=?1", [session_id], |row| row.get(0),
            )?;
            let mut active: Option<crate::task::Task> = active
                .as_deref()
                .map(super::decode)
                .transpose()
                .map_err(PlanQuestionAnswerError::State)?;
            let owns_plan = active.as_ref().is_some_and(|task| matches!(&task.workflow,
                crate::task::WorkflowSnapshot::Plan { plan: current } if current.artifact.id == source));
            if !owns_plan && matches!(request.owner(), PlanQuestionOwner::Plan) {
                return Err(PlanQuestionAnswerError::TargetMissing);
            }
            if let Some(active) = active.as_mut().filter(|_| owns_plan) {
                crate::task::SessionTaskController::apply_plan_answer(active, plan)
                    .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
                transaction.execute(
                    "UPDATE session_record SET payload=json_set(payload,'$.session.active_task',json(?2)) WHERE id=?1",
                    params![session_id, super::encode(active).map_err(PlanQuestionAnswerError::State)?],
                )?;
            }
        }

        // Commit the result with its answer; retry returns this snapshot even after later answers.
        let result = PlanQuestionAnswerCommit::new(request, elicitation)?;
        transaction.execute(
            "INSERT INTO command_receipt(session_id,id,request,result) VALUES(?1,?2,?3,?4)",
            params![
                session_id,
                identity,
                encoded,
                serde_json::to_string(&result)?
            ],
        )?;
        crate::exchange::SessionPublications::retain_plan_answer(
            &transaction,
            session_id,
            request,
            &result,
        )
        .map_err(|error| PlanQuestionAnswerError::State(error.into()))?;
        transaction.commit()?;
        self.publish_admission(session_id)
            .map_err(PlanQuestionAnswerError::State)?;
        Ok(result)
    }

    /// Exercise old JSON fixtures through the same validated transaction used by owner events.
    #[cfg(test)]
    pub(crate) fn answer_question_command(
        &mut self,
        session_id: &str,
        request: &Value,
    ) -> Result<Value> {
        let request = crate::plan::PlanQuestionAnswerRequest::parse(request.clone())?;
        let permit = crate::exchange::QuestionUpdatePermit::for_test(session_id);
        Ok(serde_json::to_value(
            self.commit_question_answer(&permit, &request)?,
        )?)
    }
}

pub(super) fn apply_plan_response(
    elicitation: &mut PlanElicitation,
    request: &crate::plan::PlanQuestionAnswerRequest,
) -> std::result::Result<(), crate::plan::PlanQuestionAnswerError> {
    use crate::plan::PlanQuestionAnswerError;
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
        .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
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
    use crate::session::SessionStore;

    #[test]
    fn streaming_save_skips_unneeded_merge_but_preserves_withdrawals() -> Result<()> {
        let mut connection = rusqlite::Connection::open_in_memory()?;
        connection
            .execute_batch("CREATE TABLE exchange_record(id TEXT PRIMARY KEY,payload TEXT);")?;
        let transaction = connection.transaction()?;
        let incoming = r#"{ "node_list":[], "elicitation":null }"#.to_owned();
        assert_eq!(
            preserve_answers(&transaction, "exchange_record", "id", incoming.clone())?,
            incoming
        );
        transaction.execute(
            "INSERT INTO exchange_record VALUES('id',?1)",
            [r#"{"node_list":[{"kind":"text","text":"question_withdrawn"}]}"#],
        )?;
        assert_eq!(
            preserve_answers(&transaction, "exchange_record", "id", incoming.clone())?,
            incoming
        );
        transaction.execute("UPDATE exchange_record SET payload=?1",
            [r#"{"node_list":[{"id":"withdrawal","kind":"question_withdrawn","question":{"id":"set"}}]}"#])?;
        let restored: Value = serde_json::from_str(&preserve_answers(
            &transaction,
            "exchange_record",
            "id",
            r#"{"node_list":[],"elicitation":{"question_set":{"id":"set"}}}"#.into(),
        )?)?;
        assert!(restored["elicitation"].is_null());
        assert_eq!(restored["awaiting_input"], false);
        assert_eq!(restored["node_list"][0]["id"], "withdrawal");
        Ok(())
    }

    #[test]
    fn answer_receipt_is_atomic_and_preserves_newer_answers() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "workspace"))?;
        let indexed = store.uses_event_history();
        let mut exchange = super::super::test::running_exchange("exchange");
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
        }
        exchange.set_awaiting_input(true);
        exchange.set_elicitation(Some(PlanElicitation::new(serde_json::from_value(json!({
            "id":"set","questions":[{"id":"question","header":"Choice","question":"Which?",
                "options":[{"label":"First","description":"First choice","recommended":true}],
                "allow_freeform":true}]
        }))?)));
        if indexed {
            store.save_interaction_question(&exchange, 31)?;
        }
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 32)?;
        if indexed {
            store.save_event_exchange_close(&exchange)?;
        } else {
            exchange.set_awaiting_input(true);
            store.save_exchange(&exchange)?;
        }
        let request = json!({"operation_id":"answer","target":{"owner":"interaction","id":"exchange",
            "set_id":"set","revision":1},"question_id":"question","response":{"kind":"selected","option":"First"}});
        store.connection.execute_batch(if indexed {
            "CREATE TEMP TRIGGER fail_receipt BEFORE INSERT ON session_event
             WHEN NEW.kind = 'plan_question_answered' BEGIN SELECT RAISE(ABORT,'receipt failed'); END;"
        } else {
            "CREATE TEMP TRIGGER fail_receipt BEFORE INSERT ON command_receipt
             BEGIN SELECT RAISE(ABORT,'receipt failed'); END;"
        })?;
        let failure = store
            .answer_question_command("session", &request)
            .unwrap_err();
        assert!(
            format!("{failure:#}").contains("receipt failed"),
            "{failure:#}"
        );
        assert!(
            store
                .load_exchange("exchange")?
                .unwrap()
                .elicitation()
                .unwrap()
                .answer
                .is_empty()
        );
        store
            .connection
            .execute_batch("DROP TRIGGER fail_receipt")?;
        let result = store.answer_question_command("session", &request)?;
        let mut newer = request.clone();
        newer["operation_id"] = json!("newer");
        newer["answer_order"] = json!(["writer", 2]);
        newer["response"] = json!({"kind":"other","text":"Newer answer"});
        store.answer_question_command("session", &newer)?;
        let mut delayed = request.clone();
        delayed["operation_id"] = json!("delayed");
        delayed["answer_order"] = json!(["writer", 1]);
        let latest = store.answer_question_command("session", &delayed)?;
        assert_eq!(
            latest["active_elicitation"]["elicitation"]["answer"][0]["response"]["text"],
            "Newer answer"
        );
        if indexed {
            let failure = store.save_interaction_question(&exchange, 33).unwrap_err();
            assert!(format!("{failure:#}").contains("interaction question revision changed"));
        } else {
            store.save_exchange(&exchange)?;
        }
        let retained = store
            .load_exchange("exchange")?
            .context("answer lost its original owner")?;
        let answers = &retained
            .elicitation()
            .context("answer lost its decision set")?
            .answer;
        assert_eq!(answers.len(), 1);
        assert!(matches!(
            &answers[0].response, crate::plan::PlanQuestionResponse::Other { text }
            if text == "Newer answer"
        ));
        let mut reopened = SqliteStore::open(root.path())?;
        assert_eq!(
            reopened.answer_question_command("session", &request)?,
            result
        );
        let mut changed = request.clone();
        changed["response"] = json!({"kind":"other","text":"Different"});
        assert!(
            reopened
                .answer_question_command("session", &changed)
                .is_err()
        );
        exchange.set_elicitation(None);
        exchange.set_awaiting_input(false);
        store.settle_interaction_question(&exchange, None, 34)?;
        assert_eq!(
            reopened.answer_question_command("session", &request)?,
            result
        );
        let mut stale = request;
        stale["operation_id"] = json!("late");
        assert!(reopened.answer_question_command("session", &stale).is_err());
        Ok(())
    }
    #[test]
    fn indexed_interaction_retains_its_wait_and_exact_answer_after_reopen() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open_event_history(root.path())?;
        store.save_session(&super::super::test::session("session", "workspace"))?;
        let mut exchange = super::super::test::running_exchange("exchange");
        store.save_event_exchange_opening(&exchange)?;
        exchange.set_awaiting_input(true);
        exchange.set_elicitation(Some(PlanElicitation::new(serde_json::from_value(json!({
            "id":"set","questions":[{"id":"question","header":"Choice","question":"Which?",
                "options":[{"label":"First","description":"First choice","recommended":true}],
                "allow_freeform":true}]
        }))?)));
        store.save_interaction_question(&exchange, 2)?;
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 3)?;
        store.save_event_exchange_close(&exchange)?;
        drop(store);

        let mut reopened = SqliteStore::open_event_history(root.path())?;
        let pending = reopened
            .pending_exchange("session")?
            .context("the closed exchange lost its decision set")?;
        assert!(pending.awaiting_input());
        assert_eq!(pending.state(), crate::exchange::ExchangeState::Complete);
        let request = json!({"operation_id":"answer","target":{"owner":"interaction","id":"exchange",
            "set_id":"set","revision":1},"question_id":"question","response":{"kind":"selected","option":"First"}});
        let stale = json!({"operation_id":"stale","target":{"owner":"interaction","id":"exchange",
            "set_id":"set","revision":2},"question_id":"question","response":{"kind":"selected","option":"First"}});
        assert!(reopened.answer_question_command("session", &stale).is_err());
        let answered = reopened.answer_question_command("session", &request)?;
        assert_eq!(
            reopened
                .latest_exchange_elicitation("session")?
                .context("the answer lost its waiting action")?
                .1
                .answer
                .len(),
            1
        );
        reopened.settle_interaction_question(&pending, None, 5)?;
        assert!(reopened.pending_exchange("session")?.is_none());
        assert_eq!(
            reopened.answer_question_command("session", &request)?,
            answered
        );
        Ok(())
    }
}
