use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::exchange::{
    AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeNode, ExchangeResumePredecessor,
    InputConsumption, InputSourceAnchor, InputSourceGap, MessageUpdate, NativeInputHistoryEdit,
    NativeInputSourceEdit,
};

use super::{SqliteStore, history_message, history_order};

impl SqliteStore {
    /// Commit a nonstructural resume and its restarted steering receipts together.
    pub(crate) fn save_resumed_exchange(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
    ) -> Result<()> {
        use crate::exchange::ExchangeState;

        ensure!(
            exchange.state() == ExchangeState::Running && exchange.elicitation().is_none(),
            "addressed resume requires an open exchange without elicitation"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_exchange_resume(exchange, previous);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let source_tail = exchange
            .source_node_count()
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(ExchangeNode::id);
        let updated = transaction.execute(
            "UPDATE exchange_record SET payload=CASE WHEN ?11 IS NULL
               THEN json_remove(json_set(payload,'$.awaiting_input',json(?9),
                                              '$.approval_mode',json(?10)),'$.input_message_id')
               ELSE json_set(payload,'$.awaiting_input',json(?9),
                                     '$.approval_mode',json(?10),'$.input_message_id',?11) END
             WHERE id=?1 AND session_id=?2 AND agent_id=?3 AND ordinal=?4
               AND json_extract(payload,'$.state')=json_extract(?5,'$')
               AND json_extract(payload,'$.awaiting_input') IS ?6
               AND json_extract(payload,'$.approval_mode') IS json_extract(?7,'$')
               AND json_extract(payload,'$.input_message_id') IS ?8
               AND json_extract(payload,'$.elicitation') IS NULL
               AND EXISTS(SELECT 1 FROM exchange_source_order WHERE exchange_id=?1 AND last_node IS ?12)",
            params![
                exchange.id, exchange.session_id, exchange.agent_id, i64::try_from(exchange.ordinal)?,
                super::encode(&ExchangeState::Running)?, previous.awaiting_input,
                super::encode(&previous.approval)?, previous.input_id,
                super::encode(&exchange.awaiting_input())?, super::encode(&exchange.approval_mode)?,
                exchange.input_message_id, source_tail,
            ],
        )?;
        ensure!(updated == 1, "resume lost its durable exchange predecessor");
        for (id, before) in &previous.steering {
            write_restarted_steering(
                &transaction,
                exchange,
                id,
                before.as_ref(),
                previous.submission,
            )?;
        }
        super::tool_output::resume_clock(&transaction, exchange, previous)?;
        transaction.commit()?;
        self.publish_admission_exchange(&exchange.session_id, &exchange.id, Some(false))
    }

    /// Check the original input row before reporting a repeated acceptance as presented.
    pub(crate) fn has_durable_input_acceptance(
        &self,
        exchange: &Exchange,
        input_id: &str,
        receipt: &forge_provider_api::SubmissionId,
    ) -> Result<bool> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if Self::uses_event_prompts(&self.connection)? {
            return Ok(Self::has_event_prompt_acceptance(
                &self.connection,
                &exchange.session_id,
                &exchange.id,
                input_id,
                receipt,
            )? || Self::has_event_generated_acceptance(
                &self.connection,
                &exchange.session_id,
                input_id,
                receipt,
            )?);
        }
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT source.payload
             FROM exchange_source_node AS source
             JOIN exchange_record AS owner ON owner.id=source.exchange_id
             WHERE source.exchange_id=?1 AND source.node_id=?2
               AND owner.session_id=?3 AND owner.agent_id=?4",
                params![
                    exchange.id,
                    input_id,
                    exchange.session_id,
                    exchange.agent_id
                ],
                |row| row.get(0),
            )
            .optional()?;
        let Some(payload) = payload else {
            ensure!(
                exchange
                    .input_node(input_id)
                    .is_some_and(|prompt| prompt.submission_id.as_ref() == Some(receipt)),
                "in-memory input has a conflicting acceptance receipt"
            );
            return Ok(false);
        };
        let node: ExchangeNode = super::decode(&payload)?;
        ensure!(
            matches!(&node, ExchangeNode::ExchangeInput { prompt }
                if prompt.id == input_id && prompt.submission_id.as_ref() == Some(receipt)),
            "retained input has a conflicting acceptance receipt"
        );
        Ok(true)
    }

    /// Commit a native user message and the exact input rows it proves were consumed.
    pub(crate) fn save_addressed_native_input(
        &mut self,
        exchange: &Exchange,
        input: Option<(&MessageUpdate, &NativeInputHistoryEdit)>,
    ) -> Result<bool> {
        let Some((update, edit)) = input else {
            return Ok(false);
        };
        let (address, item) = update.address();
        let turn = exchange
            .turn_by_address(address)
            .context("native input has no original turn")?;
        let message = turn
            .provider_message(item)
            .context("native input has no recorded message")?;
        ensure!(
            message.kind() == crate::turn::MessageKind::User,
            "native input changed message kind"
        );

        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if Self::uses_event_prompts(&self.connection)? {
            use crate::provider::ScopeOwner;

            let Some(receipt) = message.submission_id() else {
                return Ok(false);
            };
            let record = Self::event_prompt_receipt(&self.data_root, receipt)?;
            ensure!(
                record.request.owner()? == address.scope.owner()
                    && record
                        .steering_target()
                        .is_none_or(|(scope, _)| scope == &address.scope),
                "native input echo belongs to another invocation owner"
            );
            let is_user_steering = record.is_user_input()
                && record.steering_target().is_some_and(|(_, delivery)| {
                    delivery == crate::provider::session_execution::AcceptedInputDelivery::Steering
                });
            // A source move already proves consumption of an acknowledged input. A native echo
            // that merely reserves a source slot still waits for the original acceptance path.
            let consumed = matches!(update, MessageUpdate::Completed(_))
                || is_user_steering
                    && matches!(
                        &edit.source,
                        Some(NativeInputSourceEdit::MoveConsumed { .. })
                    );
            let input_id = record
                .input_message_id
                .as_deref()
                .filter(|_| consumed && record.is_user_input() && record.task_receipt.is_none());
            let now = crate::broker::Clock::now_ms(&crate::broker::SystemClock);
            let transaction = self
                .connection
                .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            super::event_store::commit_message(&transaction, exchange, now, update)?;
            if is_user_steering && let Some(source) = &edit.source {
                let follow_up_at_ms = match source {
                    NativeInputSourceEdit::Append {
                        id,
                        follows_response,
                        ..
                    } => exchange
                        .follow_up_anchors
                        .get(id)
                        .copied()
                        .filter(|_| *follows_response),
                    NativeInputSourceEdit::MoveConsumed { id, .. } => exchange
                        .input_node(id)
                        .and_then(|prompt| prompt.follow_up_at_ms),
                };
                super::event_store::retain_steering_source_slot(
                    &transaction,
                    &exchange.session_id,
                    &address.scope,
                    receipt,
                    message.id(),
                    now,
                    follow_up_at_ms,
                )?;
            }
            if !edit.restarted.is_empty() {
                Self::consume_event_restarted_steering(
                    &transaction,
                    exchange,
                    &address.scope,
                    &record,
                    &edit.restarted,
                    now,
                )?;
            }
            if let Some(input_id) = input_id {
                if let Some(NativeInputSourceEdit::MoveConsumed { id, .. }) = &edit.source {
                    ensure!(input_id == id, "native input moved an unrelated prompt");
                }
                let id = crate::exchange::command::InputId::new(input_id)?;
                if !Self::retain_event_generated_acceptance(
                    &transaction,
                    &address.scope,
                    &record,
                    input_id,
                    true,
                )? {
                    Self::retain_event_prompt_acceptance(
                        &transaction,
                        &address.scope,
                        &record,
                        &id,
                        true,
                        now,
                    )?;
                }
            }
            transaction.commit()?;
            return Ok(true);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let ordinal = history_order::next_native_item_ordinal(&transaction, exchange, turn)?;
        match update {
            MessageUpdate::Started(_) => {
                history_order::insert_native_message(
                    &transaction,
                    exchange,
                    turn,
                    message,
                    ordinal,
                )?;
            }
            MessageUpdate::Appended(append) => {
                history_message::append_message(&transaction, &exchange.id, append)?;
            }
            MessageUpdate::Completed(_) => {
                history_message::write_message_lifecycle(
                    &transaction,
                    exchange,
                    turn,
                    message,
                    update,
                )?;
            }
            MessageUpdate::Classified(_) => {
                anyhow::bail!("native input cannot change classification")
            }
        }

        for id in &edit.restarted {
            let submission = message
                .submission_id()
                .context("restarted input has no native submission")?;
            consume_input(
                &transaction,
                &exchange.id,
                exchange
                    .input_node(id)
                    .context("consumed steering has no canonical row")?,
                InputProof::Restarted(submission),
            )?;
        }
        match &edit.source {
            Some(NativeInputSourceEdit::Append {
                id,
                predecessor,
                follows_response,
            }) => {
                let node = exchange
                    .source_node(
                        exchange
                            .source_node_count()
                            .checked_sub(1)
                            .context("missing native source tail")?,
                    )
                    .filter(|node| node.id() == id)
                    .context("native source edit changed its append position")?;
                history_order::append_exchange_source(
                    &transaction,
                    exchange,
                    node,
                    predecessor.as_deref(),
                )?;
                if *follows_response {
                    let at = exchange
                        .follow_up_anchors
                        .get(id)
                        .context("native follow-up has no observed time")?;
                    write_follow_up_marker(&transaction, exchange, id, *at)?;
                }
            }
            Some(NativeInputSourceEdit::MoveConsumed {
                id,
                before,
                after,
                tail,
            }) => {
                let submission = message
                    .submission_id()
                    .context("consumed input has no native submission")?;
                consume_input(
                    &transaction,
                    &exchange.id,
                    exchange
                        .input_node(id)
                        .context("consumed steering has no canonical row")?,
                    InputProof::Original {
                        submission,
                        invocation: &address.scope,
                    },
                )?;
                move_to_tail(
                    &transaction,
                    &exchange.id,
                    id,
                    before.as_deref(),
                    after.as_deref(),
                    tail,
                )?;
            }
            None if !edit.restarted.is_empty() => {
                let changed = transaction.execute(
                    "UPDATE exchange_source_order SET revision=revision+1 WHERE exchange_id=?1",
                    [&exchange.id],
                )?;
                ensure!(changed == 1, "restarted input has no durable source owner");
            }
            None => {}
        }
        history_order::advance_observed_elapsed(
            &transaction,
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
        )?;
        transaction.commit()?;
        Ok(true)
    }

    /// Commit an accepted input at its prepared source position before applying it in memory.
    pub(crate) fn save_addressed_input_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        edit: AcceptedInputSourceEdit<'_>,
        now_ms: i64,
    ) -> Result<()> {
        if Self::uses_event_prompts(&self.connection)? {
            return self.save_indexed_input_acceptance_at(
                exchange,
                scope,
                receipt,
                prompt,
                Some(edit),
                now_ms,
            );
        }
        self.verify_addressed_input_acceptance(exchange, scope, receipt, prompt)?;
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let retained: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_record
             WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
            params![exchange.id, exchange.session_id, exchange.agent_id],
            |row| row.get(0),
        )?;
        ensure!(retained, "accepted input has no original durable owner");
        retain_accepted_input(&transaction, exchange, scope, receipt, prompt, edit)?;
        release_accepted_input_wait(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Retain exact indexed acceptance and release its child wait in one commit.
    pub(crate) fn save_indexed_input_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        now_ms: i64,
    ) -> Result<()> {
        self.save_indexed_input_acceptance_at(exchange, scope, receipt, prompt, None, now_ms)
    }

    fn save_indexed_input_acceptance_at(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        edit: Option<AcceptedInputSourceEdit<'_>>,
        now_ms: i64,
    ) -> Result<()> {
        self.verify_addressed_input_acceptance(exchange, scope, receipt, prompt)?;
        let record = Self::event_prompt_receipt(&self.data_root, receipt)?;
        let id = crate::exchange::command::InputId::new(&prompt.id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        if !Self::retain_event_generated_acceptance(
            &transaction,
            scope,
            &record,
            id.as_str(),
            prompt.consumption.is_consumed(),
        )? {
            if !record.is_user_input() && record.request.input.turn().is_question_response() {
                use crate::provider::ScopeOwner;
                use crate::provider::submission::SubmissionState;

                // The question ledger owns the transcript rows for outbox replies.
                ensure!(
                    record.input_message_id.as_deref() == Some(id.as_str())
                        && record.request.owner()? == scope.owner()
                        && record
                            .steering_target()
                            .is_some_and(|(target, _)| target == scope)
                        && (matches!(record.delivery, SubmissionState::Accepted { .. })
                            || prompt.consumption.is_consumed()
                                && matches!(record.delivery, SubmissionState::Sending { .. })),
                    "question reply acceptance does not match its delivery receipt",
                );
                super::event_store::release_accepted_input_wait(&transaction, exchange, now_ms)?;
                transaction.commit()?;
                return Ok(());
            }
            let dispatch = edit
                .filter(|_| {
                    record.steering_target().is_some_and(|(_, delivery)| {
                delivery == crate::provider::session_execution::AcceptedInputDelivery::TurnPrompt
            })
                })
                .map(|edit| {
                    super::event_store::dispatch_source(
                        &transaction,
                        exchange,
                        scope,
                        edit,
                        prompt.follow_up_at_ms,
                    )
                })
                .transpose()?;
            Self::retain_event_prompt_acceptance_at(
                &transaction,
                scope,
                &record,
                &id,
                prompt.consumption.is_consumed(),
                dispatch,
                now_ms,
            )?;
        }
        super::event_store::release_accepted_input_wait(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(())
    }

    fn verify_addressed_input_acceptance(
        &self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
    ) -> Result<()> {
        use crate::provider::ScopeOwner;

        let owner = scope.owner();
        ensure!(
            scope.exchange_id.as_str() == exchange.id
                && owner.session_id().as_str() == exchange.session_id
                && owner.agent_id().as_str() == exchange.agent_id,
            "accepted input crosses original ownership"
        );
        ensure!(
            prompt.submission_id.as_ref() == Some(receipt),
            "addressed acceptance must belong to the receipt"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        Ok(())
    }

    /// Commit a task-start row and its wait release against the original exchange.
    pub(crate) fn save_task_start_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        event: &crate::timeline::SessionEventRecord,
        review_only: bool,
    ) -> Result<bool> {
        use crate::provider::ScopeOwner;
        use crate::timeline::{SessionEventKind, TimelineOwner};

        let owner = scope.owner();
        ensure!(
            scope.exchange_id.as_str() == exchange.id
                && owner.session_id().as_str() == exchange.session_id
                && owner.agent_id().as_str() == exchange.agent_id
                && event.session_id == exchange.session_id
                && event.owner == TimelineOwner::exchange(exchange),
            "accepted task start crosses original ownership"
        );
        let SessionEventKind::TaskStarted { start, prompt } = &event.detail else {
            anyhow::bail!("accepted task start has different event content");
        };
        if self.uses_event_history() {
            return self.save_event_task_start_acceptance(exchange, scope, event, review_only);
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let durable_owner: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
            params![exchange.id, exchange.session_id, exchange.agent_id],
            |row| row.get(0),
        )?;
        ensure!(
            durable_owner,
            "accepted task start has no original durable exchange"
        );
        let existing: Option<String> = transaction
            .query_row(
                "SELECT payload FROM session_event_record WHERE id=?1",
                [&event.id],
                |row| row.get(0),
            )
            .optional()?;
        if let Some(existing) = existing {
            let existing: crate::timeline::SessionEventRecord = super::decode(&existing)?;
            ensure!(
                existing.session_id == event.session_id
                    && existing.owner.session_id() == exchange.session_id
                    && existing.owner.exchange_id() == Some(exchange.id.as_str()),
                "task entry identity was reused for another owner"
            );
            ensure!(
                matches!(existing.detail,
                    SessionEventKind::TaskStarted { start: previous, prompt: previous_prompt }
                    if &previous == start && &previous_prompt == prompt),
                "task entry identity was reused for different content"
            );
            return Ok(false);
        }
        let predecessor = exchange
            .source_node_count()
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(ExchangeNode::id);
        let durable_predecessor: Option<String> = transaction
            .query_row(
                "SELECT last_node FROM exchange_source_order WHERE exchange_id=?1",
                [&exchange.id],
                |row| row.get(0),
            )
            .context("accepted task start has no durable source order")?;
        ensure!(
            durable_predecessor.as_deref() == predecessor,
            "task start disagrees with its durable source boundary"
        );
        release_accepted_input_wait(&transaction, exchange, event.created_at_ms)?;
        if !review_only {
            Self::write_session_event(&transaction, event)?;
        }
        transaction.commit()?;
        Ok(true)
    }
}

fn release_accepted_input_wait(
    connection: &Connection,
    exchange: &Exchange,
    now_ms: i64,
) -> Result<()> {
    let elapsed = exchange.elapsed(now_ms);
    if exchange.metrics.waiting_for_agent() {
        let remaining = remove_agent_wait(connection, exchange)?;
        super::tool_output::release_non_tool_blocker(connection, &exchange.id, remaining, elapsed)
    } else {
        history_order::advance_observed_elapsed(
            connection,
            &exchange.id,
            elapsed.max(exchange.metrics.observed_elapsed_ms),
        )
    }
}

fn remove_agent_wait(connection: &Connection, exchange: &Exchange) -> Result<usize> {
    let (index, remaining): (Option<i64>, i64) = connection.query_row(
        "SELECT CASE WHEN count(*) FILTER (WHERE value='agent_wait' AND type='text')=1
                     THEN min(key) FILTER (WHERE value='agent_wait' AND type='text') END,
                count(*) FILTER (WHERE type='text' AND substr(value,1,5)<>'tool:' AND value<>'agent_wait')
         FROM exchange_record AS owner,json_each(owner.payload,'$.metrics.blocker')
         WHERE owner.id=?1 AND owner.session_id=?2 AND owner.agent_id=?3
           AND json_type(owner.payload,'$.metrics.blocker')='array'",
        params![exchange.id, exchange.session_id, exchange.agent_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    let index = usize::try_from(
        index.context("accepted input has no exact durable agent wait to release")?,
    )?;
    let path = format!("$.metrics.blocker[{index}]");
    let updated = connection.execute(
        "UPDATE exchange_record SET payload=json_remove(payload,?4)
         WHERE id=?1 AND session_id=?2 AND agent_id=?3
           AND json_extract(payload,?4)='agent_wait' AND json_type(payload,?4)='text'",
        params![exchange.id, exchange.session_id, exchange.agent_id, path],
    )?;
    ensure!(
        updated == 1,
        "durable agent wait changed before input acceptance"
    );
    Ok(usize::try_from(remaining)?)
}

/// Apply a prepared input edit within its owning history transaction.
pub(super) fn retain_accepted_input(
    connection: &Connection,
    exchange: &Exchange,
    scope: &forge_provider_api::InvocationScope,
    receipt: &forge_provider_api::SubmissionId,
    prompt: &ExchangeInput,
    edit: AcceptedInputSourceEdit<'_>,
) -> Result<()> {
    let node = ExchangeNode::ExchangeInput {
        prompt: prompt.clone(),
    };
    let gap = match edit {
        AcceptedInputSourceEdit::Insert(gap) => gap,
        AcceptedInputSourceEdit::Replace {
            anchor,
            destination,
        } => {
            unlink_input_anchor(connection, exchange, scope, receipt, &anchor)?;
            destination.unwrap_or(anchor.adjacent)
        }
    };
    insert_input_source(connection, exchange, &node, gap)
}

fn insert_input_source(
    connection: &Connection,
    exchange: &Exchange,
    node: &ExchangeNode,
    gap: InputSourceGap<'_>,
) -> Result<()> {
    if gap.next.is_none() {
        return history_order::append_exchange_source(connection, exchange, node, gap.previous);
    }
    let inserted = connection.execute(
        "INSERT INTO exchange_source_node(exchange_id,node_id,next_node,kind,payload)
         SELECT ?1,?2,?3,'source',?4
         WHERE EXISTS(SELECT 1 FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?3)",
        params![exchange.id, node.id(), gap.next, super::encode(node)?],
    )?;
    ensure!(inserted == 1, "accepted input lost its durable successor");
    change_source_link(
        connection,
        &exchange.id,
        gap.previous,
        gap.next,
        Some(node.id()),
    )?;
    let updated = connection.execute(
        "UPDATE exchange_source_order SET revision=revision+1 WHERE exchange_id=?1",
        [&exchange.id],
    )?;
    ensure!(updated == 1, "accepted input lost its durable source owner");
    Ok(())
}

fn unlink_input_anchor(
    connection: &Connection,
    exchange: &Exchange,
    scope: &forge_provider_api::InvocationScope,
    receipt: &forge_provider_api::SubmissionId,
    anchor: &InputSourceAnchor<'_>,
) -> Result<()> {
    let ExchangeNode::TurnContent {
        turn_id,
        item: crate::turn::TurnItem::Message { id },
        ..
    } = anchor.node
    else {
        anyhow::bail!("accepted input anchor changed native kind");
    };
    let anchor_id = anchor.node.id();
    let deleted = connection.execute(
        "DELETE FROM exchange_source_node
         WHERE exchange_id=?1 AND node_id=?2 AND kind='item' AND next_node IS ?3 AND turn_id=?4
           AND EXISTS(SELECT 1 FROM exchange_message AS message
                      JOIN exchange_turn_address AS owner
                        ON owner.exchange_id=message.exchange_id AND owner.turn_id=message.turn_id
                      WHERE message.exchange_id=?1 AND message.turn_id=?4 AND message.message_id=?5
                        AND message.item_id=exchange_source_node.native_id
                        AND json_extract(message.payload,'$.content.content')='user'
                        AND json_extract(message.payload,'$.content.submission_id')=?6
                        AND owner.session_id=?7 AND owner.agent_id=?8 AND owner.invocation_thread=?9
                        AND owner.invocation_exchange=?10 AND owner.invocation_turn=?11)",
        params![
            exchange.id,
            anchor_id,
            anchor.adjacent.next,
            turn_id,
            id,
            receipt.as_str(),
            exchange.session_id,
            exchange.agent_id,
            scope.thread_id.as_str(),
            scope.exchange_id.as_str(),
            scope.turn_id.as_str()
        ],
    )?;
    ensure!(
        deleted == 1,
        "accepted input anchor disagrees with its durable receipt or successor"
    );
    let previous = anchor.adjacent.previous;
    let next = anchor.adjacent.next;
    if previous.is_none() && next.is_none() {
        let updated = connection.execute(
            "UPDATE exchange_source_order SET first_node=NULL,last_node=NULL
             WHERE exchange_id=?1 AND first_node=?2 AND last_node=?2",
            params![exchange.id, anchor_id],
        )?;
        ensure!(updated == 1, "accepted input lost its sole durable anchor");
    } else {
        change_source_link(connection, &exchange.id, previous, Some(anchor_id), next)?;
    }
    if previous.is_some() && next.is_none() {
        let updated = connection.execute(
            "UPDATE exchange_source_order SET last_node=?3 WHERE exchange_id=?1 AND last_node=?2",
            params![exchange.id, anchor_id, previous],
        )?;
        ensure!(updated == 1, "accepted input anchor lost its durable tail");
    }
    if let Some(at) = anchor.follow_up_at_ms {
        let updated = connection.execute(
            "UPDATE exchange_record
             SET payload=json_set(payload,'$.follow_up_anchors',
                 json_patch(json_extract(payload,'$.follow_up_anchors'),json_object(?4,NULL)))
             WHERE id=?1 AND session_id=?2 AND agent_id=?3
               AND EXISTS(SELECT 1 FROM json_each(payload,'$.follow_up_anchors') WHERE key=?4 AND value=?5)",
            params![exchange.id, exchange.session_id, exchange.agent_id, anchor_id, at],
        )?;
        ensure!(
            updated == 1,
            "accepted input anchor lost its durable follow-up marker"
        );
    }
    Ok(())
}

fn change_source_link(
    connection: &Connection,
    exchange_id: &str,
    previous: Option<&str>,
    expected: Option<&str>,
    next: Option<&str>,
) -> Result<()> {
    let updated = match previous {
        Some(previous) => connection.execute(
            "UPDATE exchange_source_node SET next_node=?4 WHERE exchange_id=?1 AND node_id=?2 AND next_node IS ?3",
            params![exchange_id, previous, expected, next],
        )?,
        None => connection.execute(
            "UPDATE exchange_source_order SET first_node=?3 WHERE exchange_id=?1 AND first_node IS ?2",
            params![exchange_id, expected, next],
        )?,
    };
    ensure!(
        updated == 1,
        "accepted input disagrees with the durable predecessor"
    );
    Ok(())
}

fn write_follow_up_marker(
    connection: &Connection,
    exchange: &Exchange,
    anchor: &str,
    at: i64,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE exchange_record
         SET payload=json_set(payload,'$.follow_up_anchors',
             json_patch(coalesce(json_extract(payload,'$.follow_up_anchors'),'{}'),json_object(?4,?5)))
         WHERE id=?1 AND session_id=?2 AND agent_id=?3
           AND (json_type(payload,'$.follow_up_anchors') IS NULL OR json_type(payload,'$.follow_up_anchors')='object')
           AND NOT EXISTS(SELECT 1 FROM json_each(payload,'$.follow_up_anchors') WHERE key=?4)",
        params![exchange.id, exchange.session_id, exchange.agent_id, anchor, at],
    )?;
    ensure!(
        changed == 1,
        "native follow-up marker disagrees with its original durable owner"
    );
    Ok(())
}

fn write_restarted_steering(
    connection: &Connection,
    exchange: &Exchange,
    id: &str,
    before: Option<&forge_provider_api::SubmissionId>,
    submission: &forge_provider_api::SubmissionId,
) -> Result<()> {
    let canonical = exchange
        .input_node(id)
        .context("restart lost its input owner")?;
    let previous: String = connection.query_row(
        "SELECT payload FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2 AND kind='source'",
        params![exchange.id, id],
        |row| row.get(0),
    ).context("restart lost its durable input row")?;
    let mut node: ExchangeNode = super::decode(&previous)?;
    let ExchangeNode::ExchangeInput { prompt } = &mut node else {
        anyhow::bail!("restart input changed its durable source kind");
    };
    ensure!(
        prompt.restarted_submission.as_ref() == before,
        "restart lost its input receipt predecessor"
    );
    prompt.restarted_submission = Some(submission.clone());
    ensure!(
        crate::codec::to_value(prompt)? == crate::codec::to_value(canonical)?,
        "restart changed unrelated steering data"
    );
    let updated = connection.execute(
        "UPDATE exchange_source_node SET payload=?3
         WHERE exchange_id=?1 AND node_id=?2 AND payload=?4",
        params![exchange.id, id, super::encode(&node)?, previous],
    )?;
    ensure!(updated == 1, "durable steering changed before restart");
    Ok(())
}

enum InputProof<'input> {
    Original {
        submission: &'input forge_provider_api::SubmissionId,
        invocation: &'input forge_provider_api::InvocationScope,
    },
    Restarted(&'input forge_provider_api::SubmissionId),
}

pub(super) fn confirm_restarted_inputs(
    connection: &Connection,
    exchange: &Exchange,
    submission: &forge_provider_api::SubmissionId,
) -> Result<bool> {
    let mut inputs = exchange.restarted_steering_inputs(submission).peekable();
    if inputs.peek().is_none() {
        return Ok(false);
    }
    for input in inputs {
        let mut consumed = input.clone();
        consumed.consumption = InputConsumption::Consumed;
        consumed.restarted_submission = None;
        consume_input(
            connection,
            &exchange.id,
            &consumed,
            InputProof::Restarted(submission),
        )?;
    }
    let changed = connection.execute(
        "UPDATE exchange_source_order SET revision=revision+1 WHERE exchange_id=?1",
        [&exchange.id],
    )?;
    ensure!(changed == 1, "restarted input has no durable source owner");
    Ok(true)
}

fn consume_input(
    connection: &Connection,
    exchange_id: &str,
    canonical: &ExchangeInput,
    proof: InputProof<'_>,
) -> Result<()> {
    let id = &canonical.id;
    let previous: String = connection.query_row(
        "SELECT payload FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2 AND kind='source'",
        params![exchange_id, id],
        |row| row.get(0),
    ).context("consumed steering has no durable source row")?;
    let mut node: ExchangeNode = super::decode(&previous)?;
    let ExchangeNode::ExchangeInput { prompt } = &mut node else {
        anyhow::bail!("consumed steering changed source kind");
    };
    match proof {
        InputProof::Original {
            submission,
            invocation,
        } => {
            ensure!(
                prompt.submission_id.as_ref() == Some(submission)
                    && matches!(&prompt.consumption, InputConsumption::AwaitingConsumption { invocation: owner } if owner == invocation),
                "durable steering has a conflicting original submission"
            );
            prompt.follow_up_at_ms = canonical.follow_up_at_ms;
        }
        InputProof::Restarted(submission) => {
            ensure!(
                prompt.restarted_submission.as_ref() == Some(submission),
                "durable steering has a conflicting replacement submission"
            );
            prompt.restarted_submission = None;
        }
    }
    prompt.consumption = InputConsumption::Consumed;
    ensure!(
        crate::codec::to_value(prompt)? == crate::codec::to_value(canonical)?,
        "native evidence changed unrelated steering data"
    );
    let changed = connection.execute(
        "UPDATE exchange_source_node SET payload=?3 WHERE exchange_id=?1 AND node_id=?2 AND payload=?4",
        params![exchange_id, id, super::encode(&node)?, previous],
    )?;
    ensure!(changed == 1, "durable steering changed before consumption");
    Ok(())
}

fn move_to_tail(
    connection: &Connection,
    exchange: &str,
    id: &str,
    before: Option<&str>,
    after: Option<&str>,
    tail: &str,
) -> Result<()> {
    let (first, last): (Option<String>, Option<String>) = connection.query_row(
        "SELECT first_node,last_node FROM exchange_source_order WHERE exchange_id=?1",
        [exchange],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    ensure!(
        last.as_deref() == Some(tail)
            && ((tail == id) == after.is_none())
            && (before.is_some() || first.as_deref() == Some(id)),
        "durable steering source endpoints changed before consumption"
    );
    if id == tail
        && let Some(before) = before
    {
        let previous: Option<String> = connection.query_row(
            "SELECT next_node FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2",
            params![exchange, before],
            |row| row.get(0),
        )?;
        ensure!(
            previous.as_deref() == Some(id),
            "durable steering tail changed its predecessor"
        );
    }
    let moved = connection.execute(
        "UPDATE exchange_source_node SET next_node=NULL
         WHERE exchange_id=?1 AND node_id=?2 AND next_node IS ?3",
        params![exchange, id, after],
    )?;
    ensure!(
        moved == 1,
        "durable steering has a conflicting source successor"
    );
    if id != tail {
        if let Some(before) = before {
            let changed = connection.execute(
                "UPDATE exchange_source_node SET next_node=?4 WHERE exchange_id=?1 AND node_id=?2 AND next_node=?3",
                params![exchange, before, id, after],
            )?;
            ensure!(
                changed == 1,
                "durable steering has a conflicting source predecessor"
            );
        }
        let linked = connection.execute(
            "UPDATE exchange_source_node SET next_node=?3 WHERE exchange_id=?1 AND node_id=?2 AND next_node IS NULL",
            params![exchange, tail, id],
        )?;
        ensure!(
            linked == 1,
            "durable steering cannot follow its source tail"
        );
    }
    let first = if id != tail && before.is_none() {
        after
    } else {
        first.as_deref()
    };
    let changed = connection.execute(
        "UPDATE exchange_source_order SET first_node=?2,last_node=?3,revision=revision+1
         WHERE exchange_id=?1 AND last_node=?4",
        params![exchange, first, id, tail],
    )?;
    ensure!(changed == 1, "durable steering changed its source tail");
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::InputIntent;
    use crate::provider::session_execution::AcceptedInputDelivery;
    use crate::session::SessionStore;
    use crate::storage::database::legacy_fixture;
    use forge_provider_api::{
        AgentMessageRole, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageCompletion,
        MessageItemEvent, MessageOutcome, ProviderEvent, SubmissionId, UserMessageStart,
    };

    #[test]
    fn early_native_follow_up_commits_marker_with_message_and_source() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = legacy_fixture::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("follow.up-\"");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let response = crate::turn::test_support::message(
            &address,
            "response",
            Some(AgentMessageRole::Response),
            "answer",
        );
        let completion =
            crate::turn::test_support::message_completed(&address, "response", "answer");
        assert!(exchange.observe_event(&response, 11)?);
        assert!(exchange.observe_event(&completion, 12)?);
        store.save_exchange(&exchange)?;
        let prior = store
            .load_exchange(&exchange.id)?
            .context("retained response")?;

        let submission = SubmissionId::try_from("follow-up")?;
        let observed = exchange.observe_provider_evidence(
            &address.scope.clone().into(),
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new("early")?,
                event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                    text: "next".into(),
                    submission_id: Some(submission.clone()),
                })),
            },
            13,
            Vec::new(),
        )?;
        let edits = observed
            .message
            .as_ref()
            .zip(observed.native_input.as_ref());
        let Some(NativeInputSourceEdit::Append {
            id,
            follows_response: true,
            ..
        }) = observed
            .native_input
            .as_ref()
            .and_then(|edit| edit.source.as_ref())
        else {
            anyhow::bail!("early echo did not mark a follow-up");
        };
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_follow_up_marker BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'marker failed'); END;",
        )?;
        let error = store
            .save_addressed_native_input(&exchange, edits)
            .unwrap_err();
        assert!(format!("{error:#}").contains("marker failed"));
        let failed = store
            .load_exchange(&exchange.id)?
            .context("original response")?;
        assert_eq!(
            crate::codec::to_value(&failed)?,
            crate::codec::to_value(&prior)?
        );

        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_follow_up_marker")?;
        assert!(store.save_addressed_native_input(&exchange, edits)?);
        let mut loaded = store
            .load_exchange(&exchange.id)?
            .context("marked response")?;
        assert_eq!(loaded.follow_up_anchors.get(id), Some(&13));
        assert_eq!(loaded.turn[0].messages().len(), 2);
        let prepared = loaded.prepare_accepted_input(
            &address.scope,
            "acknowledged".into(),
            submission.clone(),
            InputIntent::user_text("next".into()),
            "next".into(),
            AcceptedInputDelivery::Steering,
            14,
        )?;
        assert_eq!(prepared.prompt(&loaded).follow_up_at_ms, Some(13));
        let commit = |store: &mut SqliteStore| {
            store.save_addressed_input_acceptance(
                &loaded,
                &address.scope,
                &submission,
                prepared.prompt(&loaded),
                loaded
                    .accepted_input_source_edit(&prepared)
                    .context("prepared source edit")?,
                14,
            )
        };
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_marker_removal BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'marker removal failed'); END;",
        )?;
        assert!(format!("{:#}", commit(&mut store).unwrap_err()).contains("marker removal failed"));
        let failed = store
            .load_exchange(&exchange.id)?
            .context("retained anchor")?;
        assert_eq!(
            crate::codec::to_value(&failed)?,
            crate::codec::to_value(&loaded)?
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_marker_removal")?;
        commit(&mut store)?;
        let prompt_id = loaded.apply_prepared_input(prepared).id.clone();
        loaded.observe_blocker("agent_wait".into(), false, 14);
        let restored = store
            .load_exchange(&exchange.id)?
            .context("acknowledged response")?;
        assert!(restored.follow_up_anchors.is_empty());
        assert_eq!(
            restored
                .input_node(&prompt_id)
                .context("restored follow-up")?
                .follow_up_at_ms,
            Some(13)
        );
        assert_eq!(restored.turn[0].messages().len(), 2);
        assert_eq!(
            crate::codec::to_value(&restored)?,
            crate::codec::to_value(&loaded)?
        );
        Ok(())
    }

    #[test]
    fn dispatched_acceptance_splices_before_output_and_preserves_native_echo() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = legacy_fixture::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("dispatch");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        assert!(exchange.observe_event(
            &crate::turn::test_support::message(
                &address,
                "response",
                Some(AgentMessageRole::Response),
                "answer",
            ),
            11,
        )?);
        let response = exchange
            .source_node(0)
            .context("response source")?
            .id()
            .to_owned();
        let echoed = SubmissionId::try_from("echoed")?;
        let item = ItemId::new("echo")?;
        assert!(
            exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                            text: "echoed".into(),
                            submission_id: Some(echoed.clone()),
                        })),
                    },
                    12,
                    Vec::new(),
                )?
                .changed
        );
        store.save_exchange(&exchange)?;
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_dispatch_header_update BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'dispatched receipt rewrote its header'); END;",
        )?;

        for (id, receipt) in [
            ("plain", SubmissionId::try_from("plain")?),
            ("echoed", echoed),
        ] {
            let prepared = exchange.prepare_accepted_input(
                &address.scope,
                id.into(),
                receipt.clone(),
                InputIntent::user_text(id.into()),
                id.into(),
                AcceptedInputDelivery::TurnPrompt,
                13,
            )?;
            let edit = exchange
                .accepted_input_source_edit(&prepared)
                .context("dispatched source edit")?;
            if id == "plain" {
                assert!(
                    matches!(&edit, AcceptedInputSourceEdit::Insert(gap) if gap.next == Some(response.as_str()))
                );
            } else {
                assert!(
                    matches!(&edit, AcceptedInputSourceEdit::Replace { destination: Some(gap), .. } if gap.next == Some(response.as_str()))
                );
            }
            store.save_addressed_input_acceptance(
                &exchange,
                &address.scope,
                &receipt,
                prepared.prompt(&exchange),
                edit,
                13,
            )?;
            let input = exchange.apply_prepared_input(prepared);
            assert!(input.consumption.is_consumed());
            exchange.observe_blocker("agent_wait".into(), false, 13);
        }
        let reopened = legacy_fixture::read_only(root.path())?;
        let retained = reopened
            .load_exchange(&exchange.id)?
            .context("retained dispatch source")?;
        let ids = (0..retained.source_node_count())
            .map(|position| {
                retained
                    .source_node(position)
                    .expect("retained source node")
                    .id()
            })
            .collect::<Vec<_>>();
        assert_eq!(ids, ["plain", "echoed", response.as_str()]);
        assert_eq!(
            retained.turn[0]
                .provider_message(&item)
                .context("native echo remains retained")?
                .text(),
            "echoed"
        );
        assert_eq!(
            crate::codec::to_value(&retained)?,
            crate::codec::to_value(&exchange)?
        );
        Ok(())
    }

    #[test]
    fn indexed_task_start_acceptance_releases_wait_and_retains_one_notice() -> Result<()> {
        use std::collections::BTreeSet;

        use super::super::test::{
            event_history, running_exchange, seed_event_turn_request, session,
        };
        use crate::session::SessionStore;
        use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};

        let root = tempfile::tempdir()?;
        let mut store = event_history(root.path())?;
        store.save_session(&session("session", "."))?;
        let mut exchange = running_exchange("accepted-task-start");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        let scope = &address.scope;
        seed_event_turn_request(&store, scope, 30)?;
        exchange.commit_agent_wait(true, 35, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        exchange.commit_question_waits(
            &BTreeSet::from(["answer".into()]),
            36,
            |staged, clock, previous, blockers| {
                store.save_question_waits(staged, clock, previous, blockers)
            },
        )?;
        let event = |id, prompt: &str, created_at_ms| SessionEventRecord {
            id: format!("session:task-start:{id}"),
            session_id: exchange.session_id.clone(),
            owner: TimelineOwner::exchange(&exchange),
            created_at_ms,
            detail: SessionEventKind::TaskStarted {
                start: crate::exchange::TaskStart {
                    kind: crate::task::TaskKind::Goal,
                    title: "Retained work".into(),
                },
                prompt: prompt.into(),
            },
        };
        let accepted = event("entry", "Continue the work", 40);
        let replay = event("entry", "Continue the work", 45);
        let conflict = event("entry", "Different task text", 45);
        let mut review = event("review", "Internal review prompt", 55);
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_task_start BEFORE INSERT ON session_event
             WHEN NEW.kind = 'task_timeline' BEGIN SELECT RAISE(ABORT,'task event refused'); END;",
        )?;
        assert!(
            store
                .save_task_start_acceptance(&exchange, scope, &accepted, false)
                .is_err()
        );
        let rolled_back = store
            .load_exchange(&exchange.id)?
            .context("unchanged exchange")?;
        assert!(rolled_back.metrics.waiting_for_agent());
        assert_eq!(
            rolled_back.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        assert!(store.load_session_event("session", &accepted.id)?.is_none());

        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_task_start")?;
        assert!(store.save_task_start_acceptance(&exchange, scope, &accepted, false)?);
        exchange.observe_blocker("agent_wait".into(), false, 40);
        let retained = store
            .load_exchange(&exchange.id)?
            .context("retained exchange")?;
        assert!(!retained.metrics.waiting_for_agent());
        assert_eq!(
            retained.metrics.awaited_questions().collect::<Vec<_>>(),
            ["answer"]
        );
        assert_eq!(
            retained.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        assert!(
            store
                .save_task_start_acceptance(&exchange, scope, &conflict, false)
                .is_err()
        );
        let persisted = store
            .load_session_event("session", &accepted.id)?
            .context("task start")?;
        assert_eq!(persisted.owner, accepted.owner);
        assert_eq!(persisted.created_at_ms, 40);
        let notice_count: i64 = store.connection().query_row(
            "SELECT count(*) FROM session_event WHERE session_id = 'session' AND item_id = ?1 AND kind = 'task_timeline'",
            [&accepted.id], |row| row.get(0),
        )?;
        assert_eq!(notice_count, 1);

        let started = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: forge_provider_api::TurnEvent::Started(
                forge_provider_api::turn::TurnStarted::new(46),
            ),
        };
        let start = exchange
            .observe_provider_evidence(&scope.clone().into(), &started, 46, Vec::new())?
            .turn_start
            .context("admitted native start")?;
        assert!(store.save_native_turn_start(&exchange, &start)?);
        let response = ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new("parent-message")?,
            event: ItemEvent::Started(ItemStart::AgentMessage(
                forge_provider_api::AgentMessageStart {
                    text: "Inspecting the patch".to_owned().into(),
                    classification: forge_provider_api::MessageClassification::Known(
                        AgentMessageRole::Commentary,
                    ),
                },
            )),
        };
        let message = exchange
            .observe_provider_evidence(&scope.clone().into(), &response, 47, Vec::new())?
            .message
            .context("admitted native message")?;
        store.event_save_message(&exchange, &message)?;
        let mut replay = replay;
        replay.owner = TimelineOwner::exchange(&exchange);
        assert!(!store.save_task_start_acceptance(&exchange, scope, &replay, false)?);
        let other_scope = crate::turn::test_support::address(&exchange, "different-turn").scope;
        assert!(
            store
                .save_task_start_acceptance(&exchange, &other_scope, &replay, false)
                .is_err()
        );

        exchange.commit_agent_wait(true, 50, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        let outdated = store.save_task_start_acceptance(&exchange, scope, &review, true);
        assert!(outdated.is_err());
        review.owner = TimelineOwner::exchange(&exchange);
        assert!(store.save_task_start_acceptance(&exchange, scope, &review, true)?);
        assert!(!store.save_task_start_acceptance(&exchange, scope, &review, true)?);
        assert!(store.load_session_event("session", &review.id)?.is_none());
        let retained = store
            .load_exchange(&exchange.id)?
            .context("review exchange")?;
        assert!(!retained.metrics.waiting_for_agent());
        assert_eq!(retained.metrics.activity_counts(), (0, 1));
        exchange.observe_blocker("agent_wait".into(), false, 55);
        exchange.commit_agent_wait(true, 60, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        assert!(!store.save_task_start_acceptance(&exchange, scope, &review, true)?);
        assert!(
            store
                .load_exchange(&exchange.id)?
                .context("new child wait exchange")?
                .metrics
                .waiting_for_agent()
        );
        Ok(())
    }

    #[test]
    fn addressed_task_start_commits_wait_and_event_together() -> Result<()> {
        use std::collections::BTreeSet;

        use crate::session::SessionStore;
        use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};
        use forge_provider_api::{TurnEvent, turn::TurnStarted};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("task-start");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let indexed = store.uses_event_history();
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
            super::super::test::seed_event_turn_request(&store, &address.scope, 30)?;
            let started = ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(30)),
            };
            let start = exchange
                .observe_provider_evidence(&address.scope.clone().into(), &started, 30, Vec::new())?
                .turn_start
                .context("admitted native start")?;
            assert!(store.save_native_turn_start(&exchange, &start)?);
            exchange.commit_question_waits(
                &BTreeSet::from(["answer".into()]),
                32,
                |staged, clock, previous, blockers| {
                    store.save_question_waits(staged, clock, previous, blockers)
                },
            )?;
            exchange.commit_agent_wait(true, 35, |staged, previous| {
                store.save_agent_wait(staged, previous)
            })?;
        } else {
            store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
            exchange.start_turn(address.clone(), 30)?;
            exchange.observe_blocker("checking".into(), true, 32);
            exchange.observe_blocker("agent_wait".into(), true, 35);
            store.save_exchange(&exchange)?;
        }
        let event = |exchange: &Exchange, id: &str, text: &str, at| SessionEventRecord {
            id: format!("session:task-start:{id}"),
            session_id: exchange.session_id.clone(),
            owner: TimelineOwner::exchange(exchange),
            created_at_ms: at,
            detail: SessionEventKind::TaskStarted {
                start: crate::exchange::TaskStart {
                    kind: crate::task::TaskKind::Goal,
                    title: "Retained work".into(),
                },
                prompt: text.into(),
            },
        };
        let accepted = event(&exchange, "entry", "Continue the work", 40);
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER refuse_task_start BEFORE INSERT ON session_event
             WHEN NEW.kind = 'task_timeline' BEGIN SELECT RAISE(ABORT,'task event refused'); END;
             CREATE TEMP TRIGGER forbid_turn_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.turn_id IS NOT NULL BEGIN SELECT RAISE(ABORT,'task admission rewrote the turn'); END;"
        } else {
            "CREATE TEMP TRIGGER refuse_task_start BEFORE INSERT ON session_event_record
             BEGIN SELECT RAISE(ABORT,'task event refused'); END;
             CREATE TEMP TRIGGER forbid_turn_rewrite BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'task admission rewrote the turn'); END;"
        })?;
        let error = store
            .save_task_start_acceptance(&exchange, &address.scope, &accepted, false)
            .unwrap_err();
        assert!(format!("{error:#}").contains("task event refused"));
        let rolled_back = store
            .load_exchange(&exchange.id)?
            .context("unchanged exchange")?;
        assert!(rolled_back.metrics.waiting_for_agent());
        assert_eq!(
            rolled_back.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        assert!(store.load_session_event("session", &accepted.id)?.is_none());

        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_task_start")?;
        assert!(store.save_task_start_acceptance(&exchange, &address.scope, &accepted, false)?);
        exchange.observe_blocker("agent_wait".into(), false, 40);
        let retained = store
            .load_exchange(&exchange.id)?
            .context("retained exchange")?;
        assert!(!retained.metrics.waiting_for_agent());
        assert_eq!(retained.metrics.activity_counts(), (0, 1));
        assert_eq!(
            retained.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );

        exchange.append_content_node(ExchangeNode::instruction_read(
            exchange.turn[0].id(),
            forge_provider_api::InstructionRead {
                path: "/work/AGENTS.md".into(),
                file_name: "AGENTS.md".into(),
            },
        ));
        assert!(store.save_addressed_read_rows(&exchange, &address, 0)?);
        let replay = event(&exchange, "entry", "Continue the work", 45);
        assert!(!store.save_task_start_acceptance(&exchange, &address.scope, &replay, false)?);
        let persisted = store
            .load_session_event("session", &accepted.id)?
            .context("task start")?;
        assert_eq!(persisted.owner, accepted.owner);
        assert_eq!(persisted.created_at_ms, 40);
        let conflict = event(&exchange, "entry", "Different task text", 45);
        assert!(
            store
                .save_task_start_acceptance(&exchange, &address.scope, &conflict, false)
                .is_err()
        );

        exchange.commit_agent_wait(true, 50, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        let review = event(&exchange, "review", "Internal review prompt", 55);
        assert!(store.save_task_start_acceptance(&exchange, &address.scope, &review, true)?);
        assert!(store.load_session_event("session", &review.id)?.is_none());
        let retained = store
            .load_exchange(&exchange.id)?
            .context("review exchange")?;
        assert!(!retained.metrics.waiting_for_agent());
        assert_eq!(retained.metrics.activity_counts(), (0, 1));
        Ok(())
    }

    #[test]
    fn addressed_acceptance_releases_only_the_durable_agent_wait() -> Result<()> {
        use forge_provider_api::{InspectableArguments, ToolDescriptor, ToolItemEvent};

        let root = tempfile::tempdir()?;
        let mut store = legacy_fixture::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        for (ordinal, id, overlapping) in [(1, "sole", false), (2, "shared", true)] {
            let mut exchange = super::super::test::running_exchange(id);
            exchange.ordinal = ordinal;
            let address = crate::turn::test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 30)?;
            exchange.observe_blocker("agent_wait".into(), true, 40);
            if overlapping {
                crate::turn::test_support::tool(
                    &mut exchange,
                    &address,
                    "tool",
                    ItemStart::CommandExecution(ToolDescriptor {
                        name: "exec".into(),
                        title: "running".into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(serde_json::Value::Null),
                    }),
                    [ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    }],
                    50,
                )?;
                exchange.observe_blocker("approval:pending".into(), true, 60);
                exchange.observe_blocker("question:pending".into(), true, 70);
                exchange.set_awaiting_input(true);
            }
            store.save_exchange(&exchange)?;
            let before = crate::codec::to_value(&exchange)?;
            let receipt = SubmissionId::try_from(id)?;
            let prepared = exchange.prepare_accepted_input(
                &address.scope,
                id.into(),
                receipt.clone(),
                InputIntent::user_text(id.into()),
                id.into(),
                AcceptedInputDelivery::Steering,
                100,
            )?;
            let commit = |store: &mut SqliteStore| {
                store.save_addressed_input_acceptance(
                    &exchange,
                    &address.scope,
                    &receipt,
                    prepared.prompt(&exchange),
                    exchange
                        .accepted_input_source_edit(&prepared)
                        .context("prepared wait edit")?,
                    100,
                )
            };
            store.connection().execute_batch(
                "CREATE TEMP TRIGGER reject_wait_header_rewrite BEFORE UPDATE ON exchange_record
                 WHEN NEW.payload<>json_remove(OLD.payload,'$.metrics.blocker[0]')
                 BEGIN SELECT RAISE(ABORT,'acceptance changed unrelated wait state'); END;
                 CREATE TEMP TRIGGER reject_wait_timing BEFORE UPDATE ON exchange_tool_timing
                 BEGIN SELECT RAISE(ABORT,'wait timing unavailable'); END;",
            )?;
            assert!(
                format!("{:#}", commit(&mut store).unwrap_err())
                    .contains("wait timing unavailable")
            );
            let rejected = store
                .load_exchange(&exchange.id)?
                .context("original wait owner")?;
            assert_eq!(crate::codec::to_value(&rejected)?, before);
            assert!(exchange.metrics.waiting_for_agent());
            assert!(!exchange.has_input_node(id));

            store
                .connection()
                .execute_batch("DROP TRIGGER reject_wait_timing")?;
            commit(&mut store)?;
            exchange.apply_prepared_input(prepared);
            exchange.observe_blocker("agent_wait".into(), false, 100);
            let reopened = legacy_fixture::read_only(root.path())?;
            let retained = reopened
                .load_exchange(&exchange.id)?
                .context("retained wait release")?;
            assert!(!retained.metrics.waiting_for_agent());
            assert_eq!(retained.metrics.awaiting_approval(), overlapping);
            assert_eq!(retained.metrics.awaiting_answer(), overlapping);
            assert_eq!(retained.awaiting_input(), overlapping);
            assert_eq!(
                retained.metrics.activity_counts(),
                if overlapping { (1, 3) } else { (0, 0) }
            );
            assert_eq!(
                retained.metrics.blocked_started_ms,
                overlapping.then_some(30)
            );
            assert_eq!(
                retained.metrics.blocked_duration_ms,
                if overlapping { 0 } else { 60 }
            );
            assert_eq!(
                crate::codec::to_value(&retained)?,
                crate::codec::to_value(&exchange)?
            );
            store
                .connection()
                .execute_batch("DROP TRIGGER reject_wait_header_rewrite")?;
        }
        Ok(())
    }

    #[test]
    fn native_input_commits_body_and_steering_source_edits_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = legacy_fixture::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("steering");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let scope = address.scope.clone().into();
        store.save_exchange(&exchange)?;
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_acknowledgement_header_update BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'tail acknowledgement rewrote its header'); END;",
        )?;
        for id in ["first", "restarted-one", "restarted-two", "tail"] {
            let receipt = SubmissionId::try_from(id)?;
            let prepared = exchange.prepare_accepted_input(
                &address.scope,
                id.to_owned(),
                receipt.clone(),
                InputIntent::user_text(id.to_owned()),
                id.to_owned(),
                AcceptedInputDelivery::Steering,
                1,
            )?;
            let commit = |store: &mut SqliteStore| {
                store.save_addressed_input_acceptance(
                    &exchange,
                    &address.scope,
                    &receipt,
                    prepared.prompt(&exchange),
                    exchange
                        .accepted_input_source_edit(&prepared)
                        .context("prepared source edit")?,
                    100,
                )
            };
            if id == "first" {
                store.connection().execute_batch(
                    "CREATE TEMP TRIGGER refuse_acknowledgement_timing BEFORE UPDATE ON exchange_tool_timing
                     BEGIN SELECT RAISE(ABORT,'acknowledgement elapsed write failed'); END;",
                )?;
                let error = commit(&mut store).unwrap_err();
                assert!(format!("{error:#}").contains("acknowledgement elapsed write failed"));
                assert!(!exchange.has_input_node(id));
                let retained = store
                    .load_exchange(&exchange.id)?
                    .context("retained input owner")?;
                assert!(!retained.has_input_node(id));
                store
                    .connection()
                    .execute_batch("DROP TRIGGER refuse_acknowledgement_timing")?;
            }
            commit(&mut store)?;
            exchange.apply_prepared_input(prepared);
            exchange.observe_blocker("agent_wait".into(), false, 100);
            assert!(store.has_durable_input_acceptance(&exchange, id, &receipt)?);
        }
        let acknowledged = store
            .load_exchange(&exchange.id)?
            .context("retained acknowledgements")?;
        assert_eq!(acknowledged.awaiting_inputs().count(), 4);
        assert_eq!(
            acknowledged.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_acknowledgement_header_update")?;
        let replacement = SubmissionId::try_from("replacement")?;
        let restarted_ids = ["restarted-one", "restarted-two"];
        let before_resume =
            ExchangeResumePredecessor::capture(&exchange, restarted_ids.into_iter(), &replacement);
        for id in restarted_ids {
            exchange.bind_restarted_steering(id, replacement.clone())?;
        }
        exchange.resume(103)?;
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_resume_clock BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'resume clock write failed'); END;
             CREATE TEMP TRIGGER forbid_resume_turn_write BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'resume rewrote a turn header'); END;",
        )?;
        let error = store
            .save_resumed_exchange(&exchange, &before_resume)
            .unwrap_err();
        assert!(format!("{error:#}").contains("resume clock write failed"));
        let rejected = store
            .load_exchange(&exchange.id)?
            .context("retained steering owner")?;
        assert!(restarted_ids.iter().all(|id| {
            rejected
                .input_node(id)
                .is_some_and(|input| input.restarted_submission.is_none())
        }));
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_resume_clock")?;
        store.save_resumed_exchange(&exchange, &before_resume)?;
        let resumed = store
            .load_exchange(&exchange.id)?
            .context("resumed steering owner")?;
        assert_eq!(resumed.clock, exchange.clock);
        assert!(restarted_ids.iter().all(|id| {
            resumed
                .input_node(id)
                .is_some_and(|input| input.restarted_submission.as_ref() == Some(&replacement))
        }));
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_resume_turn_write")?;
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_steering_header_update BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'native input rewrote exchange history'); END;",
        )?;

        let observe = |exchange: &mut Exchange, item_id, event| {
            exchange.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id,
                    event,
                },
                105,
                Vec::new(),
            )
        };
        let start = |submission_id, text: &str| {
            ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: text.to_owned(),
                submission_id,
            }))
        };
        for id in ["tail", "first"] {
            let observed = observe(
                &mut exchange,
                ItemId::new(format!("{id}-echo"))?,
                start(Some(SubmissionId::try_from(id)?), id),
            )?;
            assert!(
                store.save_addressed_native_input(
                    &exchange,
                    observed
                        .message
                        .as_ref()
                        .zip(observed.native_input.as_ref()),
                )?
            );
        }
        let before = store
            .load_exchange(&exchange.id)?
            .context("steering exchange")?;
        let source_order = |exchange: &Exchange| {
            exchange
                .node_list
                .iter()
                .map(|node| node.id().to_owned())
                .collect::<Vec<_>>()
        };
        assert_eq!(
            source_order(&before),
            ["restarted-one", "restarted-two", "tail", "first"]
        );
        assert_eq!(before.turn[0].messages().len(), 2);
        assert!(
            before
                .input_node("first")
                .context("consumed steering")?
                .consumption
                .is_consumed()
        );

        let observed = observe(
            &mut exchange,
            ItemId::new("replacement-echo")?,
            start(Some(replacement.clone()), "both"),
        )?;
        assert!(observed.consumed_input.is_none());
        assert_eq!(
            observed
                .native_input
                .as_ref()
                .context("native edit")?
                .restarted
                .len(),
            2
        );
        let edits = observed
            .message
            .as_ref()
            .zip(observed.native_input.as_ref());
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_restarted_commit BEFORE UPDATE ON exchange_source_node
             WHEN OLD.node_id='restarted-two'
             BEGIN SELECT RAISE(ABORT,'second restart failed'); END;",
        )?;
        let error = store
            .save_addressed_native_input(&exchange, edits)
            .unwrap_err();
        assert!(format!("{error:#}").contains("second restart failed"));
        let failed = store
            .load_exchange(&exchange.id)?
            .context("original steering history")?;
        assert_eq!(
            crate::codec::to_value(&failed)?,
            crate::codec::to_value(&before)?
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_restarted_commit")?;
        assert!(store.save_addressed_native_input(&exchange, edits)?);

        let foreign = ItemId::new("foreign")?;
        for event in [
            start(None, ""),
            ItemEvent::Message {
                event: MessageItemEvent::Delta("partial λ".into()),
            },
            ItemEvent::Completed(ItemCompletion::UserMessage(MessageCompletion {
                text: "final ν".to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
        ] {
            let observed = observe(&mut exchange, foreign.clone(), event)?;
            assert!(
                store.save_addressed_native_input(
                    &exchange,
                    observed
                        .message
                        .as_ref()
                        .zip(observed.native_input.as_ref()),
                )?
            );
        }
        let reopened = legacy_fixture::read_only(root.path())?;
        let loaded = reopened
            .load_exchange(&exchange.id)?
            .context("retained input rows")?;
        assert_eq!(source_order(&loaded), source_order(&exchange));
        assert_eq!(loaded.awaiting_inputs().count(), 0);
        for id in ["restarted-one", "restarted-two"] {
            let input = loaded
                .input_node(id)
                .context("retained restarted steering")?;
            assert!(input.consumption.is_consumed());
            assert!(input.restarted_submission.is_none());
        }
        assert_eq!(loaded.turn[0].messages().len(), 4);
        assert_eq!(
            loaded.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        let foreign = loaded.turn[0]
            .provider_message(&foreign)
            .context("retained foreign message")?;
        assert_eq!(foreign.text(), "final ν");
        assert_eq!(foreign.append_sequence, 1);
        Ok(())
    }
}
