use crate::error::{Context, Result, ensure};

use crate::exchange::{
    AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeResumePredecessor, MessageUpdate,
    NativeInputHistoryEdit, NativeInputSourceEdit,
};

use super::SqliteStore;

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
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        self.save_event_exchange_resume(exchange, previous)
    }

    /// Commit a native user echo and the accepted input it identifies.
    pub(crate) fn save_addressed_native_input(
        &mut self,
        exchange: &Exchange,
        input: Option<(&MessageUpdate, &NativeInputHistoryEdit)>,
    ) -> Result<bool> {
        use crate::provider::ScopeOwner;

        let Some((update, edit)) = input else {
            return Ok(false);
        };
        let (address, item) = update.address();
        let message = exchange
            .turn_by_address(address)
            .and_then(|turn| turn.provider_message(item))
            .context("native input has no recorded message")?;
        ensure!(
            message.kind() == crate::turn::MessageKind::User,
            "native input changed message kind"
        );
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
        // The first echo moves the prompt or leaves an anchor for its acknowledgement.
        let consumed = matches!(
            &edit.source,
            Some(NativeInputSourceEdit::Append { .. } | NativeInputSourceEdit::MoveConsumed { .. })
        );
        let now_ms = crate::provider::retry::now_ms();
        let writer = self.connection.writer(&self.data_root)?;
        let pending = writer.pending(&exchange.session_id);
        writer.commit_borrowed(
            super::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::event_store::commit_message(transaction, exchange, now_ms, update)?;
                let carried = edit
                    .restarted
                    .iter()
                    .map(String::as_str)
                    .collect::<Vec<_>>();
                forge_harness_storage::ensure!(
                    carried.iter().all(|id| record
                        .request
                        .input
                        .turn()
                        .restarted_steering_ids()
                        .any(|value| value == *id)),
                    "native input confirmed someone else's carried steer"
                );
                for id in super::event_store::retain_carried_steering(
                    transaction,
                    exchange,
                    &address.scope,
                    receipt,
                    pending.as_deref(),
                    &carried,
                    now_ms,
                )? {
                    transaction.remove_pending(&exchange.session_id, &id)?;
                }
                if let Some(input_id) = record.input_message_id.as_deref().filter(|_| {
                    consumed && record.task_receipt.is_none() && record.steering_target().is_some()
                }) {
                    if let Some(NativeInputSourceEdit::MoveConsumed { id, .. }) = &edit.source {
                        forge_harness_storage::ensure!(
                            input_id == id,
                            "native input moved an unrelated prompt"
                        );
                    }
                    super::event_store::retain_accepted_steering(
                        transaction,
                        &address.scope,
                        &record,
                        input_id,
                        true,
                        message.opened_at_ms(),
                    )?;
                    transaction.remove_pending(&exchange.session_id, input_id)?;
                }
                Ok(())
            },
        )?;
        Ok(true)
    }

    /// Commit an accepted input before applying its prepared placement in memory.
    pub(crate) fn save_addressed_input_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        edit: AcceptedInputSourceEdit<'_>,
        now_ms: i64,
    ) -> Result<()> {
        let display_at_ms = match edit {
            AcceptedInputSourceEdit::Replace {
                anchor,
                destination: None,
            } => exchange
                .message_for_node(anchor.node)
                .map_or(now_ms, crate::turn::Message::opened_at_ms),
            AcceptedInputSourceEdit::Insert(_) | AcceptedInputSourceEdit::Replace { .. } => now_ms,
        };
        self.save_indexed_input_acceptance(exchange, scope, receipt, prompt, display_at_ms)
    }

    /// Commit the accepted input and retire its exact pending send together.
    pub(crate) fn save_indexed_input_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        now_ms: i64,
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
            "acceptance belongs to another receipt"
        );
        let record = Self::event_prompt_receipt(&self.data_root, receipt)?;
        let writer = self.connection.writer(&self.data_root)?;
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::event_store::retain_accepted_steering(
                        transaction,
                        scope,
                        &record,
                        &prompt.id,
                        prompt.consumption.is_consumed(),
                        now_ms,
                    )?;
                    transaction.remove_pending(&exchange.session_id, &prompt.id)
                },
            )
            .map_err(crate::HarnessError::from)
    }

    /// Retain late native proof of the stopped invocation's steering acceptance.
    pub(crate) fn retain_stopped_steer_echo(
        &mut self,
        scope: &crate::provider::InvocationScope,
        record: &crate::provider::submission::SubmissionRecord,
        input_id: &str,
        _source_item_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        use crate::provider::ScopeOwner;

        let owner = scope.owner();
        let session_id = owner.session_id().as_str();
        let writer = self.connection.writer(&self.data_root)?;
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(session_id.to_owned()),
                |transaction| {
                    super::event_store::retain_accepted_steering(
                        transaction,
                        scope,
                        record,
                        input_id,
                        true,
                        now_ms,
                    )?;
                    transaction.remove_pending(session_id, input_id)
                },
            )
            .map_err(crate::HarnessError::from)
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
        let SessionEventKind::TaskStarted { .. } = &event.detail else {
            crate::error::bail!("accepted task start has different event content");
        };
        self.save_event_task_start_acceptance(exchange, scope, event, review_only)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        session::SessionStore,
        storage::test::{allocate_fixture_turn, running_exchange, session},
        timeline::{SessionEventKind, SessionEventRecord, TimelineOwner},
    };
    use rusqlite::{
        hooks::{AuthAction, AuthContext, Authorization},
        params,
    };

    #[test]
    fn task_start_receipt_keeps_its_original_turn_and_time() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("session", "."))?;
        let mut exchange = running_exchange("task");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let original = allocate_fixture_turn(&store, &exchange, 30)?;
        let unrelated = allocate_fixture_turn(&store, &exchange, 35)?;
        let accepted = SessionEventRecord {
            id: "session:task-start:entry".into(),
            session_id: exchange.session_id.clone(),
            owner: TimelineOwner::exchange(&exchange),
            created_at_ms: 40,
            detail: SessionEventKind::TaskStarted {
                start: crate::exchange::TaskStart {
                    kind: crate::task::TaskKind::Goal,
                    title: "Retained work".into(),
                },
                prompt: "Continue the work".into(),
            },
        };
        store
            .connection()
            .authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;

        assert!(store.save_task_start_acceptance(&exchange, &original.scope, &accepted, false)?);
        let mut replay = accepted.clone();
        replay.created_at_ms = 45;
        assert!(!store.save_task_start_acceptance(&exchange, &original.scope, &replay, false)?);
        assert!(
            store
                .save_task_start_acceptance(&exchange, &unrelated.scope, &replay, false)
                .is_err()
        );
        assert!(
            store
                .save_task_start_acceptance(&exchange, &original.scope, &replay, true)
                .is_err()
        );
        let SessionEventKind::TaskStarted { prompt, .. } = &mut replay.detail else {
            unreachable!();
        };
        *prompt = "Different task text".into();
        assert!(
            store
                .save_task_start_acceptance(&exchange, &original.scope, &replay, false)
                .is_err()
        );

        let mut review = accepted.clone();
        review.id = "session:task-start:review".into();
        assert!(store.save_task_start_acceptance(&exchange, &original.scope, &review, true)?);
        assert!(!store.save_task_start_acceptance(&exchange, &original.scope, &review, true)?);
        store
            .connection()
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let saved = |event: &SessionEventRecord| -> Result<(i64, i64, Option<i64>)> {
            Ok(store.connection().query_row(
                "SELECT turn_id, display_at_ms, retired_at_ms FROM notice
                 WHERE session_id = ?1 AND item_id = ?2",
                params![event.session_id, event.id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?)
        };
        let turn_id = original.scope.turn_id.as_str().parse()?;
        assert_eq!(saved(&accepted)?, (turn_id, 40, None));
        assert_eq!(saved(&review)?, (turn_id, 40, Some(40)));
        Ok(())
    }
}
