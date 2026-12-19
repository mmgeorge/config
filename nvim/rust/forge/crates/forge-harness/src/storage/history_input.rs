use crate::error::{Result, ensure};

use crate::exchange::{
    AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeResumePredecessor,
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
