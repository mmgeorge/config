use anyhow::{Context, Result, ensure};
use rusqlite::TransactionBehavior;

use crate::exchange::{
    AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeNode, ExchangeResumePredecessor,
    MessageUpdate, NativeInputHistoryEdit, NativeInputSourceEdit,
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
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        {
            return self.save_event_exchange_resume(exchange, previous);
        }
    }

    /// Check the original input row before reporting a repeated acceptance as presented.
    pub(crate) fn has_durable_input_acceptance(
        &self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        input_id: &str,
        record: &crate::provider::submission::SubmissionRecord,
    ) -> Result<bool> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        {
            return Ok(Self::has_event_prompt_acceptance(
                &self.connection,
                &exchange.session_id,
                scope,
                input_id,
                record,
            )? || Self::has_event_generated_acceptance(
                &self.connection,
                &exchange.session_id,
                scope,
                input_id,
                record,
            )?);
        }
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
        {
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
            if is_user_steering && edit.source.is_some() {
                super::event_store::retain_steering_source_slot(
                    &transaction,
                    &exchange.session_id,
                    &address.scope,
                    &record,
                    message.id(),
                    now,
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
        return self.save_indexed_input_acceptance_at(
            exchange,
            scope,
            receipt,
            prompt,
            Some(edit),
            now_ms,
        );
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

    /// Apply a native echo to the stopped turn's admitted steer.
    pub(crate) fn retain_stopped_steer_echo(
        &mut self,
        scope: &crate::provider::InvocationScope,
        record: &crate::provider::submission::SubmissionRecord,
        input_id: &str,
        source_item_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        use crate::provider::ScopeOwner;

        let session_id = scope.owner().session_id().to_owned();
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id.as_str()) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        super::event_store::retain_steering_source_slot(
            &transaction,
            session_id.as_str(),
            scope,
            record,
            source_item_id,
            now_ms,
        )?;
        Self::retain_event_prompt_acceptance(
            &transaction,
            scope,
            record,
            &crate::exchange::command::InputId::new(input_id)?,
            true,
            now_ms,
        )?;
        transaction.commit()?;
        Ok(())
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
                use crate::provider::submission::SendAttemptState;

                // The question ledger owns the transcript rows for outbox replies.
                ensure!(
                    record.input_message_id.as_deref() == Some(id.as_str())
                        && record.request.owner()? == scope.owner()
                        && record
                            .steering_target()
                            .is_some_and(|(target, _)| target == scope)
                        && (matches!(record.delivery, SendAttemptState::Accepted { .. })
                            || prompt.consumption.is_consumed()
                                && matches!(record.delivery, SendAttemptState::Sending { .. })),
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
                    super::event_store::dispatch_source(&transaction, exchange, scope, edit)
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
        {
            return self.save_event_task_start_acceptance(exchange, scope, event, review_only);
        }
    }
}

enum InputProof<'input> {
    Original {
        submission: &'input forge_provider_api::SubmissionId,
        invocation: &'input forge_provider_api::InvocationScope,
    },
    Restarted(&'input forge_provider_api::SubmissionId),
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::provider::session_execution::AcceptedInputDelivery;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageRole, ItemEvent, ItemId, ItemStart, ProviderEvent, SubmissionId,
    };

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
        let mut exchange = running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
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
        let other_scope = crate::storage::test::indexed_turn_address(&exchange, "99").scope;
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
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");

        {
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
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER refuse_task_start BEFORE INSERT ON session_event
             WHEN NEW.kind = 'task_timeline' BEGIN SELECT RAISE(ABORT,'task event refused'); END;
             CREATE TEMP TRIGGER forbid_turn_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.turn_id IS NOT NULL BEGIN SELECT RAISE(ABORT,'task admission rewrote the turn'); END;"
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
}
