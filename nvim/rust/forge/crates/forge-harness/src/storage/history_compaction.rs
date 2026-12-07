use anyhow::{Result, ensure};
use rusqlite::OptionalExtension;

use crate::exchange::{CompactionPredecessor, Exchange, ExchangeNode, TerminalCompactionPolicy};
use crate::provider::{Compaction, TurnAddress};
use crate::session::HarnessSession;
use crate::timeline::SessionEventRecord;

use super::SqliteStore;

/// Address a committed compaction and the exact predecessor it replaced.
#[derive(Debug)]
pub(crate) struct RetainedCompaction {
    pub exchange_id: String,
    pub node: ExchangeNode,
    pub predecessor: CompactionPredecessor,
}

impl SqliteStore {
    /// Commit a compaction under the current live exchange and exact source predecessor.
    pub(crate) fn retain_active_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange: &Exchange,
        compaction: &Compaction,
        now_ms: i64,
        address: Option<&TurnAddress>,
    ) -> Result<RetainedCompaction> {
        ensure!(
            exchange.session_id == session_id,
            "compaction belongs to another session"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        {
            return self.retain_indexed_active_compaction(exchange, compaction, now_ms, address);
        }
    }

    /// Load the first admitted session compaction matching the provider operation.
    pub(crate) fn load_session_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        return self.load_event_session_compaction(session_id, thread_id, operation_id);
    }

    /// Read the latest start of a session compaction that may have replaced native history.
    pub(crate) fn newest_session_compaction(&self, session_id: &str) -> Result<Option<i64>> {
        return self.event_newest_session_compaction(session_id);
    }

    /// Append late compaction evidence under its admitted provider turn.
    pub(crate) fn admit_late_exchange_compaction(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        {
            return self
                .admit_indexed_late_exchange_compaction(session_id, address, compaction, now_ms);
        }
    }

    /// Identify the status root with the same precedence as session observation.
    pub(crate) fn compaction_status_root(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::exchange::ExchangeState)>> {
        return self.event_compaction_status_root(session_id);
    }

    fn event_compaction_status_root(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::exchange::ExchangeState)>> {
        let row: Option<(String, String)> = self.connection.query_row(
            "WITH preferred(id) AS (
                 SELECT work.id FROM exchange AS work JOIN session_event AS opened ON opened.exchange_id = work.id
                 WHERE work.session_id = ?1 AND work.state IN ('running', 'finalizing')
                   AND opened.kind = 'exchange_opened'
                   AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                       WHERE retracted.exchange_id = work.id AND retracted.kind = 'exchange_retracted')
                 ORDER BY (work.state = 'running') DESC, opened.event_id DESC LIMIT 1
             )
             SELECT id, state FROM exchange WHERE id = coalesce(
                 (SELECT id FROM preferred),
                 (SELECT exchange_id FROM session_event AS opened WHERE session_id = ?1 AND kind = 'exchange_opened'
                  AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                      WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted')
                  ORDER BY event_id DESC LIMIT 1))",
            [session_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        ).optional()?;
        row.map(|(id, state)| {
            Ok((
                id,
                serde_json::from_value(serde_json::Value::String(state))?,
            ))
        })
        .transpose()
    }

    /// Resolve the original compaction owner from the source-node index.
    pub(crate) fn exchange_compaction_owner(
        &self,
        session_id: &str,
        thread_id: &str,
        compaction_id: &str,
        preferred_exchange: Option<&str>,
    ) -> Result<Option<String>> {
        return self.event_exchange_compaction_owner(session_id, thread_id, compaction_id);
    }

    /// Merge native observation evidence into the admitted compaction at its original position.
    pub(crate) fn observe_retained_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        self.observe_indexed_retained_exchange_compaction(
            session_id,
            exchange_id,
            compaction,
            now_ms,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::CompactionState;
    use crate::session::SessionStore;
    use anyhow::Context;

    #[test]
    fn indexed_late_compaction_stays_with_its_original_settled_turn() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let (mut original, address) =
            indexed_compaction_turn(&mut store, "session", "original", 1, 40)?;
        close_indexed_compaction_turn(
            &mut store,
            &mut original,
            &address,
            TerminalCompactionPolicy::UnconfirmThread { observed_at_ms: 47 },
        )?;
        let (current, _) = indexed_compaction_turn(&mut store, "session", "current", 2, 50)?;

        let progress = Compaction {
            id: "late-compact".into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(52),
            completed_at_ms: None,
            result: Default::default(),
        };
        let first = store
            .admit_late_exchange_compaction(&original.session_id, &address, &progress, 52)?
            .context("the admitted original invocation owns late compaction")?;
        assert_eq!(first.exchange_id, original.id);
        assert!(matches!(
            first.predecessor,
            CompactionPredecessor::Tail(None)
        ));
        let replay = store
            .admit_late_exchange_compaction(&original.session_id, &address, &progress, 53)?
            .context("late replay lost its original operation")?;
        assert_eq!(replay.node.id(), first.node.id());
        assert!(matches!(
            replay.predecessor,
            CompactionPredecessor::Existing(_)
        ));

        let mut unknown = address.clone();
        unknown.scope.turn_id = forge_provider_api::TurnId::new("unknown-invocation")?;
        unknown.turn_id.clone_from(&unknown.scope.turn_id);
        assert!(
            store
                .admit_late_exchange_compaction(&original.session_id, &unknown, &progress, 54)?
                .is_none()
        );
        let reopened = store
            .load_exchange(&original.id)?
            .context("missing late compaction owner")?;
        assert_eq!(reopened.state(), original.state());
        assert_eq!(reopened.completed_at_ms(), original.completed_at_ms());
        assert_eq!(reopened.turn.len(), 1);
        assert!(reopened.turn_by_address(&address).is_some());
        assert_eq!(reopened.compactions().count(), 1);
        assert!(
            store
                .load_exchange(&current.id)?
                .context("missing current exchange")?
                .compactions()
                .next()
                .is_none()
        );
        let owner: String = store.connection().query_row(
            "SELECT turn_id FROM session_event WHERE exchange_id = ?1 AND kind = 'compaction_started'",
            [&original.id], |row| row.get(0),
        )?;
        assert_eq!(owner, address.scope.turn_id.as_str());
        Ok(())
    }

    #[test]
    fn indexed_existing_compaction_updates_without_reopening_its_exchange() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let (mut original, address) =
            indexed_compaction_turn(&mut store, "session", "compaction-owner", 1, 40)?;
        let progress = Compaction {
            id: "native-compact".into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(42),
            completed_at_ms: None,
            result: Default::default(),
        };
        let admitted = store.retain_active_exchange_compaction(
            &original.session_id,
            &original,
            &progress,
            42,
            Some(&address),
        )?;
        assert_eq!(
            original.project_retained_compaction_edit(&admitted.node, &admitted.predecessor)?,
            Some((0, true))
        );
        close_indexed_compaction_turn(
            &mut store,
            &mut original,
            &address,
            TerminalCompactionPolicy::UnconfirmThread { observed_at_ms: 47 },
        )?;
        assert_eq!(
            original
                .compactions()
                .next()
                .context("missing settled compaction")?
                .state,
            CompactionState::Unconfirmed
        );
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_closed_compaction_reopen BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'late compaction rewrote its closed exchange'); END;",
        )?;

        let mut completed = Compaction {
            state: CompactionState::Completed,
            started_at_ms: None,
            ..progress
        };
        completed.result.summary_content = Some("Late confirmed summary".into());
        for at in [55, 56] {
            let edit = store
                .observe_retained_exchange_compaction(
                    &original.session_id,
                    &original.id,
                    &completed,
                    at,
                )?
                .context("missing durable original compaction")?;
            assert_eq!(edit.exchange_id, original.id);
            assert_eq!(edit.node.id(), admitted.node.id());
            assert!(matches!(
                edit.predecessor,
                CompactionPredecessor::Existing(_)
            ));
            assert_eq!(
                original.project_retained_compaction_edit(&edit.node, &edit.predecessor)?,
                Some((0, at == 55))
            );
        }
        let restored = store
            .load_exchange(&original.id)?
            .context("missing closed exchange")?;
        assert_eq!(restored.state(), original.state());
        assert_eq!(restored.completed_at_ms(), original.completed_at_ms());
        assert_eq!(restored.compactions().count(), 1);
        let retained = restored
            .compactions()
            .next()
            .context("missing completed compaction")?;
        assert_eq!(retained.state, CompactionState::Completed);
        assert_eq!(retained.started_at_ms, Some(42));
        assert_eq!(retained.completed_at_ms, Some(55));
        assert_eq!(
            retained.result.summary_content.as_deref(),
            Some("Late confirmed summary")
        );
        let revisions: Vec<String> = store
            .connection()
            .prepare(
                "SELECT turn_id FROM session_event WHERE exchange_id = ?1
             AND kind IN ('compaction_started', 'compaction_updated') ORDER BY event_id",
            )?
            .query_map([&original.id], |row| row.get(0))?
            .collect::<rusqlite::Result<_>>()?;
        assert_eq!(
            revisions,
            vec![address.scope.turn_id.as_str().to_owned(); 3]
        );
        Ok(())
    }

    fn indexed_compaction_turn(
        store: &mut SqliteStore,
        session_id: &str,
        exchange_id: &str,
        ordinal: u64,
        at: i64,
    ) -> Result<(Exchange, TurnAddress)> {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        let mut exchange = super::super::test::running_exchange(exchange_id);
        exchange.session_id = session_id.into();
        exchange.agent_id = HarnessSession::primary_agent_id(session_id);
        exchange.ordinal = ordinal;
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        super::super::test::seed_event_turn_request(store, &address.scope, at - 1)?;
        let started = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(at)),
                },
                at,
                Vec::new(),
            )?
            .turn_start
            .context("missing native start")?;
        assert!(store.save_native_turn_start(&exchange, &started)?);
        Ok((exchange, address))
    }

    fn close_indexed_compaction_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        policy: TerminalCompactionPolicy,
    ) -> Result<()> {
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            47,
            None,
            vec![],
            vec![],
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn_with_compactions(address, &receipt, 47, policy)?
            .context("missing terminal evidence")?;
        store.save_terminal_turn(exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 48)?;
        store.save_event_exchange_close(exchange)
    }

    #[test]
    fn indexed_active_compaction_appends_and_replays_under_the_admitted_turn() -> Result<()> {
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, ItemEvent, ItemId, ItemStart,
            MessageClassification, ProviderEvent, TurnEvent, turn::TurnStarted,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = super::super::test::running_exchange("active-compaction");
        store.save_session(&super::super::test::session(
            &exchange.session_id,
            "D:/work",
        ))?;
        store.save_event_exchange_opening(&exchange)?;
        let start = |store: &mut SqliteStore,
                     exchange: &mut Exchange,
                     address: &TurnAddress,
                     at|
         -> Result<()> {
            super::super::test::seed_event_turn_request(store, &address.scope, at - 1)?;
            let started = exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Turn {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        event: TurnEvent::Started(TurnStarted::new(at)),
                    },
                    at,
                    Vec::new(),
                )?
                .turn_start
                .context("missing native start")?;
            assert!(store.save_native_turn_start(exchange, &started)?);
            Ok(())
        };
        let older = crate::turn::test_support::address(&exchange, "older");
        start(&mut store, &mut exchange, &older, 35)?;
        let older_result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            37,
            None,
            vec![],
            vec![],
            None,
        )?;
        let receipt =
            crate::provider::test_support::completed_turn(older.scope.clone(), older_result)?;
        let terminal = exchange
            .prepare_terminal_turn(&older, &receipt, 37)?
            .context("missing terminal evidence")?;
        store.save_terminal_turn(&exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);

        let address = crate::turn::test_support::address(&exchange, "turn");
        start(&mut store, &mut exchange, &address, 40)?;
        let scope = address.scope.clone().into();
        let commentary = exchange
            .observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: ItemId::new("commentary")?,
                    event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: "Preparing work".to_owned().into(),
                        classification: MessageClassification::Known(AgentMessageRole::Commentary),
                    })),
                },
                41,
                Vec::new(),
            )?
            .message
            .context("missing commentary source")?;
        assert!(store.save_addressed_item_admission(&exchange, Some(&commentary), None)?);
        let prior_count = exchange.source_node_count();
        let predecessor = exchange
            .source_node(prior_count - 1)
            .context("missing live source tail")?
            .id()
            .to_owned();
        let session = exchange.session_id.clone();

        // Native compaction retains new observations without rewriting unrelated source facts.
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_compaction_exchange_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'compaction rewrote its exchange header'); END;
             CREATE TEMP TRIGGER refuse_compaction_event_rewrite BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'compaction rewrote its prior event'); END;",
        )?;
        let running = Compaction {
            id: "native-compact".into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(42),
            completed_at_ms: None,
            result: Default::default(),
        };
        let edit = store.retain_active_exchange_compaction(
            &session,
            &exchange,
            &running,
            42,
            Some(&older),
        )?;
        assert!(
            matches!(&edit.predecessor, CompactionPredecessor::Tail(Some(id)) if id == &predecessor)
        );
        assert_eq!(
            exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?,
            Some((prior_count, true))
        );
        let node_id = edit.node.id().to_owned();

        let mut completed = Compaction {
            state: CompactionState::Completed,
            started_at_ms: None,
            ..running
        };
        completed.result.summary_content = Some("Summary retained with completion".into());
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_compaction_completion BEFORE INSERT ON session_event
             WHEN NEW.kind = 'compaction_updated' BEGIN SELECT RAISE(ABORT,'compaction completion rejected'); END;",
        )?;
        let error = store
            .retain_active_exchange_compaction(&session, &exchange, &completed, 54, Some(&address))
            .expect_err("rejected completion must not publish summary bytes");
        assert!(format!("{error:#}").contains("compaction completion rejected"));
        let written_summary: bool = store.connection().query_row(
            "SELECT EXISTS(SELECT 1 FROM content_chunk WHERE stream_id LIKE 'compaction:%')",
            [],
            |row| row.get(0),
        )?;
        assert!(!written_summary);
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_compaction_completion")?;
        for (at, changed) in [(55, true), (56, false)] {
            let edit = store.retain_active_exchange_compaction(
                &session,
                &exchange,
                &completed,
                at,
                Some(&address),
            )?;
            assert!(matches!(
                &edit.predecessor,
                CompactionPredecessor::Existing(_)
            ));
            assert_eq!(edit.node.id(), node_id);
            assert_eq!(
                exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?,
                Some((prior_count, changed))
            );
        }
        let mut events = store.connection().prepare(
            "SELECT kind, item_id, turn_id FROM session_event WHERE exchange_id = ?1
             AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated') ORDER BY event_id",
        )?;
        let events = events
            .query_map([&exchange.id], |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, String>(1)?,
                    row.get::<_, String>(2)?,
                ))
            })?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(events.len(), 2);
        assert_eq!(events[0].0, "compaction_started");
        assert_eq!(events[1].0, "compaction_updated");
        assert_eq!(events[0].1, events[1].1);
        assert!(
            events
                .iter()
                .all(|(_, _, turn)| turn == older.scope.turn_id.as_str())
        );
        let reopened = store
            .load_exchange(&exchange.id)?
            .context("missing compaction owner")?;
        let retained = reopened
            .compactions()
            .next()
            .context("missing retained compaction")?;
        assert_eq!(retained.state, CompactionState::Completed);
        assert_eq!(retained.started_at_ms, Some(42));
        assert_eq!(retained.completed_at_ms, Some(55));
        assert_eq!(
            retained.result.summary_content.as_deref(),
            Some("Summary retained with completion")
        );
        assert_eq!(
            reopened
                .source_node(prior_count)
                .context("missing reopened compaction node")?
                .id(),
            node_id
        );
        Ok(())
    }

    #[test]
    fn active_compaction_append_commits_only_the_addressed_source_tail() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        {
            return indexed_active_compaction_refuses_wrong_owner_and_tail(&mut store);
        }
    }

    #[test]
    fn late_compaction_appends_to_its_admitted_turn_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        {
            return indexed_late_compaction_rolls_back_failed_source_admission(&mut store);
        }
    }

    #[test]
    fn session_compaction_lookup_uses_provider_identity_and_admission_order() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let session_id = "session";
        store.save_session(&super::super::test::session(session_id, "D:/work"))?;
        let compaction = Compaction {
            id: "operation".into(),
            thread_id: "thread".into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(40),
            completed_at_ms: None,
            result: Default::default(),
        };
        for (id, thread) in [
            ("different-thread", "other-thread"),
            ("first", "thread"),
            ("later", "thread"),
        ] {
            let mut compaction = compaction.clone();
            compaction.thread_id = thread.into();
            let saved = store.save_session_event(&SessionEventRecord {
                id: id.into(),
                session_id: session_id.into(),
                owner: crate::timeline::TimelineOwner::session(session_id),
                created_at_ms: 40,
                detail: crate::timeline::SessionEventKind::Compaction {
                    compaction: Box::new(compaction),
                },
            });
            if id == "later" {
                let error =
                    saved.expect_err("a competing row cannot replace the first operation owner");
                assert!(format!("{error:#}").contains("compaction changed its original owner"));
            } else {
                saved?;
            }
        }
        let found = store
            .load_session_compaction(session_id, "thread", &compaction.id)?
            .context("first matching session compaction")?;
        assert_eq!(found.id, "first");
        assert!(
            store
                .load_session_compaction("other-session", "thread", &compaction.id)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn exchange_compaction_lifecycle_updates_only_its_admitted_row() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        {
            return indexed_compaction_lifecycle_updates_only_its_admitted_row(&mut store);
        }
    }

    #[test]
    fn recovery_unconfirms_exchange_owned_compaction() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        {
            return indexed_recovery_unconfirms_exchange_owned_compaction(&mut store);
        }
    }

    fn indexed_active_compaction_refuses_wrong_owner_and_tail(
        store: &mut SqliteStore,
    ) -> Result<()> {
        let session = "session";
        store.save_session(&super::super::test::session(session, "D:/work"))?;
        let (mut exchange, address) = indexed_compaction_turn(store, session, "active", 1, 40)?;
        let compaction = running_compaction(&address, "operation", 45);
        let prior = Compaction {
            id: "prior".into(),
            ..compaction.clone()
        };
        project_active_compaction(store, &mut exchange, &address, &prior, 45)?;
        let prior_node = exchange
            .source_node(0)
            .context("missing prior source row")?
            .id()
            .to_owned();

        let mut wrong_owner = store
            .load_exchange(&exchange.id)?
            .context("missing durable exchange")?;
        wrong_owner.agent_id = "another-owner".into();
        assert!(
            store
                .retain_active_exchange_compaction(
                    session,
                    &wrong_owner,
                    &compaction,
                    46,
                    Some(&address)
                )
                .is_err()
        );
        let mut wrong_tail = store
            .load_exchange(&exchange.id)?
            .context("missing durable exchange")?;
        wrong_tail.observe_compaction(
            Compaction {
                id: "unstored".into(),
                ..compaction.clone()
            },
            46,
        );
        assert!(
            store
                .retain_active_exchange_compaction(
                    session,
                    &wrong_tail,
                    &compaction,
                    46,
                    Some(&address)
                )
                .is_err()
        );

        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_active_compaction_header_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'compaction rewrote its exchange header'); END;
             CREATE TEMP TRIGGER forbid_active_compaction_insert BEFORE INSERT ON session_event
             WHEN NEW.kind = 'compaction_started'
             BEGIN SELECT RAISE(ABORT,'compaction source append refused'); END;",
        )?;
        let error = store
            .retain_active_exchange_compaction(session, &exchange, &compaction, 46, Some(&address))
            .expect_err("the refused source append must abort admission");
        assert!(format!("{error:#}").contains("compaction source append refused"));
        assert_eq!(
            store
                .load_exchange(&exchange.id)?
                .context("missing durable exchange")?
                .source_node_count(),
            1
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_active_compaction_insert")?;

        let edit = store.retain_active_exchange_compaction(
            session,
            &exchange,
            &compaction,
            46,
            Some(&address),
        )?;
        assert!(
            matches!(&edit.predecessor, CompactionPredecessor::Tail(Some(id)) if id == &prior_node)
        );
        assert_eq!(
            exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?,
            Some((1, true))
        );
        let completed = Compaction {
            state: CompactionState::Completed,
            ..compaction
        };
        let edit = store.retain_active_exchange_compaction(
            session,
            &exchange,
            &completed,
            48,
            Some(&address),
        )?;
        assert!(matches!(
            &edit.predecessor,
            CompactionPredecessor::Existing(_)
        ));
        assert_eq!(
            exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?,
            Some((1, true))
        );
        let restored = store
            .load_exchange(&exchange.id)?
            .context("missing durable exchange")?;
        assert_eq!(restored.source_node_count(), 2);
        assert_eq!(
            restored.source_node(0).context("missing prior row")?.id(),
            prior_node
        );
        let state: Vec<_> = restored
            .compactions()
            .map(|row| (row.id.as_str(), row.state))
            .collect();
        assert_eq!(
            state,
            [
                ("prior", CompactionState::Running),
                ("operation", CompactionState::Completed)
            ]
        );
        Ok(())
    }

    fn indexed_late_compaction_rolls_back_failed_source_admission(
        store: &mut SqliteStore,
    ) -> Result<()> {
        let session = "session";
        store.save_session(&super::super::test::session(session, "D:/work"))?;
        let (mut original, address) = indexed_compaction_turn(store, session, "original", 1, 40)?;
        let prior = Compaction {
            state: CompactionState::Completed,
            completed_at_ms: Some(46),
            ..running_compaction(&address, "prior", 45)
        };
        project_active_compaction(store, &mut original, &address, &prior, 46)?;
        let prior_node = original
            .source_node(0)
            .context("missing original compaction")?
            .id()
            .to_owned();
        close_indexed_compaction_turn(
            store,
            &mut original,
            &address,
            TerminalCompactionPolicy::UnconfirmThread { observed_at_ms: 47 },
        )?;
        let (current, current_address) = indexed_compaction_turn(store, session, "current", 2, 49)?;
        let late = Compaction {
            id: "late".into(),
            started_at_ms: None,
            completed_at_ms: None,
            ..prior
        };
        let mut wrong_native_turn = address.clone();
        wrong_native_turn.turn_id = forge_provider_api::TurnId::new("unrecognized")?;
        assert!(
            store
                .admit_late_exchange_compaction(session, &wrong_native_turn, &late, 50)?
                .is_none()
        );

        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_late_compaction_header_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'late compaction rewrote its exchange header'); END;
             CREATE TEMP TRIGGER forbid_late_compaction_event BEFORE INSERT ON session_event
             WHEN NEW.kind = 'compaction_finished' AND json_extract(NEW.details, '$.id') = 'late'
             BEGIN SELECT RAISE(ABORT,'late compaction append refused'); END;",
        )?;
        let error = store
            .admit_late_exchange_compaction(session, &address, &late, 50)
            .expect_err("the refused event must abort admission");
        assert!(format!("{error:#}").contains("late compaction append refused"));
        let restored = store
            .load_exchange(&original.id)?
            .context("missing original exchange")?;
        assert_eq!(restored.source_node_count(), 1);
        assert_eq!(
            restored.source_node(0).context("missing prior row")?.id(),
            prior_node
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_late_compaction_event")?;

        let first = store
            .admit_late_exchange_compaction(session, &address, &late, 50)?
            .context("missing admitted late compaction")?;
        assert!(
            matches!(&first.predecessor, CompactionPredecessor::Tail(Some(id)) if id == &prior_node)
        );
        let repeat = store
            .admit_late_exchange_compaction(session, &address, &late, 50)?
            .context("missing replayed late compaction")?;
        assert_eq!(repeat.node.id(), first.node.id());
        assert!(matches!(
            &repeat.predecessor,
            CompactionPredecessor::Existing(_)
        ));
        assert!(
            store
                .admit_late_exchange_compaction(session, &current_address, &late, 50)?
                .is_none()
        );
        let restored = store
            .load_exchange(&original.id)?
            .context("missing original exchange")?;
        assert_eq!(restored.source_node_count(), 2);
        assert_eq!(
            restored.source_node(0).context("missing prior row")?.id(),
            prior_node
        );
        assert_eq!(
            restored
                .compactions()
                .last()
                .context("missing late compaction")?
                .completed_at_ms,
            Some(50)
        );
        assert!(
            store
                .load_exchange(&current.id)?
                .context("missing current exchange")?
                .compactions()
                .next()
                .is_none()
        );
        Ok(())
    }

    fn indexed_compaction_lifecycle_updates_only_its_admitted_row(
        store: &mut SqliteStore,
    ) -> Result<()> {
        let session = "session";
        let other_session = "other-session";
        for id in [session, other_session] {
            store.save_session(&super::super::test::session(id, "D:/work"))?;
        }
        let (mut original, address) = indexed_compaction_turn(store, session, "active", 1, 40)?;
        let (mut foreign, foreign_address) =
            indexed_compaction_turn(store, other_session, "foreign", 1, 40)?;
        let mut progress = running_compaction(&address, "same-operation", 40);
        progress.result.context_tokens_before = Some(75);
        let sibling = running_compaction(&address, "other-operation", 41);
        let foreign_progress = running_compaction(&foreign_address, &progress.id, 40);
        project_active_compaction(store, &mut original, &address, &progress, 40)?;
        project_active_compaction(store, &mut original, &address, &sibling, 41)?;
        project_active_compaction(store, &mut foreign, &foreign_address, &foreign_progress, 40)?;
        assert_eq!(
            store.exchange_compaction_owner(
                session,
                &progress.thread_id,
                &progress.id,
                Some(&foreign.id)
            )?,
            Some(original.id.clone())
        );
        assert_eq!(
            store.exchange_compaction_owner(
                other_session,
                &foreign_progress.thread_id,
                &progress.id,
                None
            )?,
            Some(foreign.id.clone())
        );
        assert!(
            store
                .observe_retained_exchange_compaction(other_session, &original.id, &progress, 55)?
                .is_none()
        );
        let (later, later_address) = indexed_compaction_turn(store, session, "later", 2, 42)?;
        assert!(
            store
                .admit_late_exchange_compaction(session, &later_address, &progress, 42)?
                .is_none()
        );
        assert_eq!(
            store.exchange_compaction_owner(
                session,
                &progress.thread_id,
                &progress.id,
                Some(&later.id)
            )?,
            Some(original.id.clone())
        );

        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_compaction_lifecycle_header_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'compaction rewrote its exchange header'); END;",
        )?;
        let mut complete = Compaction {
            state: CompactionState::Completed,
            started_at_ms: None,
            ..progress
        };
        complete.result.context_tokens_before = None;
        complete.result.context_tokens_after = Some(30);
        for time in [55, 56] {
            let edit = store
                .observe_retained_exchange_compaction(session, &original.id, &complete, time)?
                .context("missing retained original compaction")?;
            assert_eq!(
                original.project_retained_compaction_edit(&edit.node, &edit.predecessor)?,
                Some((0, time == 55))
            );
        }
        let revisions: i64 = store.connection().query_row(
            "SELECT count(*) FROM session_event WHERE exchange_id = ?1 AND kind = 'compaction_updated'",
            [&original.id], |row| row.get(0),
        )?;
        assert_eq!(revisions, 1);
        let restored = store
            .load_exchange(&original.id)?
            .context("missing original exchange")?;
        let mut compactions = restored.compactions();
        let retained = compactions.next().context("missing retained compaction")?;
        assert_eq!(retained.state, CompactionState::Completed);
        assert_eq!(retained.started_at_ms, Some(40));
        assert_eq!(retained.completed_at_ms, Some(55));
        assert_eq!(retained.result.context_tokens_before, Some(75));
        assert_eq!(retained.result.context_tokens_after, Some(30));
        assert_eq!(compactions.next(), Some(&sibling));
        let foreign = store
            .load_exchange(&foreign.id)?
            .context("missing foreign exchange")?;
        assert_eq!(foreign.compactions().next(), Some(&foreign_progress));
        Ok(())
    }

    fn indexed_recovery_unconfirms_exchange_owned_compaction(
        store: &mut SqliteStore,
    ) -> Result<()> {
        let session = "session";
        store.save_session(&super::super::test::session(session, "D:/work"))?;
        store.acquire_session_lease(session, "replacement")?;
        let (mut closed, closed_address) =
            indexed_compaction_turn(store, session, "closed", 1, 40)?;
        let background = running_compaction(&closed_address, "background", 45);
        project_active_compaction(store, &mut closed, &closed_address, &background, 45)?;
        close_indexed_compaction_turn(
            store,
            &mut closed,
            &closed_address,
            TerminalCompactionPolicy::Preserve,
        )?;

        let (mut exchange, address) = indexed_compaction_turn(store, session, "recovering", 2, 70)?;
        let compaction = Compaction {
            manual: true,
            ..running_compaction(&address, "running", 80)
        };
        project_active_compaction(store, &mut exchange, &address, &compaction, 80)?;
        let node_id = exchange
            .source_node(0)
            .context("missing active compaction")?
            .id()
            .to_owned();
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_compaction_recovery BEFORE INSERT ON session_event
             WHEN NEW.kind = 'compaction_updated'
             BEGIN SELECT RAISE(ABORT,'compaction recovery append refused'); END;",
        )?;
        let error = store
            .recover_event_work(session, 120)
            .expect_err("compaction write failure must abort recovery");
        assert!(format!("{error:#}").contains("compaction recovery append refused"));
        let previous = store
            .load_exchange(&exchange.id)?
            .context("missing unsettled exchange")?;
        assert_eq!(previous.turn[0].state(), crate::turn::TurnState::Running);
        assert_eq!(previous.compactions().next(), Some(&compaction));
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_compaction_recovery")?;

        store.recover_event_work(session, 120)?;
        store.recover_event_work(session, 140)?;
        let recovered = store
            .load_exchange(&exchange.id)?
            .context("missing recovered exchange")?;
        assert_eq!(
            recovered
                .source_node(0)
                .context("missing recovered compaction")?
                .id(),
            node_id
        );
        let retained = recovered
            .compactions()
            .next()
            .context("missing recovered compaction")?;
        assert_eq!(retained.state, CompactionState::Unconfirmed);
        assert_eq!(retained.completed_at_ms, Some(80));
        let mut revisions = store.connection().prepare(
            "SELECT turn_id, occurred_at_ms FROM session_event WHERE exchange_id = ?1 AND kind = 'compaction_updated'",
        )?;
        let revisions = revisions
            .query_map([&exchange.id], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, i64>(1)?))
            })?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(
            revisions,
            vec![(address.scope.turn_id.as_str().to_owned(), 120)]
        );
        let restored = store
            .load_exchange(&closed.id)?
            .context("missing previously closed exchange")?;
        assert_eq!(restored.state(), closed.state());
        assert_eq!(restored.compactions().next(), Some(&background));
        Ok(())
    }

    fn running_compaction(address: &TurnAddress, id: &str, at: i64) -> Compaction {
        Compaction {
            id: id.into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(at),
            completed_at_ms: None,
            result: Default::default(),
        }
    }

    fn project_active_compaction(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        compaction: &Compaction,
        at: i64,
    ) -> Result<()> {
        let edit = store.retain_active_exchange_compaction(
            &exchange.session_id,
            exchange,
            compaction,
            at,
            Some(address),
        )?;
        assert!(
            exchange
                .project_retained_compaction_edit(&edit.node, &edit.predecessor)?
                .is_some()
        );
        Ok(())
    }
}
