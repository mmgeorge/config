use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::exchange::{CompactionPredecessor, Exchange, ExchangeNode, TerminalCompactionPolicy, TerminalTurn};
use crate::provider::{Compaction, ScopeOwner, TurnAddress};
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

/// Index session compactions by provider identity, independent of their timeline row IDs.
pub(super) fn initialize(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE INDEX session_event_compaction ON session_event_record(
            session_id, json_extract(payload,'$.compaction.thread_id'), json_extract(payload,'$.compaction.id'))
         WHERE json_extract(payload,'$.kind')='compaction';",
    )?;
    Ok(())
}

impl SqliteStore {
    /// Commit a compaction under the current live exchange and exact source predecessor.
    pub(crate) fn retain_active_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange: &Exchange,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<RetainedCompaction> {
        ensure!(exchange.session_id == session_id, "compaction belongs to another session");
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        let transaction = self.connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let tail = exchange.source_node_count().checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(ExchangeNode::id);
        let matches: bool = transaction.query_row(
            "SELECT EXISTS(
                 SELECT 1 FROM exchange_record AS exchange
                 JOIN exchange_source_order AS source ON source.exchange_id=exchange.id
                 WHERE exchange.id=?1 AND exchange.session_id=?2 AND exchange.agent_id=?3
                   AND exchange.ordinal=?4 AND json_extract(exchange.payload,'$.state')=json_extract(?5,'$')
                   AND source.last_node IS ?6
             )",
            params![exchange.id, session_id, exchange.agent_id, i64::try_from(exchange.ordinal)?,
                super::encode(&exchange.state())?, tail],
            |row| row.get(0),
        )?;
        ensure!(matches, "active compaction changed its durable exchange predecessor");
        let (node, predecessor) = retain(&transaction, session_id, &exchange.id, compaction, now_ms)?;
        ensure!(
            exchange.retained_compaction_predecessor_matches(&node, &predecessor),
            "active compaction changed its live source predecessor"
        );
        transaction.commit()?;
        Ok(RetainedCompaction { exchange_id: exchange.id.clone(), node, predecessor })
    }

    /// Load the first admitted session compaction matching the provider operation.
    pub(crate) fn load_session_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        self.load_payload(
            "SELECT payload FROM session_event_record
             WHERE session_id=?1 AND json_extract(payload,'$.kind')='compaction'
               AND json_extract(payload,'$.compaction.thread_id')=?2 AND json_extract(payload,'$.compaction.id')=?3
             ORDER BY rowid LIMIT 1",
            params![session_id, thread_id, operation_id],
        )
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
        let transaction = self.connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let exchange: Option<String> = transaction.query_row(
            "SELECT owner.exchange_id FROM exchange_turn_address AS owner
             JOIN exchange_record AS exchange ON exchange.id=owner.exchange_id
             WHERE exchange.session_id=?1 AND owner.session_id=?1
               AND owner.native_thread=?2 AND owner.native_turn=?3
               AND owner.invocation_exchange=?4 AND owner.agent_id=?5
               AND owner.invocation_thread=?6 AND owner.invocation_turn=?7
               AND exchange.agent_id=owner.agent_id",
            params![session_id, address.thread_id.as_str(), address.turn_id.as_str(),
                address.scope.exchange_id.as_str(), address.scope.owner().agent_id().as_str(),
                address.scope.thread_id.as_str(), address.scope.turn_id.as_str()],
            |row| row.get(0),
        ).optional()?;
        let Some(exchange) = exchange else {
            return Ok(None);
        };
        let (node, predecessor) = retain(&transaction, session_id, &exchange, compaction, now_ms)?;
        transaction.commit()?;
        Ok(Some(RetainedCompaction { exchange_id: exchange, node, predecessor }))
    }

    /// Identify the status root with the same precedence as session observation.
    pub(crate) fn compaction_status_root(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::exchange::ExchangeState)>> {
        let root = self.connection.query_row(
            "WITH owner(id) AS (
                SELECT coalesce(
                    (SELECT id FROM exchange_record WHERE session_id=?1 AND agent_id=?2
                        AND json_extract(payload,'$.state')='running' ORDER BY ordinal DESC LIMIT 1),
                    (SELECT id FROM exchange_record WHERE session_id=?1 AND agent_id=?2
                        AND json_extract(payload,'$.state')='finalizing' ORDER BY ordinal DESC LIMIT 1),
                    (SELECT id FROM exchange_record WHERE session_id=?1 AND agent_id=?2
                        ORDER BY ordinal DESC LIMIT 1))
             )
             SELECT exchange_record.id,json_quote(json_extract(payload,'$.state'))
             FROM exchange_record JOIN owner ON owner.id=exchange_record.id",
            params![session_id, HarnessSession::primary_agent_id(session_id)],
            |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)),
        ).optional()?;
        root.map(|(id, state)| Ok((id, super::decode(&state)?))).transpose()
    }

    /// Resolve the original compaction owner from the source-node index.
    pub(crate) fn exchange_compaction_owner(
        &self,
        session_id: &str,
        thread_id: &str,
        compaction_id: &str,
        preferred_exchange: Option<&str>,
    ) -> Result<Option<String>> {
        Ok(self.connection.query_row(
            "SELECT source.exchange_id FROM exchange_source_node AS source
             JOIN exchange_record ON exchange_record.id=source.exchange_id
             WHERE exchange_record.session_id=?1 AND source.kind='compaction'
               AND source.related_id=?2 AND source.related_thread=?3
             ORDER BY (source.exchange_id=?4) DESC,(exchange_record.agent_id=?5) DESC,exchange_record.ordinal LIMIT 1",
            params![session_id, compaction_id, thread_id, preferred_exchange, HarnessSession::primary_agent_id(session_id)],
            |row| row.get(0),
        ).optional()?)
    }

    /// Read compaction evidence from one exchange without hydrating its other source rows.
    pub(crate) fn load_exchange_compaction(
        &self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
    ) -> Result<Option<Compaction>> {
        self.settle_write_behind();
        let row = read(self.connection(), session_id, exchange_id, compaction)?;
        row.map(|(id, payload)| decode_row(&id, &payload, compaction).map(|compaction| *compaction))
            .transpose()
    }

    /// Edit an admitted compaction and return the committed node at its original position.
    pub(crate) fn update_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
        change: impl FnOnce(&mut Compaction),
    ) -> Result<Option<RetainedCompaction>> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        let transaction = self.connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some((id, previous)) = read(&transaction, session_id, exchange_id, compaction)? else {
            return Ok(None);
        };
        let (node, predecessor) = write(&transaction, exchange_id, id, previous, compaction, change)?;
        transaction.commit()?;
        Ok(Some(RetainedCompaction { exchange_id: exchange_id.to_owned(), node, predecessor }))
    }
}

fn retain(
    connection: &Connection,
    session_id: &str,
    exchange: &str,
    compaction: &Compaction,
    now_ms: i64,
) -> Result<(ExchangeNode, CompactionPredecessor)> {
    if let Some((id, previous)) = read(connection, session_id, exchange, compaction)? {
        return write(connection, exchange, id, previous, compaction, |retained| {
            retained.observe(compaction.clone(), now_ms);
        });
    }
    let (node, tail) =
        super::history_order::append_compaction(connection, exchange, compaction.clone(), now_ms)?;
    Ok((node, CompactionPredecessor::Tail(tail)))
}

/// Unconfirm the exact active compaction set in the terminal transaction.
pub(super) fn settle_terminal_compactions(
    connection: &Connection,
    exchange: &str,
    terminal: &TerminalTurn,
) -> Result<()> {
    if matches!(terminal.compaction_policy, TerminalCompactionPolicy::Preserve) {
        ensure!(terminal.compactions.is_empty(), "preserved compaction has a terminal edit");
        return Ok(());
    }
    let thread = terminal.turn.address.thread_id.as_str();
    let active_count: i64 = connection.query_row(
        "SELECT count(*) FROM exchange_source_node
         WHERE exchange_id=?1 AND kind='compaction' AND related_thread=?2
           AND json_extract(payload,'$.compaction.state')='running'",
        params![exchange, thread],
        |row| row.get(0),
    )?;
    ensure!(
        active_count == i64::try_from(terminal.compactions.len())?,
        "terminal compaction set changed its durable predecessor"
    );
    if terminal.compactions.is_empty() {
        return Ok(());
    }
    let mut current = connection.prepare_cached(
        "SELECT payload FROM exchange_source_node
         WHERE exchange_id=?1 AND node_id=?2 AND kind='compaction' AND related_thread=?3",
    )?;
    let mut update = connection.prepare_cached(
        "UPDATE exchange_source_node SET payload=json_set(payload,
            '$.compaction.state','unconfirmed','$.compaction.completed_at_ms',?3)
         WHERE exchange_id=?1 AND node_id=?2",
    )?;
    for compaction in &terminal.compactions {
        let payload: String = current.query_row(
            params![exchange, compaction.node_id, thread], |row| row.get(0),
        ).context("terminal compaction lost its durable source node")?;
        let previous = decode_row(&compaction.node_id, &payload, &compaction.previous)?;
        ensure!(
            previous.as_ref() == &compaction.previous,
            "terminal compaction changed its durable predecessor"
        );
        let updated = update.execute(params![exchange, compaction.node_id, compaction.completed_at_ms])?;
        ensure!(updated == 1, "terminal compaction lost its durable source node");
    }
    advance_source_revision(connection, exchange)
}

fn write(
    connection: &Connection,
    exchange: &str,
    id: String,
    previous: String,
    compaction: &Compaction,
    change: impl FnOnce(&mut Compaction),
) -> Result<(ExchangeNode, CompactionPredecessor)> {
    let retained = decode_row(&id, &previous, compaction)?;
    let mut current = retained.clone();
    change(&mut current);
    ensure!(
        current.id == compaction.id && current.thread_id == compaction.thread_id,
        "compaction update changed its original identity",
    );
    let changed = current != retained;
    let row = ExchangeNode::Compaction { id, compaction: current };
    if changed {
        connection.execute(
            "UPDATE exchange_source_node SET payload=?3 WHERE exchange_id=?1 AND node_id=?2",
            params![exchange, row.id(), super::encode(&row)?],
        )?;
        advance_source_revision(connection, exchange)?;
    }
    Ok((row, CompactionPredecessor::Existing(retained)))
}

fn advance_source_revision(connection: &Connection, exchange: &str) -> Result<()> {
    let updated = connection.execute(
        "UPDATE exchange_source_order SET revision=revision+1 WHERE exchange_id=?1",
        [exchange],
    )?;
    ensure!(updated == 1, "compaction owner has no durable source order");
    Ok(())
}

fn read(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    compaction: &Compaction,
) -> Result<Option<(String, String)>> {
    Ok(connection.query_row(
        "SELECT source.node_id,source.payload FROM exchange_source_node AS source
         JOIN exchange_record ON exchange_record.id=source.exchange_id
         WHERE exchange_record.session_id=?1 AND source.exchange_id=?2
           AND source.kind='compaction' AND source.related_id=?3 AND source.related_thread=?4",
        params![session_id, exchange_id, compaction.id, compaction.thread_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    ).optional()?)
}

fn decode_row(id: &str, payload: &str, expected: &Compaction) -> Result<Box<Compaction>> {
    let node: ExchangeNode = super::decode(payload).context("decode stored compaction")?;
    let ExchangeNode::Compaction { id: stored_id, compaction } = node else {
        anyhow::bail!("stored compaction has a different source kind");
    };
    ensure!(
        stored_id == id && compaction.id == expected.id && compaction.thread_id == expected.thread_id,
        "stored compaction disagrees with its indexed identity",
    );
    Ok(compaction)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::CompactionState;
    use crate::session::SessionStore;

    #[test]
    fn active_compaction_append_commits_only_the_addressed_source_tail() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut parent = super::super::test::running_exchange("parent");
        store.save_session(&super::super::test::session(&parent.session_id, "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary(&parent.session_id, 0))?;
        let child = crate::agent::Agent::pending(&parent.session_id, "explorer", "inspect", 0);
        store.save_agent_run(&child)?;
        let mut exchange = super::super::test::running_exchange("child");
        exchange.agent_id.clone_from(&child.id);
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 40)?;
        let compaction = Compaction {
            id: "operation".into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(45),
            completed_at_ms: None,
            result: Default::default(),
        };
        let previous = Compaction { id: "prior".into(), ..compaction.clone() };
        exchange.observe_compaction(previous, 45);
        parent.observe_compaction(compaction.clone(), 44);
        store.save_exchange(&parent)?;
        store.save_exchange(&exchange)?;

        let mut wrong_agent = store.load_exchange(&exchange.id)?.context("durable child")?;
        wrong_agent.agent_id.clone_from(&parent.agent_id);
        assert!(store.retain_active_exchange_compaction(
            &parent.session_id, &wrong_agent, &compaction, 46,
        ).is_err());
        let mut wrong_tail = store.load_exchange(&exchange.id)?.context("durable child")?;
        wrong_tail.observe_compaction(Compaction { id: "unstored".into(), ..compaction.clone() }, 46);
        assert!(store.retain_active_exchange_compaction(
            &parent.session_id, &wrong_tail, &compaction, 46,
        ).is_err());

        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_active_compaction_header BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'compaction rewrote its exchange header'); END;
             CREATE TEMP TRIGGER refuse_active_compaction_tail BEFORE UPDATE ON exchange_source_order
             BEGIN SELECT RAISE(ABORT,'compaction tail failure'); END;",
        )?;
        let error = store.retain_active_exchange_compaction(&parent.session_id, &exchange, &compaction, 46)
            .expect_err("tail failure aborts admission");
        assert!(format!("{error:#}").contains("compaction tail failure"));
        assert!(store.load_exchange_compaction(&parent.session_id, &exchange.id, &compaction)?.is_none());
        assert_eq!(exchange.source_node_count(), 1);

        store.connection().execute_batch("DROP TRIGGER refuse_active_compaction_tail")?;
        let edit = store.retain_active_exchange_compaction(&parent.session_id, &exchange, &compaction, 46)?;
        assert!(matches!(&edit.predecessor, CompactionPredecessor::Tail(Some(id))
            if id == exchange.source_node(0).unwrap().id()));
        assert_eq!(exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?, Some((1, true)));
        let completed = Compaction { state: CompactionState::Completed, ..compaction.clone() };
        let edit = store.retain_active_exchange_compaction(&parent.session_id, &exchange, &completed, 48)?;
        assert!(matches!(&edit.predecessor, CompactionPredecessor::Existing(_)));
        assert_eq!(exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?, Some((1, true)));
        let restored = store.load_exchange(&exchange.id)?.context("active compaction exchange")?;
        assert_eq!(crate::codec::to_value(restored)?, crate::codec::to_value(exchange)?);
        let retained = store.load_exchange_compaction(&parent.session_id, &parent.id, &compaction)?
            .context("parent's colliding compaction")?;
        assert_eq!(retained.state, CompactionState::Running);
        Ok(())
    }

    #[test]
    fn late_compaction_appends_to_its_admitted_turn_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut original = super::super::test::running_exchange("original");
        store.save_session(&super::super::test::session(&original.session_id, "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary(&original.session_id, 0))?;
        let address = crate::turn::test_support::address(&original, "turn");
        original.start_turn(address.clone(), 40)?;
        let prior = Compaction {
            id: "prior".into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Completed,
            manual: false,
            started_at_ms: Some(45),
            completed_at_ms: Some(46),
            result: Default::default(),
        };
        original.observe_compaction(prior.clone(), 46);
        original.finish(crate::exchange::ExchangeOutcome::Interrupted, 48)?;
        store.save_exchange(&original)?;

        let late = Compaction {
            id: "operation-collision".into(),
            started_at_ms: None,
            completed_at_ms: None,
            ..prior
        };
        let mut competing = super::super::test::running_exchange("competing");
        competing.ordinal = 2;
        competing.observe_compaction(late.clone(), 49);
        store.save_exchange(&competing)?;

        let mut wrong_native_turn = address.clone();
        wrong_native_turn.turn_id = forge_provider_api::TurnId::new("unrecognized")?;
        assert!(store.admit_late_exchange_compaction(
            &original.session_id, &wrong_native_turn, &late, 50,
        )?.is_none());
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_late_compaction_header_rewrite BEFORE UPDATE ON exchange_record
               BEGIN SELECT RAISE(ABORT,'late compaction must update only its source order'); END;
             CREATE TEMP TRIGGER forbid_late_compaction_source_advance BEFORE UPDATE ON exchange_source_order
               BEGIN SELECT RAISE(ABORT,'source order cannot advance'); END;",
        )?;
        let error = store.admit_late_exchange_compaction(&original.session_id, &address, &late, 50)
            .expect_err("the failed source advance must abort admission");
        assert!(format!("{error:#}").contains("source order cannot advance"));
        let restored = store.load_exchange(&original.id)?.context("original exchange")?;
        assert_eq!(restored.node_list.len(), 1);
        assert_eq!(restored.node_list[0].id(), original.node_list[0].id());
        store.connection().execute_batch("DROP TRIGGER forbid_late_compaction_source_advance")?;
        let first = store.admit_late_exchange_compaction(&original.session_id, &address, &late, 50)?
            .context("first late compaction")?;
        assert_eq!(first.exchange_id, original.id);
        assert!(matches!(&first.predecessor, CompactionPredecessor::Tail(Some(id))
            if id == original.node_list[0].id()));
        let repeat = store.admit_late_exchange_compaction(&original.session_id, &address, &late, 50)?
            .context("replayed late compaction")?;
        let ExchangeNode::Compaction { compaction, .. } = first.node else {
            unreachable!("late compaction admission must return a compaction node");
        };
        assert!(matches!(repeat.predecessor, CompactionPredecessor::Existing(previous)
            if previous == compaction));
        let restored = store.load_exchange(&original.id)?.context("addressed exchange")?;
        assert_eq!(restored.node_list.len(), 2);
        assert_eq!(restored.node_list[0].id(), original.node_list[0].id());
        let retained = restored.compactions().last().context("late compaction")?;
        assert_eq!(retained.id, late.id);
        assert_eq!(retained.completed_at_ms, Some(50));
        let competing = store.load_exchange_compaction(&competing.session_id, &competing.id, &late)?
            .context("competing compaction")?;
        assert_eq!(competing.completed_at_ms, Some(49));
        Ok(())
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
        for (id, thread) in [("different-thread", "other-thread"), ("first", "thread"), ("later", "thread")] {
            let mut compaction = compaction.clone();
            compaction.thread_id = thread.into();
            store.save_session_event(&SessionEventRecord {
                id: id.into(),
                session_id: session_id.into(),
                owner: crate::timeline::TimelineOwner::session(session_id),
                created_at_ms: 40,
                detail: crate::timeline::SessionEventKind::Compaction { compaction: Box::new(compaction) },
            })?;
        }
        let found = store.load_session_compaction(session_id, "thread", &compaction.id)?
            .context("first matching session compaction")?;
        assert_eq!(found.id, "first");
        assert!(store.load_session_compaction("other-session", "thread", &compaction.id)?.is_none());
        Ok(())
    }

    #[test]
    fn exchange_compaction_lifecycle_updates_only_its_admitted_row() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = super::super::test::running_exchange("active");
        let mut foreign = super::super::test::running_exchange("foreign");
        foreign.session_id = "other-session".into();
        foreign.agent_id = HarnessSession::primary_agent_id(&foreign.session_id);
        for session_id in [&exchange.session_id, &foreign.session_id] {
            store.save_session(&super::super::test::session(session_id, "D:/work"))?;
            store.save_agent_run(&crate::agent::Agent::primary(session_id, 0))?;
        }
        let progress = Compaction {
            id: "same-operation".into(),
            thread_id: "original-thread".into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(40),
            completed_at_ms: None,
            result: crate::provider::CompactionResult {
                context_tokens_before: Some(75),
                ..Default::default()
            },
        };
        let mut sibling = progress.clone();
        sibling.thread_id = "other-thread".into();
        exchange.observe_compaction(progress.clone(), 40);
        exchange.observe_compaction(sibling, 41);
        foreign.observe_compaction(progress.clone(), 40);
        store.save_exchange(&exchange)?;
        store.save_exchange(&foreign)?;
        assert_eq!(
            store.exchange_compaction_owner(&exchange.session_id, &progress.thread_id, &progress.id, Some(&foreign.id))?,
            Some(exchange.id.clone()),
        );
        assert_eq!(
            store.exchange_compaction_owner(&foreign.session_id, &progress.thread_id, &progress.id, None)?,
            Some(foreign.id.clone()),
        );
        let mut later = super::super::test::running_exchange("later");
        later.ordinal = 2;
        later.observe_compaction(progress.clone(), 42);
        store.save_exchange(&later)?;
        assert_eq!(
            store.exchange_compaction_owner(&exchange.session_id, &progress.thread_id, &progress.id, Some(&later.id))?,
            Some(later.id.clone()),
        );
        assert!(store.update_exchange_compaction(
            &foreign.session_id,
            &exchange.id,
            &progress,
            |_| unreachable!("another session must not reach the mutation"),
        )?.is_none());
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER refuse_exchange_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'compaction must update only its source row'); END;",
        )?;
        let revision = |store: &SqliteStore| {
            store.connection().query_row(
                "SELECT revision FROM exchange_source_order WHERE exchange_id=?1",
                [&exchange.id],
                |row| row.get::<_, i64>(0),
            )
        };
        let previous_revision = revision(&store)?;
        let mut completed = progress.clone();
        completed.state = CompactionState::Completed;
        completed.started_at_ms = None;
        completed.result.context_tokens_before = None;
        completed.result.context_tokens_after = Some(30);
        for _ in 0..2 {
            assert!(store.update_exchange_compaction(
                &exchange.session_id,
                &exchange.id,
                &completed,
                |retained| retained.observe(completed.clone(), 55),
            )?.is_some());
            assert_eq!(revision(&store)?, previous_revision + 1);
        }
        let retained = store
            .load_exchange_compaction(&exchange.session_id, &exchange.id, &completed)?
            .context("existing compaction")?;
        assert_eq!(retained.state, CompactionState::Completed);
        assert_eq!(retained.started_at_ms, Some(40));
        assert_eq!(retained.completed_at_ms, Some(55));
        assert_eq!(retained.result.context_tokens_before, Some(75));
        assert_eq!(retained.result.context_tokens_after, Some(30));
        let restored = store.load_exchange(&exchange.id)?.context("existing exchange")?;
        assert_eq!(
            restored.compactions().map(|row| (row.thread_id.as_str(), row.state)).collect::<Vec<_>>(),
            [("original-thread", CompactionState::Completed), ("other-thread", CompactionState::Running)],
        );
        let unrelated = store
            .load_exchange_compaction(&foreign.session_id, &foreign.id, &progress)?
            .context("other session's compaction")?;
        assert_eq!(unrelated.state, CompactionState::Running);
        Ok(())
    }

    #[test]
    fn recovery_unconfirms_exchange_owned_compaction() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = super::super::test::running_exchange("recovering");
        store.save_session(&super::super::test::session(&exchange.session_id, "D:/work"))?;
        let agent = crate::agent::Agent::primary(&exchange.session_id, 0);
        store.save_agent_run(&agent)?;
        let compaction = Compaction {
            id: "running".into(),
            thread_id: "thread".into(),
            state: CompactionState::Running,
            manual: true,
            started_at_ms: Some(80),
            completed_at_ms: None,
            result: Default::default(),
        };
        exchange.observe_compaction(compaction.clone(), 80);
        let node_id = exchange.node_list[0].id().to_owned();
        store.save_exchange(&exchange)?;
        store.interrupt_detached_execution(&exchange.session_id)?;
        let recovered = store.load_exchange(&exchange.id)?.context("recovered exchange")?;
        assert_eq!(recovered.node_list[0].id(), node_id);
        let retained = recovered.compactions().next().context("recovered compaction")?;
        assert_eq!(retained.state, CompactionState::Unconfirmed);
        assert_eq!(retained.completed_at_ms, Some(80));
        Ok(())
    }
}
