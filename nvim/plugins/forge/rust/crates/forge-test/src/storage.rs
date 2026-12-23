//! Operate on disposable history through fixture-owned failure and seeding boundaries.
use crate::SessionFixture;
use forge_harness::error::{Context, Result};
use forge_harness::history::{objects, state};
use forge_harness::session::checks::CheckRun;
use forge_harness::session::planning::PlanState;
use forge_history::{
    check::runtime::{admit_live_check, finish_live_check},
    database::HistoryConnection,
    state_code::StateCode,
};
use rusqlite::{Connection, params};
use std::path::Path;

pub mod seed;

impl SessionFixture {
    /// Refuse matching writes until the fixture restores the writer or falls out of scope.
    pub fn reject_write(&self, failure: WriteFailure) -> Result<RejectedWrite> {
        failure.install(self.state.path().join("data"))
    }
}

/// Reject a specific statement on the host's real transaction without taking a lock.
pub enum WriteFailure {
    Prompt,
    GoalObservation,
    ClosingCheckpoint,
    ForkSession,
}

impl WriteFailure {
    pub fn install(self, data: impl AsRef<Path>) -> Result<RejectedWrite> {
        let (trigger, condition, reason) = match self {
            Self::Prompt => (
                "refuse_prompt",
                "INSERT ON prompt",
                "authored prompt refused",
            ),
            Self::GoalObservation => (
                "refuse_goal_observation",
                "UPDATE OF task ON session WHEN json_type(NEW.task,'$.observed_turn')='object'",
                "goal observation refused",
            ),
            Self::ClosingCheckpoint => (
                "reject_closing_checkpoint",
                "INSERT ON checkpoint WHEN EXISTS (SELECT 1 FROM exchange
                    WHERE baseline_checkpoint_id IS NOT NULL AND closed_at_ms IS NULL)",
                "test refused closing checkpoint",
            ),
            Self::ForkSession => (
                "reject_fork_session",
                "INSERT ON session WHEN NEW.source_turn_id IS NOT NULL",
                "test refused fork session",
            ),
        };
        #[expect(
            clippy::disallowed_methods,
            reason = "install a scoped write failure independently of the service writer"
        )]
        let database = HistoryConnection::open(data.as_ref())?;
        database.execute_batch(&format!(
            "CREATE TRIGGER {trigger} BEFORE {condition} BEGIN SELECT RAISE(ABORT,'{reason}'); END;"
        ))?;
        Ok(RejectedWrite {
            database,
            trigger: Some(trigger),
        })
    }
}

#[must_use = "keep the write failure active until the affected request completes"]
pub struct RejectedWrite {
    database: HistoryConnection,
    trigger: Option<&'static str>,
}

impl RejectedWrite {
    pub fn restore(mut self) -> Result<()> {
        self.remove()
    }

    fn remove(&mut self) -> Result<()> {
        if let Some(trigger) = self.trigger {
            self.database
                .execute_batch(&format!("DROP TRIGGER {trigger}"))?;
            self.trigger = None;
        }
        Ok(())
    }
}

impl Drop for RejectedWrite {
    fn drop(&mut self) {
        let _ = self.remove();
    }
}

/// Seed archived rows that the live service cannot create, including malformed recovery inputs.
#[expect(
    clippy::disallowed_methods,
    reason = "seed a disposable existing database outside the live writer's transaction"
)]
fn archive(data: &Path) -> Result<Connection> {
    Ok(Connection::open(state::database(data))?)
}

/// Persist both sides of the real check writer without launching a command.
pub fn seed_check_runs(data: &Path, runs: &[(CheckRun, CheckRun)]) -> Result<()> {
    let mut database = archive(data)?;
    let objects = objects::open(data)?;
    for (admitted, finished) in runs {
        let transaction = database.transaction()?;
        transaction.execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
             SELECT ?1, id, 1, 1, 0, workspace_path FROM session WHERE id = ?2",
            params![
                admitted
                    .owner
                    .exchange_id()
                    .context("check missing exchange")?,
                admitted.owner.session_id()
            ],
        )?;
        transaction.execute(
            "INSERT INTO exchange_summary(exchange_id) VALUES (last_insert_rowid())",
            [],
        )?;
        transaction.commit()?;
        admit_live_check(&mut database, &objects, admitted, None)?;
        finish_live_check(&mut database, &objects, finished, false)?;
    }
    Ok(())
}

pub fn seed_malformed_pending_receipt(data: &Path, session: &str) -> Result<()> {
    archive(data)?.execute(
        "INSERT INTO command_receipt(session_id, command_id, request_json, state)
         VALUES(?1, 'broken', 'invalid-json', 'pending')",
        [session],
    )?;
    Ok(())
}

impl SessionFixture {
    /// An unreadable neighboring body detects accidental eager hydration.
    pub fn seed_paged_notice(&self, source: &str) -> Result<()> {
        let connection = archive(&self.state.path().join("data"))?;
        connection.execute(
            "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
                 body_stream_id, body_end_byte, body_text)
             VALUES (2, ?1, 11, 9, 'Deferred notice', '/other',
                 'deferred-notice', 1, CAST(X'FF' AS TEXT));",
            [&self.session],
        )?;
        connection.execute(
            "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
                 body_stream_id, body_end_byte, body_text)
             VALUES (1, ?3, 10, 9, 'Paged notice', '/paged', 'paged-notice', ?1, ?2)",
            params![i64::try_from(source.len())?, source, self.session],
        )?;
        Ok(())
    }

    /// Give listing a fork, a recall-only session, a background session, and mixed plan states.
    pub fn seed_session_catalog(&self) -> Result<()> {
        let mut database = archive(&self.state.path().join("data"))?;
        let transaction = database.transaction()?;
        for (id, kind, created, updated, parent) in [
            ("older", 0, 10, 90, None),
            ("newer", 0, 20, 30, None),
            ("background", 2, 40, 50, None),
            ("inherited", 5, 25, 25, Some("older")),
        ] {
            transaction.execute("INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
                 SELECT ?1, workspace_path, ?1, ?2, ?3, provider, settings, 0, ?4, ?5 FROM session WHERE id=?6",
                 params![id,kind,parent,created,updated,self.session])?;
        }
        transaction.execute_batch(
            "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
             VALUES (1, 'older', 3, 10, 50, 0, '/workspace'), (2, 'older', 1, 60, NULL, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);
             RELEASE fixture_exchange;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, provider_boundary_id)
             VALUES (1, 2, 'mock', 4, 60, 70, NULL), (2, 1, 'mock', 2, 10, 50, 'fork-checkpoint');
             UPDATE session SET source_turn_id = 2, provider_thread_id = 'inherited-native' WHERE id = 'inherited';
             INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'newer', 1);",
        )?;
        for (id, state) in [
            ("accepted", PlanState::Accepted),
            ("review", PlanState::AwaitingReview),
            ("cancelled", PlanState::Cancelled),
            ("rejected", PlanState::Rejected),
            ("draft", PlanState::Generating),
        ] {
            transaction.execute("INSERT INTO plan (id, session_id, title, state, draft_revision) VALUES (?1,'older',?1,?2,1)",params![id,StateCode(state)])?;
        }
        transaction.commit()?;
        Ok(())
    }
}

/// Include both incomplete child usage and usage outside the selected tree.
pub fn seed_token_history(data: &Path, session: &str) -> Result<()> {
    let mut connection = archive(data)?;
    let transaction = connection.transaction()?;
    transaction.execute(
        "INSERT INTO session (id,workspace_path,name,session_type,provider,settings,deleted,created_at_ms,updated_at_ms)
         SELECT 'unrelated',workspace_path,'unrelated',0,provider,settings,0,1,1 FROM session WHERE id=?1",[session])?;
    for (id, owner, input, output) in [
        (1, session, 52_000, Some(8_100)),
        (2, "child", 20_000, Some(2_000)),
        (3, "child", 8_000, None),
        (4, "nested", 4_000, Some(2_300)),
        (5, "unrelated", 18_000, Some(10_000)),
    ] {
        let child = matches!(owner, "child" | "nested");
        if !child {
            transaction.execute("INSERT INTO exchange (id,session_id,state,opened_at_ms,closed_at_ms,opening_kind,workspace_path)
                SELECT ?1,id,3,1,3,0,workspace_path FROM session WHERE id=?2",params![id,owner])?;
            transaction.execute(
                "INSERT INTO exchange_summary(exchange_id) VALUES (?1)",
                [id],
            )?;
        } else if id != 3 {
            transaction.execute("INSERT INTO agent(exchange_id,id,parent_id,origin_turn_id,invocation_key,native_id,
                identity_json,definition,state,started_at_ms) VALUES(1,?1,?2,1,'fixture',?1,'{}','worker','completed',2)",
                params![owner,(id==4).then_some("child")])?;
        }
        let mut breakdown = [(None, false); 6];
        breakdown[0] = (Some(input), false);
        breakdown[1] = (output, output.is_none());
        transaction.execute("INSERT INTO turn (id,exchange_id,provider,state,requested_at_ms,started_at_ms,finished_at_ms,usage_breakdown_json,agent_id)
            VALUES (?1,?3,'mock',4,1,2,3,?2,?4)",params![id,serde_json::to_string(&breakdown)?,if child {1}else{id},child.then_some(owner)])?;
    }
    transaction.commit()?;
    Ok(())
}
