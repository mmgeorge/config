//! Operate on disposable history through fixture-owned failure and seeding boundaries.
use crate::Test;
use forge_harness::error::{Context, Result};
use forge_harness::{
    checks::CheckRun,
    plan::PlanState,
    storage::{objects, state},
};
use forge_harness_storage::{
    check::runtime::{admit_live_check, finish_live_check},
    database::HistoryConnection,
    state_code::StateCode,
};
use rusqlite::{Connection, params};
use std::path::Path;

pub mod seed;

impl Test {
    /// Refuse matching writes until the fixture restores the writer or falls out of scope.
    pub fn reject_write(&self, failure: WriteFailure) -> Result<RejectedWrite> {
        failure.install(self.state.path().join("data"))
    }
}

/// Reject a specific statement on the host's real transaction without taking a lock.
pub enum WriteFailure {
    Prompt,
    MessageReceipt,
    GoalObservation,
    ClosingCheckpoint,
}

impl WriteFailure {
    pub fn install(self, data: impl AsRef<Path>) -> Result<RejectedWrite> {
        let (trigger, condition, reason) = match self {
            Self::Prompt => (
                "refuse_prompt",
                "INSERT ON prompt",
                "authored prompt refused",
            ),
            Self::MessageReceipt => (
                "reject_message_delete",
                "DELETE ON pending_messages",
                "receipt unavailable",
            ),
            Self::GoalObservation => (
                "refuse_goal_observation",
                "UPDATE OF task ON session WHEN json_type(NEW.task,'$.observed_turn')='object'",
                "goal observation refused",
            ),
            Self::ClosingCheckpoint => (
                "reject_closing_checkpoint",
                "UPDATE OF closing_checkpoint_id ON exchange WHEN NEW.closing_checkpoint_id IS NOT NULL",
                "test refused closing checkpoint",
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
        database.execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (?1, ?2, 1, 1, 0)",
            params![
                admitted
                    .owner
                    .exchange_id()
                    .context("check missing exchange")?,
                admitted.owner.session_id()
            ],
        )?;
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

impl Test {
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
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
             VALUES (1, 'older', 3, 10, 50, 0), (2, 'older', 1, 60, NULL, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 2, 'mock', 4, 60, 70);
             INSERT INTO fork (session_id, state) VALUES ('inherited', 5);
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

/// Attach a legacy child to a single completed exchange in a closed fixture.
pub fn seed_archived_child(data: &Path, session: &str) -> Result<String> {
    let mut connection = archive(data)?;
    let transaction = connection.transaction()?;
    let parent: i64 = transaction.query_row(
        "SELECT id FROM exchange WHERE session_id = ?1",
        [session],
        |row| row.get(0),
    )?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         SELECT 'archived', workspace_path, 'Survey', 4, id, provider, settings, 0, 1, 2
         FROM session WHERE id = ?1",
        [session],
    )?;
    transaction.execute(
        "INSERT INTO subagent (session_id, profile, model_id, service_tier, source,
             instructions, forked, reasoning_effort, approval_mode, write_access)
         VALUES ('archived', 'survey', 'mock', 0, 'model', '', 0, 'medium', 'ask', 'off')",
        [],
    )?;
    let child = transaction.query_row(
        "INSERT INTO exchange (session_id, state, opened_at_ms, closed_at_ms, opening_kind,
             assigning_exchange_id, assigning_session_id, assignment_operation_id,
             assignment_source, assignment_ordinal, opening_stream_id, opening_text_end_byte, opening_text)
         VALUES ('archived', 3, 1, 2, 1, ?1, ?2, 'count', 'model', 1,
             'survey', 11, 'Count trees') RETURNING id",
        rusqlite::params![parent, session],
        |row| row.get::<_, i64>(0),
    )?;
    transaction.execute(
        "INSERT INTO exchange_summary (exchange_id, opening_text_end_byte, thinking_has_detail,
             tool_count, tool_success_count, tool_failure_count, tool_denial_count,
             check_has_detail, check_run_count, check_definition_count,
             check_definition_passed_count, check_case_count, check_case_passed_count,
             timeline_has_notices)
         VALUES (?1, 11, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)",
        [child],
    )?;
    transaction.execute(
        "UPDATE exchange_summary SET agent_completed_count = 1 WHERE exchange_id = ?1",
        [parent],
    )?;
    transaction.commit()?;
    Ok(child.to_string())
}

/// Include both incomplete child usage and usage outside the selected tree.
pub fn seed_token_history(data: &Path, session: &str) -> Result<()> {
    let mut connection = archive(data)?;
    let transaction = connection.transaction()?;
    for (id, parent) in [
        ("child", Some(session)),
        ("nested", Some("child")),
        ("unrelated", None),
    ] {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
             SELECT ?1, workspace_path, ?1, ?2, ?3, provider, settings, 0, 1, 1 FROM session WHERE id=?4",
            params![id, if parent.is_some() { 4 } else { 0 }, parent, session],
        )?;
        if parent.is_some() {
            transaction.execute(
                "INSERT INTO subagent (session_id, profile, model_id, service_tier, source,
                    instructions, forked, reasoning_effort, approval_mode, write_access)
                 VALUES (?1, 'worker', 'mock', 0, 'model', '', 0, 'medium', 'ask', 'off')",
                [id],
            )?;
        }
    }
    for (id, owner, input, output) in [
        (1, session, 52_000, Some(8_100)),
        (2, "child", 20_000, Some(2_000)),
        (3, "child", 8_000, None),
        (4, "nested", 4_000, Some(2_300)),
        (5, "unrelated", 18_000, Some(10_000)),
    ] {
        transaction.execute("INSERT INTO exchange (id,session_id,state,opened_at_ms,closed_at_ms,opening_kind) VALUES (?1,?2,3,1,3,0)",params![id,owner])?;
        let mut breakdown = [(None, false); 6];
        breakdown[0] = (Some(input), false);
        breakdown[1] = (output, output.is_none());
        transaction.execute("INSERT INTO turn (id,exchange_id,provider,state,requested_at_ms,started_at_ms,finished_at_ms,usage_breakdown_json)
            VALUES (?1,?1,'mock',4,1,2,3,?2)",params![id,serde_json::to_string(&breakdown)?])?;
    }
    transaction.commit()?;
    Ok(())
}
