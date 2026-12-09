//! Reachability of saved entity rows and their artifacts under session deletion.

use std::collections::{BTreeSet, VecDeque};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, types::FromSql};

use crate::task::{Task, WorkflowSnapshot};

use super::super::{artifact::record::ArtifactId, pending_messages};

/// Identify the history to keep after applying a set of eligible session tombstones.
#[derive(Default)]
pub(super) struct RetainedHistory {
    pub(super) sessions: BTreeSet<String>,
    pub(super) exchanges: BTreeSet<i64>,
    pub(super) turns: BTreeSet<i64>,
    pub(super) prompts: BTreeSet<i64>,
    pub(super) checks: BTreeSet<String>,
    pub(super) plans: BTreeSet<String>,
    pub(super) plan_revisions: BTreeSet<(String, u32)>,
    pub(super) notices: BTreeSet<i64>,
    pub(super) compactions: BTreeSet<i64>,
    pub(super) checkpoints: BTreeSet<String>,
    pub(super) artifacts: BTreeSet<ArtifactId>,
    pub(super) streams: BTreeSet<String>,
}

#[derive(Default)]
struct PendingHistory {
    sessions: VecDeque<String>,
    exchanges: VecDeque<i64>,
    plans: VecDeque<String>,
    prompts: VecDeque<i64>,
    notices: VecDeque<i64>,
    compactions: VecDeque<i64>,
}

/// Visit all display and operational evidence reached by retained history.
pub(super) fn retained_history(
    connection: &Connection,
    deleting: &BTreeSet<String>,
) -> Result<RetainedHistory> {
    ensure!(
        !connection.is_autocommit(),
        "history reachability requires a stable transaction"
    );
    let mut history = RetainedHistory::default();
    let mut pending = PendingHistory::default();
    let mut roots = connection.prepare("SELECT id, deleted FROM session")?;
    let mut rows = roots.query([])?;
    while let Some(row) = rows.next()? {
        let id: String = row.get(0)?;
        let deleted: bool = row.get(1)?;
        if !deleted || !deleting.contains(&id) {
            pending.sessions.push_back(id.clone());
            pending.exchanges.extend(values::<i64>(
                connection,
                "SELECT id FROM exchange WHERE session_id = ?1",
                [&id],
            )?);
            pending.notices.extend(values::<i64>(
                connection,
                "SELECT id FROM notice WHERE session_id = ?1 AND exchange_id IS NULL",
                [&id],
            )?);
            pending.compactions.extend(values::<i64>(
                connection,
                "SELECT id FROM compaction WHERE session_id = ?1 AND exchange_id IS NULL",
                [&id],
            )?);
            pending.prompts.extend(values::<i64>(
                connection,
                "SELECT id FROM prompt WHERE session_id = ?1",
                [&id],
            )?);
            pending
                .prompts
                .extend(pending_messages::authored_prompt_ids(connection, &id)?);
            pending.plans.extend(values::<String>(
                connection,
                "SELECT id FROM plan WHERE session_id = ?1",
                [&id],
            )?);
        }
    }

    // Follow references that still reach rows in a tombstoned session.
    loop {
        if let Some(id) = pending.sessions.pop_front() {
            if history.sessions.insert(id.clone()) {
                retain_session(connection, &mut history, &mut pending, &id)?;
            }
        } else if let Some(id) = pending.exchanges.pop_front() {
            if history.exchanges.insert(id) {
                retain_exchange(connection, &mut history, &mut pending, id)?;
            }
        } else if let Some(id) = pending.plans.pop_front() {
            if history.plans.insert(id.clone()) {
                retain_plan(connection, &mut history, &mut pending, &id)?;
            }
        } else if let Some(id) = pending.prompts.pop_front() {
            if history.prompts.insert(id) {
                let (session, stream): (String, Option<String>) = connection.query_row(
                    "SELECT session_id, authored_stream_id FROM prompt WHERE id = ?1",
                    [id],
                    |row| Ok((row.get(0)?, row.get(1)?)),
                )?;
                pending.sessions.push_back(session);
                history.streams.extend(stream);
            }
        } else if let Some(id) = pending.notices.pop_front() {
            if history.notices.insert(id) {
                let (session, plan, revision, artifact, stream): (String, Option<String>, Option<u32>, Option<ArtifactId>, Option<String>) =
                    connection.query_row(
                        "SELECT session_id, plan_id, plan_revision, artifact_id, body_stream_id FROM notice WHERE id = ?1",
                        [id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?)),
                    )?;
                pending.sessions.push_back(session);
                if let Some((plan, revision)) = plan.as_ref().zip(revision) {
                    history.plan_revisions.insert((plan.clone(), revision));
                }
                pending.plans.extend(plan);
                history.artifacts.extend(artifact);
                history.streams.extend(stream);
            }
        } else if let Some(id) = pending.compactions.pop_front() {
            if history.compactions.insert(id) {
                let (session, detail, summary): (String, Option<String>, Option<String>) =
                    connection.query_row(
                        "SELECT session_id, detail_stream_id, summary_stream_id FROM compaction WHERE id = ?1",
                        [id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
                    )?;
                pending.sessions.push_back(session);
                history.streams.extend(detail);
                history.streams.extend(summary);
            }
        } else {
            break;
        }
    }
    for id in &history.checkpoints {
        let artifact_id = connection
            .query_row(
                "SELECT manifest_artifact_id FROM checkpoint WHERE id = ?1",
                [id],
                |row| row.get(0),
            )
            .with_context(|| format!("retained checkpoint {id} has no artifact reference"))?;
        history.artifacts.insert(artifact_id);
    }
    Ok(history)
}

fn retain_plan(
    connection: &Connection,
    history: &mut RetainedHistory,
    pending: &mut PendingHistory,
    id: &str,
) -> Result<()> {
    let session =
        connection.query_row("SELECT session_id FROM plan WHERE id = ?1", [id], |row| {
            row.get::<_, String>(0)
        })?;
    pending.sessions.push_back(session);
    history.checkpoints.extend(values::<String>(
        connection,
        "SELECT baseline_checkpoint_id FROM plan_execution
         WHERE plan_id = ?1 AND baseline_checkpoint_id IS NOT NULL
         UNION ALL
         SELECT observed_checkpoint_id FROM plan_execution
         WHERE plan_id = ?1 AND observed_checkpoint_id IS NOT NULL",
        [id],
    )?);
    Ok(())
}

fn retain_session(
    connection: &Connection,
    history: &mut RetainedHistory,
    pending: &mut PendingHistory,
    id: &str,
) -> Result<()> {
    let (parent, task): (Option<String>, Option<String>) = connection.query_row(
        "SELECT parent_id, task FROM session WHERE id = ?1",
        [id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    pending.sessions.extend(parent);
    pending.exchanges.extend(values::<i64>(
        connection,
        "SELECT turn.exchange_id FROM fork JOIN turn ON turn.id = fork.source_turn_id
         WHERE fork.session_id = ?1",
        [id],
    )?);
    if let Some(task) = task {
        let task: Task = crate::codec::from_str(&task)
            .with_context(|| format!("decode retained task for {id}"))?;
        match &task.workflow {
            WorkflowSnapshot::Goal { goal } => {
                history
                    .checkpoints
                    .extend(goal.observed_checkpoint.iter().cloned());
            }
            WorkflowSnapshot::Implement { execution } => {
                history.checkpoints.extend(
                    execution
                        .record
                        .baseline_checkpoint
                        .iter()
                        .chain(&execution.record.observed_checkpoint)
                        .cloned(),
                );
            }
            WorkflowSnapshot::Plan { .. } => {}
        }
    }
    Ok(())
}

fn retain_exchange(
    connection: &Connection,
    history: &mut RetainedHistory,
    pending: &mut PendingHistory,
    id: i64,
) -> Result<()> {
    let (session, parent, prompt, opening): (String, Option<i64>, Option<i64>, Option<String>) =
        connection
            .query_row(
                "SELECT session_id, assigning_exchange_id, opening_prompt_id, opening_stream_id
             FROM exchange WHERE id = ?1",
                [id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
            )
            .with_context(|| format!("retained exchange {id} is missing"))?;
    pending.sessions.push_back(session);
    pending.exchanges.extend(parent);
    pending.prompts.extend(prompt);
    history.streams.extend(opening);

    pending.exchanges.extend(values::<i64>(
        connection,
        "SELECT id FROM exchange WHERE assigning_exchange_id = ?1
         UNION SELECT question.exchange_id FROM exchange JOIN question
               ON question.id = exchange.opening_question_id WHERE exchange.id = ?1
         UNION SELECT question_message.exchange_id FROM question JOIN question_message
               ON question_message.question_id = question.id
               WHERE question.exchange_id = ?1 AND question_message.exchange_id IS NOT NULL
         UNION SELECT question.exchange_id FROM question JOIN question_message
               ON question_message.question_id = question.id WHERE question_message.exchange_id = ?1",
        [id],
    )?);
    pending.prompts.extend(values::<i64>(
        connection,
        "SELECT prompt_id FROM steer WHERE exchange_id = ?1
         UNION SELECT authored_prompt_id FROM turn WHERE exchange_id = ?1 AND authored_prompt_id IS NOT NULL",
        [id],
    )?);
    pending.plans.extend(values::<String>(
        connection,
        "SELECT plan_id FROM question WHERE exchange_id = ?1 AND plan_id IS NOT NULL",
        [id],
    )?);
    history.checks.extend(values::<String>(
        connection,
        "SELECT id FROM \"check\" WHERE exchange_id = ?1",
        [id],
    )?);
    history.artifacts.extend(values::<ArtifactId>(
        connection, "SELECT result_artifact_id FROM \"check\" WHERE exchange_id = ?1 AND result_artifact_id IS NOT NULL", [id],
    )?);
    history.checkpoints.extend(values::<String>(
        connection,
        "SELECT baseline_checkpoint_id FROM exchange WHERE id = ?1 AND baseline_checkpoint_id IS NOT NULL
         UNION SELECT closing_checkpoint_id FROM exchange WHERE id = ?1 AND closing_checkpoint_id IS NOT NULL",
        [id],
    )?);
    history.streams.extend(values::<String>(
        connection,
        "SELECT response_stream_id FROM exchange_summary WHERE exchange_id = ?1 AND response_stream_id IS NOT NULL
         UNION SELECT stream_id FROM exchange_text WHERE exchange_id = ?1
         UNION SELECT input_stream_id FROM tool_call WHERE exchange_id = ?1 AND input_stream_id IS NOT NULL
         UNION SELECT output_stream_id FROM tool_call WHERE exchange_id = ?1 AND output_stream_id IS NOT NULL
         UNION SELECT completion_output_stream_id FROM tool_call WHERE exchange_id = ?1 AND completion_output_stream_id IS NOT NULL
         UNION SELECT file_changes_stream_id FROM tool_call WHERE exchange_id = ?1 AND file_changes_stream_id IS NOT NULL
         UNION SELECT admitted_input_stream_id FROM turn WHERE exchange_id = ?1 AND admitted_input_stream_id IS NOT NULL
         UNION SELECT stream_id FROM question WHERE exchange_id = ?1
         UNION SELECT message.stream_id FROM question_message AS message
          JOIN question ON question.id = message.question_id WHERE question.exchange_id = ?1",
        [id],
    )?);
    pending.notices.extend(values::<i64>(
        connection,
        "SELECT id FROM notice WHERE exchange_id = ?1",
        [id],
    )?);
    pending.compactions.extend(values::<i64>(
        connection,
        "SELECT id FROM compaction WHERE exchange_id = ?1",
        [id],
    )?);
    history.turns.extend(values::<i64>(
        connection,
        "SELECT id FROM turn WHERE exchange_id = ?1",
        [id],
    )?);
    Ok(())
}

fn values<T: FromSql>(
    connection: &Connection,
    sql: &str,
    parameters: impl rusqlite::Params,
) -> Result<Vec<T>> {
    let mut statement = connection.prepare_cached(sql)?;
    Ok(statement
        .query_map(parameters, |row| row.get(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::storage::event_store::{
        artifact::record::{artifact_get, artifact_put},
        notice::{self, NoticeKind, NoticeOwner, NoticeRowWrite},
        retention::prune::prune_reachable,
    };
    use crate::storage::objects::ObjectStore;

    #[test]
    fn deleted_owner_releases_only_its_artifact_row_and_stream() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('dead', '.', 'Dead', 0, 'mock', '{}', 1, 1, 1),
                    ('live', '.', 'Live', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO prompt (id, recall_eligible, session_id, authored_stream_id, authored_text_end_byte)
             VALUES (1, 1, 'dead', 'prompt-dead', 2), (2, 1, 'live', 'prompt-live', 2);
             INSERT INTO attachment (prompt_id, ordinal, path) VALUES (1, 0, '/source');
             INSERT INTO content_chunk VALUES ('prompt-dead', 0, 0, x'6161'), ('prompt-live', 0, 0, x'6262');",
        )?;
        let first = artifact_put(&transaction, &objects, b"shared body")?;
        let second = artifact_put(&transaction, &objects, b"shared body")?;
        for (owner, artifact_id) in [("dead", first.id), ("live", second.id)] {
            notice::insert_row(
                &transaction,
                NoticeRowWrite {
                    owner: NoticeOwner::Session(owner),
                    item_id: None,
                    detail_json: None,
                    display_at_ms: 4,
                    heading: "Host files",
                    body: None,
                    kind: NoticeKind::HostFileChange(artifact_id),
                },
            )?;
        }
        let history = retained_history(&transaction, &["dead".into()].into())?;
        prune_reachable(&transaction, &history)?;
        transaction.commit()?;
        assert!(artifact_get(&connection, first.id)?.is_none());
        assert_eq!(
            artifact_get(&connection, second.id)?
                .unwrap()
                .read(&objects, None)?,
            b"shared body"
        );
        let streams = values::<String>(&connection, "SELECT stream_id FROM content_chunk", [])?;
        assert_eq!(streams, ["prompt-live"]);
        assert!(values::<i64>(&connection, "SELECT prompt_id FROM attachment", [])?.is_empty());
        Ok(())
    }

    #[test]
    fn pending_fork_pins_only_its_selected_exchange_and_releases_it_after_copy() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Deleted source', 0, NULL, 'mock', '{}', 1, 1, 1),
                    ('fork', '.', 'Live fork', 5, 'source', 'mock', '{}', 0, 3, 3);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms)
             VALUES (1, 'source', 3, 1, 0, 2),
                    (2, 'source', 3, 2, 0, 3),
                    (3, 'source', 3, 4, 0, 5);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 2, 'mock', 2, 2, 3);
             INSERT INTO fork (session_id, state, source_turn_id)
             VALUES ('fork', 1, 1);",
        )?;
        let deleting = ["source".into()].into();
        let waiting = retained_history(&transaction, &deleting)?;
        assert_eq!(waiting.exchanges, [2].into());
        assert_eq!(waiting.turns, [1].into());
        assert!(waiting.artifacts.is_empty());

        transaction.execute(
            "UPDATE fork SET state = 5, source_turn_id = NULL WHERE session_id = 'fork'",
            [],
        )?;
        let copied = retained_history(&transaction, &deleting)?;
        assert!(copied.exchanges.is_empty());
        assert!(copied.turns.is_empty());
        assert!(copied.artifacts.is_empty());
        assert!(
            copied.sessions.contains("source"),
            "the parent remains addressable"
        );
        transaction.commit()?;
        Ok(())
    }

    #[test]
    fn retains_admitted_input_tool_streams_and_exchange_checkpoint() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        let manifest = artifact_put(&transaction, &objects, b"checkpoint manifest")?;
        transaction.execute(
            "INSERT INTO checkpoint (id, manifest_artifact_id) VALUES ('checkpoint', ?1)",
            [manifest.id],
        )?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('live', '.', 'Live', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closing_checkpoint_id)
             VALUES (1, 'live', 3, 1, 0, 'checkpoint');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms,
                               admitted_input_stream_id)
             VALUES (1, 1, 'mock', 2, 1, 2, 'input');
             INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind,
                                    title, input_stream_id, input_end_byte, input_character_end, input_digest,
                                    output_stream_id, output_end_byte,
                                    completion_output_stream_id, completion_output_end_byte)
             VALUES ('live', 1, 1, 'tool', 1, 0, 'Run tool', 'tool-input', 1, 1,
                     'digest', 'output-new', 1, 'output-pinned', 2);
             INSERT INTO content_chunk VALUES ('input', 0, 0, x'69'),
                     ('output-new', 0, 0, x'6e'), ('output-pinned', 0, 0, x'6f6c'),
                     ('tool-input', 0, 0, x'69'), ('orphan', 0, 0, x'6f');",
        )?;
        let retained = retained_history(&transaction, &BTreeSet::new())?;
        prune_reachable(&transaction, &retained)?;
        transaction.commit()?;

        assert_eq!(
            values::<String>(
                &connection,
                "SELECT stream_id FROM content_chunk ORDER BY stream_id",
                []
            )?,
            ["input", "output-new", "output-pinned", "tool-input"]
        );
        assert!(artifact_get(&connection, manifest.id)?.is_some());
        Ok(())
    }

    #[test]
    fn a_pending_input_pins_its_authored_prompt_until_acceptance() -> Result<()> {
        use crate::{
            provider::ProviderInput,
            storage::{PromptId, pending_messages::PendingMessage},
        };

        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 1, 1, 1),
                    ('recipient', '.', 'Recipient', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO prompt (id, recall_eligible, session_id, authored_stream_id, authored_text_end_byte)
             VALUES (1, 0, 'source', 'authored', 1);
             INSERT INTO content_chunk VALUES ('authored', 0, 0, x'61');",
        )?;
        let input =
            ProviderInput::from_user_text("a").with_authored_prompt_id(Some(PromptId::new(1)?));
        let pending = PendingMessage::prepare("pending".into(), "recipient".into(), &input)?;
        pending_messages::enqueue(&transaction, &pending)?;

        let deleting = ["source".into()].into();
        let retained = retained_history(&transaction, &deleting)?;
        assert!(retained.sessions.contains("source"));
        assert!(retained.prompts.contains(&1));
        assert!(retained.streams.contains("authored"));
        prune_reachable(&transaction, &retained)?;

        pending_messages::remove(&transaction, "recipient", "pending")?;
        let retained = retained_history(&transaction, &deleting)?;
        prune_reachable(&transaction, &retained)?;
        transaction.commit()?;
        assert!(values::<i64>(&connection, "SELECT id FROM prompt", [])?.is_empty());
        assert!(
            values::<String>(&connection, "SELECT stream_id FROM content_chunk", [])?.is_empty()
        );
        Ok(())
    }

    fn database() -> Result<Connection> {
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise pruning in a disposable schema"
        )]
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("../schema_v110.sql"))?;
        Ok(connection)
    }
}
