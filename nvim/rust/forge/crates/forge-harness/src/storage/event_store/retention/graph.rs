//! Reachability of durable v108 history under session deletion.

use std::collections::{BTreeSet, VecDeque};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params, types::FromSql};

use crate::{
    storage::objects::ObjectStore,
    task::{Task, WorkflowSnapshot},
};

use super::super::{
    artifact::record::ArtifactId,
    delivery,
    projection::display::{self, RetainedReference, SavedExchangeDetails},
    timeline_manifest::{self, TimelineVersion},
};

/// Identify the history to keep after applying a set of eligible session tombstones.
#[derive(Default)]
pub(super) struct RetainedHistory {
    pub(super) sessions: BTreeSet<String>,
    pub(super) events: BTreeSet<i64>,
    pub(super) exchanges: BTreeSet<i64>,
    pub(super) turns: BTreeSet<i64>,
    pub(super) prompts: BTreeSet<i64>,
    pub(super) checks: BTreeSet<String>,
    pub(super) checklists: BTreeSet<i64>,
    pub(super) plans: BTreeSet<String>,
    pub(super) plan_revisions: BTreeSet<(String, u32)>,
    pub(super) notices: BTreeSet<i64>,
    pub(super) compactions: BTreeSet<i64>,
    pub(super) checkpoints: BTreeSet<String>,
    pub(super) artifacts: BTreeSet<ArtifactId>,
    pub(super) streams: BTreeSet<String>,
    pub(super) tools: BTreeSet<String>,
}

#[derive(Default)]
struct PendingHistory {
    sessions: VecDeque<String>,
    exchanges: VecDeque<i64>,
    notices: VecDeque<i64>,
    compactions: VecDeque<i64>,
    visited_manifests: BTreeSet<ArtifactId>,
    visited_versions: BTreeSet<ArtifactId>,
}

/// Visit all display and operational evidence reached by retained history.
pub(super) fn retained_history(
    connection: &Connection,
    objects: &ObjectStore,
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
            history.prompts.extend(values::<i64>(
                connection,
                "SELECT id FROM prompt WHERE session_id = ?1",
                [&id],
            )?);
            history.plans.extend(values::<String>(
                connection,
                "SELECT id FROM plan WHERE session_id = ?1",
                [&id],
            )?);
            retain_events(
                connection,
                &mut history,
                &mut pending,
                "session_id = ?1 AND exchange_id IS NULL",
                [&id],
            )?;
        }
    }

    // A snapshot may reach another exchange or standalone row in a tombstoned parent.
    loop {
        if let Some(id) = pending.sessions.pop_front() {
            if history.sessions.insert(id.clone()) {
                retain_session(connection, &mut history, &mut pending, &id)?;
            }
        } else if let Some(id) = pending.exchanges.pop_front() {
            if history.exchanges.insert(id) {
                retain_exchange(connection, objects, &mut history, &mut pending, id)?;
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
                history.plans.extend(plan);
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
    history
        .streams
        .extend(history.prompts.iter().map(|id| format!("prompt:{id}")));
    for id in &history.checklists {
        let owner: i64 = connection
            .query_row(
                "SELECT exchange_id FROM checklist WHERE id = ?1",
                [id],
                |row| row.get(0),
            )
            .with_context(|| format!("retained Checklist version {id} is missing"))?;
        ensure!(
            history.exchanges.contains(&owner),
            "retained Checklist lost its exchange"
        );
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
    retain_events(
        connection,
        history,
        pending,
        "session_id = ?1 AND kind = 'managed_profile_selected'",
        [id],
    )?;
    pending.exchanges.extend(values::<i64>(
        connection,
        "SELECT turn.exchange_id FROM fork JOIN turn ON turn.id = fork.source_turn_id
         WHERE fork.session_id = ?1",
        [id],
    )?);
    if let Some((source, opening, boundary)) = connection.query_row(
        "SELECT exchange.session_id, exchange.opening_source_event_id, coalesce((
            SELECT max(event_id) FROM session_event WHERE turn_id = turn.id
         ), exchange.opening_source_event_id)
         FROM fork JOIN turn ON turn.id = fork.source_turn_id
                   JOIN exchange ON exchange.id = turn.exchange_id
         WHERE fork.session_id = ?1 AND fork.state = 1 AND turn.timeline_snapshot_artifact_id IS NULL",
        [id], |row| Ok((row.get::<_, String>(0)?, row.get::<_, i64>(1)?, row.get::<_, i64>(2)?)),
    ).optional()? {
        // The selected live turn can still publish the manifest that will replace this prefix pin.
        pending.exchanges.extend(values::<i64>(
            connection,
            "SELECT id FROM exchange WHERE session_id = ?1 AND opening_source_event_id <= ?2
               AND history_disposition = 0 AND retracted_at_ms IS NULL",
            params![source, opening],
        )?);
        pending.notices.extend(values::<i64>(
            connection,
            "SELECT id FROM notice WHERE session_id = ?1 AND exchange_id IS NULL
               AND introduction_event_id <= ?2 AND retired_at_ms IS NULL",
            params![source, boundary],
        )?);
        pending.compactions.extend(values::<i64>(
            connection,
            "SELECT id FROM compaction WHERE session_id = ?1 AND exchange_id IS NULL
               AND introduction_event_id <= ?2",
            params![source, boundary],
        )?);
    }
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
    objects: &ObjectStore,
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
    history.prompts.extend(prompt);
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
    history.prompts.extend(values::<i64>(
        connection,
        "SELECT prompt_id FROM steer WHERE exchange_id = ?1",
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
        "SELECT file_checkpoint_before_id FROM exchange_summary
            WHERE exchange_id = ?1 AND file_checkpoint_before_id IS NOT NULL
         UNION SELECT file_checkpoint_after_id FROM exchange_summary
            WHERE exchange_id = ?1 AND file_checkpoint_after_id IS NOT NULL",
        [id],
    )?);
    history.streams.extend(values::<String>(
        connection,
        "SELECT response_stream_id FROM exchange_summary WHERE exchange_id = ?1 AND response_stream_id IS NOT NULL
         UNION SELECT stream_id FROM exchange_text WHERE exchange_id = ?1
         UNION SELECT output_stream_id FROM tool_call WHERE exchange_id = ?1 AND output_stream_id IS NOT NULL
         UNION SELECT file_changes_stream_id FROM tool_call WHERE exchange_id = ?1 AND file_changes_stream_id IS NOT NULL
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
    retain_events(connection, history, pending, "exchange_id = ?1", [id])?;

    let mut turns = connection.prepare_cached(
        "SELECT id, timeline_snapshot_artifact_id FROM turn WHERE exchange_id = ?1",
    )?;
    let mut rows = turns.query([id])?;
    while let Some(row) = rows.next()? {
        history.turns.insert(row.get(0)?);
        if let Some(manifest_id) = row.get::<_, Option<ArtifactId>>(1)?
            && pending.visited_manifests.insert(manifest_id)
        {
            history.artifacts.insert(manifest_id);
            let manifest = timeline_manifest::read(connection, objects, manifest_id)?;
            for entry in manifest.entries {
                retain_version(connection, objects, history, pending, entry)?;
            }
        }
    }
    Ok(())
}

fn retain_version(
    connection: &Connection,
    objects: &ObjectStore,
    history: &mut RetainedHistory,
    pending: &mut PendingHistory,
    version: TimelineVersion,
) -> Result<()> {
    let artifact_id = match version {
        TimelineVersion::Exchange { artifact_id, .. }
        | TimelineVersion::Notice { artifact_id, .. }
        | TimelineVersion::Compaction { artifact_id, .. } => artifact_id,
    };
    if !pending.visited_versions.insert(artifact_id) {
        return Ok(());
    }
    history.artifacts.insert(artifact_id);
    match version {
        TimelineVersion::Exchange { exchange_id, .. } => {
            pending.exchanges.push_back(exchange_id);
            let saved =
                display::load_exchange_version(connection, objects, exchange_id, artifact_id)?;
            saved.visit_retained(|reference| retain_reference(history, pending, reference))?;
            if let Some(details_id) = saved.details_artifact_id()
                && pending.visited_versions.insert(details_id)
            {
                let details: SavedExchangeDetails =
                    display::load_version(connection, objects, details_id)?;
                details.visit_retained(|reference| retain_reference(history, pending, reference));
            }
        }
        TimelineVersion::Notice { notice_id, .. } => {
            pending.notices.push_back(notice_id);
            let saved = display::load_version(connection, objects, artifact_id)?;
            display::visit_notice_references(&saved, |reference| {
                retain_reference(history, pending, reference)
            });
        }
        TimelineVersion::Compaction { compaction_id, .. } => {
            pending.compactions.push_back(compaction_id);
            let saved = display::load_version(connection, objects, artifact_id)?;
            display::visit_activity_references(&saved, |reference| {
                retain_reference(history, pending, reference)
            });
        }
    }
    Ok(())
}

fn retain_reference(
    history: &mut RetainedHistory,
    pending: &mut PendingHistory,
    reference: RetainedReference<'_>,
) {
    match reference {
        RetainedReference::Stream(id) => {
            history.streams.insert(id.to_owned());
        }
        RetainedReference::Prompt(id) => {
            history.prompts.insert(id);
        }
        RetainedReference::Artifact(id) => {
            history.artifacts.insert(id);
        }
        RetainedReference::Checkpoint(id) => {
            history.checkpoints.insert(id.to_owned());
        }
        RetainedReference::Check(id) => {
            history.checks.insert(id.to_owned());
        }
        RetainedReference::Plan(id, revision) => {
            history.plans.insert(id.to_owned());
            history.plan_revisions.insert((id.to_owned(), revision));
        }
        RetainedReference::Checklist(id) => {
            history.checklists.insert(id);
        }
        RetainedReference::ChildExchange(id) => pending.exchanges.push_back(id),
    }
}

fn retain_events(
    connection: &Connection,
    history: &mut RetainedHistory,
    pending: &mut PendingHistory,
    predicate: &str,
    parameters: impl rusqlite::Params,
) -> Result<()> {
    let mut statement = connection.prepare_cached(&format!(
        "SELECT event_id, kind, item_id, stream_id, details FROM session_event WHERE {predicate}",
    ))?;
    let mut rows = statement.query(parameters)?;
    while let Some(row) = rows.next()? {
        history.events.insert(row.get(0)?);
        history.streams.extend(row.get::<_, Option<String>>(3)?);
        let kind: String = row.get(1)?;
        let item: Option<String> = row.get(2)?;
        match kind.as_str() {
            "tool_opened" => history.tools.extend(item),
            "turn_requested" | "steering_requested" => {
                #[derive(serde::Deserialize)]
                struct AuthoredInput {
                    prompt_id: Option<i64>,
                }
                if let Some(details) = row.get::<_, Option<String>>(4)? {
                    let input: AuthoredInput = serde_json::from_str(&details)?;
                    history.prompts.extend(input.prompt_id);
                }
            }
            "checkpoint_captured" => {
                #[derive(serde::Deserialize)]
                struct Capture {
                    checkpoint_id: String,
                }
                let capture: Capture = serde_json::from_str(&row.get::<_, String>(4)?)?;
                history.checkpoints.insert(capture.checkpoint_id);
            }
            "task_checkpoint" => history.checkpoints.extend(item),
            "plan_execution_state" => {
                #[derive(serde::Deserialize)]
                struct ExecutionCheckpoints {
                    baseline_checkpoint: Option<String>,
                    observed_checkpoint: Option<String>,
                }
                let execution: ExecutionCheckpoints =
                    serde_json::from_str(&row.get::<_, String>(4)?)?;
                history.checkpoints.extend(execution.baseline_checkpoint);
                history.checkpoints.extend(execution.observed_checkpoint);
            }
            "plan_revision_frozen" | "plan_lifecycle" | "plan_amendment_submitted" => {
                history.plans.extend(item);
            }
            "delivery_opened" => {
                let opening: delivery::Opening = serde_json::from_str(&row.get::<_, String>(4)?)?;
                if let delivery::Source::ChildReport { child_exchange_id } = opening.source {
                    pending
                        .exchanges
                        .push_back(child_exchange_id.as_str().parse()?);
                }
            }
            _ => {}
        }
    }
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
        exchange_summary::record::CompletedExchangeSummary,
        notice::{self, NoticeKind, NoticeOwner, NoticePosition, NoticeWrite, RelativePosition},
        retention::prune::prune_reachable,
    };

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
             INSERT INTO prompt (id, recall_eligible, session_id)
             VALUES (1, 1, 'dead'), (2, 1, 'live');
             INSERT INTO attachment (prompt_id, ordinal, path) VALUES (1, 0, '/source');
             INSERT INTO content_chunk VALUES ('prompt:1', 0, 0, x'6161'), ('prompt:2', 0, 0, x'6262');",
        )?;
        let first = artifact_put(&transaction, &objects, b"shared body")?;
        let second = artifact_put(&transaction, &objects, b"shared body")?;
        for (owner, artifact_id, source_event_id) in [("dead", first.id, 1), ("live", second.id, 2)]
        {
            notice::insert(
                &transaction,
                NoticeWrite {
                    owner: NoticeOwner::Session(owner),
                    position: NoticePosition {
                        source_event_id,
                        relative: RelativePosition::AtAnchor,
                        introduction_event_id: source_event_id,
                    },
                    display_at_ms: 4,
                    heading: "Host files",
                    body: None,
                    kind: NoticeKind::HostFileChange(artifact_id),
                },
            )?;
        }
        let history = retained_history(&transaction, &objects, &["dead".into()].into())?;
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
        assert_eq!(streams, ["prompt:2"]);
        assert!(values::<i64>(&connection, "SELECT prompt_id FROM attachment", [])?.is_empty());
        Ok(())
    }

    #[test]
    fn live_fork_pins_its_source_turn_manifest_and_its_predecessor_versions() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Deleted source', 0, NULL, 'mock', '{}', 1, 1, 1),
                    ('fork', '.', 'Live fork', 5, 'source', 'mock', '{}', 0, 3, 3);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_source_event_id, closed_at_ms)
             VALUES (1, 'source', 3, 1, 0, 1, 2),
                    (2, 'source', 3, 2, 0, 2, 3),
                    (3, 'source', 3, 4, 0, 4, 5);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 2, 'mock', 2, 2, 3);
             INSERT INTO fork (session_id, state, source_turn_id)
             VALUES ('fork', 0, 1);",
        )?;
        let mut summary =
            CompletedExchangeSummary::new(1, crate::exchange::ExchangeOutcome::Complete);
        summary.response_stream_id = Some("pinned-answer".into());
        summary.response_text_end_byte = Some(2);
        summary.response_at_ms = Some(2);
        summary.response_source_event_id = Some(2);
        summary.write(&transaction)?;
        transaction.execute(
            "INSERT INTO content_chunk VALUES ('pinned-answer', 0, 0, x'6f6b')",
            [],
        )?;
        let display = display::saved_exchange(&transaction, "source", 1)?.unwrap();
        let version = artifact_put(&transaction, &objects, &serde_json::to_vec(&display)?)?;
        transaction.execute(
            "UPDATE exchange_summary SET response_stream_id = NULL, response_text_end_byte = NULL,
                 response_at_ms = NULL, response_source_event_id = NULL WHERE exchange_id = 1",
            [],
        )?;
        let manifest = timeline_manifest::TimelineManifest {
            entries: vec![TimelineVersion::Exchange {
                exchange_id: 1,
                artifact_id: version.id,
            }],
        };
        let snapshot = timeline_manifest::seal(&transaction, &objects, 1, &manifest)?;
        let history = retained_history(&transaction, &objects, &["source".into()].into())?;
        assert_eq!(history.exchanges, [1, 2].into());
        assert_eq!(history.artifacts, [version.id, snapshot].into());
        prune_reachable(&transaction, &history)?;
        transaction.commit()?;
        assert_eq!(
            timeline_manifest::at_turn(&connection, &objects, 1)?,
            Some(manifest)
        );
        assert_eq!(
            values::<i64>(&connection, "SELECT id FROM exchange ORDER BY id", [])?,
            [1, 2]
        );
        assert_eq!(
            values::<String>(&connection, "SELECT stream_id FROM content_chunk", [])?,
            ["pinned-answer"]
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
        connection.execute_batch(include_str!("../schema_v109.sql"))?;
        Ok(connection)
    }
}
