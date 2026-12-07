use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    path::PathBuf,
};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};

use crate::{
    storage::objects::ObjectStore,
    task::{Task, WorkflowSnapshot},
};

use super::{artifact, lineage, session::ForkState};

mod objects;
pub use objects::reclaim_idle_objects;
mod prune;
#[cfg(test)]
pub(super) use prune::prune_deleted_history;

/// Identify a frozen plan file independently of the plan's current selected revision.
#[derive(Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct FrozenPlan {
    pub(super) session_id: String,
    pub(super) plan_id: String,
    pub(super) revision: u32,
    pub(super) document_version: u64,
}

/// Keys that retain rows or files in one SQLite snapshot.
///
/// Treat these as roots for cleanup under the same transaction and owner locks.
/// External objects can have other roots, including restore journals.
#[derive(Debug, Default, Eq, PartialEq)]
pub(super) struct Retained {
    pub(super) sessions: BTreeSet<String>,
    pub(super) events: BTreeSet<i64>,
    pub(super) exchanges: BTreeSet<String>,
    pub(super) streams: BTreeSet<String>,
    pub(super) checks: BTreeSet<String>,
    pub(super) prompts: BTreeSet<String>,
    pub(super) plans: BTreeSet<String>,
    pub(super) frozen_plans: BTreeSet<FrozenPlan>,
    pub(super) checkpoints: BTreeSet<String>,
    pub(super) artifacts: BTreeSet<String>,
    /// Child exchange IDs for assignments referenced by retained history.
    pub(super) delegations: BTreeSet<String>,
    /// Pairs of owner kind and identity for retained artifact reference rows.
    pub(super) artifact_owners: BTreeSet<(String, String)>,
}

/// Physical roots named inside retained checkpoint manifests.
#[derive(Debug, Default, Eq, PartialEq)]
pub(super) struct CheckpointSources {
    pub(super) object_keys: BTreeSet<String>,
    pub(super) git_repositories: BTreeSet<PathBuf>,
}

/// Recompute reachable history and database-backed file references from committed deletion flags.
///
/// Include tombstoned ancestors wherever a surviving session still needs their graph or
/// history. Resolve exact pending fork pins before admitting cleanup. This calculation
/// is read-only and can be repeated after an interruption.
pub(super) fn reachable(transaction: &Connection) -> Result<Retained> {
    reachable_with_pending_deletions(transaction, None)
}

// A deletion sweep owns the selected tombstones' leases. Other tombstones remain roots
// until their own cleanup can run, including pending rows with filesystem work left.
fn reachable_with_pending_deletions(
    transaction: &Connection,
    deleting: Option<&BTreeSet<String>>,
) -> Result<Retained> {
    let deleting_json = deleting.map(serde_json::to_string).transpose()?;
    ensure!(
        !transaction.is_autocommit(),
        "history reachability requires a stable transaction"
    );
    let mut retained = Retained::default();
    let mut roots = BTreeMap::new();
    let mut structural_cutoffs = BTreeSet::new();
    let mut statement = transaction.prepare(
        "SELECT id, parent_id, fork_state, task FROM session
         WHERE deleted = 0 OR (?1 IS NOT NULL AND id NOT IN (SELECT value FROM json_each(?1)))",
    )?;
    let sessions = statement.query_map([&deleting_json], |row| {
        Ok((
            row.get::<_, String>(0)?,
            row.get::<_, Option<String>>(1)?,
            row.get::<_, Option<String>>(2)?,
            row.get::<_, Option<String>>(3)?,
        ))
    })?;
    for session in sessions {
        let (session_id, parent, fork_state, task) = session?;
        retain_lineage(transaction, &session_id, i64::MAX, &mut roots)?;
        retain_session_graph(
            transaction,
            &session_id,
            &mut retained.sessions,
            &mut structural_cutoffs,
        )?;
        if let Some(task) = task {
            // The task column holds the current workflow. Historical execution facts follow event visibility.
            let task: Task = crate::codec::from_str(&task)
                .with_context(|| format!("decode retained task for {session_id}"))?;
            match &task.workflow {
                WorkflowSnapshot::Goal { goal } => {
                    retained
                        .checkpoints
                        .extend(goal.observed_checkpoint.iter().cloned());
                }
                WorkflowSnapshot::Implement { execution } => {
                    retained.checkpoints.extend(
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
        let Some(state) = fork_state else {
            continue;
        };
        if let ForkState::WaitingForTurn { turn_id } | ForkState::TurnUnavailable { turn_id, .. } =
            serde_json::from_str(&state)
                .with_context(|| format!("decode fork state for {session_id}"))?
        {
            let parent = parent.context("pinned fork has no source session")?;
            let upper = pending_cutoff(transaction, &parent, &turn_id)?;
            retain_lineage(transaction, &parent, upper, &mut roots)?;
        }
    }

    // Gather visible roots before expanding shared tools and delegated histories.
    let mut graph = EventGraph::default();
    graph.read(
        transaction,
        &mut retained,
        "1",
        [],
        |event_id, session_id| {
            structural_cutoffs.contains(&event_id)
                || roots
                    .get(session_id)
                    .is_some_and(|cutoff| event_id <= *cutoff)
        },
    )?;
    graph.expand(transaction, &mut retained)?;
    retain_rows(
        transaction,
        &mut retained,
        deleting,
        deleting_json.as_deref(),
    )?;
    Ok(retained)
}

/// Resolve physical checkpoint sources without modifying their stores.
///
/// A missing or invalid manifest fails the calculation so callers can leave shared
/// objects in place. Each retained Git repository is a root as a whole.
pub(super) fn checkpoint_sources(
    transaction: &Connection,
    objects: &ObjectStore,
    retained: &Retained,
) -> Result<CheckpointSources> {
    ensure!(
        !transaction.is_autocommit(),
        "checkpoint roots require a stable transaction"
    );
    let mut sources = CheckpointSources::default();
    for checkpoint_id in &retained.checkpoints {
        let manifest = artifact::checkpoint_get(transaction, objects, checkpoint_id)?
            .with_context(|| format!("retained checkpoint {checkpoint_id} has no manifest"))?;
        sources
            .object_keys
            .extend(manifest.file.into_iter().map(|file| file.object_id));
        if let Some(retained) = manifest.retained {
            sources.git_repositories.insert(retained.repository);
        }
    }
    Ok(sources)
}

#[derive(Default)]
struct EventGraph {
    tools: VecDeque<(String, String, String, String)>,
    assignments: VecDeque<String>,
}

impl EventGraph {
    fn read(
        &mut self,
        connection: &Connection,
        retained: &mut Retained,
        predicate: &str,
        parameters: impl rusqlite::Params,
        include: impl Fn(i64, &str) -> bool,
    ) -> Result<()> {
        let mut statement = connection.prepare_cached(&format!(
            "SELECT event_id, session_id, exchange_id, turn_id, item_id, kind, stream_id, details
             FROM session_event WHERE {predicate}"
        ))?;
        let mut rows = statement.query(parameters)?;
        while let Some(row) = rows.next()? {
            let event_id = row.get(0)?;
            let session_id: String = row.get(1)?;
            if !include(event_id, &session_id) || !retained.events.insert(event_id) {
                continue;
            }
            let exchange_id: Option<String> = row.get(2)?;
            let item_id: Option<String> = row.get(4)?;
            let kind: String = row.get(5)?;
            if let Some(stream) = row.get::<_, Option<String>>(6)? {
                retained.streams.insert(stream);
            }
            match kind.as_str() {
                "tool_opened" => self.tools.push_back((
                    session_id.clone(),
                    exchange_id
                        .clone()
                        .context("tool opening has no exchange")?,
                    row.get(3)?,
                    item_id.clone().context("tool opening has no item ID")?,
                )),
                "check_admitted" => {
                    retained
                        .checks
                        .insert(item_id.context("check admission has no item ID")?);
                }
                "checkpoint_captured" => {
                    #[derive(serde::Deserialize)]
                    struct Capture {
                        checkpoint_id: String,
                    }
                    let capture: Capture = decode_details(row, event_id)?;
                    retained.checkpoints.insert(capture.checkpoint_id);
                }
                "task_checkpoint" => {
                    let checkpoint_id: String = decode_details(row, event_id)?;
                    ensure!(
                        item_id.as_deref() == Some(checkpoint_id.as_str()),
                        "task checkpoint event {event_id} changed its retained identity"
                    );
                    retained.checkpoints.insert(checkpoint_id);
                }
                "plan_execution_state" => {
                    #[derive(serde::Deserialize)]
                    struct ExecutionCheckpoints {
                        baseline_checkpoint: Option<String>,
                        observed_checkpoint: Option<String>,
                    }
                    let execution: ExecutionCheckpoints = decode_details(row, event_id)?;
                    retained.checkpoints.extend(
                        [execution.baseline_checkpoint, execution.observed_checkpoint]
                            .into_iter()
                            .flatten(),
                    );
                }
                "plan_revision_frozen" => {
                    #[derive(serde::Deserialize)]
                    struct Revision {
                        revision: u32,
                        document_version: u64,
                    }
                    let plan_id = item_id.context("frozen revision has no plan ID")?;
                    let revision: Revision = decode_details(row, event_id)?;
                    retained.plans.insert(plan_id.clone());
                    retained.frozen_plans.insert(FrozenPlan {
                        session_id: session_id.clone(),
                        plan_id,
                        revision: revision.revision,
                        document_version: revision.document_version,
                    });
                }
                "plan_lifecycle" | "plan_amendment_submitted" => {
                    retained
                        .plans
                        .insert(item_id.context("plan lifecycle event has no plan ID")?);
                }
                "delegation" | "assignment_opened" => {
                    let child = item_id.context("assignment event has no child exchange ID")?;
                    if retained.delegations.insert(child.clone()) {
                        self.assignments.push_back(child);
                    }
                }
                _ => {}
            }
            retained.sessions.insert(session_id);
            retained
                .artifact_owners
                .insert(("event".into(), event_id.to_string()));
            if let Some(exchange_id) = exchange_id {
                retained.exchanges.insert(exchange_id);
            }
        }
        Ok(())
    }

    fn expand(&mut self, connection: &Connection, retained: &mut Retained) -> Result<()> {
        while let Some(child) = self.assignments.pop_front() {
            let (parent, parent_session, child_session): (String, String, String) = connection
                .query_row(
                    "SELECT parent.id, parent.session_id, child.session_id
                 FROM delegation
                 JOIN exchange AS child ON child.id = delegation.child_exchange_id
                 JOIN exchange AS parent ON parent.id = delegation.parent_exchange_id
                 WHERE delegation.child_exchange_id = ?1",
                    [&child],
                    |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
                )
                .with_context(|| format!("resolve retained assignment {child}"))?;
            retained.exchanges.insert(parent);
            let mut cutoffs = BTreeSet::new();
            retain_session_graph(
                connection,
                &parent_session,
                &mut retained.sessions,
                &mut cutoffs,
            )?;
            retain_session_graph(
                connection,
                &child_session,
                &mut retained.sessions,
                &mut cutoffs,
            )?;
            for cutoff in cutoffs {
                self.read(connection, retained, "event_id = ?1", [cutoff], |_, _| true)?;
            }
            retained.exchanges.insert(child.clone());
            self.read(
                connection,
                retained,
                "exchange_id = ?1",
                [&child],
                |_, _| true,
            )?;
        }
        while let Some((owner, exchange, turn, item)) = self.tools.pop_front() {
            retained
                .artifact_owners
                .insert(("tool".into(), item.clone()));
            for kinds in [
                "kind IN ('tool_opened', 'tool_metadata_changed')",
                "kind IN ('tool_opened', 'tool_state_changed', 'tool_finished')",
                "kind = 'tool_output'",
                "kind = 'tool_changes'",
            ] {
                let predicate = format!(
                    "session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4 AND {kinds}"
                );
                self.read(
                    connection,
                    retained,
                    &predicate,
                    params![owner, exchange, turn, item],
                    |_, _| true,
                )?;
            }
        }
        Ok(())
    }
}

fn retain_lineage(
    connection: &Connection,
    source: &str,
    through: i64,
    roots: &mut BTreeMap<String, i64>,
) -> Result<()> {
    for range in lineage::visible_ranges(connection, source)? {
        let upper = range.through_event_id.min(through);
        let previous = roots.entry(range.session_id).or_insert(upper);
        *previous = (*previous).max(upper);
    }
    Ok(())
}

fn retain_session_graph(
    connection: &Connection,
    source: &str,
    sessions: &mut BTreeSet<String>,
    cutoffs: &mut BTreeSet<i64>,
) -> Result<()> {
    let mut seen = BTreeSet::new();
    let mut cursor = Some(source.to_owned());
    let mut statement =
        connection.prepare_cached("SELECT parent_id, fork_event_id FROM session WHERE id = ?1")?;
    while let Some(session_id) = cursor {
        ensure!(
            seen.insert(session_id.clone()),
            "retained session lineage cycles at {session_id}"
        );
        let (parent, cutoff): (Option<String>, Option<i64>) = statement
            .query_row([&session_id], |row| Ok((row.get(0)?, row.get(1)?)))
            .with_context(|| format!("read retained session {session_id}"))?;
        if let Some(cutoff) = cutoff {
            cutoffs.insert(cutoff);
        }
        sessions.insert(session_id);
        cursor = parent;
    }
    Ok(())
}

fn pending_cutoff(connection: &Connection, parent: &str, turn_id: &str) -> Result<i64> {
    let (request_id, exchange_id): (i64, String) = connection
        .query_row(
            "SELECT event_id, exchange_id FROM session_event
         WHERE session_id = ?1 AND turn_id = ?2 AND kind = 'turn_requested'",
            params![parent, turn_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .with_context(|| format!("pinned turn {turn_id} is outside source {parent}"))?;
    let Some(finish) = lineage::turn_finish(connection, turn_id)? else {
        return Ok(i64::MAX);
    };
    ensure!(
        finish.session_id == parent
            && finish.exchange_id == exchange_id
            && finish.event_id > request_id,
        "pinned turn {turn_id} has a mismatching finish"
    );
    Ok(finish.event_id)
}

fn retain_rows(
    connection: &Connection,
    retained: &mut Retained,
    deleting: Option<&BTreeSet<String>>,
    deleting_json: Option<&str>,
) -> Result<()> {
    // Session-scoped rows survive independently of events, including drafts and recall.
    for (query, targets) in [
        (
            "SELECT exchange.id FROM exchange JOIN session ON session.id = exchange.session_id WHERE session.deleted = 0 OR (?1 IS NOT NULL AND session.id NOT IN (SELECT value FROM json_each(?1)))",
            &mut retained.exchanges,
        ),
        (
            "SELECT plan.id FROM plan JOIN session ON session.id = plan.session_id WHERE session.deleted = 0 OR (?1 IS NOT NULL AND session.id NOT IN (SELECT value FROM json_each(?1)))",
            &mut retained.plans,
        ),
        (
            "SELECT run.id FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id JOIN session ON session.id = exchange.session_id WHERE session.deleted = 0 OR (?1 IS NOT NULL AND session.id NOT IN (SELECT value FROM json_each(?1)))",
            &mut retained.checks,
        ),
    ] {
        targets.extend(strings(connection, query, [deleting_json])?);
    }
    let mut prompts = connection.prepare(
        "SELECT prompt.id, prompt.body_stream_id, prompt.exchange_id, session.deleted,
                prompt.session_id
         FROM prompt JOIN session ON session.id = prompt.session_id",
    )?;
    let mut rows = prompts.query([])?;
    while let Some(row) = rows.next()? {
        let exchange: Option<String> = row.get(2)?;
        let deleted: bool = row.get(3)?;
        let owner: String = row.get(4)?;
        if deleted
            && deleting.is_none_or(|deleting| deleting.contains(&owner))
            && exchange.is_none_or(|exchange| !retained.exchanges.contains(&exchange))
        {
            continue;
        }
        retained.prompts.insert(row.get(0)?);
        retained.streams.insert(row.get(1)?);
    }
    for (kind, owners) in [
        ("session", &retained.sessions),
        ("exchange", &retained.exchanges),
        ("check", &retained.checks),
        ("prompt", &retained.prompts),
        ("plan", &retained.plans),
        ("checkpoint", &retained.checkpoints),
    ] {
        retained
            .artifact_owners
            .extend(owners.iter().map(|id| (kind.to_owned(), id.clone())));
    }
    let mut references =
        connection.prepare("SELECT owner_kind, owner_id, artifact_id FROM artifact_reference")?;
    let mut rows = references.query([])?;
    while let Some(row) = rows.next()? {
        let owner: (String, String) = (row.get(0)?, row.get(1)?);
        if !matches!(
            owner.0.as_str(),
            "event" | "session" | "exchange" | "check" | "prompt" | "plan" | "checkpoint" | "tool"
        ) {
            // Cleanup has no ownership rule for an unrecognized kind.
            retained.artifact_owners.insert(owner.clone());
        }
        if retained.artifact_owners.contains(&owner) {
            retained.artifacts.insert(row.get(2)?);
        }
    }
    for id in &retained.checkpoints {
        retained.artifacts.insert(
            artifact::checkpoint_manifest(connection, id)?
                .with_context(|| format!("retained checkpoint {id} is missing"))?,
        );
    }
    Ok(())
}

fn strings(
    connection: &Connection,
    query: &str,
    parameters: impl rusqlite::Params,
) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(query)?;
    Ok(statement
        .query_map(parameters, |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?)
}

fn decode_details<T: serde::de::DeserializeOwned>(
    row: &rusqlite::Row<'_>,
    event_id: i64,
) -> Result<T> {
    let details: String = row.get(7)?;
    serde_json::from_str(&details).with_context(|| format!("decode retained event {event_id}"))
}

#[cfg(test)]
mod tests;
