//! Persist the parent exchange, assignment controls and managed identity.
use super::{decode_source, entity};
use crate::{
    admission::{ExchangeAdmission, allocate_exchange},
    content,
    exchange::{self, ExchangeOwner},
    identity::{read_id, row_id},
    session,
};
use crate::{Result};
use crate::ensure;
use forge_exchange::{
    Exchange, ExchangeState, ManagedSpawnHistory,
    agent::{AgentSource, AgentTask},
};
use rusqlite::{Connection, OptionalExtension, params};

#[derive(Clone, Copy)]
pub enum ParentAdmission {
    Retain,
    CompleteManual,
}

const MANAGED_AGENT_SELECT: &str = "WITH RECURSIVE member(id) AS (
         SELECT id FROM session WHERE id = ?1
         UNION
         SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
         WHERE child.session_type = 4
     )
     SELECT child.id, child.name, child.provider_thread_id, child.created_at_ms,
            child.updated_at_ms, child.provider, subagent.*
     FROM member JOIN session AS child ON child.id = member.id
     JOIN subagent ON subagent.session_id = child.id
     WHERE child.id <> ?1 AND child.deleted = 0";

pub fn admit_parent(
    transaction: &Connection,
    parent: &Exchange,
    task: &AgentTask,
    parent_admission: ParentAdmission,
) -> Result<String> {
    let parent_exists: bool = transaction.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2)",
        params![parent.id, parent.session_id],
        |row| row.get(0),
    )?;
    if matches!(parent_admission, ParentAdmission::CompleteManual) {
        ensure!(
            !parent_exists
                && task.source == AgentSource::User
                && parent.state() == ExchangeState::Running
                && parent.turn.is_empty()
                && parent.input_message_id.is_none()
                && parent.checkpoint_before.is_none()
                && parent.checkpoint_after.is_none(),
            "manual child admission requires a fresh user-owned parent without provider work"
        );
    }
    let parent_exchange_id = if parent_exists {
        parent.id.clone()
    } else {
        ensure!(
            matches!(task.source, AgentSource::User),
            "model delegation has no admitted parent exchange"
        );
        let opening = exchange::Opening {
            ordinal: parent.ordinal,
            state: ExchangeState::Running,
            prompt_id: None,
            approval_mode: parent.approval_mode,
            access_label: parent.opening_access_label.clone(),
            input: exchange::OpeningInput::UserText,
        };
        allocate_exchange(
            transaction,
            ExchangeAdmission {
                session_id: &parent.session_id,
                opened_at_ms: parent.created_at_ms,
                opening: &opening,
                text: Some(&parent.prompt),
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )?
        .to_string()
    };

    Ok(parent_exchange_id)
}

pub fn selection_json(
    task: &AgentTask,
    history: Option<&ManagedSpawnHistory>,
    selection: Option<&forge_exchange::agent::AgentSelection>,
) -> Result<Option<String>> {
    // The first assignment owns the immutable handoff. Later manual rows own model controls.
    ensure!(
        task.ordinal == 1 || history.is_none(),
        "a follow-up cannot replace child history"
    );
    let selection_json = if task.ordinal == 1 {
        history.map(serde_json::to_string).transpose()?
    } else if task.source == AgentSource::User {
        selection.map(serde_json::to_string).transpose()?
    } else {
        None
    };

    Ok(selection_json)
}

pub fn operations(connection: &Connection, root: &str) -> Result<Vec<(String, String)>> {
    let mut statement = connection.prepare_cached(
                "WITH RECURSIVE member(id) AS (
                     SELECT id FROM session WHERE id = ?1
                     UNION
                     SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
                     WHERE child.session_type = 4
                 )
                 SELECT work.assigning_session_id, work.assignment_operation_id
                 FROM member JOIN exchange AS work ON work.assigning_session_id = member.id
                 JOIN session AS child ON child.id = work.session_id AND child.deleted = 0
                 WHERE work.assignment_operation_id IS NOT NULL ORDER BY work.opened_at_ms, work.id",
            )?;
    let operations = statement
        .query_map([root], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;

    Ok(operations)
}

pub fn write_identity(
    connection: &Connection,
    id: &str,
    provider_thread_id: Option<&str>,
    updated_at_ms: i64,
) -> Result<bool> {
    let changed = connection.execute(
        "UPDATE session SET provider_thread_id = COALESCE(?2, provider_thread_id),
                updated_at_ms = MAX(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND session_type = 4",
        params![id, provider_thread_id, updated_at_ms],
    )?;

    Ok(changed == 1)
}

pub fn task_operation(
    connection: &Connection,
    session_id: &str,
    operation_id: &str,
) -> Result<Option<AgentTask>> {
    let previous = connection.query_row(
                "SELECT exchange.id, session_id, assigning_exchange_id, opening_stream_id, opened_at_ms,
                        state, assignment_ordinal, closed_at_ms, assignment_error, assignment_source,
                        assignment_cancelled_by, (closed_at_ms IS NOT NULL AND pending.id IS NULL)
                 FROM exchange LEFT JOIN pending_messages AS pending
                     ON pending.recipient_session_id = exchange.assigning_session_id
                     AND pending.id = 'child-report:' || CAST(exchange.id AS TEXT)
                 WHERE assigning_session_id = ?1 AND assignment_operation_id = ?2",
                params![session_id, operation_id],
                |row| Ok((
                    read_id(row, 0)?, row.get::<_, String>(1)?, read_id(row, 2)?,
                    row.get::<_, String>(3)?, row.get(4)?, exchange::read_state(row, 5)?,
                    row.get(6)?, row.get(7)?, row.get(8)?, row.get::<_, String>(9)?,
                    row.get::<_, Option<String>>(10)?, row.get(11)?,
                )),
            ).optional()?;
    let Some((
        id,
        agent_id,
        parent_exchange_id,
        stream,
        created_at_ms,
        state,
        ordinal,
        completed_at_ms,
        error,
        source,
        cancelled_by,
        parent_reported,
    )) = previous
    else {
        return Ok(None);
    };
    let bytes = content::read_bytes(connection, &stream, 0, usize::MAX)?;
    let final_response = if state == ExchangeState::Complete {
        entity::response(
            connection,
            ExchangeOwner {
                session_id: &agent_id,
                exchange_id: &id,
            },
        )?
    } else {
        None
    };
    Ok(Some(AgentTask {
        id,
        session_id: session::record::subagent_root(connection, session_id)?,
        agent_id,
        operation_id: operation_id.to_owned(),
        ordinal,
        source: decode_source(&source)?,
        parent_exchange_id,
        message: String::from_utf8(bytes.content)?,
        state,
        final_response,
        error,
        parent_reported,
        cancelled_by: cancelled_by.as_deref().map(decode_source).transpose()?,
        created_at_ms,
        last_activity_at_ms: None,
        completed_at_ms,
    }))
}
pub fn clear_cleanup(
    transaction: &Connection,
    agent_id: &str,
    updated_at_ms: i64,
    task: &AgentTask,
    completed_at_ms: i64,
) -> Result<()> {
    let changed = transaction.execute(
                "UPDATE exchange SET close_diagnostic = NULL
                 WHERE id = ?1 AND session_id = ?2 AND assignment_operation_id = ?3 AND closed_at_ms = ?4",
                params![row_id(&task.id)?, agent_id, task.operation_id, completed_at_ms],
            )?;
    ensure!(
        changed == 1,
        "child cleanup has no matching closed assignment"
    );
    transaction.execute(
        "UPDATE session SET updated_at_ms = MAX(updated_at_ms, ?2) WHERE id = ?1 AND deleted = 0",
        params![agent_id, updated_at_ms],
    )?;

    Ok(())
}
/// List the independent runtime identities held by one root.
pub fn managed_child_ids(connection: &Connection, root_session_id: &str) -> Result<Vec<String>> {
    let root_active: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0)",
        [root_session_id],
        |row| row.get(0),
    )?;
    if !root_active {
        return Ok(Vec::new());
    }
    let mut child = session::record::subagent_tree(connection, root_session_id)?;
    child.sort_unstable();
    Ok(child)
}

pub fn managed_agent_headers<Agent>(
    connection: &Connection,
    root: &str,
    read_managed_agent_header: fn(&str, &rusqlite::Row<'_>) -> Result<Agent>,
) -> Result<Vec<Agent>> {
    let sql = format!("{MANAGED_AGENT_SELECT} ORDER BY child.created_at_ms, child.id");
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query([root])?;
    let mut agents = Vec::new();
    while let Some(row) = rows.next()? {
        agents.push(read_managed_agent_header(root, row)?);
    }
    Ok(agents)
}
