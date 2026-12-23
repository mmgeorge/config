//! Read saved Thought activity from its owning rows and immutable stream references.

use crate::Result;
use crate::bail;
use forge_provider_api::CompactionState;
use rusqlite::{Connection, Row, ToSql};
use serde::{Deserialize, Serialize};

use forge_exchange::turn::ToolKind;

use crate::{state_code::StateCode, stored_state};

pub mod write;

pub use forge_exchange::timeline::order::{DisplayKind, DisplayOrder};

/// Describe one display row at its captured position within the timeline.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ActivityRow {
    /// Identity in the activity's owning table.
    pub id: i64,
    /// Forge turn that owns this activity, when known.
    pub turn_id: Option<i64>,
    /// Time shown alongside the activity.
    pub display_at_ms: i64,
    /// Display facts and references to lazily loaded content.
    pub activity: Activity,
}

impl ActivityRow {
    /// Get the position for merging this row with other saved activity.
    pub fn display_order(&self) -> DisplayOrder {
        let kind = match self.activity {
            Activity::Tool(_) => DisplayKind::Tool,
            Activity::Skill(_) => DisplayKind::Skill,
            Activity::Instruction { .. } => DisplayKind::Instruction,
            Activity::Text(_) => DisplayKind::Text,
            Activity::Steer(_) => DisplayKind::Steer,
            Activity::Compaction(_) => DisplayKind::Compaction,
        };
        DisplayOrder(self.display_at_ms, kind, self.id)
    }
}

/// Identify the rendering behavior of a saved Thought entry.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum Activity {
    Tool(ToolCall),
    Skill(SkillRead),
    Instruction { path: String },
    Text(ExchangeText),
    Steer(Steer),
    Compaction(Compaction),
}

/// Pin the exclusive byte boundary of text displayed by one row.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct StreamRange {
    pub stream_id: String,
    pub end_byte: usize,
}

/// Describe one provider tool's display state.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ToolCall {
    /// Provider item identifier scoped to the owning turn.
    pub item_id: String,
    pub kind: ToolKind,
    pub title: String,
    pub command_shell: Option<String>,
    pub outcome: Option<ToolOutcome>,
    pub outcome_diagnostic: Option<String>,
    pub duration_ms: Option<u64>,
    pub file_changes: Option<FileChanges>,
}

/// Identify the displayed result of a settled tool.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum ToolOutcome {
    Succeeded,
    Failed,
    Denied,
    Cancelled,
    Interrupted,
    Unknown,
}

/// Reference provider-reported changes for one tool.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FileChanges {
    /// Saved diff heading measurements, when the operations produced a diff.
    pub count: Option<FileChangeCount>,
}

/// Preserve a complete set of diff heading measurements.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FileChangeCount {
    pub files: u64,
    pub added_lines: u64,
    pub deleted_lines: u64,
}

/// Preserve the source of a selected skill and the tool that read it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SkillRead {
    pub tool_call_id: i64,
    pub resource_id: String,
    pub name: String,
    pub path: String,
}

/// Preserve the identity and range of a visible provider message.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ExchangeText {
    pub item_id: String,
    pub kind: TextKind,
    pub body: StreamRange,
}

/// Distinguish commentary from an eligible earlier answer.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum TextKind {
    Commentary,
    EarlierAnswer,
}

/// Reference the immutable prompt sent as a steer.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Steer {
    /// Authored prompt range retained at acceptance.
    pub body: StreamRange,
    /// Filesystem access label of the turn that accepted the steer.
    pub access_label: Option<String>,
}

/// Keep a compaction's display state separate from its operational evidence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Compaction {
    pub provider_thread_id: String,
    pub provider_operation_id: String,
    pub started_at_ms: Option<i64>,
    pub completed_at_ms: Option<i64>,
    pub state: CompactionState,
    pub manual: bool,
    pub turn_restarted: bool,
    pub context_tokens: Option<ContextTokens>,
    pub provider_explanation: Option<String>,
    pub detail: Option<StreamRange>,
    pub summary: Option<StreamRange>,
}

/// Pair comparable context measurements used in the compaction heading.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ContextTokens {
    pub before: u64,
    pub after: u64,
}

stored_state!(ToolKind {
    CommandExecution = 0,
    FileChange = 1,
    ToolCall = 2,
});
stored_state!(ToolOutcome {
    Succeeded = 0,
    Failed = 1,
    Denied = 2,
    Cancelled = 3,
    Interrupted = 4,
    Unknown = 5,
});
stored_state!(TextKind {
    Commentary = 0,
    EarlierAnswer = 1,
});
stored_state!(CompactionState {
    Running = 0,
    Completed = 1,
    Failed = 2,
    Unconfirmed = 3,
});

const TOOL_COLUMNS: &str = "item_id, kind, title, command_shell, outcome, outcome_diagnostic,
    duration_ms, file_changes_json IS NOT NULL AS has_file_changes, file_changed_count,
    file_added_line_count, file_deleted_line_count";
const COMPACTION_COLUMNS: &str = "provider_thread_id, provider_operation_id, started_at_ms,
    completed_at_ms, state, manual, turn_restarted, context_tokens_before, context_tokens_after,
    provider_explanation, detail_stream_id, detail_end_byte, summary_stream_id, summary_end_byte";

/// Read all persisted Thought activity under one exchange in source order.
pub fn exchange(connection: &Connection, exchange_id: i64) -> Result<Vec<ActivityRow>> {
    const EXCHANGE: &str = "exchange_id = ?1 AND (turn_id IS NULL OR turn_id IN (
        SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS NULL
    ))";
    let mut activity = select(
        connection,
        "tool_call",
        TOOL_COLUMNS,
        EXCHANGE,
        &[&exchange_id],
        read_tool,
    )?;
    activity.extend(select(
        connection,
        "skill_read",
        "tool_call_id, resource_id, name, path",
        EXCHANGE,
        &[&exchange_id],
        |row| {
            Ok(Activity::Skill(SkillRead {
                tool_call_id: row.get("tool_call_id")?,
                resource_id: row.get("resource_id")?,
                name: row.get("name")?,
                path: row.get("path")?,
            }))
        },
    )?);
    activity.extend(select(
        connection,
        "instruction_read",
        "path",
        EXCHANGE,
        &[&exchange_id],
        |row| {
            Ok(Activity::Instruction {
                path: row.get("path")?,
            })
        },
    )?);
    activity.extend(select(
        connection,
        "exchange_text",
        "item_id, kind, stream_id, text_end_byte",
        "exchange_id = ?1 AND kind IS NOT NULL AND text_end_byte > 0
         AND turn_id IN (SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS NULL)
         AND stream_id IS NOT (SELECT response_stream_id FROM exchange_summary WHERE exchange_id = ?1)",
        &[&exchange_id],
        |row| {
            Ok(Activity::Text(ExchangeText {
                item_id: row.get("item_id")?,
                kind: row.get::<_, StateCode<TextKind>>("kind")?.0,
                body: StreamRange {
                    stream_id: row.get("stream_id")?,
                    end_byte: row.get("text_end_byte")?,
                },
            }))
        },
    )?);
    activity.extend(select(
        connection,
        "steer",
        "(SELECT authored_stream_id FROM prompt WHERE prompt.id = steer.prompt_id) AS stream_id,
         (SELECT authored_text_end_byte FROM prompt WHERE prompt.id = steer.prompt_id) AS text_end_byte,
         (SELECT access_label FROM turn WHERE turn.id = steer.turn_id) AS access_label",
        EXCHANGE,
        &[&exchange_id],
        |row| {
            Ok(Activity::Steer(Steer {
                body: StreamRange {
                    stream_id: row.get("stream_id")?,
                    end_byte: row.get("text_end_byte")?,
                },
                access_label: row.get("access_label")?,
            }))
        },
    )?);
    activity.extend(select(
        connection,
        "compaction",
        COMPACTION_COLUMNS,
        "exchange_id = ?1 AND state <> 0 AND visible = 1",
        &[&exchange_id],
        read_compaction,
    )?);
    activity.sort_by_key(ActivityRow::display_order);
    Ok(activity)
}

/// Resolve a tool by its provider item identifier in the original turn.
#[cfg(test)]
pub fn tool(connection: &Connection, turn_id: i64, item_id: &str) -> Result<Option<ActivityRow>> {
    Ok(select(
        connection,
        "tool_call",
        TOOL_COLUMNS,
        "turn_id = ?1 AND item_id = ?2",
        &[&turn_id, &item_id],
        read_tool,
    )?
    .pop())
}

/// Read settled compactions displayed between exchanges of the same session.
pub fn standalone_compactions(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<ActivityRow>> {
    select(
        connection,
        "compaction",
        COMPACTION_COLUMNS,
        "session_id = ?1 AND exchange_id IS NULL AND state <> 0 AND visible = 1",
        &[&session_id],
        read_compaction,
    )
}

/// Read the latest standalone compaction headers preceding the timeline cursor.
pub fn standalone_compaction_window(
    connection: &Connection,
    session_id: &str,
    before: Option<DisplayOrder>,
    limit: usize,
) -> Result<Vec<ActivityRow>> {
    let seek = before.map_or("", |cursor| match DisplayKind::Compaction.cmp(&cursor.1) {
        std::cmp::Ordering::Less => "AND display_at_ms <= :before_time",
        std::cmp::Ordering::Equal => "AND (display_at_ms, id) < (:before_time, :before_id)",
        std::cmp::Ordering::Greater => "AND display_at_ms < :before_time",
    });
    let mut statement = connection.prepare_cached(&format!(
        "SELECT id, turn_id, display_at_ms, {COMPACTION_COLUMNS} FROM compaction
         WHERE session_id = :session AND exchange_id IS NULL AND state <> 0 AND visible = 1 {seek}
         ORDER BY display_at_ms DESC, id DESC LIMIT :limit"
    ))?;
    let session_parameter = statement.parameter_index(":session")?.unwrap();
    let limit_parameter = statement.parameter_index(":limit")?.unwrap();
    statement.raw_bind_parameter(session_parameter, session_id)?;
    statement.raw_bind_parameter(limit_parameter, limit)?;
    if let Some(before) = before {
        let time_parameter = statement.parameter_index(":before_time")?.unwrap();
        statement.raw_bind_parameter(time_parameter, before.0)?;
        if let Some(index) = statement.parameter_index(":before_id")? {
            statement.raw_bind_parameter(index, before.2)?;
        }
    }
    decode_activity(statement.raw_query(), read_compaction)
}

/// Read a standalone compaction by its exact provider scope and operation.
pub fn standalone_compaction(
    connection: &Connection,
    session_id: &str,
    thread_id: &str,
    operation_id: &str,
) -> Result<Option<ActivityRow>> {
    Ok(select(
        connection,
        "compaction",
        COMPACTION_COLUMNS,
        "session_id = ?1 AND provider_thread_id = ?2 AND provider_operation_id = ?3
         AND exchange_id IS NULL AND state <> 0 AND visible = 1",
        &[&session_id, &thread_id, &operation_id],
        read_compaction,
    )?
    .pop())
}

/// Resolve a saved local tool only while its exchange remains visible.
pub fn visible_local_tool_by_id(
    connection: &Connection,
    session_id: &str,
    tool_id: i64,
) -> Result<Option<ToolCall>> {
    let row = select(
        connection,
        "tool_call",
        TOOL_COLUMNS,
        "id = ?1 AND EXISTS (
            SELECT 1 FROM exchange WHERE exchange.id = tool_call.exchange_id
            AND exchange.session_id = ?2 AND exchange.history_disposition = 0
            AND exchange.retracted_at_ms IS NULL
         )",
        &[&tool_id, &session_id],
        read_tool,
    )?
    .pop();
    Ok(row.map(|row| {
        let Activity::Tool(tool) = row.activity else {
            unreachable!("saved tool query uses the tool decoder");
        };
        tool
    }))
}

/// Resolve a settled local compaction under its standalone or visible exchange scope.
pub fn visible_local_compaction_by_id(
    connection: &Connection,
    session_id: &str,
    compaction_id: i64,
) -> Result<Option<Compaction>> {
    let row = select(
        connection,
        "compaction",
        COMPACTION_COLUMNS,
        "id = ?1 AND session_id = ?2 AND state <> 0 AND visible = 1 AND (exchange_id IS NULL OR EXISTS (
            SELECT 1 FROM exchange WHERE exchange.id = compaction.exchange_id
            AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
         ))",
        &[&compaction_id, &session_id],
        read_compaction,
    )?
    .pop();
    Ok(row.map(|row| {
        let Activity::Compaction(compaction) = row.activity else {
            unreachable!("saved compaction query uses the compaction decoder");
        };
        compaction
    }))
}

fn select(
    connection: &Connection,
    table: &str,
    columns: &str,
    predicate: &str,
    parameters: &[&dyn ToSql],
    read_activity: impl Fn(&Row<'_>) -> Result<Activity>,
) -> Result<Vec<ActivityRow>> {
    let mut statement = connection.prepare_cached(&format!(
        "SELECT id, turn_id, display_at_ms, {columns}
         FROM {table} WHERE {predicate}
         ORDER BY display_at_ms, id"
    ))?;
    decode_activity(statement.query(parameters)?, read_activity)
}

fn decode_activity(
    mut rows: rusqlite::Rows<'_>,
    read_activity: impl Fn(&Row<'_>) -> Result<Activity>,
) -> Result<Vec<ActivityRow>> {
    let mut activity = Vec::new();
    while let Some(row) = rows.next()? {
        let id = row.get("id")?;
        let display_at_ms = row.get("display_at_ms")?;
        activity.push(ActivityRow {
            id,
            turn_id: row.get("turn_id")?,
            display_at_ms,
            activity: read_activity(row)?,
        });
    }
    Ok(activity)
}

fn read_tool(row: &Row<'_>) -> Result<Activity> {
    let count = match (
        row.get("file_changed_count")?,
        row.get("file_added_line_count")?,
        row.get("file_deleted_line_count")?,
    ) {
        (Some(files), Some(added_lines), Some(deleted_lines)) => Some(FileChangeCount {
            files,
            added_lines,
            deleted_lines,
        }),
        (None, None, None) => None,
        _ => bail!("tool has incomplete file change measurements"),
    };
    let file_changes = match (row.get("has_file_changes")?, count) {
        (true, count) => Some(FileChanges { count }),
        (false, None) => None,
        (false, Some(_)) => bail!("tool file change measurements lack operations"),
    };
    Ok(Activity::Tool(ToolCall {
        item_id: row.get("item_id")?,
        kind: row.get::<_, StateCode<ToolKind>>("kind")?.0,
        title: row.get("title")?,
        command_shell: row.get("command_shell")?,
        outcome: row
            .get::<_, Option<StateCode<ToolOutcome>>>("outcome")?
            .map(|value| value.0),
        outcome_diagnostic: row.get("outcome_diagnostic")?,
        duration_ms: row.get("duration_ms")?,
        file_changes,
    }))
}

fn read_compaction(row: &Row<'_>) -> Result<Activity> {
    let context_tokens = match (
        row.get("context_tokens_before")?,
        row.get("context_tokens_after")?,
    ) {
        (Some(before), Some(after)) => Some(ContextTokens { before, after }),
        (None, None) => None,
        _ => bail!("compaction has incomplete context measurements"),
    };
    Ok(Activity::Compaction(Compaction {
        provider_thread_id: row.get("provider_thread_id")?,
        provider_operation_id: row.get("provider_operation_id")?,
        started_at_ms: row.get("started_at_ms")?,
        completed_at_ms: row.get("completed_at_ms")?,
        state: row.get::<_, StateCode<CompactionState>>("state")?.0,
        manual: row.get("manual")?,
        turn_restarted: row.get("turn_restarted")?,
        context_tokens,
        provider_explanation: row.get("provider_explanation")?,
        detail: range(row, "detail_stream_id", "detail_end_byte")?,
        summary: range(row, "summary_stream_id", "summary_end_byte")?,
    }))
}

fn range(row: &Row<'_>, stream_column: &str, end_column: &str) -> Result<Option<StreamRange>> {
    match (row.get(stream_column)?, row.get(end_column)?) {
        (Some(stream_id), Some(end_byte)) => Ok(Some(StreamRange {
            stream_id,
            end_byte,
        })),
        (None, None) => Ok(None),
        _ => bail!("saved range has incomplete fields {stream_column} and {end_column}"),
    }
}
