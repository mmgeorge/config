//! Persist display observations in the same transaction as their operational evidence.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use super::{
    Compaction, ExchangeText, FileChanges, SkillRead, SourcePosition, StateCode, Steer,
    StreamRange, ToolCall,
};

/// Address the exchange and turn that own a display observation.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct TurnOwner {
    pub(in crate::storage::event_store) exchange_id: i64,
    pub(in crate::storage::event_store) turn_id: i64,
}

/// Capture the placement and display time of a new activity row.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct Introduction {
    pub(in crate::storage::event_store) position: SourcePosition,
    pub(in crate::storage::event_store) display_at_ms: i64,
}

/// Address a compaction under its original local scope.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct CompactionOwner<'session> {
    pub(in crate::storage::event_store) session_id: &'session str,
    pub(in crate::storage::event_store) exchange_id: Option<i64>,
    pub(in crate::storage::event_store) turn_id: Option<i64>,
}

/// Insert or refresh a tool's display facts while preserving its original placement.
pub(in crate::storage::event_store) fn tool(
    connection: &Connection,
    owner: TurnOwner,
    introduction: Introduction,
    tool: &ToolCall,
) -> Result<i64> {
    require_transaction(connection)?;
    let (output_stream_id, output_end_byte) = range_columns(tool.output.as_ref());
    let changes = tool.file_changes.as_ref();
    let counts = changes.and_then(|changes| changes.count);
    let position = introduction.position;
    Ok(connection.query_row(
        "INSERT INTO tool_call (
            exchange_id, turn_id, item_id, display_at_ms, kind, title, command_shell, outcome,
            outcome_diagnostic, duration_ms, output_stream_id, output_end_byte,
            file_changes_stream_id, file_changed_count, file_added_line_count, file_deleted_line_count,
            source_event_id, source_relative_position, introduction_event_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15, ?16, ?17, ?18, ?19)
         ON CONFLICT(turn_id, item_id) DO UPDATE SET
            title = excluded.title, command_shell = excluded.command_shell,
            outcome = excluded.outcome, outcome_diagnostic = excluded.outcome_diagnostic,
            duration_ms = excluded.duration_ms, output_stream_id = excluded.output_stream_id,
            output_end_byte = excluded.output_end_byte, file_changes_stream_id = excluded.file_changes_stream_id,
            file_changed_count = excluded.file_changed_count, file_added_line_count = excluded.file_added_line_count,
            file_deleted_line_count = excluded.file_deleted_line_count
         WHERE tool_call.kind = excluded.kind AND tool_call.exchange_id = excluded.exchange_id
         RETURNING id",
        params![
            owner.exchange_id, owner.turn_id, tool.item_id, introduction.display_at_ms,
            StateCode(tool.kind), tool.title, tool.command_shell, tool.outcome.map(StateCode),
            tool.outcome_diagnostic, tool.duration_ms, output_stream_id, output_end_byte,
            changes.map(|changes| changes.stream_id.as_str()), counts.map(|count| count.files),
            counts.map(|count| count.added_lines), counts.map(|count| count.deleted_lines),
            position.event_id, position.relative, position.introduction_id(),
        ],
        |row| row.get(0),
    ).optional()?.context("tool display update changed its original owner or kind")?)
}

/// Update the latest output of a retained tool without moving it or changing its outcome.
pub(in crate::storage::event_store) fn tool_output(
    connection: &Connection,
    owner: TurnOwner,
    item_id: &str,
    output: Option<&StreamRange>,
) -> Result<()> {
    require_transaction(connection)?;
    let (stream_id, end_byte) = range_columns(output);
    let changed = connection.execute(
        "UPDATE tool_call SET output_stream_id = ?4, output_end_byte = ?5
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![
            owner.exchange_id,
            owner.turn_id,
            item_id,
            stream_id,
            end_byte
        ],
    )?;
    ensure!(
        changed == 1,
        "saved output has no display tool in its owning turn"
    );
    Ok(())
}

/// Replace the provider file operation reference and its diff heading.
pub(in crate::storage::event_store) fn tool_changes(
    connection: &Connection,
    owner: TurnOwner,
    item_id: &str,
    changes: Option<&FileChanges>,
) -> Result<()> {
    require_transaction(connection)?;
    let count = changes.and_then(|changes| changes.count);
    let changed = connection.execute(
        "UPDATE tool_call SET file_changes_stream_id = ?4, file_changed_count = ?5,
            file_added_line_count = ?6, file_deleted_line_count = ?7
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![
            owner.exchange_id,
            owner.turn_id,
            item_id,
            changes.map(|changes| changes.stream_id.as_str()),
            count.map(|count| count.files),
            count.map(|count| count.added_lines),
            count.map(|count| count.deleted_lines),
        ],
    )?;
    ensure!(
        changed == 1,
        "saved file changes have no display tool in their owning turn"
    );
    Ok(())
}

/// Insert a selected skill read in the same scope as the tool that read it.
pub(in crate::storage::event_store) fn skill(
    connection: &Connection,
    owner: TurnOwner,
    introduction: Introduction,
    read: &SkillRead,
) -> Result<i64> {
    require_transaction(connection)?;
    let position = introduction.position;
    connection
        .query_row(
            "INSERT INTO skill_read (
            exchange_id, turn_id, display_at_ms, tool_call_id, resource_id, name, path,
            source_event_id, source_relative_position, introduction_event_id
         ) SELECT exchange_id, turn_id, ?3, id, ?5, ?6, ?7, ?8, ?9, ?10
           FROM tool_call WHERE exchange_id = ?1 AND turn_id = ?2 AND id = ?4
         RETURNING id",
            params![
                owner.exchange_id,
                owner.turn_id,
                introduction.display_at_ms,
                read.tool_call_id,
                read.resource_id,
                read.name,
                read.path,
                position.event_id,
                position.relative,
                position.introduction_id(),
            ],
            |row| row.get(0),
        )
        .optional()?
        .context("skill read has no tool in its owning turn")
}

/// Insert one instruction source read.
pub(in crate::storage::event_store) fn instruction(
    connection: &Connection,
    owner: TurnOwner,
    introduction: Introduction,
    path: &str,
) -> Result<i64> {
    require_transaction(connection)?;
    let position = introduction.position;
    Ok(connection.query_row(
        "INSERT INTO instruction_read (
            exchange_id, turn_id, display_at_ms, path, source_event_id, source_relative_position,
            introduction_event_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
         RETURNING id",
        params![
            owner.exchange_id,
            owner.turn_id,
            introduction.display_at_ms,
            path,
            position.event_id,
            position.relative,
            position.introduction_id(),
        ],
        |row| row.get(0),
    )?)
}

/// Insert or refresh one visible provider message while keeping its original place.
pub(in crate::storage::event_store) fn text(
    connection: &Connection,
    owner: TurnOwner,
    introduction: Introduction,
    text: &ExchangeText,
) -> Result<i64> {
    require_transaction(connection)?;
    let position = introduction.position;
    connection.query_row(
        "INSERT INTO exchange_text (
            exchange_id, turn_id, item_id, display_at_ms, kind, stream_id, text_end_byte,
            source_event_id, source_relative_position, introduction_event_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)
         ON CONFLICT(turn_id, item_id) DO UPDATE SET
            kind = excluded.kind, stream_id = excluded.stream_id, text_end_byte = excluded.text_end_byte
         WHERE exchange_text.exchange_id = excluded.exchange_id
         RETURNING id",
        params![
            owner.exchange_id, owner.turn_id, text.item_id, introduction.display_at_ms,
            StateCode(text.kind), text.body.stream_id, text.body.end_byte, position.event_id,
            position.relative, position.introduction_id(),
        ],
        |row| row.get(0),
    ).optional()?.context("message display update changed its original owner")
}

/// Remove a message from Thought once it becomes the selected response or is hidden.
pub(in crate::storage::event_store) fn remove_text(
    connection: &Connection,
    owner: TurnOwner,
    item_id: &str,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "DELETE FROM exchange_text WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![owner.exchange_id, owner.turn_id, item_id],
    )?;
    Ok(())
}

/// Insert a visible steer associated with an immutable prompt in the same session.
pub(in crate::storage::event_store) fn steer(
    connection: &Connection,
    owner: TurnOwner,
    introduction: Introduction,
    steer: &Steer,
) -> Result<i64> {
    require_transaction(connection)?;
    let position = introduction.position;
    connection
        .query_row(
            "INSERT INTO steer (
            exchange_id, turn_id, prompt_id, display_at_ms, unconfirmed, source_event_id,
            source_relative_position, introduction_event_id
         ) SELECT exchange.id, ?2, prompt.id, ?4, ?5, ?6, ?7, ?8
           FROM exchange JOIN prompt ON prompt.session_id = exchange.session_id
           WHERE exchange.id = ?1 AND prompt.id = ?3
         RETURNING id",
            params![
                owner.exchange_id,
                owner.turn_id,
                steer.prompt_id,
                introduction.display_at_ms,
                steer.unconfirmed,
                position.event_id,
                position.relative,
                position.introduction_id(),
            ],
            |row| row.get(0),
        )
        .optional()?
        .context("steer prompt is outside the exchange's session")
}

/// Confirm and reposition an existing steer without changing its turn or prompt.
pub(in crate::storage::event_store) fn confirm_steer(
    connection: &Connection,
    owner: TurnOwner,
    steer_id: i64,
    introduction: Introduction,
) -> Result<()> {
    require_transaction(connection)?;
    let position = introduction.position;
    let changed = connection.execute(
        "UPDATE steer SET unconfirmed = 0, display_at_ms = ?4, source_event_id = ?5,
            source_relative_position = ?6, introduction_event_id = ?7
         WHERE exchange_id = ?1 AND turn_id = ?2 AND id = ?3",
        params![
            owner.exchange_id,
            owner.turn_id,
            steer_id,
            introduction.display_at_ms,
            position.event_id,
            position.relative,
            position.introduction_id(),
        ],
    )?;
    ensure!(
        changed == 1,
        "steer confirmation has no row in its owning turn"
    );
    Ok(())
}

/// Persist a compaction's current display values without moving its opening.
pub(in crate::storage::event_store) fn compaction(
    connection: &Connection,
    owner: CompactionOwner<'_>,
    introduction: Introduction,
    compaction: &Compaction,
) -> Result<i64> {
    require_transaction(connection)?;
    let position = introduction.position;
    let (detail_stream_id, detail_end_byte) = range_columns(compaction.detail.as_ref());
    let (summary_stream_id, summary_end_byte) = range_columns(compaction.summary.as_ref());
    connection.query_row(
        "INSERT INTO compaction (
            session_id, exchange_id, turn_id, provider_thread_id, provider_operation_id,
            display_at_ms, started_at_ms, completed_at_ms, state, manual, turn_restarted,
            context_tokens_before, context_tokens_after, provider_explanation, detail_stream_id,
            detail_end_byte, summary_stream_id, summary_end_byte, source_event_id,
            source_relative_position, introduction_event_id
         ) VALUES (
            ?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15, ?16, ?17, ?18, ?19, ?20, ?21
         ) ON CONFLICT(session_id, provider_thread_id, provider_operation_id) DO UPDATE SET
            started_at_ms = excluded.started_at_ms, completed_at_ms = excluded.completed_at_ms,
            state = excluded.state, turn_restarted = excluded.turn_restarted,
            context_tokens_before = excluded.context_tokens_before, context_tokens_after = excluded.context_tokens_after,
            provider_explanation = excluded.provider_explanation, detail_stream_id = excluded.detail_stream_id,
            detail_end_byte = excluded.detail_end_byte, summary_stream_id = excluded.summary_stream_id,
            summary_end_byte = excluded.summary_end_byte
         WHERE compaction.exchange_id IS excluded.exchange_id AND compaction.turn_id IS excluded.turn_id
         RETURNING id",
        params![
            owner.session_id, owner.exchange_id, owner.turn_id, compaction.provider_thread_id,
            compaction.provider_operation_id, introduction.display_at_ms, compaction.started_at_ms,
            compaction.completed_at_ms, StateCode(compaction.state), compaction.manual,
            compaction.turn_restarted, compaction.context_tokens.map(|tokens| tokens.before),
            compaction.context_tokens.map(|tokens| tokens.after), compaction.provider_explanation,
            detail_stream_id, detail_end_byte, summary_stream_id, summary_end_byte,
            position.event_id, position.relative, position.introduction_id(),
        ],
        |row| row.get(0),
    ).optional()?.context("compaction display update changed its original owner")
}

/// Mark completed manual compactions whose owning exchange has started another turn.
pub(in crate::storage::event_store) fn mark_restarted_compactions(
    connection: &Connection,
    exchange_id: i64,
    started_at_ms: i64,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE compaction SET turn_restarted = 1
         WHERE exchange_id = ?1 AND manual = 1 AND state = 1 AND started_at_ms <= ?2
           AND turn_restarted = 0",
        params![exchange_id, started_at_ms],
    )?;
    Ok(())
}

fn range_columns(range: Option<&StreamRange>) -> (Option<&str>, Option<usize>) {
    (
        range.map(|range| range.stream_id.as_str()),
        range.map(|range| range.end_byte),
    )
}

fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "activity writes require an owner transaction"
    );
    Ok(())
}
