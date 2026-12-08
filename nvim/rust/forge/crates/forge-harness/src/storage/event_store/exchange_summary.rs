use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use super::{exchange::ExchangeOwner, state_code};
use crate::{exchange::Exchange, storage::SqliteStore};

pub(super) mod record;

const TERMINAL: &str = "owner.state IN (3, 4, 5, 6)";

impl SqliteStore {
    /// Test whether this session has a settled summary for the exact exchange.
    pub(crate) fn has_exchange_summary(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        let sql = format!(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
                WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}
            )",
        );
        let mut statement = self.connection.prepare_cached(&sql)?;
        Ok(statement.query_row(
            params![session_id, super::admission::row_id(exchange_id)?],
            |row| row.get(0),
        )?)
    }
}

/// Read the exact scalar summaries written for one session in a storage fixture.
#[cfg(test)]
pub(super) fn read_local(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<record::CompletedExchangeSummary>> {
    let mut statement = connection.prepare(
        "SELECT saved.* FROM exchange_summary AS saved
         JOIN exchange AS owner ON owner.id = saved.exchange_id
         WHERE owner.session_id = ?1 AND owner.history_disposition = 0 AND owner.retracted_at_ms IS NULL
         ORDER BY owner.opening_source_event_id",
    )?;
    Ok(statement
        .query_map([session_id], record::CompletedExchangeSummary::read)?
        .collect::<rusqlite::Result<_>>()?)
}

/// Read a scalar summary by its owner and exchange for a storage fixture.
#[cfg(test)]
pub(super) fn read_one(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<Option<record::CompletedExchangeSummary>> {
    Ok(connection
        .query_row(
            "SELECT saved.* FROM exchange_summary AS saved
         JOIN exchange AS owner ON owner.id = saved.exchange_id
         WHERE owner.session_id = ?1 AND owner.id = ?2
           AND owner.history_disposition = 0 AND owner.retracted_at_ms IS NULL",
            params![session_id, super::admission::row_id(exchange_id)?],
            record::CompletedExchangeSummary::read,
        )
        .optional()?)
}

/// Record the collapsed snapshot in the transaction that commits the exchange close.
pub(super) fn write_closed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    closing_event_id: i64,
    live: Option<&Exchange>,
) -> Result<()> {
    let id = super::admission::row_id(owner.exchange_id)?;
    let (state_code::StateCode(outcome), opening_stream): (_, Option<String>) = connection
        .query_row(
            "SELECT state, opening_stream_id FROM exchange WHERE id = ?1 AND session_id = ?2",
            params![id, owner.session_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
    let restored;
    let exchange = match live {
        Some(exchange) => exchange,
        None => {
            restored = super::exchange::hydrate::load(connection, owner.exchange_id, None, true)?
                .context("closing exchange cannot be hydrated")?;
            &restored
        }
    };
    let mut summary = record::CompletedExchangeSummary::new(id, outcome);
    summary.measure(exchange)?;
    measure_assigned_files(connection, owner, closing_event_id, &mut summary)?;
    super::tool::retain_host_diagnostics(connection, exchange)?;
    summary.opening_access_label = opening_access_label(connection, owner.session_id, id)?;
    if let Some(stream) = opening_stream {
        summary.opening_text_end_byte = Some(connection.query_row(
            "SELECT COALESCE(max(byte_offset + length(bytes)), 0)
             FROM content_chunk WHERE stream_id = ?1",
            [stream],
            |row| row.get(0),
        )?);
    }
    if let Some(response) = super::message::retain_display(connection, exchange)? {
        summary.response_stream_id = Some(response.body.stream_id);
        summary.response_text_end_byte = Some(response.body.end_byte.try_into()?);
        summary.response_at_ms = Some(response.display_at_ms);
        summary.response_source_event_id = Some(response.source_event_id);
    }
    super::notice::place_turn_results(connection, id, summary.response_source_event_id)?;
    if let Some((edits, comparison)) =
        super::checkpoint::visible_edits(connection, owner, closing_event_id)?
    {
        summary.file_checkpoint_before_id = Some(comparison.before);
        summary.file_checkpoint_after_id = Some(comparison.after);
        match edits {
            super::checkpoint::EditsSummary::Compared {
                files,
                additions,
                deletions,
            } => {
                summary.file_changed_count = Some(files.try_into()?);
                summary.file_added_line_count = Some(additions.try_into()?);
                summary.file_deleted_line_count = Some(deletions.try_into()?);
            }
            super::checkpoint::EditsSummary::Unavailable { kind, reason } => {
                summary.file_edits_unavailable_reason = Some(kind);
                summary.file_edits_diagnostic = Some(reason);
            }
        }
    }
    apply_sections(connection, &mut summary)?;
    summary.write(connection)?;
    refresh_parent(connection, owner.exchange_id)
}

fn apply_sections(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    summary.thinking_has_detail = has_thought_detail(connection, summary.exchange_id)?;
    summary.timeline_has_notices = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM notice WHERE exchange_id = ?1 AND retired_at_ms IS NULL)",
        [summary.exchange_id],
        |row| row.get(0),
    )?;
    super::check::record::apply_summary(connection, summary)?;
    apply_checklist(connection, summary)?;
    apply_agents(connection, summary)
}

/// Capture the access label from the opening's first admitted turn.
pub(super) fn opening_access_label(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
) -> Result<Option<String>> {
    Ok(connection
        .query_row(
            "SELECT json_extract(details, '$.access_label') FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'turn_timing'
           AND turn_id = (SELECT id FROM turn WHERE exchange_id = ?2 ORDER BY id LIMIT 1)
           AND json_extract(details, '$.access_label') IS NOT NULL
         ORDER BY event_id DESC LIMIT 1",
            params![session_id, exchange_id],
            |row| row.get(0),
        )
        .optional()?
        .flatten())
}

/// Determine whether the exchange has a saved Thought body.
pub(super) fn has_thought_detail(connection: &Connection, exchange_id: i64) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM skill_read WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = ?1)",
        [exchange_id],
        |row| row.get(0),
    )?)
}

fn apply_checklist(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    use forge_provider_api::ChecklistStatus;

    summary.checklist_id = None;
    summary.checklist_name = None;
    summary.checklist_item_count = 0;
    summary.checklist_completed_count = 0;
    summary.checklist_superseded_count = 0;
    let exchange_id = summary.exchange_id;
    let Some(version_id) = super::checklist::record::latest_id(connection, exchange_id)? else {
        return Ok(());
    };
    let version = super::checklist::record::read(connection, exchange_id, version_id)?
        .context("latest checklist version is missing")?;
    for item in version.items {
        match item.state {
            ChecklistStatus::Pending | ChecklistStatus::InProgress => {
                summary.checklist_item_count += 1
            }
            ChecklistStatus::Completed => {
                summary.checklist_item_count += 1;
                summary.checklist_completed_count += 1;
            }
            ChecklistStatus::Superseded => summary.checklist_superseded_count += 1,
        }
    }
    if summary.checklist_item_count > 0 {
        summary.checklist_id = Some(version_id);
        summary.checklist_name = version.name;
    }
    Ok(())
}

/// Remove the collapsed row when the exchange itself is retracted.
pub(super) fn remove(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary retraction requires a transaction"
    );
    connection.execute(
        "DELETE FROM exchange_summary WHERE exchange_id = ?2
         AND EXISTS (SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2)",
        params![owner.session_id, owner.exchange_id],
    )?;
    refresh_parent(connection, owner.exchange_id)
}

/// Refresh collapsed facts through the latest source event while preserving the close boundary.
pub(super) fn refresh_closed(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary refresh requires a transaction"
    );
    refresh_local(connection, owner)?;
    refresh_parent(connection, owner.exchange_id)
}

/// Refresh the collapsed managed-agent outcome under the exact assigning exchange.
pub(super) fn refresh_parent(connection: &Connection, child_exchange_id: &str) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "parent summary refresh requires a transaction"
    );
    let parent: Option<i64> = connection
        .query_row(
            "SELECT assigning_exchange_id FROM exchange WHERE id = ?1",
            [super::admission::row_id(child_exchange_id)?],
            |row| row.get(0),
        )
        .optional()?
        .flatten();
    if let Some(id) = parent {
        let existing = connection
            .query_row(
                "SELECT * FROM exchange_summary WHERE exchange_id = ?1",
                [id],
                record::CompletedExchangeSummary::read,
            )
            .optional()?;
        if let Some(mut summary) = existing {
            apply_agents(connection, &mut summary)?;
            summary.write(connection)?;
        }
    }
    Ok(())
}

fn refresh_local(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    let id = super::admission::row_id(owner.exchange_id)?;
    let saved = connection
        .query_row(
            "SELECT saved.* FROM exchange_summary AS saved
             JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE owner.session_id = ?1 AND owner.id = ?2",
            params![owner.session_id, id],
            record::CompletedExchangeSummary::read,
        )
        .optional()?;
    let Some(mut summary) = saved else {
        return Ok(());
    };
    let exchange = super::exchange::hydrate::load(connection, owner.exchange_id, None, false)?
        .context("cannot read measurements for a settled exchange")?;
    summary.measure(&exchange)?;
    measure_assigned_files(connection, owner, i64::MAX, &mut summary)?;
    apply_sections(connection, &mut summary)?;
    summary.write(connection)
}

fn measure_assigned_files(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    through: i64,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    let assigned: bool = connection.query_row(
        "SELECT assigning_exchange_id IS NOT NULL FROM exchange WHERE id = ?1 AND session_id = ?2",
        params![summary.exchange_id, owner.session_id],
        |row| row.get(0),
    )?;
    if assigned {
        summary.file_provider_changed_count = super::file_paths::count(connection, owner, through)?
            .map(u64::try_from)
            .transpose()?;
    }
    Ok(())
}

fn apply_agents(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    (
        summary.agent_count,
        summary.agent_completed_count,
        summary.agent_elapsed_ms,
        summary.agent_tool_count,
        summary.agent_tool_success_count,
        summary.agent_tool_denial_count,
        summary.agent_tool_duration_ms,
        summary.agent_token_input_count,
        summary.agent_token_cached_input_count,
        summary.agent_token_output_count,
    ) = connection.query_row(
        "SELECT count(*), count(*) FILTER (WHERE saved.exchange_outcome = 3),
                max(0, max(child.closed_at_ms) - min(child.opened_at_ms)),
                coalesce(sum(saved.tool_count), 0),
                coalesce(sum(saved.tool_success_count), 0),
                coalesce(sum(saved.tool_denial_count), 0),
                CASE WHEN count(*) = count(saved.tool_duration_ms) THEN sum(saved.tool_duration_ms) END,
                CASE WHEN count(*) = count(saved.token_input_count) THEN sum(saved.token_input_count) END,
                CASE WHEN count(*) = count(saved.token_cached_input_count) THEN sum(saved.token_cached_input_count) END,
                CASE WHEN count(*) = count(saved.token_output_count) THEN sum(saved.token_output_count) END
         FROM exchange AS child LEFT JOIN exchange_summary AS saved ON saved.exchange_id = child.id
         WHERE child.assigning_exchange_id = ?1
           AND child.history_disposition = 0 AND child.retracted_at_ms IS NULL",
        [summary.exchange_id],
        |row| Ok((
            row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?,
            row.get(5)?, row.get(6)?, row.get(7)?, row.get(8)?, row.get(9)?,
        )),
    )?;
    Ok(())
}
