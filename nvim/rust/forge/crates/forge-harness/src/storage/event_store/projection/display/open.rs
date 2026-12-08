use super::*;

/// Project the newest open exchange from its committed display facts.
pub(in crate::storage::event_store::projection) fn unfinished_preview(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    width: &WidthProfile,
    show_token_usage: bool,
    owned: bool,
) -> Result<Option<(i64, ProjectedEntry)>> {
    let sql = format!(
        "SELECT owner.id, owner.state,
                CASE WHEN owner.opening_stream_id IS NOT NULL THEN (
                    SELECT coalesce(max(byte_offset + length(bytes)), 0)
                    FROM content_chunk WHERE stream_id = owner.opening_stream_id
                ) END,
                (SELECT sum(observed_duration_ms) FROM turn WHERE exchange_id = owner.id),
                (SELECT timeline_snapshot_artifact_id FROM turn
                 WHERE exchange_id = owner.id AND timeline_snapshot_artifact_id IS NOT NULL
                 ORDER BY id DESC LIMIT 1),
                (SELECT max(id) FROM checklist WHERE exchange_id = owner.id)
         FROM exchange AS owner {VISIBLE_OPENINGS}
         AND owner.closed_at_ms IS NULL AND owner.state IN (?2, ?3, ?4)
         ORDER BY owner.opening_source_event_id DESC LIMIT 1"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![
        session_id,
        StateCode(ExchangeState::Queued),
        StateCode(ExchangeState::Running),
        StateCode(ExchangeState::Finalizing),
    ])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let exchange_id = row.get(0)?;
    let StateCode(state) = row.get::<_, StateCode<ExchangeState>>(1)?;
    let elapsed_ms = row
        .get::<_, Option<i64>>(3)?
        .map(u64::try_from)
        .transpose()?;
    let manifest = row.get::<_, Option<ArtifactId>>(4)?;
    let response = manifest
        .map(|id| last_saved_response(connection, objects, exchange_id, id))
        .transpose()?
        .flatten();
    let tools = connection.query_row(
        "SELECT coalesce(sum(outcome = 0), 0), coalesce(sum(outcome = 2), 0), count(*)
         FROM tool_call WHERE exchange_id = ?1",
        [exchange_id],
        |row| {
            Ok((
                row.get::<_, i64>(0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, i64>(2)?,
            ))
        },
    )?;
    let summary = OpenExchangeSummary {
        exchange_id,
        state,
        opening_text_end_byte: row
            .get::<_, Option<i64>>(2)?
            .map(u64::try_from)
            .transpose()?,
        opening_access_label: None,
        response,
        thinking_has_detail: super::super::super::exchange_summary::has_thought_detail(
            connection,
            exchange_id,
        )?,
        measurements: SettledHeadingMeasurements {
            elapsed_ms,
            tools: ToolTally {
                successful: usize::try_from(tools.0)?,
                denied: usize::try_from(tools.1)?,
                total: usize::try_from(tools.2)?,
            },
            tool_duration_ms: None,
            usage: TokenUsage::default(),
            response_duration_ms: None,
            response_timing_complete: false,
        },
        checklist_id: row.get(5)?,
    };
    let Some(mut exchange) = capture_open_exchange(connection, session_id, exchange_id, summary)?
    else {
        return Ok(None);
    };
    if !owned && let DisplaySummary::Open(summary) = &mut exchange.summary {
        summary.state = ExchangeState::Interrupted;
    }
    Ok(Some((
        exchange.opening_event_id,
        render_exchange(connection, width, &exchange, show_token_usage)?,
    )))
}

fn last_saved_response(
    connection: &Connection,
    objects: &ObjectStore,
    exchange_id: i64,
    manifest: ArtifactId,
) -> Result<Option<SavedResponse>> {
    let timeline = timeline_manifest::read(connection, objects, manifest)?;
    let Some(artifact_id) = timeline.entries.iter().find_map(|entry| match *entry {
        TimelineVersion::Exchange {
            exchange_id: owner,
            artifact_id,
        } if owner == exchange_id => Some(artifact_id),
        _ => None,
    }) else {
        return Ok(None);
    };
    let exchange = load_exchange_version(connection, objects, exchange_id, artifact_id)?;
    match exchange.summary {
        DisplaySummary::Open(summary) => Ok(summary.response),
        DisplaySummary::Closed(summary) => match (
            summary.response_stream_id,
            summary.response_text_end_byte,
            summary.response_at_ms,
            summary.response_source_event_id,
        ) {
            (Some(stream_id), Some(text_end_byte), Some(at_ms), Some(source_event_id)) => {
                Ok(Some(SavedResponse {
                    stream_id,
                    text_end_byte,
                    at_ms,
                    source_event_id,
                }))
            }
            (None, None, None, None) => Ok(None),
            _ => anyhow::bail!("exchange {exchange_id} has an incomplete response reference"),
        },
    }
}
