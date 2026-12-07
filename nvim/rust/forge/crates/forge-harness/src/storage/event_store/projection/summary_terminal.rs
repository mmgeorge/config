use std::collections::HashSet;

use anyhow::{Context, Result};
use forge_buffer::{identity::BlockId, width::WidthProfile};
use forge_provider_api::{
    ProviderFailure, ToolDescriptor,
    turn::{TurnCompletionReason, TurnOutcome},
};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};

use crate::{
    buffer::{projection::ProjectedEntry, tool_outcome, transcript::TranscriptRenderer},
    provider::tool_timeout::ToolTimeoutRecord,
    turn::{ToolCall, ToolState},
};

use super::super::{
    exchange::ExchangeOwner,
    tool,
    transcript::SourcePosition,
    turn::{self, TurnOwner},
};

/// Preserve foreground notices that remain visible after the exchange response.
#[derive(Debug, Deserialize, Serialize)]
pub(super) enum TerminalNotice {
    ToolTimeout {
        index: usize,
        label: String,
    },
    Diagnostic {
        turn_id: String,
        index: usize,
        failure: ProviderFailure,
    },
    Stop {
        turn_id: String,
        reason: TurnCompletionReason,
    },
}

impl TerminalNotice {
    /// Restore the original live heading ID and notice label.
    pub(super) fn render(
        &self,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        section_id: &str,
    ) -> Result<ProjectedEntry> {
        let (suffix, label) = match self {
            Self::ToolTimeout { index, label } => (format!("tool-timeout:{index}"), label.clone()),
            Self::Diagnostic {
                turn_id,
                index,
                failure,
            } => (
                format!("turn:{turn_id}:error:{index}"),
                format!("Provider turn error: {failure}"),
            ),
            Self::Stop { turn_id, reason } => (
                format!("turn:{turn_id}:stop-reason"),
                crate::buffer::projection::turn_stop_notice(*reason)
                    .context("normal completion has no stop notice")?
                    .to_owned(),
            ),
        };
        let mut block = renderer.literal(BlockId(format!("{section_id}:{suffix}")), &label, 0)?;
        block.metadata.transcript_exchange = Some(section_id.to_owned());
        ProjectedEntry::retained_block(block, width, false)
    }
}

/// Collect exact diagnostics, native stop reasons, and resolved timeout names for one section.
pub(super) fn capture(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
    after: SourcePosition,
    before: Option<SourcePosition>,
    turns: Option<&HashSet<String>>,
) -> Result<Vec<TerminalNotice>> {
    let mut notices = capture_timeouts(connection, owner, cutoff, after, before)?;
    let mut requested = connection.prepare_cached(
        "SELECT requested.turn_id, finish.details FROM session_event AS requested
         LEFT JOIN session_event AS finish ON finish.turn_id = requested.turn_id
            AND finish.session_id = requested.session_id AND finish.exchange_id = requested.exchange_id
            AND finish.kind = 'turn_finished' AND finish.event_id <= ?3
         WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
           AND requested.kind = 'turn_requested' AND requested.event_id <= ?3
           AND (json_extract(finish.details, '$.outcome.stop_reason') IN ('refusal', 'token_limit', 'request_limit')
              OR EXISTS (SELECT 1 FROM session_event AS diagnostic
                   WHERE diagnostic.turn_id = requested.turn_id AND diagnostic.kind = 'turn_diagnostic'
                     AND diagnostic.event_id <= ?3))
         ORDER BY requested.event_id",
    )?;
    let rows = requested.query_map(
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| Ok((row.get::<_, String>(0)?, row.get::<_, Option<String>>(1)?)),
    )?;
    for row in rows {
        let (turn_id, finish) = row?;
        if turns.is_some_and(|turns| !turns.contains(&turn_id)) {
            continue;
        }
        let scoped = TurnOwner {
            session_id: owner.session_id,
            exchange_id: owner.exchange_id,
            turn_id: &turn_id,
        };
        if scoped.native_started_at(connection)?.is_none() {
            continue;
        }
        let presentation = turn::presentation_id(connection, scoped)?;
        let (_, failures) = scoped.metadata_through(connection, cutoff)?;
        notices.extend(failures.into_iter().enumerate().map(|(index, failure)| {
            TerminalNotice::Diagnostic {
                turn_id: presentation.clone(),
                index,
                failure,
            }
        }));
        if let Some(finish) = finish
            && let TurnOutcome::Completed { stop_reason } =
                serde_json::from_str::<turn::TurnFinish>(&finish)?.outcome
            && crate::buffer::projection::turn_stop_notice(stop_reason).is_some()
        {
            notices.push(TerminalNotice::Stop {
                turn_id: presentation,
                reason: stop_reason,
            });
        }
    }
    Ok(notices)
}

fn capture_timeouts(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
    after: SourcePosition,
    before: Option<SourcePosition>,
) -> Result<Vec<TerminalNotice>> {
    let mut statement = connection.prepare_cached(
        "SELECT opened.event_id, opened.details, timeout.details, timeout.item_id, (
             SELECT details FROM session_event WHERE session_id = timeout.session_id AND item_id = timeout.item_id
               AND exchange_id = timeout.exchange_id AND turn_id = timeout.turn_id
               AND kind = 'tool_metadata_changed' AND kind IN ('tool_opened', 'tool_metadata_changed')
               AND event_id <= ?3 ORDER BY event_id DESC LIMIT 1
         )
         FROM session_event AS timeout
         JOIN session_event AS opened ON opened.session_id = timeout.session_id
           AND opened.exchange_id = timeout.exchange_id AND opened.turn_id = timeout.turn_id
           AND opened.item_id = timeout.item_id AND opened.kind = 'tool_opened'
         WHERE timeout.session_id = ?1 AND timeout.exchange_id = ?2
           AND timeout.kind = 'tool_timed_out' AND timeout.event_id <= ?3
         ORDER BY timeout.event_id",
    )?;
    let rows = statement.query_map(
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| {
            Ok((
                row.get::<_, i64>(0)?,
                row.get::<_, String>(1)?,
                row.get::<_, String>(2)?,
                row.get::<_, String>(3)?,
                row.get::<_, Option<String>>(4)?,
            ))
        },
    )?;
    let mut notices = Vec::new();
    for row in rows {
        let (event_id, opening, timeout, item_id, revised) = row?;
        let position = SourcePosition::at(event_id);
        if position <= after || before.is_some_and(|before| position >= before) {
            continue;
        }
        let opening: tool::ToolOpening = serde_json::from_str(&opening)?;
        let record: ToolTimeoutRecord = serde_json::from_str(&timeout)?;
        let descriptor: ToolDescriptor = revised
            .as_deref()
            .map(serde_json::from_str)
            .transpose()?
            .unwrap_or(opening.descriptor);
        let mut call = ToolCall::projection(
            item_id,
            opening.kind.label().to_owned(),
            descriptor.title,
            ToolState::Failed,
            None,
            None,
        );
        if let forge_provider_api::tool::ToolSemantics::Command { shell, .. } = descriptor.semantics
        {
            call.command_shell = shell;
        }
        notices.push(TerminalNotice::ToolTimeout {
            index: notices.len(),
            label: tool_outcome::timeout_notice_for(Some(&call), &record),
        });
    }
    Ok(notices)
}
