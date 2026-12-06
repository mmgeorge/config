use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};

use super::{exchange::restart_access::RestartAccess, lineage, message};
#[cfg(test)]
use super::exchange::{ExchangeOwner, restart_access};

const DISPLAY_PREDICATE: &str =
    "(kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
     'question_opened', 'question_positioned', 'check_started', 'check_finished', 'compaction_started', 'compaction_finished', 'task_timeline',
     'instruction_read', 'skill_read', 'implementation_report_recorded', 'delegation')
     OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))";
pub(super) const GROUP_PREDICATE: &str =
    "(kind IN ('commentary_opened', 'steering_confirmed', 'question_opened', 'question_positioned', 'turn_requested',
               'implementation_report_recorded', 'delegation')
     OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))";
// Match the partial index predicates so the item lookups can seek directly.
const QUESTION_PREDICATE: &str =
    "kind IN ('question_opened', 'question_revised', 'question_answered', 'question_withdrawn')";
const TOOL_METADATA_PREDICATE: &str = "kind IN ('tool_opened', 'tool_metadata_changed')";
const TOOL_LIFECYCLE_PREDICATE: &str =
    "kind IN ('tool_opened', 'tool_state_changed', 'tool_finished')";
const TOOL_OUTPUT_PREDICATE: &str = "kind = 'tool_output'";
const COMPACTION_PREDICATE: &str =
    "kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')";
const ROOT_PREDICATE: &str =
    "kind IN ('exchange_opened', 'compaction_started', 'compaction_finished', 'task_timeline')
     AND (kind = 'exchange_opened' OR exchange_id IS NULL)";
const STANDALONE_NOTICE_PREDICATE: &str =
    "(kind != 'task_timeline' OR (
        json_extract(details, '$.kind') = 'task_finished'
        AND json_extract(details, '$.outcome.state') = 'cancelled'
     ))";
const EVENT_COLUMNS: &str = "event_id, kind, turn_id, item_id, occurred_at_ms, details, stream_id";
pub(super) const DISPLAY_POSITION: &str = "coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
    THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id)";
pub(super) const DISPLAY_RELATIVE_POSITION: &str = "CASE WHEN kind = 'steering_confirmed'
    AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END";

/// Stored event kinds that participate in transcript reads.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum EventKind {
    MessageOpened,
    CommentaryOpened,
    ToolOpened,
    InstructionRead,
    SkillRead,
    SteeringConfirmed,
    SteeringUnconfirmed,
    SteeringAdopted,
    SteeringRestartConsumed,
    QuestionOpened,
    QuestionPositioned,
    Delegation,
    CheckStarted,
    CheckFinished,
    PlanLifecycle,
    PlanAmendment,
    CompactionStarted,
    CompactionFinished,
    ExchangeOpened,
    TaskTimeline,
    ImplementationReport,
    TaskTerminalDisposition,
    CompactionUpdated,
    TurnRequested,
    QuestionRevised,
    QuestionAnswered,
    QuestionWithdrawn,
    ToolMetadataChanged,
    ToolStateChanged,
    ToolFinished,
    ToolOutput,
    MessageText,
    MessageClassified,
}

/// An exchange opening that can serve as a display-page address.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Opening {
    /// Event ID of the exchange opening and its position in the transcript.
    pub(super) event_id: i64,
    /// Session that owns the exchange.
    pub(super) session_id: String,
    /// Exchange that the opening introduced.
    pub(super) exchange_id: String,
}

/// A bounded newest-first page with an exclusive cursor for older rows.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Page<Entry, Position = i64> {
    /// Selected entries in descending source order.
    pub(super) entries: Vec<Entry>,
    /// Exclusive source position for the next older page when another row exists.
    pub(super) next_before_event_id: Option<Position>,
}

/// Stable source order, separate from the introduction's visibility cutoff.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, serde::Deserialize, serde::Serialize)]
pub(super) struct SourcePosition {
    pub(super) event_id: i64,
    pub(super) relative: i64,
    introduction_id: i64,
}

impl SourcePosition {
    pub(super) fn at(event_id: i64) -> Self {
        Self { event_id, relative: 1, introduction_id: event_id }
    }

    fn through(event_id: i64) -> Self {
        Self { event_id, relative: 2, introduction_id: event_id }
    }
}

/// The display events and grouping context for one visible exchange.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct ExchangePage {
    /// Visible introductions and their resolved item state.
    pub(super) display: Page<DisplayEntry, SourcePosition>,
    /// Latest grouping boundary strictly before the oldest introduction in this page.
    pub(super) preceding_boundary: Option<Event>,
    /// The visible conversation opening immediately before this fragment.
    pub(super) preceding_follow_up: Option<Event>,
    /// The next visible conversation opening when it follows this fragment.
    pub(super) following_follow_up_at_ms: Option<i64>,
    pub(super) cutoff: i64,
    /// Restart policies rendered between the opening and activity, newest first.
    pub(super) restart_access: Vec<RestartAccess>,
    pub(super) has_restart_access: bool,
}

/// An event selected for display, grouping context, or item state.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Event {
    /// Durable event position in the shared history order.
    pub(super) event_id: i64,
    /// Stored event classification.
    pub(super) kind: EventKind,
    /// Local turn associated with the event, when present.
    pub(super) turn_id: Option<String>,
    /// Stable item identity within the owning session, when present.
    pub(super) item_id: Option<String>,
    /// Recorded event time in milliseconds.
    pub(super) occurred_at_ms: i64,
    /// Kind-specific stored payload, when present.
    pub(super) details: Option<String>,
    /// Content stream referenced by the event, when present.
    pub(super) stream_id: Option<String>,
}

/// The fixed display position and independently resolved state of an item.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct DisplayEntry {
    /// Event that fixes where the entry is shown.
    pub(super) introduction: Event,
    /// Latest visible presentation state of the introduction.
    pub(super) revision: Option<Event>,
    /// Latest lifecycle event under the original tool owner.
    pub(super) tool_lifecycle: Option<Event>,
    /// Latest output event under the original tool owner.
    pub(super) tool_output: Option<Event>,
    /// Committed authored extent at the requested history cutoff.
    pub(super) message_body: Option<message::MessageBody>,
}

/// Position from which an older session page resumes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[cfg(test)]
pub(super) enum Cursor {
    /// Seek roots older than this event ID.
    BeforeRoot(i64),
    /// Continue paging the exchange before seeking older roots.
    WithinExchange {
        opening_event_id: i64,
        position: ExchangeCursor,
    },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[cfg(test)]
pub(super) enum ExchangeCursor {
    Activity {
        before: Option<SourcePosition>,
        before_restart: Option<i64>,
    },
    RestartAccess { before_restart: Option<i64> },
}

/// A transcript root and its selected exchange or session activity.
pub(super) struct Root {
    pub(super) owner: String,
    pub(super) event: Event,
    pub(super) exchange_id: Option<String>,
    pub(super) cutoff: i64,
}

/// One newest-first unit of a session page.
#[cfg(test)]
pub(super) enum SessionEntry {
    Exchange {
        root: Root,
        continued: bool,
        page: ExchangePage,
    },
    Notice {
        owner: String,
        entry: Box<DisplayEntry>,
    },
}

/// One bounded session page and its exclusive continuation.
#[cfg(test)]
pub(super) struct SessionPage {
    pub(super) entries: Vec<SessionEntry>,
    pub(super) next: Option<Cursor>,
}

/// Read an initial or older session page in one SQLite snapshot.
///
/// The positive limit counts exchange openings, display introductions, restart access rows, and notices.
/// Continuation context does not consume another slot. The cursor never moves a late tool
/// update or compaction revision into a new display position.
#[cfg(test)]
pub(super) fn session_page(
    connection: &Connection,
    session_id: &str,
    cursor: Option<Cursor>,
    limit: usize,
) -> Result<SessionPage> {
    ensure!(limit > 0, "transcript page limit must be greater than zero");
    if connection.is_autocommit() {
        let transaction = connection.unchecked_transaction()?;
        let page = read_session_page(&transaction, session_id, cursor, limit)?;
        transaction.commit()?;
        return Ok(page);
    }
    read_session_page(connection, session_id, cursor, limit)
}

#[cfg(test)]
fn read_session_page(
    connection: &Connection,
    session_id: &str,
    cursor: Option<Cursor>,
    mut remaining: usize,
) -> Result<SessionPage> {
    let ranges = lineage::visible_ranges(connection, session_id)?;
    let mut entries = Vec::new();
    let mut next = cursor;
    loop {
        let (root, position) = match next {
            Some(Cursor::WithinExchange {
                opening_event_id,
                position,
            }) => {
                let Some(root) = exchange_root(connection, &ranges, opening_event_id)? else {
                    next = Some(Cursor::BeforeRoot(opening_event_id));
                    continue;
                };
                (root, Some(position))
            }
            None | Some(Cursor::BeforeRoot(_)) => {
                let before = match next {
                    Some(Cursor::BeforeRoot(id)) => Some(id),
                    _ => None,
                };
                let Some(root) = newest_root(connection, &ranges, before)? else {
                    return Ok(SessionPage {
                        entries,
                        next: None,
                    });
                };
                (root, None)
            }
        };
        if remaining == 0 {
            return Ok(SessionPage { entries, next });
        }
        let continued = position.is_some();
        if !continued {
            remaining -= 1;
        }
        next = Some(Cursor::BeforeRoot(root.event.event_id));
        if root.exchange_id.is_some() {
            let (page, left, continuation) = exchange_page_with_restarts(connection, &root, position, remaining)?;
            remaining = left;
            if let Some(position) = continuation {
                next = Some(Cursor::WithinExchange {
                    opening_event_id: root.event.event_id,
                    position,
                });
                entries.push(SessionEntry::Exchange {
                    root,
                    continued,
                    page,
                });
                return Ok(SessionPage { entries, next });
            }
            entries.push(SessionEntry::Exchange {
                root,
                continued,
                page,
            });
            if continued {
                let Some(Cursor::BeforeRoot(before)) = next else {
                    unreachable!("a completed exchange advances to the preceding root")
                };
                if newest_root(connection, &ranges, Some(before))?.is_none() {
                    next = None;
                }
                return Ok(SessionPage { entries, next });
            }
        } else {
            let entry = resolve_entry(connection, &root.owner, root.cutoff, root.event)?;
            entries.push(SessionEntry::Notice {
                owner: root.owner,
                entry: Box::new(entry),
            });
        }
    }
}

#[cfg(test)]
fn exchange_page_with_restarts(
    connection: &Connection,
    root: &Root,
    cursor: Option<ExchangeCursor>,
    mut remaining: usize,
) -> Result<(ExchangePage, usize, Option<ExchangeCursor>)> {
    let owner = ExchangeOwner {
        session_id: &root.owner,
        exchange_id: root.exchange_id.as_deref().context("restart access has no owning exchange")?,
    };
    let (before_activity, mut before_restart, access_only) = match cursor {
        None => (None, None, false),
        Some(ExchangeCursor::Activity { before, before_restart }) => (before, before_restart, false),
        Some(ExchangeCursor::RestartAccess { before_restart }) => (None, before_restart, true),
    };
    let first_activity_page = !access_only && before_activity.is_none() && before_restart.is_none();
    let first = if first_activity_page {
        // Reserve a slot for the latest policy in the initial preview, where older pages are unavailable.
        restart_access::page(connection, owner, root.cutoff, None, usize::from(remaining > 0))?
    } else {
        restart_access::RestartAccessPage { entries: Vec::new(), has_older: false }
    };
    before_restart = first.entries.first().map(|marker| marker.start_event_id).or(before_restart);
    remaining -= first.entries.len();
    let mut page = if access_only {
        ExchangePage {
            display: Page { entries: Vec::new(), next_before_event_id: None },
            preceding_boundary: None,
            preceding_follow_up: None,
            following_follow_up_at_ms: None,
            cutoff: root.cutoff,
            restart_access: Vec::new(),
            has_restart_access: false,
        }
    } else {
        exchange_display(connection, root, None, before_activity, remaining, IntroductionProjection::Complete, |_| Ok(true))?
    };
    remaining -= page.display.entries.len();
    page.restart_access = first.entries;
    page.has_restart_access = before_restart.is_some() || first.has_older;
    if let Some(before) = page.display.next_before_event_id {
        let position = ExchangeCursor::Activity {
            before: (before != SourcePosition::at(root.event.event_id)).then_some(before),
            before_restart,
        };
        return Ok((page, remaining, Some(position)));
    }

    if first_activity_page && !first.has_older {
        return Ok((page, remaining, None));
    }
    let older = restart_access::page(connection, owner, root.cutoff, before_restart, remaining)?;
    remaining -= older.entries.len();
    before_restart = older.entries.last().map(|marker| marker.start_event_id).or(before_restart);
    page.has_restart_access |= !older.entries.is_empty() || older.has_older;
    page.restart_access.extend(older.entries);
    let position = older.has_older.then_some(ExchangeCursor::RestartAccess { before_restart });
    Ok((page, remaining, position))
}

#[cfg(test)]
fn newest_root(
    connection: &Connection,
    ranges: &[lineage::VisibleRange],
    before: Option<i64>,
) -> Result<Option<Root>> {
    let task_visibility = task_notice_visibility("?3");
    let mut statement = connection.prepare_cached(&format!(
        "SELECT {EVENT_COLUMNS}, exchange_id FROM session_event AS visible
         WHERE session_id = ?1 AND event_id <= ?2 AND {ROOT_PREDICATE}
           AND {task_visibility}
           AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
               WHERE retracted.exchange_id = visible.exchange_id AND retracted.kind = 'exchange_retracted'
                 AND retracted.event_id <= ?3)
         ORDER BY event_id DESC LIMIT 1"
    ))?;
    let latest = before.map_or(i64::MAX, |id| id.saturating_sub(1));
    let mut newest: Option<Root> = None;
    for range in ranges {
        let found = statement
            .query_row(
                params![range.session_id, range.through_event_id.min(latest), range.through_event_id],
                |row| {
                    Ok(Root {
                        owner: range.session_id.clone(),
                        event: read_event(row)?,
                        exchange_id: row.get(7)?,
                        cutoff: range.through_event_id,
                    })
                },
            )
            .optional()?;
        if let Some(found) = found
            && newest
                .as_ref()
                .is_none_or(|root| root.event.event_id < found.event.event_id)
        {
            newest = Some(found);
        }
    }
    Ok(newest)
}

fn task_notice_visibility(cutoff: &str) -> String {
    format!(
        "(visible.kind != 'task_timeline' OR (
            NOT EXISTS (SELECT 1 FROM session_event AS retired
                WHERE retired.session_id = visible.session_id AND retired.item_id = visible.item_id
                  AND retired.kind = 'task_timeline_retired' AND retired.event_id <= {cutoff})
            AND NOT EXISTS (SELECT 1 FROM session_event AS rollback
                WHERE rollback.exchange_id = visible.exchange_id
                  AND rollback.kind = 'exchange_rolled_back' AND rollback.event_id <= {cutoff})
            AND (substr(visible.item_id, 1, length(visible.session_id || ':terminal:plan_acceptance:'))
                    != visible.session_id || ':terminal:plan_acceptance:'
                OR NOT EXISTS (SELECT 1 FROM session_event AS disposition
                    WHERE disposition.session_id = visible.session_id
                      AND disposition.item_id = substr(visible.item_id, length(visible.session_id || ':terminal:') + 1)
                      AND disposition.kind = 'task_terminal_disposition' AND disposition.event_id <= {cutoff}
                      AND json_extract(disposition.details, '$.state') = 'committed'
                      AND json_type(disposition.details, '$.result.execution_started') = 'false'))
        ))"
    )
}

impl crate::storage::SqliteStore {
    /// Read local conversation prose for an explicitly requested recap or name.
    pub(crate) fn indexed_conversation_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| local_conversation_lines(&self.connection, session_id))
    }
}

fn local_conversation_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let task_visibility = task_notice_visibility("9223372036854775807");
    let mut statement = connection.prepare_cached(&format!(
        "WITH current_opening AS MATERIALIZED (
            SELECT exchange_id, event_id AS opening_event_id FROM session_event AS opening
            WHERE opening.session_id = ?1 AND opening.kind = 'exchange_opened'
              AND NOT EXISTS (SELECT 1 FROM session_event AS retired
                WHERE retired.exchange_id = opening.exchange_id AND retired.kind = 'exchange_retracted')
              AND NOT EXISTS (SELECT 1 FROM session_event AS rolled_back
                WHERE rolled_back.exchange_id = opening.exchange_id AND rolled_back.kind = 'exchange_rolled_back')
        ), conversation AS (
            SELECT visible.*, current_opening.opening_event_id, visible.event_id AS source_event_id, 1 AS source_order
            FROM current_opening JOIN session_event AS visible ON visible.event_id = current_opening.opening_event_id
            UNION ALL
            SELECT visible.*, current_opening.opening_event_id, {DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION}
            FROM current_opening JOIN session_event AS visible ON visible.exchange_id = current_opening.exchange_id
            WHERE visible.session_id = ?1 AND {DISPLAY_PREDICATE}
              AND visible.kind IN ('message_opened', 'commentary_opened', 'steering_confirmed',
                                   'steering_unconfirmed', 'steering_adopted', 'task_timeline')
              AND {task_visibility}
              AND (visible.kind != 'steering_unconfirmed' OR NOT EXISTS (
                  SELECT 1 FROM session_event AS confirmed WHERE confirmed.kind = 'steering_confirmed'
                    AND confirmed.item_id = visible.item_id))
        )
        SELECT {EVENT_COLUMNS} FROM conversation ORDER BY opening_event_id, source_event_id, source_order, event_id"
    ))?;
    let mut lines = Vec::new();
    for event in statement.query_map([session_id], read_event)? {
        let event = event?;
        let (role, text) = match event.kind {
            EventKind::ExchangeOpened | EventKind::SteeringConfirmed | EventKind::SteeringUnconfirmed
            | EventKind::SteeringAdopted => (
                "User",
                match event.stream_id {
                    Some(stream) => conversation_text(connection, &stream, usize::MAX)?,
                    None => String::new(),
                },
            ),
            EventKind::MessageOpened | EventKind::CommentaryOpened => {
                let opening: message::Opening = serde_json::from_str(
                    event.details.as_deref().context("conversation message opening lacks its facts")?,
                )?;
                if opening.kind != crate::turn::MessageKind::Assistant {
                    continue;
                }
                let entry = resolve_entry(connection, session_id, i64::MAX, event)?;
                let body = entry.message_body.context("conversation message body is missing")?;
                ("Assistant", conversation_text(connection, &body.stream_id, body.byte_end)?)
            }
            EventKind::TaskTimeline => {
                let notice: crate::timeline::SessionEventRecord = serde_json::from_str(
                    event.details.as_deref().context("conversation task notice lacks its facts")?,
                )?;
                let crate::timeline::SessionEventKind::TaskStarted { prompt, .. } = notice.detail else {
                    continue;
                };
                ("User", prompt)
            }
            _ => unreachable!("conversation query selected an unrelated event"),
        };
        lines.push(format!("{role}: {text}"));
    }
    Ok(lines)
}

fn conversation_text(connection: &Connection, stream: &str, byte_end: usize) -> Result<String> {
    if byte_end == 0 {
        return Ok(String::new());
    }
    Ok(String::from_utf8(super::content::read_bytes(connection, stream, 0, byte_end)?.content)?)
}

/// Read the session's visible compaction and idle task rows in their original order.
pub(super) fn local_notices(connection: &Connection, session_id: &str) -> Result<Vec<DisplayEntry>> {
    let task_visibility = task_notice_visibility("9223372036854775807");
    let mut statement = connection.prepare_cached(&format!(
        "SELECT {EVENT_COLUMNS} FROM session_event AS visible
         WHERE session_id = ?1 AND {ROOT_PREDICATE} AND exchange_id IS NULL
           AND kind != 'exchange_opened' AND {STANDALONE_NOTICE_PREDICATE} AND {task_visibility}
         ORDER BY event_id"
    ))?;
    let introductions = statement.query_map([session_id], read_event)?;
    introductions.map(|event| resolve_entry(connection, session_id, i64::MAX, event?)).collect()
}

/// Resolve a standalone compaction at the position of its original introduction.
pub(super) fn local_compaction(connection: &Connection, session_id: &str, item_id: &str) -> Result<Option<DisplayEntry>> {
    let event = connection.prepare_cached(&format!(
        "SELECT {EVENT_COLUMNS} FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND exchange_id IS NULL
           AND kind IN ('compaction_started', 'compaction_finished')
           AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
         ORDER BY event_id LIMIT 1"
    ))?.query_row(params![session_id, item_id], read_event).optional()?;
    event.map(|event| resolve_entry(connection, session_id, i64::MAX, event)).transpose()
}

/// Check the local transcript order when an existing exchange is replaced on settlement.
pub(super) fn has_preceding_root(connection: &Connection, session_id: &str, before: i64) -> Result<bool> {
    let task_visibility = task_notice_visibility("9223372036854775807");
    Ok(connection.prepare_cached(&format!(
        "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND parent_id IS NOT NULL)
             OR EXISTS(SELECT 1 FROM session_event AS visible
                 WHERE session_id = ?1 AND event_id < ?2 AND {ROOT_PREDICATE}
                   AND {STANDALONE_NOTICE_PREDICATE} AND {task_visibility}
                   AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                       WHERE retracted.exchange_id = visible.exchange_id AND retracted.kind = 'exchange_retracted')
                   AND NOT EXISTS (SELECT 1 FROM session_event AS rolled_back
                       WHERE rolled_back.exchange_id = visible.exchange_id AND rolled_back.kind = 'exchange_rolled_back'))"
    ))?.query_row(params![session_id, before], |row| row.get(0))?)
}

/// Find the newest unfinished exchange owned by this session for a detached or live preview.
pub(super) fn local_unfinished_opening(connection: &Connection, session_id: &str) -> Result<Option<i64>> {
    Ok(connection.prepare_cached(
        "SELECT opening.event_id FROM exchange AS owner
         JOIN session_event AS opening ON opening.exchange_id = owner.id AND opening.kind = 'exchange_opened'
         WHERE owner.session_id = ?1 AND owner.state IN ('queued', 'running', 'finalizing')
         ORDER BY opening.event_id DESC LIMIT 1",
    )?.query_row([session_id], |row| row.get(0)).optional()?)
}

/// Read visible exchange openings older than an optional exclusive cursor.
///
/// Use a caller-owned read transaction for a stable lineage and event snapshot.
/// The limit must be positive. A cursor at or below the beginning returns an empty page.
pub(super) fn openings(
    connection: &Connection,
    session_id: &str,
    before_event_id: Option<i64>,
    limit: usize,
) -> Result<Page<Opening>> {
    let mut remaining = fetch_limit(limit)?;
    let ranges = lineage::visible_ranges(connection, session_id)?;
    let through = before_event_id.map_or(i64::MAX, |before| before.saturating_sub(1));
    let mut statement = connection.prepare_cached(
        "SELECT event_id, exchange_id FROM session_event AS opened
         WHERE session_id = ?1 AND kind = 'exchange_opened' AND event_id <= ?2
           AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
               WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted'
                 AND retracted.event_id <= ?3)
         ORDER BY event_id DESC LIMIT ?4",
    )?;
    let mut entries = Vec::new();
    for range in ranges {
        let rows = statement.query_map(
            params![
                range.session_id,
                range.through_event_id.min(through),
                range.through_event_id,
                remaining
            ],
            |row| {
                Ok(Opening {
                    event_id: row.get(0)?,
                    session_id: range.session_id.clone(),
                    exchange_id: row.get(1)?,
                })
            },
        )?;
        for row in rows {
            entries.push(row?);
            remaining -= 1;
        }
        // A child can open exchanges only after its inherited range is pinned.
        if remaining == 0 {
            break;
        }
    }
    Ok(page(entries, limit, |opening| opening.event_id))
}

/// Read a page of introductions and the preceding grouping boundary in one visible exchange.
///
/// The opening ID must belong to the requested lineage. The optional cursor is exclusive
/// and the limit must be positive. Use a caller-owned read transaction to keep all lookups
/// in one snapshot. Item payloads and stream references come from events. Content is fetched
/// separately when the reader needs a preview or expansion.
#[cfg(test)]
pub(super) fn exchange_page(
    connection: &Connection,
    session_id: &str,
    opening_event_id: i64,
    before: Option<SourcePosition>,
    limit: usize,
) -> Result<ExchangePage> {
    ensure!(limit > 0, "transcript page limit must be greater than zero");
    let ranges = lineage::visible_ranges(connection, session_id)?;
    let root = exchange_root(connection, &ranges, opening_event_id)?
        .context("exchange opening has been retracted")?;
    exchange_display(connection, &root, None, before, limit, IntroductionProjection::Complete, |_| Ok(true))
}

/// Read the display positions and collapsed text evidence for one local summary.
pub(super) fn local_summary(
    connection: &Connection,
    session_id: &str,
    opening_event_id: i64,
) -> Result<Option<(Root, ExchangePage)>> {
    let Some(root) = local_root(connection, session_id, opening_event_id)? else {
        return Ok(None);
    };
    let page = exchange_display(connection, &root, None, None, usize::MAX, IntroductionProjection::Summary, |event| {
        Ok(matches!(event.kind, EventKind::MessageOpened | EventKind::TaskTimeline
            | EventKind::CompactionStarted | EventKind::CompactionFinished
            | EventKind::SteeringUnconfirmed | EventKind::SteeringAdopted))
    })?;
    Ok(Some((root, page)))
}

/// Read the introductions and requested item state within one local Activity section.
pub(super) fn local_activity(
    connection: &Connection,
    session_id: &str,
    opening_event_id: i64,
    after: SourcePosition,
    before: Option<SourcePosition>,
    resolve: impl FnMut(&Event) -> Result<bool>,
) -> Result<Option<(Root, ExchangePage)>> {
    let Some(root) = local_root(connection, session_id, opening_event_id)? else {
        return Ok(None);
    };
    let page = exchange_display(connection, &root, Some(after), before, usize::MAX, IntroductionProjection::Activity, resolve)?;
    Ok(Some((root, page)))
}

fn local_root(connection: &Connection, session_id: &str, opening_event_id: i64) -> Result<Option<Root>> {
    exchange_root(connection, &[lineage::VisibleRange {
        session_id: session_id.to_owned(),
        through_event_id: i64::MAX,
    }], opening_event_id)
}

fn exchange_root(
    connection: &Connection,
    ranges: &[lineage::VisibleRange],
    opening_event_id: i64,
) -> Result<Option<Root>> {
    let (event, owner, exchange_id) = connection
        .prepare_cached(&format!(
            "SELECT {EVENT_COLUMNS}, session_id, exchange_id FROM session_event
             WHERE event_id = ?1 AND kind = 'exchange_opened'"
        ))?
        .query_row([opening_event_id], |row| {
            Ok((
                read_event(row)?,
                row.get::<_, String>(7)?,
                row.get::<_, String>(8)?,
            ))
        })?;
    let cutoff = ranges
        .iter()
        .find(|range| range.session_id == owner && opening_event_id <= range.through_event_id)
        .context("exchange opening is outside the requested transcript lineage")?
        .through_event_id;
    if lineage::exchange_retracted(connection, &exchange_id, cutoff)? {
        return Ok(None);
    }
    Ok(Some(Root {
        owner,
        event,
        exchange_id: Some(exchange_id),
        cutoff,
    }))
}

#[derive(Clone, Copy)]
enum IntroductionProjection {
    #[cfg(test)]
    Complete,
    Summary,
    Activity,
}

fn exchange_display(
    connection: &Connection,
    root: &Root,
    after: Option<SourcePosition>,
    before: Option<SourcePosition>,
    limit: usize,
    projection: IntroductionProjection,
    mut resolve: impl FnMut(&Event) -> Result<bool>,
) -> Result<ExchangePage> {
    let fetch = i64::try_from(limit.saturating_add(1)).unwrap_or(i64::MAX);
    let opening_event_id = root.event.event_id;
    let cutoff = root.cutoff;
    let owner = &root.owner;
    let exchange = root
        .exchange_id
        .as_deref()
        .context("exchange opening has no exchange ID")?;
    let before = before.unwrap_or_else(|| SourcePosition::through(cutoff));
    let after = after.unwrap_or_else(|| SourcePosition::through(opening_event_id));

    // Seek only introductions in the requested window, plus one row to detect continuation.
    let task_visibility = task_notice_visibility("?6");
    let report_visibility = implementation_report_visibility("?6");
    let question_visibility = question_position_visibility("?6");
    let columns = match projection {
        #[cfg(test)]
        IntroductionProjection::Complete => EVENT_COLUMNS,
        IntroductionProjection::Summary =>
            "event_id, kind, turn_id, item_id, occurred_at_ms,
             CASE WHEN kind IN ('message_opened', 'steering_confirmed', 'task_timeline',
                 'compaction_started', 'compaction_finished', 'implementation_report_recorded',
                 'plan_lifecycle', 'plan_amendment_submitted') THEN details END,
             CASE WHEN kind IN ('message_opened', 'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
                 'compaction_started', 'compaction_finished', 'plan_lifecycle', 'plan_amendment_submitted') THEN stream_id END",
        IntroductionProjection::Activity =>
            "event_id, kind, turn_id, item_id, occurred_at_ms,
             CASE WHEN kind = 'tool_opened' THEN json_object('kind', json_extract(details, '$.kind'))
                  WHEN kind != 'commentary_opened' THEN details END,
             CASE WHEN kind NOT IN ('commentary_opened', 'tool_opened') THEN stream_id END",
    };
    let mut display = connection.prepare_cached(&format!(
        "SELECT {columns}, {DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION} FROM session_event AS visible
         WHERE exchange_id = ?1 AND session_id = ?2 AND {DISPLAY_POSITION} >= ?3 AND {DISPLAY_POSITION} <= ?4
         AND ({DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION}, event_id) > (?3, ?9, ?10)
         AND ({DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION}, event_id) < (?4, ?7, ?8)
         AND {DISPLAY_PREDICATE}
         AND event_id <= ?6
         AND {task_visibility}
         AND {report_visibility}
         AND {question_visibility}
         AND (kind != 'steering_unconfirmed' OR NOT EXISTS (
            SELECT 1 FROM session_event AS observed
            WHERE observed.kind = 'steering_confirmed' AND observed.item_id = visible.item_id
              AND observed.event_id <= ?6
         ))
         ORDER BY {DISPLAY_POSITION} DESC, {DISPLAY_RELATIVE_POSITION} DESC, event_id DESC LIMIT ?5"
    ))?;
    let events = display
        .query_map(
            params![exchange, owner, after.event_id, before.event_id, fetch, cutoff, before.relative, before.introduction_id,
                after.relative, after.introduction_id],
            |row| Ok((read_event(row)?, SourcePosition {
                event_id: row.get(7)?, relative: row.get(8)?, introduction_id: row.get(0)?,
            })),
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    if limit == 0 {
        return Ok(ExchangePage {
            display: Page {
                next_before_event_id: (!events.is_empty()).then_some(SourcePosition::at(opening_event_id)),
                entries: Vec::new(),
            },
            preceding_boundary: None,
            preceding_follow_up: None,
            following_follow_up_at_ms: None,
            cutoff,
            restart_access: Vec::new(),
            has_restart_access: false,
        });
    }
    let introductions = page(events, limit, |(_, position)| *position);
    let (preceding_boundary, preceding_follow_up, following_follow_up_at_ms) =
        if !matches!(projection, IntroductionProjection::Summary)
        && let Some((_, oldest)) = introductions.entries.last()
    {
        let newest = introductions.entries[0].1;
        let preceding = grouping_boundary(connection, opening_event_id, *oldest, cutoff)?;
        let start = follow_up_boundary(connection, root, *oldest, false)?;
        let end = follow_up_boundary(connection, root, newest, true)?
            .as_ref().map(Event::follow_up).transpose()?.flatten().map(|(_, at)| at);
        (preceding, start, end)
    } else {
        (None, None, None)
    };

    // Resolve item state without moving the introduction or reading intervening appends.
    let entries = introductions
        .entries
        .into_iter()
        .map(|(mut event, _)| {
            if resolve(&event)? {
                if matches!(projection, IntroductionProjection::Activity)
                    && matches!(event.kind, EventKind::CommentaryOpened | EventKind::ToolOpened)
                {
                    (event.details, event.stream_id) = connection.prepare_cached(
                        "SELECT details, stream_id FROM session_event WHERE event_id = ?1",
                    )?.query_row([event.event_id], |row| Ok((row.get(0)?, row.get(1)?)))?;
                }
                return resolve_entry(connection, owner, cutoff, event);
            }
            Ok(DisplayEntry {
                introduction: event, revision: None, tool_lifecycle: None, tool_output: None, message_body: None,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(ExchangePage {
        display: Page {
            entries,
            next_before_event_id: introductions.next_before_event_id,
        },
        preceding_boundary,
        preceding_follow_up,
        following_follow_up_at_ms,
        cutoff,
        restart_access: Vec::new(),
        has_restart_access: false,
    })
}

/// Locate the latest visible group boundary before an effective source position.
pub(super) fn grouping_boundary(connection: &Connection, opening_event_id: i64, before: SourcePosition, cutoff: i64) -> Result<Option<Event>> {
    let report_visibility = implementation_report_visibility("?3");
    let question_visibility = question_position_visibility("?3");
    Ok(connection.prepare_cached(&format!(
        "SELECT {EVENT_COLUMNS} FROM session_event AS visible
         WHERE exchange_id = (SELECT exchange_id FROM session_event WHERE event_id = ?1)
         AND {DISPLAY_POSITION} > ?1 AND {DISPLAY_POSITION} <= ?2
         AND ({DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION}, event_id) < (?2, ?4, ?5)
         AND {GROUP_PREDICATE} AND event_id <= ?3
         AND {report_visibility}
         AND {question_visibility}
         ORDER BY {DISPLAY_POSITION} DESC, {DISPLAY_RELATIVE_POSITION} DESC, event_id DESC LIMIT 1"
    ))?.query_row(
        params![opening_event_id, before.event_id, cutoff, before.relative, before.introduction_id], read_event,
    ).optional()?)
}

fn question_position_visibility(cutoff: &str) -> String {
    format!("(visible.kind != 'question_opened' OR NOT EXISTS (
        SELECT 1 FROM session_event AS positioned WHERE positioned.kind = 'question_positioned'
          AND positioned.session_id = visible.session_id AND positioned.item_id = visible.item_id
          AND positioned.event_id <= {cutoff}
    ))")
}

fn implementation_report_visibility(cutoff: &str) -> String {
    format!("(visible.kind != 'implementation_report_recorded' OR NOT EXISTS (
        SELECT 1 FROM session_event AS newer
        WHERE newer.kind = 'implementation_report_recorded'
          AND newer.exchange_id = visible.exchange_id AND newer.session_id = visible.session_id
          AND newer.event_id > visible.event_id AND newer.event_id <= {cutoff}
    ))")
}

fn follow_up_boundary(connection: &Connection, root: &Root, position: SourcePosition, after: bool) -> Result<Option<Event>> {
    let (comparison, bound, order) = if after { (">", ">=", "ASC") } else { ("<", "<=", "DESC") };
    Ok(connection.prepare_cached(&format!(
        "SELECT {EVENT_COLUMNS} FROM session_event
         WHERE exchange_id = ?1 AND session_id = ?2 AND kind = 'steering_confirmed'
         AND json_extract(details, '$.follow_up_at_ms') IS NOT NULL
         AND {DISPLAY_POSITION} {bound} ?3 AND {DISPLAY_POSITION} <= ?4 AND event_id <= ?4
         AND ({DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION}, event_id) {comparison} (?3, ?5, ?6)
         ORDER BY {DISPLAY_POSITION} {order}, {DISPLAY_RELATIVE_POSITION} {order}, event_id {order} LIMIT 1"
    ))?.query_row(params![root.exchange_id, root.owner, position.event_id, root.cutoff, position.relative, position.introduction_id], read_event).optional()?)
}

impl Event {
    pub(super) fn position(&self) -> Result<SourcePosition> {
        if self.kind == EventKind::QuestionPositioned {
            #[derive(serde::Deserialize)]
            struct Placement { source_event_id: i64 }
            let placement: Placement = serde_json::from_str(self.details.as_deref().context("positioned question has no source")?)?;
            return Ok(SourcePosition { event_id: placement.source_event_id, relative: 1, introduction_id: self.event_id });
        }
        let Some(confirmation) = self.confirmation()? else { return Ok(SourcePosition::at(self.event_id)); };
        Ok(SourcePosition {
            event_id: confirmation.source_event_id.unwrap_or(self.event_id),
            relative: i64::from(!confirmation.before_source_event),
            introduction_id: self.event_id,
        })
    }

    pub(super) fn follow_up(&self) -> Result<Option<(&str, i64)>> {
        Ok(self.confirmation()?.and_then(|confirmation| {
            confirmation.follow_up_at_ms.map(|at| (confirmation.prompt_id, at))
        }))
    }

    fn confirmation(&self) -> Result<Option<super::steering::Confirmation<'_>>> {
        if self.kind != EventKind::SteeringConfirmed {
            return Ok(None);
        }
        self.details.as_deref().map(serde_json::from_str).transpose().map_err(Into::into)
    }
}

/// Resolve an expansion target from its introduction ID without paging its exchange.
///
/// A missing introduction or one outside the session's visible history yields no target.
/// Keep the subsequent content read in the same snapshot.
pub(super) fn entry(
    connection: &Connection,
    session_id: &str,
    introduction_event_id: i64,
) -> Result<Option<DisplayEntry>> {
    let event = connection
        .prepare_cached(&format!(
            "SELECT {EVENT_COLUMNS}, session_id, exchange_id FROM session_event
             WHERE event_id = ?1 AND (
                 (exchange_id IS NOT NULL AND {DISPLAY_PREDICATE})
                 OR kind IN ('exchange_opened', 'compaction_started', 'compaction_finished')
             )"
        ))?
        .query_row([introduction_event_id], |row| {
            Ok((read_event(row)?, row.get::<_, String>(7)?, row.get::<_, Option<String>>(8)?))
        })
        .optional()?;
    let Some((event, owner, exchange)) = event else {
        return Ok(None);
    };
    let ranges = lineage::visible_ranges(connection, session_id)?;
    let visible = ranges
        .iter()
        .find(|range| range.session_id == owner && event.event_id <= range.through_event_id);
    let Some(range) = visible else {
        return Ok(None);
    };
    if let Some(exchange) = exchange
        && lineage::exchange_retracted(connection, &exchange, range.through_event_id)?
    {
        return Ok(None);
    }
    if event.kind == EventKind::SteeringUnconfirmed {
        let confirmed: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event
             WHERE kind = 'steering_confirmed' AND item_id = ?1 AND event_id <= ?2)",
            params![event.item_id, range.through_event_id],
            |row| row.get(0),
        )?;
        if confirmed {
            return Ok(None);
        }
    }
    resolve_entry(connection, &owner, range.through_event_id, event).map(Some)
}

fn fetch_limit(limit: usize) -> Result<i64> {
    ensure!(limit > 0, "transcript page limit must be greater than zero");
    Ok(i64::try_from(limit.saturating_add(1)).unwrap_or(i64::MAX))
}

fn page<Entry, Position>(
    mut entries: Vec<Entry>,
    limit: usize,
    event_id: impl FnOnce(&Entry) -> Position,
) -> Page<Entry, Position> {
    let has_older = entries.len() > limit;
    entries.truncate(limit);
    Page {
        next_before_event_id: entries.last().filter(|_| has_older).map(event_id),
        entries,
    }
}

fn resolve_entry(
    connection: &Connection,
    owner: &str,
    cutoff: i64,
    introduction: Event,
) -> Result<DisplayEntry> {
    let mut entry = DisplayEntry {
        introduction,
        revision: None,
        tool_lifecycle: None,
        tool_output: None,
        message_body: None,
    };
    match entry.introduction.kind {
        EventKind::ToolOpened => {
            entry.revision = latest_item(
                connection,
                owner,
                &entry.introduction,
                cutoff,
                TOOL_METADATA_PREDICATE,
            )?;
            entry.tool_lifecycle = latest_item(
                connection,
                owner,
                &entry.introduction,
                i64::MAX,
                TOOL_LIFECYCLE_PREDICATE,
            )?;
            entry.tool_output = latest_item(
                connection,
                owner,
                &entry.introduction,
                i64::MAX,
                TOOL_OUTPUT_PREDICATE,
            )?;
        }
        EventKind::QuestionOpened | EventKind::QuestionPositioned => {
            entry.revision = latest_item(
                connection,
                owner,
                &entry.introduction,
                cutoff,
                QUESTION_PREDICATE,
            )?;
        }
        EventKind::CompactionStarted | EventKind::CompactionFinished => {
            entry.revision = latest_item(
                connection,
                owner,
                &entry.introduction,
                cutoff,
                COMPACTION_PREDICATE,
            )?;
        }
        EventKind::MessageOpened | EventKind::CommentaryOpened => {
            if let Some(details) = &entry.introduction.details {
                let opening: message::Opening = serde_json::from_str(details)?;
                let text = latest_item(
                    connection,
                    owner,
                    &entry.introduction,
                    cutoff,
                    "kind = 'message_text'",
                )?;
                let revision = text.as_ref().unwrap_or(&entry.introduction);
                let extent: message::BodyVersion = match text.as_ref() {
                    Some(text) => serde_json::from_str(
                        text.details
                            .as_deref()
                            .context("message text extent is missing")?,
                    )?,
                    None => opening.body,
                };
                entry.message_body = Some(message::MessageBody {
                    stream_id: revision
                        .stream_id
                        .clone()
                        .context("message body stream is missing")?,
                    byte_end: extent.byte_end,
                });
                entry.revision = latest_item(
                    connection,
                    owner,
                    &entry.introduction,
                    cutoff,
                    "kind = 'message_classified' AND kind IN ('message_finished', 'message_classified')",
                )?;
            }
        }
        EventKind::TaskTimeline => {
            if let Some(id) = entry.introduction.item_id.as_deref().and_then(|item| task_terminal_id(owner, item)) {
                entry.revision = connection.prepare_cached(
                    "SELECT event_id, kind, turn_id, item_id, occurred_at_ms, details, stream_id
                     FROM session_event WHERE session_id = ?1 AND item_id = ?2
                       AND kind = 'task_terminal_disposition' AND event_id <= ?3
                     ORDER BY event_id DESC LIMIT 1",
                )?.query_row(params![owner, id, cutoff], read_event).optional()?;
            }
        }
        EventKind::SteeringUnconfirmed | EventKind::SteeringAdopted => {
            // Restart consumption changes the marker on the existing row. The original stream
            // and display position stay with the acceptance retained by the interrupted turn.
            entry.revision = latest_item(
                connection,
                owner,
                &entry.introduction,
                cutoff,
                "kind = 'steering_restart_consumed'",
            )?;
        }
        EventKind::SteeringConfirmed
        | EventKind::SteeringRestartConsumed
        | EventKind::InstructionRead
        | EventKind::SkillRead
        | EventKind::CheckStarted
        | EventKind::CheckFinished
        | EventKind::Delegation
        | EventKind::PlanLifecycle
        | EventKind::PlanAmendment
        | EventKind::ImplementationReport
        | EventKind::CompactionUpdated
        | EventKind::ExchangeOpened
        | EventKind::TaskTerminalDisposition
        | EventKind::TurnRequested
        | EventKind::QuestionRevised
        | EventKind::QuestionAnswered
        | EventKind::QuestionWithdrawn
        | EventKind::ToolMetadataChanged
        | EventKind::ToolStateChanged
        | EventKind::ToolFinished
        | EventKind::ToolOutput
        | EventKind::MessageClassified
        | EventKind::MessageText => {}
    }
    Ok(entry)
}

fn latest_item(
    connection: &Connection,
    owner: &str,
    introduction: &Event,
    cutoff: i64,
    predicate: &str,
) -> Result<Option<Event>> {
    let item = introduction
        .item_id
        .as_deref()
        .context("transcript introduction has no item ID")?;
    Ok(connection
        .prepare_cached(&format!(
            "SELECT {EVENT_COLUMNS} FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND event_id >= ?3 AND event_id <= ?4
             AND {predicate} ORDER BY event_id DESC LIMIT 1"
        ))?
        .query_row(
            params![owner, item, introduction.event_id, cutoff],
            read_event,
        )
        .optional()?)
}

/// Get the request identity carried by a task terminal notice.
pub(super) fn task_terminal_id<'item>(session: &str, item: &'item str) -> Option<&'item str> {
    item.strip_prefix(session)?.strip_prefix(":terminal:")
}

fn read_event(row: &Row<'_>) -> rusqlite::Result<Event> {
    let kind: String = row.get(1)?;
    let kind = match kind.as_str() {
        "message_opened" => EventKind::MessageOpened,
        "commentary_opened" => EventKind::CommentaryOpened,
        "tool_opened" => EventKind::ToolOpened,
        "instruction_read" => EventKind::InstructionRead,
        "skill_read" => EventKind::SkillRead,
        "steering_confirmed" => EventKind::SteeringConfirmed,
        "steering_unconfirmed" => EventKind::SteeringUnconfirmed,
        "steering_adopted" => EventKind::SteeringAdopted,
        "steering_restart_consumed" => EventKind::SteeringRestartConsumed,
        "question_opened" => EventKind::QuestionOpened,
        "question_positioned" => EventKind::QuestionPositioned,
        "delegation" => EventKind::Delegation,
        "check_started" => EventKind::CheckStarted,
        "check_finished" => EventKind::CheckFinished,
        "plan_lifecycle" => EventKind::PlanLifecycle,
        "plan_amendment_submitted" => EventKind::PlanAmendment,
        "compaction_started" => EventKind::CompactionStarted,
        "compaction_finished" => EventKind::CompactionFinished,
        "compaction_updated" => EventKind::CompactionUpdated,
        "exchange_opened" => EventKind::ExchangeOpened,
        "task_timeline" => EventKind::TaskTimeline,
        "implementation_report_recorded" => EventKind::ImplementationReport,
        "task_terminal_disposition" => EventKind::TaskTerminalDisposition,
        "turn_requested" => EventKind::TurnRequested,
        "question_revised" => EventKind::QuestionRevised,
        "question_answered" => EventKind::QuestionAnswered,
        "question_withdrawn" => EventKind::QuestionWithdrawn,
        "tool_metadata_changed" => EventKind::ToolMetadataChanged,
        "tool_state_changed" => EventKind::ToolStateChanged,
        "tool_finished" => EventKind::ToolFinished,
        "tool_output" => EventKind::ToolOutput,
        "message_text" => EventKind::MessageText,
        "message_classified" => EventKind::MessageClassified,
        _ => {
            return Err(rusqlite::Error::InvalidColumnType(
                1,
                kind,
                rusqlite::types::Type::Text,
            ));
        }
    };
    Ok(Event {
        event_id: row.get(0)?,
        kind,
        turn_id: row.get(2)?,
        item_id: row.get(3)?,
        occurred_at_ms: row.get(4)?,
        details: row.get(5)?,
        stream_id: row.get(6)?,
    })
}

#[cfg(test)]
mod tests;
