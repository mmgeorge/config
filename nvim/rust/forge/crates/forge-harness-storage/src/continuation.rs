//! Read continuation and child history from visible entity rows in a single snapshot.
use crate::Result;
use crate::{
    activity::TextKind,
    artifact::record::ArtifactId,
    fork_lineage,
    state_code::{OpeningKind, StateCode},
};
use forge_provider_api::forge::{HandoffEntry, HandoffExchange, HandoffOpening};
use rusqlite::{Connection, OptionalExtension, params};
use std::{collections::BTreeSet, path::Path};

const NAME_MESSAGE_CHARACTERS: usize = 1024;

/// A continued chat's source, read from its session and fork rows.
pub struct ContinuationSource {
    /// Session the chat continues.
    pub source_session_id: String,
    /// Display name of the source chat.
    pub source_name: String,
    /// Provider that ran the source chat.
    pub from_provider: String,
    /// Model the source chat last used at the fork boundary.
    pub from_model: String,
}

/// Select the exchange details the receiving model sees.
#[derive(Clone, Copy)]
enum MessageScope<'a> {
    Handoff(&'a str),
    Naming,
}

/// An entry with the time it was recorded, before the exchange sorts them into display order.
struct Timed {
    at_ms: i64,
    entry: HandoffEntry,
}

type TextRow = (i64, Option<StateCode<TextKind>>, i64, Option<String>);
type QuestionRow = (
    String,
    i64,
    String,
    Option<String>,
    i64,
    Option<String>,
    Option<String>,
);
type NoticeRow = (i64, i64, Option<String>, Option<String>, Option<ArtifactId>);
type ChildRow = (
    i64,
    i64,
    Option<String>,
    Option<String>,
    String,
    Option<String>,
);

/// Pin the original source and the complete list of exchanges visible to a child.
pub struct ChildHistory {
    pub source: ContinuationSource,
    pub history: Vec<(String, i64)>,
    pub through_session_id: String,
    pub through_exchange_id: i64,
}

pub fn child_history(
    connection: &Connection,
    session_id: &str,
    assigning_exchange: &str,
) -> Result<Option<ChildHistory>> {
    let mut source = connection.query_row(
        "SELECT name, provider FROM session WHERE id = ?1 AND deleted = 0",
        [session_id],
        |row| {
            Ok(ContinuationSource {
                source_session_id: session_id.to_owned(),
                source_name: row.get(0)?,
                from_provider: row.get(1)?,
                from_model: String::new(),
            })
        },
    )?;
    let mut history = fork_lineage::inherited_exchanges(connection, session_id)?;
    let mut local = connection.prepare_cached(
        "SELECT id FROM exchange WHERE session_id = ?1 AND id <> ?2
         AND assigning_exchange_id IS NULL AND closed_at_ms IS NOT NULL
         AND history_disposition = 0 AND retracted_at_ms IS NULL ORDER BY opened_at_ms, id",
    )?;
    for id in local.query_map(params![session_id, assigning_exchange], |row| row.get(0))? {
        history.push((session_id.to_owned(), id?));
    }
    let Some((through_session_id, through_exchange_id)) = history.last().cloned() else {
        return Ok(None);
    };
    let mut model = connection.prepare_cached(
        "SELECT model_id FROM turn WHERE exchange_id = ?1 AND provider = ?2
         AND model_id IS NOT NULL ORDER BY requested_at_ms DESC, id DESC LIMIT 1",
    )?;
    for (_, exchange_id) in history.iter().rev() {
        if let Some(name) = model
            .query_row(params![exchange_id, source.from_provider], |row| row.get(0))
            .optional()?
        {
            source.from_model = name;
            break;
        }
    }
    Ok(Some(ChildHistory {
        source,
        history,
        through_session_id,
        through_exchange_id,
    }))
}

/// Read the source of a fork whose provider differs from its parent's.
///
/// Only a continuation has a different provider from its parent: native forks copy the provider
/// and aside or inline children always share it. A continuation has no native history to copy, so
/// its fork row carries no provider session, checkpoint, or error.
pub fn continuation_source(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<ContinuationSource>> {
    let row: Option<(String, String, String, Option<i64>, i64)> = connection
        .prepare_cached(
            "SELECT parent.id, parent.name, parent.provider, fork.source_turn_id,
                    child.created_at_ms
             FROM session AS child
             JOIN fork ON fork.session_id = child.id
             JOIN session AS parent ON parent.id = child.parent_id
             WHERE child.id = ?1 AND child.deleted = 0
               AND child.provider <> parent.provider
               AND fork.provider_session_id IS NULL
               AND fork.provider_checkpoint_id IS NULL AND fork.error IS NULL",
        )?
        .query_row(params![session_id], |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
            ))
        })
        .optional()?;
    let Some((source_session_id, source_name, from_provider, source_turn_id, created_at_ms)) = row
    else {
        return Ok(None);
    };
    let from_model = source_model(
        connection,
        &source_session_id,
        source_turn_id,
        created_at_ms,
    )?;
    Ok(Some(ContinuationSource {
        source_session_id,
        source_name,
        from_provider,
        from_model,
    }))
}

/// Read the latest non-empty model recorded on `source_session_id` at or before the fork boundary.
fn source_model(
    connection: &Connection,
    source_session_id: &str,
    source_turn_id: Option<i64>,
    created_at_ms: i64,
) -> Result<String> {
    let model = match source_turn_id {
        Some(turn_id) => connection
            .prepare_cached(
                "WITH boundary AS (
                     SELECT exchange.opened_at_ms, exchange.id AS exchange_id,
                            turn.requested_at_ms, turn.id AS turn_id
                     FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                     WHERE turn.id = ?2 AND exchange.session_id = ?1
                 )
                 SELECT turn.model_id
                 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 JOIN boundary
                 WHERE exchange.session_id = ?1 AND turn.model_id IS NOT NULL
                   AND (exchange.history_disposition = 0 OR exchange.rolled_back_at_ms > ?3)
                   AND exchange.retracted_at_ms IS NULL
                   AND (
                       (exchange.opened_at_ms, exchange.id) < (boundary.opened_at_ms, boundary.exchange_id)
                       OR (exchange.id = boundary.exchange_id
                           AND (turn.requested_at_ms, turn.id) <= (boundary.requested_at_ms, boundary.turn_id))
                   )
                 ORDER BY exchange.opened_at_ms DESC, exchange.id DESC,
                          turn.requested_at_ms DESC, turn.id DESC LIMIT 1",
            )?
            .query_row(params![source_session_id, turn_id, created_at_ms], |row| {
                row.get(0)
            })
            .optional()?,
        None => connection
            .prepare_cached(
                "SELECT turn.model_id FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 WHERE exchange.session_id = ?1 AND turn.model_id IS NOT NULL
                   AND (exchange.history_disposition = 0 OR exchange.rolled_back_at_ms > ?2)
                   AND exchange.retracted_at_ms IS NULL
                   AND exchange.opened_at_ms < ?2
                 ORDER BY exchange.opened_at_ms DESC, exchange.id DESC,
                          turn.requested_at_ms DESC, turn.id DESC LIMIT 1",
            )?
            .query_row(params![source_session_id, created_at_ms], |row| row.get(0))
            .optional()?,
    };
    Ok(model.unwrap_or_default())
}

/// Report whether the session's visible history holds a turn the provider started.
pub fn has_started_turn(connection: &Connection, session_id: &str) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0
               AND exchange.retracted_at_ms IS NULL AND turn.started_at_ms IS NOT NULL
         )",
        [session_id],
        |row| row.get(0),
    )?)
}

/// Read one exchange's opening and recorded entries in display order.
///
/// Prompts come from `exchange.opening_text` and `prompt`, with attachment file names from
/// `attachment`. Agent text comes from `exchange_text`: a completed Commentary row becomes
/// [`HandoffEntry::Commentary`], a completed Response becomes [`HandoffEntry::Response`] with
/// `interrupted` from its saved state, a row with no saved kind becomes
/// [`HandoffEntry::Unclassified`], and unfinished or interrupted commentary is skipped. Steers
/// come from `steer` joined to `prompt`. Questions come from `question` and `question_option` or
/// `question_message`. Plan review decisions come from `notice` rows. Child spawns and results come
/// from child exchanges whose `assigning_exchange_id` names this exchange. Check results come from
/// `check` rows. Changed files come from succeeded file-change `tool_call` rows, file notices, and
/// host file-change artifacts, excluding planning paths.
pub fn read_exchange(
    connection: &Connection,
    objects: &crate::objects::ObjectStore,
    session_id: &str,
    exchange_id: i64,
) -> Result<HandoffExchange> {
    let (opened_at_ms, mut timed) =
        read_messages(connection, exchange_id, MessageScope::Handoff(session_id))?;

    let questions: Vec<QuestionRow> = connection
        .prepare_cached(
            "SELECT id, display_at_ms, header, body, state, selected_option_id,
                        answer_message_id
                 FROM question WHERE exchange_id = ?1 AND state IN (1, 5)
                 ORDER BY display_at_ms, ordinal",
        )?
        .query_map([exchange_id], |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
                row.get(5)?,
                row.get(6)?,
            ))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (question_id, at_ms, header, body, state, option, message) in questions {
        let answer = if state == 1 {
            question_answer(connection, &question_id, option, message)?
        } else {
            None
        };
        timed.push(Timed {
            at_ms,
            entry: HandoffEntry::Question {
                header,
                body: body.unwrap_or_default(),
                answer,
            },
        });
    }

    let mut changed = BTreeSet::new();
    let notices: Vec<NoticeRow> = connection
        .prepare_cached(
            "SELECT kind, display_at_ms, path, body_text, artifact_id FROM notice
             WHERE session_id = ?1 AND exchange_id = ?2 AND retired_at_ms IS NULL
             ORDER BY display_at_ms, id",
        )?
        .query_map(params![session_id, exchange_id], |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
            ))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (code, at_ms, path, body, artifact) in notices {
        match code {
            // File notice.
            9 => changed.extend(path),
            // Plan review decisions; submission and stop notices are not decisions.
            11..=13 => {
                let decision = match code {
                    11 => "changes_requested",
                    12 => "accepted",
                    _ => "rejected",
                };
                timed.push(Timed {
                    at_ms,
                    entry: HandoffEntry::PlanReview {
                        decision: decision.to_owned(),
                        comments: body.unwrap_or_default(),
                    },
                });
            }
            // Host file change artifact.
            16 => {
                if let Some(artifact) = artifact {
                    let changes =
                        crate::exchange::host_effect::read_saved(connection, objects, artifact)?;
                    changed.extend(forge_exchange::change::reported_paths(&changes));
                }
            }
            _ => {}
        }
    }

    let children: Vec<ChildRow> = connection
        .prepare_cached(
            "SELECT child.id, child.opened_at_ms, child.opening_text,
                        child.opening_task_title, session.name, subagent.profile
                 FROM exchange AS child
                 JOIN session ON session.id = child.session_id
                 LEFT JOIN subagent ON subagent.session_id = child.session_id
                 WHERE child.assigning_exchange_id = ?1 AND child.assigning_session_id = ?2
                 ORDER BY child.opened_at_ms, child.id",
        )?
        .query_map(params![exchange_id, session_id], |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
                row.get(5)?,
            ))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (child_exchange, at_ms, task, title, name, profile) in children {
        timed.push(Timed {
            at_ms,
            entry: HandoffEntry::AgentSpawned {
                name: name.clone(),
                profile: profile.unwrap_or_default(),
                task: task.or(title).unwrap_or_default(),
            },
        });
        let result: Option<String> = connection
            .query_row(
                "SELECT text.body FROM exchange_summary AS summary
                 JOIN exchange_text AS text
                   ON text.exchange_id = summary.exchange_id
                  AND text.stream_id = summary.response_stream_id
                 WHERE summary.exchange_id = ?1 AND text.state = 1",
                [child_exchange],
                |row| row.get(0),
            )
            .optional()?;
        if let Some(text) = result {
            timed.push(Timed {
                at_ms,
                entry: HandoffEntry::AgentResult { name, text },
            });
        }
    }

    let checks: Vec<(String, String, i64)> = connection
        .prepare_cached(
            "SELECT name, id, state FROM \"check\" WHERE exchange_id = ?1
             ORDER BY admitted_at_ms, id",
        )?
        .query_map([exchange_id], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get(2)?))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (name, run_id, state) in checks {
        timed.push(Timed {
            at_ms: opened_at_ms,
            entry: HandoffEntry::CheckResult {
                name,
                outcome: check_outcome(state).to_owned(),
                run_id,
            },
        });
    }

    let tool_paths: Vec<String> = connection
        .prepare_cached(
            "SELECT file_paths_json FROM tool_call
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 1 AND outcome = 0
               AND file_paths_json IS NOT NULL",
        )?
        .query_map(params![session_id, exchange_id], |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?;
    for json in tool_paths {
        changed.extend(serde_json::from_str::<Vec<String>>(&json)?);
    }
    let changed_files = forge_exchange::change::workspace_paths(changed).collect();

    timed.sort_by_key(|item| item.at_ms);
    Ok(HandoffExchange {
        number: 0,
        opening: opening(connection, exchange_id)?,
        entries: timed.into_iter().map(|item| item.entry).collect(),
        changed_files,
    })
}

/// Read opening and reply excerpts without loading steering messages or attachments.
pub(crate) fn conversation_lines(
    connection: &Connection,
    exchange_id: i64,
    append: &mut impl FnMut(crate::transcript::Role, &str),
) -> Result<()> {
    use crate::transcript::Role;

    let opening = opening(connection, exchange_id)?;
    let (_, mut timed) = read_messages(connection, exchange_id, MessageScope::Naming)?;
    if let HandoffOpening::TaskStarted { title } = &opening {
        let excerpt: String = title.chars().take(NAME_MESSAGE_CHARACTERS).collect();
        append(Role::User, &excerpt);
    }
    timed.sort_by_key(|item| item.at_ms);
    for item in timed {
        match item.entry {
            HandoffEntry::Prompt { text, .. } if opening == HandoffOpening::User => {
                append(Role::User, &text);
            }
            HandoffEntry::Response { text, .. } | HandoffEntry::Unclassified { text } => {
                append(Role::Assistant, &text);
            }
            HandoffEntry::Prompt { .. }
            | HandoffEntry::Steer { .. }
            | HandoffEntry::Commentary { .. }
            | HandoffEntry::Question { .. }
            | HandoffEntry::PlanReview { .. }
            | HandoffEntry::AgentSpawned { .. }
            | HandoffEntry::AgentResult { .. }
            | HandoffEntry::CheckResult { .. } => {}
        }
    }
    Ok(())
}

/// Read prompts, steers and provider text with their display times for chronological merging.
fn read_messages(
    connection: &Connection,
    exchange_id: i64,
    scope: MessageScope<'_>,
) -> Result<(i64, Vec<Timed>)> {
    let limit = match scope {
        MessageScope::Handoff(_) => None,
        MessageScope::Naming => Some(NAME_MESSAGE_CHARACTERS),
    };
    let (opened_at_ms, opening_text, prompt_id): (i64, Option<String>, Option<i64>) = connection
        .query_row(
            "SELECT opened_at_ms,
                    CASE WHEN ?2 IS NULL THEN opening_text ELSE substr(opening_text, 1, ?2) END,
                    opening_prompt_id FROM exchange WHERE id = ?1",
            params![exchange_id, limit],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
    let mut timed = Vec::new();
    if let Some(text) = opening_text.filter(|text| !text.is_empty()) {
        let attachments = match (scope, prompt_id) {
            (MessageScope::Handoff(_), Some(id)) => attachment_names(connection, id)?,
            (MessageScope::Naming, _) | (MessageScope::Handoff(_), None) => Vec::new(),
        };
        timed.push(Timed {
            at_ms: opened_at_ms,
            entry: HandoffEntry::Prompt { text, attachments },
        });
    }

    if let MessageScope::Handoff(session_id) = scope {
        let mut steers = connection.prepare_cached(
            "SELECT steer.display_at_ms, prompt.authored_text FROM steer
             JOIN prompt ON prompt.id = steer.prompt_id
             WHERE steer.session_id = ?1 AND steer.exchange_id = ?2
               AND prompt.authored_text IS NOT NULL
             ORDER BY steer.display_at_ms, steer.id",
        )?;
        let mut rows = steers.query(params![session_id, exchange_id])?;
        while let Some(row) = rows.next()? {
            timed.push(Timed {
                at_ms: row.get(0)?,
                entry: HandoffEntry::Steer { text: row.get(1)? },
            });
        }
    }

    let texts: Vec<TextRow> = connection
        .prepare_cached(
            "SELECT display_at_ms, kind, state,
                    CASE WHEN ?2 IS NULL THEN body ELSE substr(body, 1, ?2) END
             FROM exchange_text
             WHERE exchange_id = ?1 AND state <> 0 AND (?2 IS NULL OR kind IS NOT ?3)
             ORDER BY display_at_ms, id",
        )?
        .query_map(
            params![exchange_id, limit, StateCode(TextKind::Commentary)],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
        )?
        .collect::<rusqlite::Result<_>>()?;
    for (at_ms, kind, state, body) in texts {
        // Text state: 0 streaming, 1 completed, 2 interrupted. Unfinished text is never read.
        let Some(text) = body else { continue };
        let entry = match (kind.map(|kind| kind.0), state) {
            (Some(TextKind::Commentary), 1) => HandoffEntry::Commentary { text },
            (Some(TextKind::EarlierAnswer), _) => HandoffEntry::Response {
                text,
                interrupted: state == 2,
            },
            (None, 1) => HandoffEntry::Unclassified { text },
            _ => continue,
        };
        timed.push(Timed { at_ms, entry });
    }
    Ok((opened_at_ms, timed))
}

/// Map an exchange's saved opening kind, task title, and generated input to its handoff opening.
///
/// A generated opening names its source in the input's `kind` field.
fn opening(connection: &Connection, exchange_id: i64) -> Result<HandoffOpening> {
    let (kind, title, generated): (StateCode<OpeningKind>, Option<String>, Option<String>) =
        connection.query_row(
            "SELECT opening_kind, opening_task_title, opening_generated_input_json
             FROM exchange WHERE id = ?1",
            [exchange_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
    Ok(match kind.0 {
        OpeningKind::TaskStarted => HandoffOpening::TaskStarted {
            title: title.unwrap_or_default(),
        },
        OpeningKind::TaskContinuation => HandoffOpening::TaskContinuation {
            reason: title.unwrap_or_default(),
        },
        OpeningKind::User | OpeningKind::Delegated => {
            match generated.as_deref().and_then(generated_kind).as_deref() {
                Some("check_result") => HandoffOpening::CheckResult,
                Some("question_response") => HandoffOpening::QuestionResponse,
                Some("status_change") => HandoffOpening::StatusChange,
                _ => HandoffOpening::User,
            }
        }
    })
}

fn generated_kind(json: &str) -> Option<String> {
    #[derive(serde::Deserialize)]
    struct Generated {
        kind: String,
    }
    serde_json::from_str::<Generated>(json)
        .ok()
        .map(|generated| generated.kind)
}

/// Name the files an exchange's prompt attached, without their contents.
fn attachment_names(connection: &Connection, prompt_id: i64) -> Result<Vec<String>> {
    let paths: Vec<String> = connection
        .prepare_cached("SELECT path FROM attachment WHERE prompt_id = ?1 ORDER BY ordinal")?
        .query_map([prompt_id], |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?;
    Ok(paths
        .iter()
        .map(|path| {
            Path::new(path)
                .file_name()
                .and_then(|name| name.to_str())
                .unwrap_or(path.as_str())
                .to_owned()
        })
        .collect())
}

/// Read the user's answer to a question: the selected option label or the written reply.
fn question_answer(
    connection: &Connection,
    question_id: &str,
    option: Option<String>,
    message: Option<String>,
) -> Result<Option<String>> {
    if let Some(option) = option {
        return Ok(connection
            .query_row(
                "SELECT label FROM question_option WHERE question_id = ?1 AND id = ?2",
                params![question_id, option],
                |row| row.get(0),
            )
            .optional()?);
    }
    let Some(message) = message else {
        return Ok(None);
    };
    Ok(connection
        .query_row(
            "SELECT body FROM question_message WHERE question_id = ?1 AND id = ?2",
            params![question_id, message],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten())
}

/// Name a check's saved outcome in one word, from its stored state code.
fn check_outcome(state: i64) -> &'static str {
    match state {
        2 => "passed",
        3 => "failed",
        4 | 7 | 8 => "blocked",
        5 | 10 => "interrupted",
        6 => "skipped",
        9 => "stale",
        _ => "running",
    }
}

/// Report whether the source has an exchange that has not closed.
pub fn source_has_open_exchange(transaction: &Connection, source_id: &str) -> Result<bool> {
    Ok(transaction.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM exchange
             WHERE session_id = ?1 AND closed_at_ms IS NULL AND retracted_at_ms IS NULL
         )",
        [source_id],
        |row| row.get(0),
    )?)
}

/// Report whether any of the source's checks is still pending, running, or collecting.
pub fn source_has_active_check(transaction: &Connection, source_id: &str) -> Result<bool> {
    Ok(transaction.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
             WHERE exchange.session_id = ?1 AND run.state IN (0, 1, 11)
         )",
        [source_id],
        |row| row.get(0),
    )?)
}
