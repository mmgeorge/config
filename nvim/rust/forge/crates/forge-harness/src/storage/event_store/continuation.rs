//! Read a continued chat's source lineage into a `<handoff>`.
//!
//! A continued chat is a fork whose provider differs from its parent's, saved as a `Ready` fork
//! whose source turn bounds the history it inherits, like every other fork. The handoff stays
//! owed until the chat's own history holds a visible turn that started, which means the new
//! provider accepted a prompt that carried it. A rewind that removes every such turn makes it
//! owed again, matching the provider's rolled-back conversation.
//!
//! Every read here uses entity tables and never `session_event`, so building a handoff keeps the
//! saved-history hydration rule.

use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};

use anyhow::{Context, Result};
use forge_provider_api::forge::{
    HANDOFF_BYTE_BUDGET, Handoff, HandoffCheck, HandoffCheckState, HandoffEntry, HandoffExchange,
    HandoffOpening, HandoffRecipient,
};
use rusqlite::{Connection, OptionalExtension, params};

use super::{
    activity::TextKind,
    artifact::record::ArtifactId,
    check::CheckOwner,
    exchange::host_effect,
    fork_lineage,
    state_code::{OpeningKind, StateCode},
};
use crate::{
    agent::ManagedSpawnHistory,
    checks::{CheckRun, CheckState, completion},
    storage::{SqliteStore, objects::ObjectStore},
};

/// Maximum diagnostics kept for one failed check.
const DIAGNOSTIC_LIMIT: usize = 5;

/// A continued chat's source, read from its session and fork rows.
struct ContinuationSource {
    /// Session the chat continues.
    source_session_id: String,
    /// Display name of the source chat.
    source_name: String,
    /// Provider that ran the source chat.
    from_provider: String,
    /// Model the source chat last used at the fork boundary.
    from_model: String,
}

/// An entry with the time it was recorded, before the exchange sorts them into display order.
struct Timed {
    at_ms: i64,
    entry: HandoffEntry,
}

impl SqliteStore {
    /// Build the handoff a continued chat still owes its new conversation.
    ///
    /// `None` means the session is not a continued chat, or its conversation already received
    /// the handoff.
    pub(crate) fn event_continuation_handoff(&self, session_id: &str) -> Result<Option<Handoff>> {
        self.read_snapshot(|| build_handoff(&self.connection, &self.objects, session_id))
    }

    /// Freeze the visible parent conversation before the child provider starts.
    pub(crate) fn managed_spawn_history(
        &self,
        session_id: &str,
        assigning_exchange: &str,
    ) -> Result<Option<ManagedSpawnHistory>> {
        self.read_snapshot(|| {
            capture_history(&self.connection, &self.objects, session_id, assigning_exchange)
        })
    }

    /// Report whether the interactive chat continues on a different provider.
    pub(crate) fn event_is_continuation(&self, session_id: &str) -> Result<bool> {
        Ok(continuation_source(&self.connection, session_id)?.is_some())
    }
}

/// Append only the immediate parent's closed exchanges to its pinned lineage.
fn capture_history(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    assigning_exchange: &str,
) -> Result<Option<ManagedSpawnHistory>> {
    let mut source = connection.query_row(
        "SELECT name, provider FROM session WHERE id = ?1 AND deleted = 0",
        [session_id],
        |row| Ok(ContinuationSource {
            source_session_id: session_id.to_owned(),
            source_name: row.get(0)?,
            from_provider: row.get(1)?,
            from_model: String::new(),
        }),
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
    Ok(Some(ManagedSpawnHistory {
        through_session_id,
        through_exchange_id,
        handoff: assemble(connection, objects, source, history, HandoffRecipient::Child)?,
    }))
}

/// Build the handoff on one read snapshot.
fn build_handoff(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
) -> Result<Option<Handoff>> {
    let Some(source) = continuation_source(connection, session_id)? else {
        return Ok(None);
    };
    if has_started_turn(connection, session_id)? {
        return Ok(None);
    }
    let history = fork_lineage::inherited_exchanges(connection, session_id)?;
    assemble(connection, objects, source, history, HandoffRecipient::Chat).map(Some)
}

/// Read the selected entity records and fit them using the recipient's framing.
fn assemble(
    connection: &Connection,
    objects: &ObjectStore,
    source: ContinuationSource,
    history: Vec<(String, i64)>,
    recipient: HandoffRecipient,
) -> Result<Handoff> {
    let mut exchanges = history
        .into_iter()
        .map(|(owner, exchange_id)| read_exchange(connection, objects, &owner, exchange_id))
        .collect::<Result<Vec<_>>>()?;
    for (index, exchange) in exchanges.iter_mut().enumerate() {
        exchange.number = u32::try_from(index + 1).context("handoff has too many exchanges")?;
    }
    let checks = latest_checks(connection, objects, &source.source_session_id, &exchanges)?;
    let mut handoff = Handoff {
        source_session_id: source.source_session_id,
        source_name: source.source_name,
        from_provider: source.from_provider,
        from_model: source.from_model,
        exchanges,
        omitted: Vec::new(),
        checks,
    };
    handoff.fit_for(HANDOFF_BYTE_BUDGET, recipient);
    Ok(handoff)
}

/// Read the source of a fork whose provider differs from its parent's.
///
/// Only a continuation has a different provider from its parent: native forks copy the provider
/// and aside or inline children always share it. A continuation has no native history to copy, so
/// its fork row carries no provider session, checkpoint, or error.
fn continuation_source(connection: &Connection, session_id: &str) -> Result<Option<ContinuationSource>> {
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
            Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?))
        })
        .optional()?;
    let Some((source_session_id, source_name, from_provider, source_turn_id, created_at_ms)) = row
    else {
        return Ok(None);
    };
    let from_model = source_model(connection, &source_session_id, source_turn_id, created_at_ms)?;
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
fn has_started_turn(connection: &Connection, session_id: &str) -> Result<bool> {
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
fn read_exchange(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: i64,
) -> Result<HandoffExchange> {
    let (opened_at_ms, opening_text, prompt_id): (i64, Option<String>, Option<i64>) = connection
        .query_row(
            "SELECT opened_at_ms, opening_text, opening_prompt_id FROM exchange WHERE id = ?1",
            [exchange_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
    let mut timed = Vec::new();
    if let Some(text) = opening_text.filter(|text| !text.is_empty()) {
        let attachments = match prompt_id {
            Some(prompt_id) => attachment_names(connection, prompt_id)?,
            None => Vec::new(),
        };
        timed.push(Timed {
            at_ms: opened_at_ms,
            entry: HandoffEntry::Prompt {
                text,
                attachments,
            },
        });
    }

    let steers: Vec<(i64, Option<String>)> = connection
        .prepare_cached(
            "SELECT steer.display_at_ms, prompt.authored_text FROM steer
             JOIN prompt ON prompt.id = steer.prompt_id
             WHERE steer.session_id = ?1 AND steer.exchange_id = ?2
             ORDER BY steer.display_at_ms, steer.id",
        )?
        .query_map(params![session_id, exchange_id], |row| {
            Ok((row.get(0)?, row.get(1)?))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (at_ms, text) in steers {
        if let Some(text) = text {
            timed.push(Timed {
                at_ms,
                entry: HandoffEntry::Steer { text },
            });
        }
    }

    let texts: Vec<(i64, Option<StateCode<TextKind>>, i64, Option<String>)> = connection
        .prepare_cached(
            "SELECT display_at_ms, kind, state, body FROM exchange_text
             WHERE exchange_id = ?1 ORDER BY display_at_ms, id",
        )?
        .query_map([exchange_id], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (at_ms, kind, state, body) in texts {
        // Text state: 0 streaming, 1 completed, 2 interrupted. Unfinished text is never read.
        let (Some(text), true) = (body, state != 0) else {
            continue;
        };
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

    let questions: Vec<(String, i64, String, Option<String>, i64, Option<String>, Option<String>)> =
        connection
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
    let notices: Vec<(i64, i64, Option<String>, Option<String>, Option<ArtifactId>)> = connection
        .prepare_cached(
            "SELECT kind, display_at_ms, path, body_text, artifact_id FROM notice
             WHERE session_id = ?1 AND exchange_id = ?2 AND retired_at_ms IS NULL
             ORDER BY display_at_ms, id",
        )?
        .query_map(params![session_id, exchange_id], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (code, at_ms, path, body, artifact) in notices {
        match code {
            // File notice.
            9 => changed.extend(path),
            // Plan review decisions; submission and stop notices are not decisions.
            11 | 12 | 13 => {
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
                    changed.extend(host_changed_paths(connection, objects, artifact)?);
                }
            }
            _ => {}
        }
    }

    let children: Vec<(i64, i64, Option<String>, Option<String>, String, Option<String>)> =
        connection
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
    let changed_files: Vec<String> = changed
        .into_iter()
        .filter(|path| !crate::plan::is_authoring_path(path))
        .collect();

    timed.sort_by_key(|item| item.at_ms);
    Ok(HandoffExchange {
        number: 0,
        opening: opening(connection, exchange_id)?,
        entries: timed.into_iter().map(|item| item.entry).collect(),
        changed_files,
    })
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
    serde_json::from_str::<serde_json::Value>(json)
        .ok()?
        .get("kind")?
        .as_str()
        .map(str::to_owned)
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

/// Read the files a host-observed change artifact touched, excluding nothing yet.
fn host_changed_paths(
    connection: &Connection,
    objects: &ObjectStore,
    artifact: ArtifactId,
) -> Result<Vec<String>> {
    let changes = host_effect::read_saved(connection, objects, artifact)?;
    Ok(changes
        .files()
        .iter()
        .flat_map(crate::exchange::change_paths)
        .collect())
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

/// Summarize the latest run of each check named in the handoff's exchanges.
///
/// A run is stale when a later exchange in the handoff changed files. Diagnostics come from the
/// run's saved result through `crate::checks::completion::result` and render only for a failed
/// latest run, at most [`DIAGNOSTIC_LIMIT`] of them.
fn latest_checks(
    connection: &Connection,
    objects: &ObjectStore,
    source_session_id: &str,
    exchanges: &[HandoffExchange],
) -> Result<Vec<HandoffCheck>> {
    Ok(summarize_checks(exchanges, |run_id| {
        // A saved run that cannot be read keeps its exchange line but gets no summary, so one
        // damaged result never blocks the handoff.
        match CheckOwner::saved_by_id(connection, objects, run_id, None) {
            Ok(Some(run)) => Some((handoff_state(run.state), diagnostic_lines(&run))),
            Ok(None) => None,
            Err(error) => {
                tracing::warn!(target: "forge::harness", event_name = "handoff.check_unreadable",
                    source_session_id, run_id, error = %format!("{error:#}"),
                    "a handed-off check result could not be read");
                None
            }
        }
    }))
}

/// Keep the latest run of each check name, mark it stale after later file changes, and keep
/// at most [`DIAGNOSTIC_LIMIT`] diagnostics, only for a failed run.
fn summarize_checks(
    exchanges: &[HandoffExchange],
    mut load: impl FnMut(&str) -> Option<(HandoffCheckState, Vec<String>)>,
) -> Vec<HandoffCheck> {
    let mut latest: BTreeMap<&str, (usize, &str)> = BTreeMap::new();
    for (index, exchange) in exchanges.iter().enumerate() {
        for entry in &exchange.entries {
            if let HandoffEntry::CheckResult { name, run_id, .. } = entry {
                latest.insert(name.as_str(), (index, run_id.as_str()));
            }
        }
    }
    let mut checks = Vec::new();
    for (name, (index, run_id)) in latest {
        let Some((state, diagnostics)) = load(run_id) else {
            continue;
        };
        let stale = exchanges[index + 1..]
            .iter()
            .any(|later| !later.changed_files.is_empty());
        let diagnostics = if state == HandoffCheckState::Failed {
            diagnostics.into_iter().take(DIAGNOSTIC_LIMIT).collect()
        } else {
            Vec::new()
        };
        checks.push(HandoffCheck {
            name: name.to_owned(),
            run_id: run_id.to_owned(),
            state,
            stale,
            diagnostics,
        });
    }
    checks
}

fn handoff_state(state: CheckState) -> HandoffCheckState {
    match state {
        CheckState::Passed => HandoffCheckState::Passed,
        CheckState::Failed => HandoffCheckState::Failed,
        CheckState::Interrupted | CheckState::Stopped => HandoffCheckState::Interrupted,
        _ => HandoffCheckState::Blocked,
    }
}

/// Render the first diagnostics of a saved run as `path:line: message` lines.
fn diagnostic_lines(run: &CheckRun) -> Vec<String> {
    let exchange_id = run.owner.exchange_id().unwrap_or_default();
    completion::result(run, exchange_id)
        .checks
        .iter()
        .flat_map(|outcome| outcome.diagnostics.iter())
        .map(|diagnostic| match (&diagnostic.path, diagnostic.line) {
            (Some(path), Some(line)) => format!("{path}:{line}: {}", diagnostic.message),
            (Some(path), None) => format!("{path}: {}", diagnostic.message),
            (None, _) => diagnostic.message.clone(),
        })
        .collect()
}

/// Report whether the source has an exchange that has not closed.
pub(super) fn source_has_open_exchange(transaction: &Connection, source_id: &str) -> Result<bool> {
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
pub(super) fn source_has_active_check(transaction: &Connection, source_id: &str) -> Result<bool> {
    Ok(transaction.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
             WHERE exchange.session_id = ?1 AND run.state IN (0, 1, 11)
         )",
        [source_id],
        |row| row.get(0),
    )?)
}

#[cfg(test)]
mod tests {
    use rusqlite::Connection;

    use super::super::{
        fork,
        session::{self, SessionParent},
    };
    use super::*;
    use crate::storage::test::session as fixture_session;

    /// Build a source with one finished exchange, then a continuation on another provider created
    /// after it. The session and fork rows come from the real admission path; the exchanges and
    /// their turns are inserted directly.
    fn continued() -> Result<(Connection, tempfile::TempDir, ObjectStore)> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        let source = session::SessionRow::from_session(&fixture_session("source", "/workspace"), None);
        session::create(&transaction, &source)?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text)
             VALUES (1, 'source', 3, 10, 12, 0, 'first prompt');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, model_id)
             VALUES (10, 1, 'mock', 2, 10, 12, 'pinned-model');
             INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                        display_at_ms, kind, content_json, pending_check_ids_json,
                                        state, finished_at_ms, stream_id, body, text_end_byte)
             VALUES (1, 10, 'c', 'c', 11, 0, '{}', '[]', 1, 11, 's', 'working on it', 0);",
        )?;
        let mut child = session::SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.provider = "other-provider".to_owned();
        child.created_at_ms = 100;
        child.parent = session::SessionParent::Fork("source".to_owned());
        fork::admit(&transaction, "source", child, fork::Boundary::Continuation)?;
        transaction.commit()?;
        Ok((connection, directory, objects))
    }

    #[test]
    fn managed_history_respects_lineage_closed_rows_and_equal_clocks() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        assert!(capture_history(&connection, &objects, "source", "1")?.is_none());
        let inherited = capture_history(&connection, &objects, "child", "")?.unwrap();
        assert_eq!(inherited.through_session_id, "source");
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, opening_text)
             VALUES (2, 'child', 3, 101, 101, 0, 'second'),
                    (3, 'child', 3, 101, 101, 0, 'third'),
                    (4, 'child', 3, 101, 101, 0, 'removed'),
                    (5, 'child', 3, 101, 101, 0, 'rolled back'),
                    (6, 'child', 1, 101, NULL, 0, 'active');
             UPDATE exchange SET retracted_at_ms = 102 WHERE id = 4;
             UPDATE exchange SET history_disposition = 1 WHERE id = 5;",
        )?;
        let history = capture_history(&connection, &objects, "child", "")?.unwrap();
        assert_eq!(history.through_session_id, "child");
        assert_eq!(history.through_exchange_id, 3);
        assert_eq!(history.handoff.exchanges.len(), 3);
        assert_eq!(history.handoff.exchanges[0], inherited.handoff.exchanges[0]);
        Ok(())
    }

    /// The handoff is owed before any turn starts, stops once a visible turn starts, and is owed
    /// again after that exchange is rolled back.
    #[test]
    fn handoff_is_owed_until_a_visible_turn_starts() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        let owed = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        assert_eq!(owed.source_session_id, "source");
        assert_eq!(owed.exchanges.len(), 1);

        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   history_disposition)
             VALUES (2, 'child', 1, 200, 0, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (1, 2, 'other-provider', 1, 200, 201);",
        )?;
        assert!(build_handoff(&connection, &objects, "child")?.is_none());

        connection.execute("UPDATE exchange SET retracted_at_ms = 202 WHERE id = 2", [])?;
        assert!(build_handoff(&connection, &objects, "child")?.is_some());
        Ok(())
    }

    /// Only exchanges the source opened before the continuation was created are inherited.
    #[test]
    fn handoff_covers_source_history_before_creation_only() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_text)
             VALUES (3, 'source', 3, 500, 0, 'added later');",
        )?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        let prompts: Vec<&str> = handoff
            .exchanges
            .iter()
            .flat_map(|exchange| exchange.entries.iter())
            .filter_map(|entry| match entry {
                HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(prompts, ["first prompt"]);
        Ok(())
    }

    /// A continuation keeps its pinned turn's model and inherits source exchanges rolled back
    /// after the fork, while ignoring exchanges rolled back before the fork or opened after it.
    #[test]
    fn handoff_preserves_post_fork_rollback_and_pinned_model() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text, history_disposition, rolled_back_at_ms)
             VALUES (2, 'source', 3, 5, 6, 0, 'undone before fork', 1, 50),
                    (3, 'source', 3, 200, 210, 0, 'after fork', 0, NULL);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms,
                               model_id)
             VALUES (30, 3, 'mock', 2, 200, 210, 'later-model');
             UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 150 WHERE id = 1;",
        )?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        assert_eq!(handoff.from_model, "pinned-model");
        assert_eq!(handoff.exchanges.len(), 1);
        assert_eq!(
            handoff.exchanges[0].entries,
            [
                HandoffEntry::Prompt {
                    text: "first prompt".to_owned(),
                    attachments: Vec::new(),
                },
                HandoffEntry::Commentary {
                    text: "working on it".to_owned(),
                },
            ]
        );
        Ok(())
    }

    /// Commentary and responses are recorded by saved kind and state, and unfinished text is
    /// skipped.
    #[test]
    fn handoff_classifies_agent_text_by_saved_kind_and_state() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                        display_at_ms, kind, content_json, pending_check_ids_json,
                                        state, finished_at_ms, stream_id, body, text_end_byte)
             VALUES (1, 10, 'r', 'r', 13, 1, '{}', '[]', 2, 13, 's2', 'stopped answer', 0),
                    (1, 10, 'u', 'u', 14, 0, '{}', '[]', 0, NULL, 's3', 'unfinished', 0),
                    (1, 10, 'n', 'n', 15, NULL, '{}', '[]', 1, 15, 's4', 'no role', 0);",
        )?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        let entries = &handoff.exchanges[0].entries;
        assert!(entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Commentary { text } if text == "working on it"
        )));
        assert!(entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Response { text, interrupted: true } if text == "stopped answer"
        )));
        assert!(entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Unclassified { text } if text == "no role"
        )));
        assert!(!entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Commentary { text } | HandoffEntry::Response { text, .. } if text == "unfinished"
        )));
        Ok(())
    }

    /// A provider fork is refused while the source has an open exchange or an active check, and
    /// the refusal creates no session.
    #[test]
    fn continuation_requires_an_idle_source() -> Result<()> {
        use crate::session::SessionStore;

        let directory = tempfile::tempdir()?;
        let mut store = crate::storage::test::event_history(directory.path())?;
        store.save_session(&fixture_session("source", "/workspace"))?;
        let fork = |id: &str| {
            let mut child = fixture_session(id, "/workspace");
            child.provider = "other-provider".to_owned();
            child
        };
        store.connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 10, 0);",
        )?;
        let open = store
            .event_session_fork(
                "source",
                &fork("busy"),
                crate::session::ForkCreation::Continuation,
                None,
                || Ok(()),
            )
            .err()
            .context("a source with an open exchange was forked")?;
        assert!(format!("{open:#}").contains("working"), "{open:#}");

        store.connection.execute_batch(
            "UPDATE exchange SET closed_at_ms = 11 WHERE id = 1;
             INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
             VALUES ('running-check', 1, 'rust-test', 1, 10);",
        )?;
        let checking = store
            .event_session_fork(
                "source",
                &fork("checking"),
                crate::session::ForkCreation::Continuation,
                None,
                || Ok(()),
            )
            .err()
            .context("a source with a running check was forked")?;
        assert!(format!("{checking:#}").contains("checks are running"), "{checking:#}");
        assert!(store.load_session("busy")?.is_none());
        assert!(store.load_session("checking")?.is_none());

        store
            .connection
            .execute("UPDATE \"check\" SET state = 2 WHERE id = 'running-check'", [])?;
        store.event_session_fork(
            "source",
            &fork("idle"),
            crate::session::ForkCreation::Continuation,
            None,
            || Ok(()),
        )?;
        assert!(store.load_session("idle")?.is_some());
        Ok(())
    }

    /// Record prompts, steers, commentary, answered questions, child results, check lines, and
    /// changed paths, without tool input, and without reading `session_event`.
    #[test]
    fn handoff_records_conversation_without_tools_or_event_reads() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let (connection, _directory, objects) = continued()?;
        // One transaction, because a question and its selected option reference each other.
        connection.execute_batch(
            "BEGIN;
             INSERT INTO prompt (id, recall_eligible, session_id, authored_text)
             VALUES (5, 1, 'source', 'also check the docs');
             INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, display_at_ms)
             VALUES ('source', 1, 10, 5, 'steer-1', 11);
             INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind,
                                    title, outcome, file_paths_json, input_text)
             VALUES ('source', 1, 10, 'tool', 11, 1, 'edit', 0, '[\"src/lib.rs\"]',
                     'secret tool input');
             INSERT INTO question (id, exchange_id, question_set_id, ordinal, display_at_ms, revision,
                                   header, stream_id, body, text_end_byte, requirement,
                                   allow_freeform, state, selected_option_id)
             VALUES ('q1', 1, 'set', 0, 11, 1, 'Scope', 'qs', 'Which scope?', 0, 1, 0, 1, 'o1');
             INSERT INTO question_option (id, question_id, ordinal, label, description, recommended)
             VALUES ('o1', 'q1', 0, 'Narrow', '', 1);
             INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
             VALUES ('run-1', 1, 'rust-test', 3, 11);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('kid', '/workspace', 'explorer', 4, 'source', 'mock', '{}', 0, 11, 11);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text, assigning_exchange_id, assigning_session_id)
             VALUES (7, 'kid', 3, 11, 12, 1, 'look around', 1, 'source');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (70, 7, 'mock', 1, 11);
             INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                        display_at_ms, kind, content_json, pending_check_ids_json,
                                        state, finished_at_ms, stream_id, body, text_end_byte)
             VALUES (7, 70, 'a', 'a', 12, 1, '{}', '[]', 1, 12, 'resp', 'found it', 0);
             INSERT INTO exchange_summary (exchange_id, thinking_has_detail, response_stream_id,
                 response_text_end_byte, response_at_ms, tool_count, tool_success_count,
                 tool_failure_count, tool_denial_count, check_has_detail, check_run_count,
                 check_definition_count, check_definition_passed_count, check_case_count,
                 check_case_passed_count, timeline_has_notices)
             VALUES (7, 0, 'resp', 0, 12, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
             COMMIT;",
        )?;
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "session_event",
                ..
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        let managed = capture_history(&connection, &objects, "child", "")?.unwrap();
        assert_eq!(managed.handoff.exchanges, handoff.exchanges);
        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let exchange = &handoff.exchanges[0];
        let has = |wanted: &dyn Fn(&HandoffEntry) -> bool| exchange.entries.iter().any(wanted);
        assert!(has(&|entry| matches!(entry, HandoffEntry::Prompt { text, .. } if text == "first prompt")));
        assert!(has(&|entry| matches!(entry, HandoffEntry::Steer { text } if text == "also check the docs")));
        assert!(has(&|entry| matches!(entry, HandoffEntry::Commentary { text } if text == "working on it")));
        assert!(has(&|entry| matches!(
            entry,
            HandoffEntry::Question { header, answer: Some(answer), .. }
                if header == "Scope" && answer == "Narrow"
        )));
        assert!(has(&|entry| matches!(
            entry,
            HandoffEntry::AgentSpawned { name, task, .. } if name == "explorer" && task == "look around"
        )));
        assert!(has(&|entry| matches!(entry, HandoffEntry::AgentResult { text, .. } if text == "found it")));
        assert!(has(&|entry| matches!(
            entry,
            HandoffEntry::CheckResult { name, outcome, run_id }
                if name == "rust-test" && outcome == "failed" && run_id == "run-1"
        )));
        assert_eq!(exchange.changed_files, ["src/lib.rs"]);
        let serialized = serde_json::to_string(&handoff)?;
        assert!(!serialized.contains("secret tool input"), "{serialized}");
        Ok(())
    }

    /// Follow a native fork's selected turn and an earlier continuation, oldest first.
    #[test]
    fn handoff_follows_fork_and_continuation_lineage() -> Result<()> {
        let (mut connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text)
             VALUES (2, 'child', 3, 150, 151, 0, 'child own'),
                    (4, 'child', 3, 220, 221, 0, 'child after the native fork');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (20, 2, 'other-provider', 1, 150, 150),
                    (40, 4, 'other-provider', 1, 220, 220);",
        )?;
        let transaction = connection.transaction()?;
        let mut native =
            session::SessionRow::from_session(&fixture_session("native", "/workspace"), None);
        native.provider = "other-provider".to_owned();
        native.created_at_ms = 200;
        native.parent = SessionParent::Fork("child".to_owned());
        native.fork = Some(session::ForkLineage {
            parent_id: "child".to_owned(),
            source_turn_id: Some(20),
            copied_native_history: false,
            state: Some(session::ForkState::Preparing {
                point: crate::session::ProviderForkPoint {
                    provider_session_id: Some("native-child".to_owned()),
                    checkpoint_id: Some("checkpoint".to_owned()),
                },
            }),
        });
        session::create(&transaction, &native)?;
        // The native copy finished, so the fork keeps only its selected turn.
        transaction.execute_batch(
            "UPDATE fork SET state = 5, provider_session_id = NULL, provider_checkpoint_id = NULL
             WHERE session_id = 'native';
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text)
             VALUES (3, 'native', 3, 210, 211, 0, 'native own');",
        )?;
        let mut last = session::SessionRow::from_session(&fixture_session("last", "/workspace"), None);
        last.created_at_ms = 300;
        last.parent = SessionParent::Fork("native".to_owned());
        fork::admit(&transaction, "native", last, fork::Boundary::Continuation)?;
        transaction.commit()?;

        let handoff = build_handoff(&connection, &objects, "last")?.context("handoff is owed")?;
        let prompts: Vec<&str> = handoff
            .exchanges
            .iter()
            .flat_map(|exchange| exchange.entries.iter())
            .filter_map(|entry| match entry {
                HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(prompts, ["first prompt", "child own", "native own"]);
        let numbers: Vec<u32> = handoff.exchanges.iter().map(|exchange| exchange.number).collect();
        assert_eq!(numbers, [1, 2, 3]);
        Ok(())
    }

    /// Keep only the newest run per check, mark it stale after later file changes, and keep
    /// diagnostics only for a failure, at most five.
    #[test]
    fn handoff_summarizes_latest_checks() -> Result<()> {
        let exchange = |number: u32, run_id: &str, changed: &[&str]| HandoffExchange {
            number,
            opening: HandoffOpening::User,
            entries: vec![HandoffEntry::CheckResult {
                name: "rust-test".into(),
                outcome: "failed".into(),
                run_id: run_id.into(),
            }],
            changed_files: changed.iter().map(|path| (*path).to_owned()).collect(),
        };
        let mut lint = exchange(3, "lint-run", &[]);
        lint.entries = vec![HandoffEntry::CheckResult {
            name: "lint".into(),
            outcome: "passed".into(),
            run_id: "lint-run".into(),
        }];
        let exchanges = [
            exchange(1, "old-run", &[]),
            exchange(2, "new-run", &[]),
            lint,
            HandoffExchange {
                number: 4,
                opening: HandoffOpening::User,
                entries: Vec::new(),
                changed_files: vec!["src/lib.rs".into()],
            },
        ];
        let diagnostics: Vec<String> = (0..7).map(|index| format!("src/lib.rs:{index}: e")).collect();
        let checks = summarize_checks(&exchanges, |run_id| match run_id {
            "new-run" => Some((HandoffCheckState::Failed, diagnostics.clone())),
            "lint-run" => Some((HandoffCheckState::Passed, diagnostics.clone())),
            _ => panic!("loaded a superseded run: {run_id}"),
        });
        assert_eq!(checks.len(), 2);
        let test = checks
            .iter()
            .find(|check| check.name == "rust-test")
            .context("rust-test summary missing")?;
        assert_eq!(test.run_id, "new-run");
        assert!(test.stale);
        assert_eq!(test.diagnostics.len(), DIAGNOSTIC_LIMIT);
        let lint = checks
            .iter()
            .find(|check| check.name == "lint")
            .context("lint summary missing")?;
        assert!(lint.stale);
        assert!(lint.diagnostics.is_empty());
        Ok(())
    }
}
