//! Calculate saved detail revisions from the records visible in the caller's snapshot.

use std::collections::{HashMap, HashSet};

use crate::activity::{self, Activity};
use crate::check::record as check;
use crate::exchange::ExchangeKey;
use crate::notice::{self, NoticeKind, StatusNotice};
use crate::timeline::{self, body};
use crate::question::display as question;
use crate::Result;
use rusqlite::Connection;
use serde::Serialize;

/// Exact history records used to version an expandable saved section.
pub enum SectionSource<'a> {
    /// Notice metadata inside the given exchange or viewing session.
    Notice { id: i64, exchange: Option<i64> },
    /// Compaction metadata inside the given exchange or viewing session.
    Compaction { id: i64, exchange: Option<i64> },
    /// Retained child summary revision and the members shown in one group.
    Children { revision: &'a Option<String>, members: Vec<&'a str> },
    /// Only the selected skill or instruction rows.
    Activity { exchange: i64, ids: HashSet<i64> },
    /// Tool rows in visible group order.
    Tools { exchange: i64, ids: Vec<i64> },
    /// Runs and their facts for the captured exchange.
    Checks { exchange: i64, identity: &'a str },
    /// Retained Thought activities and notices.
    Thought { exchange: i64, agent_revision: &'a Option<String> },
    /// The already-retained child summary version.
    Agents(&'a Option<String>),
    /// The original opening and its question rows.
    Opening(i64),
    /// Question summaries for the exchange.
    Questions(i64),
    /// One question set and each question's saved details.
    QuestionSet { exchange: i64, id: &'a str },
}

pub(crate) fn read(
    connection: &Connection,
    session_id: &str,
    source: SectionSource<'_>,
) -> Result<Option<String>> {
    let version = match source {
        SectionSource::Notice { id, exchange } => {
            let notice = match exchange {
                Some(exchange) => body::exchange_notice(connection, exchange, id)?,
                None => notice::current_for_session_by_id(connection, session_id, id)?,
            };
            return notice.map(|notice| fingerprint(&notice)).transpose();
        }
        SectionSource::Compaction { id, exchange } => {
            let compaction = match exchange {
                Some(exchange) => body::exchange_compaction(connection, exchange, id)?,
                None => activity::visible_local_compaction_by_id(connection, session_id, id)?,
            };
            return compaction.map(|compaction| fingerprint(&compaction)).transpose();
        }
        SectionSource::Children { revision, members } => fingerprint(&(revision, members))?,
        SectionSource::Activity { exchange, ids } => {
            let rows = activity::exchange(connection, exchange)?
                .into_iter().filter(|row| ids.contains(&row.id)).collect::<Vec<_>>();
            fingerprint(&rows)?
        }
        SectionSource::Tools { exchange, ids } => return tools(connection, session_id, exchange, ids),
        SectionSource::Checks { exchange, identity } => {
            let source_session = timeline::source_session(connection, exchange)?;
            let runs = check::runs_in_order(connection, ExchangeKey {
                session_id: &source_session,
                exchange_id: identity,
            })?;
            fingerprint(&runs)?
        }
        SectionSource::Thought { exchange, agent_revision } => {
            let activity = activity::exchange(connection, exchange)?;
            let mut notices = notice::current_for_exchanges(connection, &[exchange])?;
            notices.retain(|notice| matches!(notice.kind,
                NoticeKind::Status(StatusNotice::ApprovalTimeout | StatusNotice::AgentInteraction)
            ));
            fingerprint(&(activity, notices, agent_revision))?
        }
        SectionSource::Agents(version) => return Ok(version.clone()),
        SectionSource::Opening(exchange) => {
            let source = timeline::opening_version(connection, exchange)?;
            fingerprint(&(source, question::list(connection, &[exchange])?))?
        }
        SectionSource::Questions(exchange) => fingerprint(&question::list(connection, &[exchange])?)?,
        SectionSource::QuestionSet { exchange, id } => question_set(connection, exchange, id)?,
    };
    Ok(Some(version))
}

fn tools(
    connection: &Connection,
    session_id: &str,
    exchange: i64,
    ids: Vec<i64>,
) -> Result<Option<String>> {
    let mut inherited = None;
    let mut tools = Vec::new();
    for id in ids {
        let tool = match activity::visible_local_tool_by_id(connection, session_id, id)? {
            Some(tool) => tool,
            None => {
                if inherited.is_none() {
                    inherited = Some(activity::exchange(connection, exchange)?
                        .into_iter().filter_map(|row| match row.activity {
                            Activity::Tool(tool) => Some((row.id, tool)),
                            _ => None,
                        }).collect::<HashMap<_, _>>());
                }
                let Some(tool) = inherited.as_mut().and_then(|tools| tools.remove(&id)) else {
                    return Ok(None);
                };
                tool
            }
        };
        tools.push((id, tool));
    }
    fingerprint(&tools).map(Some)
}

fn question_set(connection: &Connection, exchange: i64, id: &str) -> Result<String> {
    let questions = question::list(connection, &[exchange])?
        .into_iter()
        .filter(|question| question.question_set_id == id)
        .collect::<Vec<_>>();
    let detail = questions
        .iter()
        .map(|question| question::detail_version(connection, question))
        .collect::<Result<Vec<_>>>()?;
    fingerprint(&(questions, detail))
}

fn fingerprint(value: &impl Serialize) -> Result<String> {
    Ok(forge_plan::digest_serialized(value)?)
}
