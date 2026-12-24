//! Load the addressed body visible in a saved transcript.

use crate::activity::{self, Activity};
use crate::content::ContentPage;
use crate::fork_lineage;
use crate::notice::{self, Notice, NoticeKind};
use crate::objects::ObjectStore;
use crate::timeline::exchange::{self, Opening};
use crate::timeline::{self, Body, InheritedRow};
use crate::question::display::{self as question, Resolution, SavedQuestion, SavedQuestionDetails};
use crate::{Context, Result, ensure};
use rusqlite::Connection;

/// Identify a saved body by its owning row.
#[derive(Clone, Copy)]
pub enum BodyKey {
    /// Notice text or its immutable Plan review.
    Notice(i64),
    /// Standalone or exchange-owned compaction.
    Compaction(i64),
    /// Exchange opening visible from this session.
    Opening(i64),
}

/// Original data for a saved document body.
pub enum SavedBody {
    /// Bytes read at the requested offset.
    Bytes(ContentPage<Vec<u8>>),
    /// Markdown captured with a Plan review.
    Markdown(String),
    /// Questions and answers committed to the opening.
    Answers(Vec<AnsweredQuestion>),
}

/// Retain the wording and answer from a matched historical question.
pub struct AnsweredQuestion {
    /// Short question heading.
    pub heading: String,
    /// Saved question wording.
    pub wording: String,
    /// Saved answer.
    pub answer: String,
}

/// Read an addressed body without reading unrelated content during the snapshot.
pub(crate) fn read(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    key: BodyKey,
    offset: usize,
    limit: usize,
) -> Result<Option<SavedBody>> {
    match key {
        BodyKey::Notice(id) => notice_body(connection, objects, session_id, id, offset, limit),
        BodyKey::Compaction(id) => {
            let mut compaction =
                activity::visible_local_compaction_by_id(connection, session_id, id)?;
            if compaction.is_none()
                && let Some(exchange_id) = timeline::inherited_row_exchange(
                    connection,
                    session_id,
                    InheritedRow::Compaction,
                    id,
                )?
            {
                compaction = exchange_compaction(connection, exchange_id, id)?;
            }
            compaction
                .map(|compaction| {
                    compaction_page(connection, compaction, offset, limit).map(SavedBody::Bytes)
                })
                .transpose()
        }
        BodyKey::Opening(id) => opening_body(connection, session_id, id, offset, limit),
    }
}

/// Find a current notice in an exchange whose visibility the caller has validated.
pub fn exchange_notice(
    connection: &Connection,
    exchange_id: i64,
    id: i64,
) -> Result<Option<Notice>> {
    Ok(notice::current_for_exchanges(connection, &[exchange_id])?
        .into_iter()
        .find(|notice| notice.id == id))
}

/// Find a settled compaction in an exchange whose visibility the caller has validated.
pub fn exchange_compaction(
    connection: &Connection,
    exchange_id: i64,
    id: i64,
) -> Result<Option<activity::Compaction>> {
    Ok(activity::exchange(connection, exchange_id)?
        .into_iter()
        .find_map(|row| match row.activity {
            Activity::Compaction(compaction) if row.id == id => Some(compaction),
            _ => None,
        }))
}

/// Read an addressed question set and its saved details scoped to a local exchange.
pub fn question_set(
    connection: &Connection,
    viewing_session: &str,
    exchange_id: i64,
    set_id: &str,
) -> Result<Vec<(SavedQuestion, SavedQuestionDetails)>> {
    let Some(opening_set) = timeline::opening_question(connection, viewing_session, exchange_id)?
    else {
        return Ok(Vec::new());
    };
    let answer_opening = (opening_set.as_deref() == Some(set_id)).then_some(exchange_id);
    question::list(connection, &[exchange_id])?
        .into_iter()
        .filter(|question| reaches_question(question, set_id, answer_opening))
        .map(|question| {
            let details = question::details(connection, &question)?;
            Ok((question, details))
        })
        .collect()
}

fn notice_body(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    id: i64,
    offset: usize,
    limit: usize,
) -> Result<Option<SavedBody>> {
    let mut notice = notice::current_for_session_by_id(connection, session_id, id)?;
    if notice.is_none()
        && let Some(exchange_id) =
            timeline::inherited_row_exchange(connection, session_id, InheritedRow::Notice, id)?
    {
        notice = exchange_notice(connection, exchange_id, id)?;
    }
    let Some(notice) = notice else {
        return Ok(None);
    };
    if let NoticeKind::Plan {
        review: Some(artifact_id),
        ..
    } = notice.kind
    {
        let detail = notice::read_plan_review(connection, objects, artifact_id)?;
        return Ok(Some(SavedBody::Markdown(detail.markdown())));
    }
    notice
        .body
        .map(|body| {
            read_range(
                connection,
                &body.stream_id,
                usize::try_from(body.end_byte)?,
                offset,
                limit,
            )
            .map(SavedBody::Bytes)
        })
        .transpose()
}

fn opening_body(
    connection: &Connection,
    session_id: &str,
    id: i64,
    offset: usize,
    limit: usize,
) -> Result<Option<SavedBody>> {
    let inherited = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    let Some(exchange) = exchange::saved_exchange(connection, session_id, id, &inherited)? else {
        return Ok(None);
    };
    if let Opening::AnsweredQuestions { set_id, .. } = &exchange.opening.opening {
        return opening_answers(connection, id, set_id)
            .map(|answers| Some(SavedBody::Answers(answers)));
    }
    exchange.opening_body()?
        .map(|body| body.read(connection, offset, limit).map(SavedBody::Bytes))
        .transpose()
}

fn opening_answers(
    connection: &Connection,
    id: i64,
    set_id: &str,
) -> Result<Vec<AnsweredQuestion>> {
    let mut answers = Vec::new();
    for question in question::list(connection, &[id])? {
        if !reaches_question(&question, set_id, Some(id)) {
            continue;
        }
        let details = question::details(connection, &question)?;
        let Resolution::Answered {
            answer_message_id,
            opening_exchange_id,
            ..
        } = question.resolution
        else {
            continue;
        };
        if opening_exchange_id == Some(id)
            && let Some(answer) = details
                .messages
                .iter()
                .find(|message| message.id == answer_message_id)
        {
            answers.push(AnsweredQuestion {
                heading: question.header,
                wording: question.wording.read(connection)?,
                answer: answer.text.read(connection)?,
            });
        }
    }
    Ok(answers)
}

fn reaches_question(question: &SavedQuestion, set_id: &str, answer_opening: Option<i64>) -> bool {
    question.question_set_id == set_id
        || matches!(question.resolution, Resolution::Answered { opening_exchange_id: Some(opening_id), .. }
            if answer_opening == Some(opening_id))
}

fn read_range(
    connection: &Connection,
    stream_id: &str,
    byte_end: usize,
    offset: usize,
    limit: usize,
) -> Result<ContentPage<Vec<u8>>> {
    Body {
        stream_id,
        byte_end: Some(byte_end),
    }
    .read(connection, offset, limit)
}

fn compaction_page(
    connection: &Connection,
    compaction: activity::Compaction,
    offset: usize,
    limit: usize,
) -> Result<ContentPage<Vec<u8>>> {
    let detail = compaction.detail.as_ref().map_or(0, |range| range.end_byte);
    let summary = compaction
        .summary
        .as_ref()
        .map_or(0, |range| range.end_byte);
    let separator: &[u8] = if detail > 0 && summary > 0 {
        b"\n\n"
    } else {
        b""
    };
    let summary_start = detail
        .checked_add(separator.len())
        .context("compaction extent overflow")?;
    let total = summary_start
        .checked_add(summary)
        .context("compaction extent overflow")?;
    ensure!(limit > 0, "body page limit must be greater than zero");
    ensure!(offset <= total, "body offset exceeds its visible extent");
    let page_end = offset.saturating_add(limit).min(total);
    let mut content = Vec::new();
    if let Some(range) = compaction.detail
        && offset < page_end.min(detail)
    {
        content.extend(
            read_range(
                connection,
                &range.stream_id,
                detail,
                offset,
                page_end.min(detail) - offset,
            )?
            .content,
        );
    }
    let separator_from = offset.clamp(detail, summary_start) - detail;
    let separator_to = page_end.clamp(detail, summary_start) - detail;
    if separator_from < separator_to {
        content.extend_from_slice(&separator[separator_from..separator_to]);
    }
    if let Some(range) = compaction.summary
        && offset.max(summary_start) < page_end
    {
        let start = offset.max(summary_start);
        content.extend(
            read_range(
                connection,
                &range.stream_id,
                summary,
                start - summary_start,
                page_end - start,
            )?
            .content,
        );
    }
    Ok(ContentPage {
        content,
        total,
        next_offset: (page_end < total).then_some(page_end),
    })
}
