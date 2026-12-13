//! Render a saved question set from its current or fork-pinned display facts.

use super::super::super::question::SavedQuestionPresentation as _;
use crate::error::{Context, Result};
use forge_buffer::{
    identity::{BlockId, FoldId},
    node::NodeKind,
    width::WidthProfile,
};
use rusqlite::Connection;

use crate::{
    buffer::{
        projection::{ProjectedEntry, retained_saved_question_action},
        transcript::TranscriptRenderer,
    },
    question::QuestionMessageKind,
};

use super::super::{
    super::question::display::{Resolution, SavedQuestion, SavedQuestionDetails},
    deferred_block,
};

/// Get the saved fold ID for a question set introduced in an exchange.
pub(super) fn group_fold(exchange_id: &str, set_id: &str) -> FoldId {
    FoldId(format!("{exchange_id}:question-set:{set_id}"))
}

/// Build one ordered set heading and any requested branches from saved display records.
pub(super) fn group(
    connection: &Connection,
    width: &WidthProfile,
    exchange_id: &str,
    questions: &[(&SavedQuestion, Option<&SavedQuestionDetails>)],
) -> Result<ProjectedEntry> {
    let (first, _) = questions.first().context("saved question set is empty")?;
    let set_id = &first.question_set_id;
    let id = BlockId(group_fold(exchange_id, set_id).0);
    let counts = questions.iter().fold(
        (0, 0, 0, 0),
        |(answered, moved, pending, withdrawn), (question, _)| {
            (
                answered
                    + usize::from(matches!(
                        question.resolution,
                        Resolution::Answered {
                            opening_exchange_id: None,
                            ..
                        }
                    )),
                moved
                    + usize::from(matches!(
                        question.resolution,
                        Resolution::Answered {
                            opening_exchange_id: Some(_),
                            ..
                        }
                    )),
                pending + usize::from(matches!(question.resolution, Resolution::Pending)),
                withdrawn
                    + usize::from(matches!(
                        question.resolution,
                        Resolution::Withdrawn(_) | Resolution::Retired(_)
                    )),
            )
        },
    );
    let (answered, moved, pending, withdrawn) = counts;
    let is_answer_here = pending == 0 && answered > 0 && moved == 0;
    let heading = if withdrawn == questions.len() {
        "▸ Questions · Withdrawn".to_owned()
    } else if moved > 0 && answered == 0 && pending == 0 {
        "▸ Questions · Answers in later exchanges".to_owned()
    } else if moved > 0 {
        format!("▸ Questions · {answered} answered here · {moved} answered later")
    } else if is_answer_here {
        let noun = if answered == 1 {
            "question"
        } else {
            "questions"
        };
        format!("▸ Answered {answered} {noun}")
    } else {
        format!("▸ Questions · {answered}/{} answered", questions.len())
    };
    let renderer = TranscriptRenderer::new(width)?;
    let mut heading = renderer.literal(id.clone(), &heading, 0)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    if is_answer_here {
        TranscriptRenderer::question_prompt(&mut heading);
    }
    let mut entry = ProjectedEntry::retained_block(heading, width, is_answer_here)?;
    retained_saved_question_action(&mut entry, first.exchange_id, set_id);

    if questions.iter().all(|(_, details)| details.is_some()) {
        for (question, details) in questions {
            let details = details.context("expanded question set has missing branches")?;
            entry.retain_rows(render_branch(
                connection,
                width,
                exchange_id,
                &id,
                question,
                details,
            )?);
        }
    } else {
        entry.entry.block.push(deferred_block(&id, exchange_id));
    }
    ProjectedEntry::retained_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
    Ok(entry)
}

fn render_branch(
    connection: &Connection,
    width: &WidthProfile,
    exchange_id: &str,
    group_id: &BlockId,
    question: &SavedQuestion,
    details: &SavedQuestionDetails,
) -> Result<Vec<ProjectedEntry>> {
    let id = format!("{}:question:{}", group_id.0, question.id.as_str());
    let wording = question.wording.read(connection)?;
    let status = question.status();
    let renderer = TranscriptRenderer::new(width)?;
    let mut heading = renderer.literal(BlockId(id.clone()), &format!("{wording} · {status}"), 2)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut heading = ProjectedEntry::retained_block(heading, width, false)?;
    retained_saved_question_action(
        &mut heading,
        question.exchange_id,
        &question.question_set_id,
    );
    let mut rows = vec![heading];
    for (ordinal, option) in details.options.iter().enumerate() {
        let marker = if option.recommended { "●" } else { "○" };
        let mut block = renderer.literal(
            BlockId(format!("{id}:option:{ordinal}")),
            &format!("{marker} {}: {}", option.label, option.description),
            4,
        )?;
        block.metadata.transcript_exchange = Some(exchange_id.to_owned());
        rows.push(ProjectedEntry::retained_block(block, width, false)?);
    }
    for message in &details.messages {
        if message.kind == QuestionMessageKind::Answer
            && matches!(&question.resolution,
                Resolution::Answered { opening_exchange_id: Some(_), answer_message_id, .. }
                    if answer_message_id == &message.id)
        {
            continue;
        }
        let label = question.discussion_label(message);
        let body = message.text.read(connection)?;
        let mut block = renderer.literal(
            BlockId(format!("{id}:message:{}", message.id)),
            &format!("● {label}: {body}"),
            4,
        )?;
        block.metadata.transcript_exchange = Some(exchange_id.to_owned());
        TranscriptRenderer::question_prompt(&mut block);
        rows.push(ProjectedEntry::retained_block(block, width, true)?);
    }
    Ok(rows)
}
