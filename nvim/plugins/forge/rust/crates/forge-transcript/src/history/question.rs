//! Format question rows from saved labels, wording and discussion.

use crate::blocks;
use crate::error::Result;
use crate::question::{heading_label, message_row, option_label};
use forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, FoldId},
    width::WidthProfile,
};
use forge_history::question::display::{Resolution, SavedQuestion, SavedQuestionBranch};

/// Identify a question set introduced in the given exchange.
pub(crate) fn group_fold(exchange_id: &str, set_id: &str) -> FoldId {
    FoldId(format!("{exchange_id}:question-set:{set_id}"))
}

/// Render the set heading and report whether it doubles as a prompt.
pub(crate) fn group_heading<'a>(
    width: &WidthProfile,
    exchange_id: &str,
    set_id: &str,
    questions: impl ExactSizeIterator<Item = &'a SavedQuestion>,
) -> Result<(BufferBlock, bool)> {
    let count = questions.len();
    let (mut answered, mut moved, mut pending, mut withdrawn) = (0, 0, 0, 0);
    for question in questions {
        match &question.resolution {
            Resolution::Answered {
                opening_exchange_id: None,
                ..
            } => answered += 1,
            Resolution::Answered {
                opening_exchange_id: Some(_),
                ..
            } => moved += 1,
            Resolution::Pending => pending += 1,
            Resolution::Withdrawn(_) | Resolution::Retired(_) => withdrawn += 1,
            Resolution::Dismissed(_) | Resolution::Skipped(_) => {}
        }
    }
    let answered_here = pending == 0 && answered > 0 && moved == 0;
    let heading = if withdrawn == count {
        "▸ Questions · Withdrawn".to_owned()
    } else if moved > 0 && answered == 0 && pending == 0 {
        "▸ Questions · Answers in later exchanges".to_owned()
    } else if moved > 0 {
        format!("▸ Questions · {answered} answered here · {moved} answered later")
    } else if answered_here {
        let noun = if answered == 1 {
            "question"
        } else {
            "questions"
        };
        format!("▸ Answered {answered} {noun}")
    } else {
        format!("▸ Questions · {answered}/{count} answered")
    };
    let id = BlockId(group_fold(exchange_id, set_id).0);
    let mut block = row(width, exchange_id, id, &heading, 0)?;
    if answered_here {
        blocks::question_prompt(&mut block);
    }
    Ok((block, answered_here))
}

/// Render one question heading and the rows from its addressed saved branch.
pub(crate) fn branch(
    width: &WidthProfile,
    exchange_id: &str,
    group_id: &BlockId,
    question: &SavedQuestion,
    source: SavedQuestionBranch<'_>,
) -> Result<Vec<(BufferBlock, bool)>> {
    let id = format!("{}:question:{}", group_id.0, question.id.as_str());
    let answered = matches!(
        question.resolution,
        Resolution::Answered {
            opening_exchange_id: None,
            ..
        }
    );
    let status = (!answered).then(|| question.status());
    let heading = row(
        width,
        exchange_id,
        BlockId(id.clone()),
        &heading_label(&source.wording, status),
        2,
    )?;
    let mut rows = vec![(heading, false)];
    for (ordinal, option) in source.options.iter().enumerate() {
        rows.push((
            row(
                width,
                exchange_id,
                BlockId(format!("{id}:option:{ordinal}")),
                &option_label(&option.label, &option.description),
                4,
            )?,
            false,
        ));
    }
    for message in source.messages {
        let id = BlockId(format!("{id}:message:{}", message.id));
        let mut block = message_row(width, id, message.kind, &message.body, 4)?;
        block.metadata.transcript_exchange = Some(exchange_id.to_owned());
        rows.push((block, true));
    }
    Ok(rows)
}

fn row(
    width: &WidthProfile,
    exchange_id: &str,
    id: BlockId,
    text: &str,
    indent: usize,
) -> Result<BufferBlock> {
    let mut block = blocks::literal(width, id, text, indent)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    Ok(block)
}
