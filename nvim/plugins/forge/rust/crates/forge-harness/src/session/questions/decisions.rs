//! Apply question decisions together and group their provider replies.

use std::collections::HashMap;

use forge_history::question::QuestionTransaction;

use crate::error::{Context, Result, ensure};

use super::{
    PendingQuestionReply, QuestionAction, QuestionCommand, QuestionMessage, QuestionMessageKind,
    QuestionRecord, QuestionRequirement, QuestionResolution, QuestionState, SessionQuestions,
    answer_text,
};

/// Keep individual replies separate or group one batch by recipient task.
pub(super) enum ReplyGrouping {
    Individual,
    ByTask,
}

/// Apply decisions in order before grouping their replies.
pub(super) fn apply(
    questions: &SessionQuestions,
    transaction: &QuestionTransaction<'_>,
    state: &mut QuestionState,
    commands: Vec<QuestionCommand>,
    operation_id: &str,
    grouping: ReplyGrouping,
) -> Result<()> {
    let reply_start = state.pending_replies.len();
    apply_decisions(questions, transaction, state, commands)?;
    if matches!(grouping, ReplyGrouping::ByTask) {
        group_replies(questions, state, operation_id, reply_start);
    }
    Ok(())
}

fn apply_decisions(
    questions: &SessionQuestions,
    transaction: &QuestionTransaction<'_>,
    state: &mut QuestionState,
    commands: Vec<QuestionCommand>,
) -> Result<()> {
    let mut required = state
        .snapshot
        .questions
        .iter()
        .filter(|question| {
            question.requirement == QuestionRequirement::Required && question.pending()
        })
        .count();
    for command in commands {
        let position = questions
            .position(command.question_id.as_str())
            .context("question does not belong to this session")?;
        let question = &state.snapshot.questions[position];
        let pending = question.requirement == QuestionRequirement::Required && question.pending();
        let others = required - usize::from(pending);
        apply_decision(
            questions,
            transaction,
            state,
            command,
            position,
            others != 0,
        )?;
        if pending && !state.snapshot.questions[position].pending() {
            required = others;
        }
    }
    Ok(())
}

/// Stage one validated action in the transaction's private state.
fn apply_decision(
    questions: &SessionQuestions,
    transaction: &QuestionTransaction<'_>,
    state: &mut QuestionState,
    mut command: QuestionCommand,
    position: usize,
    other_required_pending: bool,
) -> Result<()> {
    state.changed_questions.insert(position);
    let question = &mut state.snapshot.questions[position];
    let cancelled = questions
        .runtime()
        .cancelled_exchanges
        .contains(&question.exchange_id);
    ensure!(
        question.content.revision == command.revision,
        "question changed; review its current choices before submitting"
    );
    ensure!(
        !matches!(question.resolution, QuestionResolution::Retired { .. }),
        "question is no longer active"
    );
    command.prepare_prompt(&questions.workspace)?;
    let message_id = command.operation_id.clone();
    let reply = match command.action {
        QuestionAction::Answer { answer } => {
            ensure!(
                question.pending(),
                "question already resolved; send a correction instead"
            );
            let text = answer_text(&question.content, &answer)?;
            question.resolution = QuestionResolution::Answered {
                answer,
                message_id: message_id.clone(),
            };
            Some((QuestionMessageKind::Answer, text))
        }
        QuestionAction::Clarify { text } => {
            ensure!(!cancelled, "question execution was cancelled");
            ensure!(question.pending(), "question is no longer pending");
            ensure!(!text.trim().is_empty(), "clarification is empty");
            Some((QuestionMessageKind::Clarification, text))
        }
        QuestionAction::Correct { text } => {
            ensure!(
                matches!(question.resolution, QuestionResolution::Answered { .. }),
                "only an answered question accepts a correction"
            );
            ensure!(!text.trim().is_empty(), "correction is empty");
            Some((QuestionMessageKind::Correction, text))
        }
        QuestionAction::Dismiss => {
            ensure!(question.pending(), "question is no longer pending");
            ensure!(
                question.requirement == QuestionRequirement::Optional,
                "required questions cannot be dismissed"
            );
            question.resolution = QuestionResolution::Dismissed;
            None
        }
        QuestionAction::Reply {
            message_id: parent,
            text,
        } => {
            ensure!(!text.trim().is_empty(), "clarification reply is empty");
            ensure!(
                question
                    .discussion
                    .iter()
                    .any(|message| message.id == parent
                        && message.kind == QuestionMessageKind::Clarification),
                "clarification message not found"
            );
            question.discussion.push(QuestionMessage {
                id: message_id.clone(),
                kind: QuestionMessageKind::Reply,
                text,
                reply_to: Some(parent),
            });
            None
        }
        QuestionAction::Revise { draft } => {
            ensure!(question.pending(), "resolved questions cannot be revised");
            ensure!(
                draft.requirement == question.requirement,
                "question requirement cannot change during revision"
            );
            let next = draft.into_content(
                question
                    .content
                    .revision
                    .checked_add(1)
                    .context("question revision exhausted")?,
            )?;
            question
                .previous
                .push(std::mem::replace(&mut question.content, next));
            state.pending_replies.retain(|message| {
                message.reply.question_id != question.id.as_str()
                    && message
                        .additional_replies
                        .iter()
                        .all(|reply| reply.question_id != question.id.as_str())
            });
            None
        }
        QuestionAction::Withdraw { reason } => {
            ensure!(question.pending(), "question is no longer pending");
            ensure!(!reason.trim().is_empty(), "withdrawal reason is required");
            question.resolution = QuestionResolution::Withdrawn { reason };
            None
        }
    };
    let Some((kind, text)) = reply else {
        return Ok(());
    };
    question.discussion.push(QuestionMessage {
        id: message_id.clone(),
        kind,
        text: text.clone(),
        reply_to: None,
    });
    // A paused task can still use its answer. A stopped chat cannot.
    if cancelled && question.task_id.is_none()
        || !transaction.task_is_current(question.task_id.as_deref())?
    {
        return Ok(());
    }
    let response = provider_response(question, kind, &text, other_required_pending)?;
    let reply = forge_provider_api::QuestionReply {
        question_id: question.id.as_str().to_owned(),
        revision: question.content.revision,
        message_id: message_id.clone(),
        question: question.content.question.clone(),
        response,
    };
    state.pending_replies.push(PendingQuestionReply {
        id: message_id,
        question_id: question.id.clone(),
        task_id: question.task_id.clone(),
        kind,
        text,
        reply,
        additional_replies: Vec::new(),
    });
    Ok(())
}

fn provider_response(
    question: &QuestionRecord,
    kind: QuestionMessageKind,
    text: &str,
    other_required_pending: bool,
) -> Result<forge_provider_api::QuestionReplyResponse> {
    Ok(match kind {
        QuestionMessageKind::Clarification => {
            forge_provider_api::QuestionReplyResponse::Clarification {
                options: question
                    .content
                    .options
                    .iter()
                    .map(|option| forge_provider_api::QuestionReplyOption {
                        id: option.id.clone(),
                        label: option.label.clone(),
                        description: option.description.clone(),
                        recommended: option.recommended,
                    })
                    .collect(),
                text: text.to_owned(),
                reply_to: None,
            }
        }
        QuestionMessageKind::Answer => forge_provider_api::QuestionReplyResponse::Answer {
            answer: text.to_owned(),
            required_questions_remain: other_required_pending,
        },
        QuestionMessageKind::Correction => forge_provider_api::QuestionReplyResponse::Correction {
            answer: text.to_owned(),
            required_questions_remain: other_required_pending,
        },
        QuestionMessageKind::Reply => {
            crate::error::bail!("a discussion reply cannot be submitted as a question response")
        }
    })
}

fn group_replies(
    questions: &SessionQuestions,
    state: &mut QuestionState,
    operation_id: &str,
    reply_start: usize,
) {
    // Keep each task's complete set of answers together as one input.
    let pending = state.snapshot.required_pending();
    let mut grouped: Vec<PendingQuestionReply> = Vec::new();
    let mut by_task = HashMap::<Option<String>, usize>::new();
    let mut held = Vec::new();
    for mut message in state.pending_replies.split_off(reply_start) {
        if let forge_provider_api::QuestionReplyResponse::Answer {
            required_questions_remain,
            ..
        } = &mut message.reply.response
        {
            *required_questions_remain = pending;
        }
        if questions.has_live_wait(&message.question_id) {
            held.push(message);
            continue;
        }
        if let Some(&index) = by_task.get(&message.task_id) {
            let group = &mut grouped[index];
            group.text.push_str("\n\n");
            group
                .text
                .push_str(&format!("{}: {}", message.reply.question, message.text));
            group.additional_replies.push(message.reply);
        } else {
            by_task.insert(message.task_id.clone(), grouped.len());
            message.id = format!("{operation_id}:delivery:{}", grouped.len());
            message.text = format!("{}: {}", message.reply.question, message.text);
            grouped.push(message);
        }
    }
    state.pending_replies.extend(grouped);
    state.pending_replies.extend(held);
}
