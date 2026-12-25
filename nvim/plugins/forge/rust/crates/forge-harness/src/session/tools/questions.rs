use super::error::ToolErrorContext;
use super::invocation::decode_arguments;
use super::{
    ToolInvocation, ToolOutput, ToolContext, ToolResult, validate_arguments,
};
use crate::plan::PlanQuestionOption;
use crate::session::questions::{
    QuestionAction, QuestionCommand, QuestionDraft, QuestionId, QuestionRecord, QuestionRequirement,
    SessionQuestions,
};
use crate::task::Task;
use crate::session::{
    QuestionChange, QuestionCreation, QuestionCreationOrigin, QuestionEvents, QuestionToolCall,
};
use forge_tools::questions::{
    Ask, Draft, QuestionOption, REPLY, REVISE, Reply, Revise, WITHDRAW, Withdraw,
};
use serde::Serialize;

/// Committed answers to a blocking question tool.
#[derive(Serialize)]
pub(super) struct Answers {
    /// Answers committed to this tool's registered questions.
    pub(super) answers: Vec<QuestionRecord>,
}

/// Validated question request that can outlive the executor lock.
pub(super) struct QuestionRequest {
    events: QuestionEvents,
    creation: QuestionCreation,
}

impl QuestionRequest {
    /// Register optional questions and return their IDs.
    pub(super) async fn ask(self) -> ToolResult<ToolOutput> {
        let question_ids = self.events.ask(self.creation).await?;
        ToolOutput::structured(Asked { question_ids })
    }

    /// Register required questions and wait for their committed answers.
    pub(super) async fn wait_for_answers(self) -> ToolResult<Vec<QuestionRecord>> {
        let wait = self.events.begin_wait(self.creation).await?;
        Ok(wait.answers().await?)
    }
}

#[derive(Serialize)]
struct Asked {
    question_ids: Vec<QuestionId>,
}

/// Decode the request and choose how this tool returns.
pub(super) fn decode_ask(
    context: &ToolContext,
    invocation: &ToolInvocation,
) -> ToolResult<(Vec<Draft>, QuestionRequirement)> {
    validate_arguments(invocation)?;
    let Ask { questions, wait } = decode_arguments(invocation)?;
    let requirement = if wait || context.mode == crate::session::provider::PromptMode::Plan {
        QuestionRequirement::Required
    } else {
        QuestionRequirement::Optional
    };
    Ok((questions, requirement))
}

/// Capture question creation before releasing the tool executor lock.
pub(super) fn capture_request(
    context: &ToolContext,
    invocation: &ToolInvocation,
    questions: Vec<Draft>,
    requirement: QuestionRequirement,
) -> ToolResult<QuestionRequest> {
    context
        .questions
        .as_ref()
        .context("asking questions requires a session")?;
    let task = current_task(context)?;
    let drafts = questions
        .into_iter()
        .map(|draft| draft_from_input(draft, requirement))
        .collect();
    let events = context
        .question_events
        .as_ref()
        .context("the session cannot accept questions")?;
    let exchange = context
        .question_exchange_id
        .as_ref()
        .context("question has no originating exchange")?;
    let origin = if context.question_discussion {
        QuestionCreationOrigin::Discussion
    } else {
        QuestionCreationOrigin::Workflow
    };
    let callback_permit = context
        .callback_permit()
        .context("question creation has no captured tool authority")?;
    let creation = QuestionCreation::from_tool(
        tool_call(context, invocation)?,
        exchange.clone(),
        task,
        drafts,
        origin,
        callback_permit,
    )?;
    Ok(QuestionRequest {
        events: events.clone(),
        creation,
    })
}

/// Send an edit, reply or withdrawal through the session queue.
pub(super) async fn change(
    context: &ToolContext,
    invocation: &ToolInvocation,
) -> ToolResult<ToolOutput> {
    let questions = context
        .questions
        .as_ref()
        .context("changing a question requires a session")?;
    let (id, revision, action) = decode_change(invocation, questions)?;
    current_task(context)?;
    let events = context
        .question_events
        .as_ref()
        .context("the session cannot change questions")?;
    let call = tool_call(context, invocation)?;
    let command = QuestionCommand {
        attachments: Vec::new(),
        operation_id: call.operation_id().as_str().to_owned(),
        question_id: id.try_into()?,
        revision,
        action,
    };
    let callback_permit = context
        .callback_permit()
        .context("question mutation has no captured tool authority")?;
    let snapshot = events
        .change(QuestionChange::tool(command, callback_permit, call)?)
        .await?;
    ToolOutput::structured(snapshot)
}

fn decode_change(
    invocation: &ToolInvocation,
    questions: &SessionQuestions,
) -> ToolResult<(String, u64, QuestionAction)> {
    Ok(match invocation.request.name() {
        REPLY => {
            let Reply {
                question_id,
                revision,
                message_id,
                text,
            } = decode_arguments(invocation)?;
            (
                question_id,
                revision,
                QuestionAction::Reply { message_id, text },
            )
        }
        REVISE => {
            let Revise {
                question_id,
                revision,
                draft,
            } = decode_arguments(invocation)?;
            let requirement = questions
                .snapshot()
                .questions
                .iter()
                .find(|question| question.id.as_str() == question_id)
                .context("question does not belong to this session")?
                .requirement;
            let draft = draft_from_input(draft, requirement);
            (question_id, revision, QuestionAction::Revise { draft })
        }
        WITHDRAW => {
            let Withdraw {
                question_id,
                revision,
                reason,
            } = decode_arguments(invocation)?;
            (question_id, revision, QuestionAction::Withdraw { reason })
        }
        name => super::error::bail!("unknown questions tool: {name}"),
    })
}

fn current_task(context: &ToolContext) -> ToolResult<Option<Task>> {
    let Some(permit) = &context.task_permit else {
        return Ok(None);
    };
    let task = context
        .tasks
        .as_ref()
        .context("questions require the originating task")?
        .current()?;
    permit.validate(task.as_ref())?;
    Ok(task)
}

fn draft_from_input(input: Draft, requirement: QuestionRequirement) -> QuestionDraft {
    let Draft {
        header,
        question,
        options,
        allow_freeform: _,
    } = input;
    QuestionDraft {
        header,
        question,
        requirement,
        options: options
            .into_iter()
            .map(|option| {
                let QuestionOption {
                    label,
                    description,
                    recommended,
                } = option;
                PlanQuestionOption {
                    label,
                    description,
                    recommended,
                }
            })
            .collect(),
    }
}

fn tool_call(
    context: &ToolContext,
    invocation: &ToolInvocation,
) -> ToolResult<QuestionToolCall> {
    let scope = context
        .invocation
        .clone()
        .context("question tool has no authenticated invocation")?;
    let call_id = invocation
        .call_id
        .clone()
        .context("question tool has no authenticated call identity")?;
    Ok(QuestionToolCall::new(
        scope,
        call_id,
        invocation.item_id.clone(),
    ))
}
