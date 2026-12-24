use super::error::ToolContext;
use super::invocation::decode_arguments;
use super::{
    ControlToolInvocation, ControlToolResult, ControlTurnContext, ToolResult, validate_arguments,
};
use crate::session::planning::PlanQuestionOption;
use crate::session::questions::{
    QuestionAction, QuestionCommand, QuestionDraft, QuestionId, QuestionRecord, QuestionRequirement,
    QuestionWait, SessionQuestions,
};
use crate::session::tasks::Task;
use crate::session::{
    QuestionChange, QuestionCreation, QuestionCreationOrigin, QuestionEvents, QuestionToolCall,
};
use forge_tools::questions::{
    ASK, Ask, Draft, QuestionOption, REPLY, REVISE, Reply, Revise, WITHDRAW, Withdraw,
};
use serde::Serialize;

/// Committed answers to a blocking question tool.
#[derive(Serialize)]
pub(super) struct Answers {
    /// Answers committed to this tool's registered questions.
    pub(super) answers: Vec<QuestionRecord>,
}

/// Authenticated request carried across release of the tool runtime lock.
pub(super) struct QuestionRequest {
    events: QuestionEvents,
    creation: QuestionCreation,
}

impl QuestionRequest {
    /// Register the wait through the session queue before waiting for answers.
    pub(super) async fn publish(self) -> ToolResult<QuestionWait> {
        Ok(self.events.begin_wait(self.creation).await?)
    }
}

#[derive(Serialize)]
struct Asked {
    question_ids: Vec<QuestionId>,
}

/// Send non-blocking question tools through the session queue.
pub(super) async fn execute(
    context: &ControlTurnContext,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    if invocation.request.name() == ASK {
        return ask(context, &invocation).await;
    }
    change(context, &invocation).await
}

/// Capture required questions before the executor releases the runtime lock.
pub(super) fn prepare_wait(
    context: &ControlTurnContext,
    invocation: &ControlToolInvocation,
) -> ToolResult<QuestionRequest> {
    validate_arguments(invocation)?;
    capture_request(context, invocation, QuestionRequirement::Required)
}

async fn ask(
    context: &ControlTurnContext,
    invocation: &ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let request = capture_request(context, invocation, QuestionRequirement::Optional)?;
    let question_ids = request.events.ask(request.creation).await?;
    ControlToolResult::structured(Asked { question_ids })
}

fn capture_request(
    context: &ControlTurnContext,
    invocation: &ControlToolInvocation,
    requirement: QuestionRequirement,
) -> ToolResult<QuestionRequest> {
    context
        .questions
        .as_ref()
        .context("asking questions requires a session")?;
    let task = current_task(context)?;
    let Ask { questions, wait: _ } = decode_arguments(invocation)?;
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
        .as_deref()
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
        exchange.into(),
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

async fn change(
    context: &ControlTurnContext,
    invocation: &ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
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
    ControlToolResult::structured(snapshot)
}

fn decode_change(
    invocation: &ControlToolInvocation,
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

fn current_task(context: &ControlTurnContext) -> ToolResult<Option<Task>> {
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
    context: &ControlTurnContext,
    invocation: &ControlToolInvocation,
) -> ToolResult<QuestionToolCall> {
    let scope = context
        .question_invocation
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
