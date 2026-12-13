use crate::tools::error::ToolContext;
pub(super) use forge_tools::questions::ASK as NAME;
use forge_tools::questions::Ask;
use serde::{Deserialize, Serialize};
use serde_json::Value;

#[derive(Serialize)]
pub(in crate::tools) struct Answers {
    pub(in crate::tools) answers: Vec<crate::question::QuestionRecord>,
}

#[derive(Serialize)]
struct Asked {
    question_ids: Vec<crate::question::QuestionId>,
}

#[derive(Deserialize)]
struct WaitPolicy {
    #[serde(default)]
    wait: bool,
}

/// Decide whether a `question_ask` call with `arguments`, made in a turn of `mode`, keeps its
/// tool pending until the user answers.
///
/// A planning turn always waits. An asynchronous question let the planner end its turn while
/// the question was unanswered, and its answer arrives only as a read-only discussion message,
/// so the planning loop ran continuation turns that had nothing to plan with until its
/// no-progress limit stopped planning with the question still waiting.
pub fn question_ask_waits(arguments: &Value, mode: crate::provider::PromptMode) -> bool {
    mode == crate::provider::PromptMode::Plan
        || WaitPolicy::deserialize(arguments).is_ok_and(|policy| policy.wait)
}

/// Ask persistent questions through their owner before returning a result.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    if runtime.context.questions.is_some() {
        #[cfg(test)]
        let controller = runtime
            .context
            .questions
            .clone()
            .expect("the question controller was checked above");
        let task = super::state::current_task(runtime)?;

        let input: Ask = crate::tools::invocation::decode_arguments(&invocation)?;
        let wait = runtime.context.mode == crate::provider::PromptMode::Plan || input.wait;
        let requirement = if wait {
            crate::question::QuestionRequirement::Required
        } else {
            crate::question::QuestionRequirement::Optional
        };
        let drafts = input
            .questions
            .into_iter()
            .map(|draft| crate::question::QuestionDraft::from_input(draft, requirement))
            .collect();
        let call = super::state::tool_call(runtime, &invocation)?;
        #[cfg(test)]
        let operation_id = call
            .as_ref()
            .map(|call| call.operation_id().as_str().to_owned())
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
        let authority = crate::tools::TaskAuthority::capture(&runtime.context);
        let exchange_id = runtime
            .context
            .question_exchange_id
            .as_deref()
            .context("question has no originating exchange")?;
        if wait {
            let waiting = if let Some(events) = &runtime.context.question_events {
                let creation = crate::exchange::QuestionCreation::from_tool(
                    call.clone()
                        .context("question creation has no authenticated tool call")?,
                    exchange_id.into(),
                    task,
                    drafts,
                    if runtime.context.question_discussion {
                        crate::exchange::QuestionCreationOrigin::Discussion
                    } else {
                        crate::exchange::QuestionCreationOrigin::Workflow
                    },
                    authority
                        .as_ref()
                        .context("question creation has no captured tool authority")?
                        .clone(),
                )?;
                events.begin_wait(creation).await?
            } else {
                #[cfg(test)]
                {
                    controller
                        .prepare_tool_wait(
                            &operation_id,
                            exchange_id,
                            task.as_ref(),
                            drafts,
                            authority.as_ref(),
                            None,
                        )?
                        .into_test_owned()
                }
                #[cfg(not(test))]
                {
                    return Err(crate::tools::ToolError::MissingState(
                        "question creation owner is missing".into(),
                    ));
                }
            };
            let answers = waiting.answers().await?;
            if let Some(authority) = &authority {
                authority.validate_scope()?;
            }
            return Ok(crate::tools::ControlToolResult {
                invocation: None,
                message: serde_json::to_string(&Answers { answers })?,
            });
        }
        let ids = if let Some(events) = &runtime.context.question_events {
            let creation = crate::exchange::QuestionCreation::from_tool(
                call.context("question creation has no authenticated tool call")?,
                exchange_id.into(),
                task,
                drafts,
                if runtime.context.question_discussion {
                    crate::exchange::QuestionCreationOrigin::Discussion
                } else {
                    crate::exchange::QuestionCreationOrigin::Workflow
                },
                authority.context("question creation has no captured tool authority")?,
            )?;
            events.ask(creation).await?
        } else {
            #[cfg(test)]
            {
                let publish = || {
                    controller.ask(
                        &operation_id,
                        exchange_id,
                        if runtime.context.question_discussion {
                            crate::question::QuestionOrigin::Discussion(task.as_ref())
                        } else {
                            task.as_ref().map_or(
                                crate::question::QuestionOrigin::Chat,
                                crate::question::QuestionOrigin::Task,
                            )
                        },
                        drafts,
                    )
                };
                match authority {
                    Some(authority) => authority.commit(publish)?,
                    None => publish()?,
                }
            }
            #[cfg(not(test))]
            {
                return Err(crate::tools::ToolError::MissingState(
                    "question creation owner is missing".into(),
                ));
            }
        };
        return Ok(crate::tools::ControlToolResult {
            invocation: None,
            message: serde_json::to_string(&Asked { question_ids: ids })?,
        });
    }

    Err(crate::tools::ToolError::MissingState(
        "question creation owner is missing".into(),
    ))
}

/// Retain a prepared wait without holding the tool runtime lock across owner intake or user input.
pub(in crate::tools) enum PreparedQuestionWait {
    Owner {
        events: crate::exchange::QuestionEvents,
        creation: Box<crate::exchange::QuestionCreation>,
    },
    #[cfg(test)]
    Local(crate::question::OwnedQuestionWait),
}

impl PreparedQuestionWait {
    /// Publish through the owner before releasing the ordered tool mutation barrier.
    pub(in crate::tools) async fn publish(
        self,
    ) -> crate::tools::ToolResult<crate::question::OwnedQuestionWait> {
        match self {
            Self::Owner { events, creation } => Ok(events.begin_wait(*creation).await?),
            #[cfg(test)]
            Self::Local(wait) => Ok(wait),
        }
    }
}

/// Capture the exact question scope while the tool runtime is held; publication happens after release.
pub(in crate::tools) fn prepare_wait(
    runtime: &crate::tools::runtime::ControlToolRuntime,
    invocation: &crate::tools::ControlToolInvocation,
) -> crate::tools::ToolResult<PreparedQuestionWait> {
    crate::tools::validate_arguments(invocation)?;
    runtime
        .context
        .questions
        .as_ref()
        .context("waiting questions require the session question controller")?;
    #[cfg(test)]
    let controller = runtime
        .context
        .questions
        .as_ref()
        .expect("the question controller was validated above");
    let task = super::state::current_task(runtime)?;
    let input: Ask = crate::tools::invocation::decode_arguments(invocation)?;
    let drafts = input
        .questions
        .into_iter()
        .map(|draft| {
            crate::question::QuestionDraft::from_input(
                draft,
                crate::question::QuestionRequirement::Required,
            )
        })
        .collect();
    let authority = crate::tools::TaskAuthority::capture(&runtime.context);
    let exchange = runtime
        .context
        .question_exchange_id
        .as_deref()
        .context("question has no originating exchange")?;
    if let Some(events) = &runtime.context.question_events {
        return Ok(PreparedQuestionWait::Owner {
            events: events.clone(),
            creation: Box::new(crate::exchange::QuestionCreation::from_tool(
                super::state::tool_call(runtime, invocation)?
                    .context("question creation has no authenticated tool call")?,
                exchange.into(),
                task,
                drafts,
                if runtime.context.question_discussion {
                    crate::exchange::QuestionCreationOrigin::Discussion
                } else {
                    crate::exchange::QuestionCreationOrigin::Workflow
                },
                authority.context("question creation has no captured tool authority")?,
            )?),
        });
    }
    #[cfg(test)]
    {
        Ok(PreparedQuestionWait::Local(
            controller
                .prepare_tool_wait(
                    &uuid::Uuid::new_v4().to_string(),
                    exchange,
                    task.as_ref(),
                    drafts,
                    authority.as_ref(),
                    None,
                )?
                .into_test_owned(),
        ))
    }
    #[cfg(not(test))]
    {
        Err(crate::tools::ToolError::MissingState(
            "question creation owner is missing".into(),
        ))
    }
}
