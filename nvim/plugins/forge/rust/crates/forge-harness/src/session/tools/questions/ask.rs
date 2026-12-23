use crate::session::tools::error::ToolContext;
pub(super) use forge_tools::questions::ASK as NAME;
use forge_tools::questions::Ask;
use serde::Serialize;

#[derive(Serialize)]
pub(in crate::session::tools) struct Answers {
    pub(in crate::session::tools) answers: Vec<crate::session::questions::QuestionRecord>,
}

#[derive(Serialize)]
struct Asked {
    question_ids: Vec<crate::session::questions::QuestionId>,
}

/// Ask persistent questions through their owner before returning a result.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    if runtime.context.questions.is_some() {
        #[cfg(test)]
        let controller = runtime
            .context
            .questions
            .clone()
            .expect("the question controller was checked above");
        let task = super::state::current_task(runtime)?;

        let input: Ask = crate::session::tools::invocation::decode_arguments(&invocation)?;
        let wait = runtime.context.mode == crate::session::provider::PromptMode::Plan || input.wait;
        let requirement = if wait {
            crate::session::questions::QuestionRequirement::Required
        } else {
            crate::session::questions::QuestionRequirement::Optional
        };
        let drafts = input
            .questions
            .into_iter()
            .map(|draft| crate::session::questions::QuestionDraft::from_input(draft, requirement))
            .collect();
        let call = super::state::tool_call(runtime, &invocation)?;
        #[cfg(test)]
        let operation_id = call
            .as_ref()
            .map(|call| call.operation_id().as_str().to_owned())
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
        let authority = runtime.context.task_authority();
        let exchange_id = runtime
            .context
            .question_exchange_id
            .as_deref()
            .context("question has no originating exchange")?;
        if wait {
            let waiting = if let Some(events) = &runtime.context.question_events {
                let creation = crate::session::QuestionCreation::from_tool(
                    call.clone()
                        .context("question creation has no authenticated tool call")?,
                    exchange_id.into(),
                    task,
                    drafts,
                    if runtime.context.question_discussion {
                        crate::session::QuestionCreationOrigin::Discussion
                    } else {
                        crate::session::QuestionCreationOrigin::Workflow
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
                    return Err(crate::session::tools::ToolError::MissingState(
                        "question creation owner is missing".into(),
                    ));
                }
            };
            let answers = waiting.answers().await?;
            if let Some(authority) = &authority {
                authority.validate_scope()?;
            }
            return crate::session::tools::ControlToolResult::structured(Answers { answers });
        }
        let ids = if let Some(events) = &runtime.context.question_events {
            let creation = crate::session::QuestionCreation::from_tool(
                call.context("question creation has no authenticated tool call")?,
                exchange_id.into(),
                task,
                drafts,
                if runtime.context.question_discussion {
                    crate::session::QuestionCreationOrigin::Discussion
                } else {
                    crate::session::QuestionCreationOrigin::Workflow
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
                            crate::session::questions::QuestionOrigin::Discussion(task.as_ref())
                        } else {
                            task.as_ref().map_or(
                                crate::session::questions::QuestionOrigin::Chat,
                                crate::session::questions::QuestionOrigin::Task,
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
                return Err(crate::session::tools::ToolError::MissingState(
                    "question creation owner is missing".into(),
                ));
            }
        };
        return crate::session::tools::ControlToolResult::structured(Asked { question_ids: ids });
    }

    Err(crate::session::tools::ToolError::MissingState(
        "question creation owner is missing".into(),
    ))
}

/// Retain a prepared wait without holding the tool runtime lock across owner intake or user input.
pub(in crate::session::tools) enum PreparedQuestionWait {
    Owner {
        events: crate::session::QuestionEvents,
        creation: Box<crate::session::QuestionCreation>,
    },
    #[cfg(test)]
    Local(crate::session::questions::OwnedQuestionWait),
}

impl PreparedQuestionWait {
    /// Publish through the owner before releasing the ordered tool mutation barrier.
    pub(in crate::session::tools) async fn publish(
        self,
    ) -> crate::session::tools::ToolResult<crate::session::questions::OwnedQuestionWait> {
        match self {
            Self::Owner { events, creation } => Ok(events.begin_wait(*creation).await?),
            #[cfg(test)]
            Self::Local(wait) => Ok(wait),
        }
    }
}

/// Capture the exact question scope while the tool runtime is held; publication happens after release.
pub(in crate::session::tools) fn prepare_wait(
    runtime: &crate::session::tools::runtime::ControlToolRuntime,
    invocation: &crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<PreparedQuestionWait> {
    crate::session::tools::validate_arguments(invocation)?;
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
    let input: Ask = crate::session::tools::invocation::decode_arguments(invocation)?;
    let drafts = input
        .questions
        .into_iter()
        .map(|draft| {
            crate::session::questions::QuestionDraft::from_input(
                draft,
                crate::session::questions::QuestionRequirement::Required,
            )
        })
        .collect();
    let authority = runtime.context.task_authority();
    let exchange = runtime
        .context
        .question_exchange_id
        .as_deref()
        .context("question has no originating exchange")?;
    if let Some(events) = &runtime.context.question_events {
        return Ok(PreparedQuestionWait::Owner {
            events: events.clone(),
            creation: Box::new(crate::session::QuestionCreation::from_tool(
                super::state::tool_call(runtime, invocation)?
                    .context("question creation has no authenticated tool call")?,
                exchange.into(),
                task,
                drafts,
                if runtime.context.question_discussion {
                    crate::session::QuestionCreationOrigin::Discussion
                } else {
                    crate::session::QuestionCreationOrigin::Workflow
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
        Err(crate::session::tools::ToolError::MissingState(
            "question creation owner is missing".into(),
        ))
    }
}
