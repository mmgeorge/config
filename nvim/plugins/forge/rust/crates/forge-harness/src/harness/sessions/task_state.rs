use super::*;
use crate::protocol::question::{ContinueQuestion, PlanQuestionTarget};
use crate::session::command::{
    CommandError, ExecuteCommandError, PlanExecutionSelection, PlanQuestionSetSelection,
    TaskCommandError,
};
use crate::session::tasks::command::SessionCommand;

/// Answer a review freshness check without admitting a task command.
pub(super) async fn respond_plan_freshness(
    handle: &SessionHandle,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    use crate::protocol::plan::{PlanFreshness, StalePaths};
    let PlanFreshness { plan_id, digest } = request.decode_params()?;
    let session_view = handle.services.view.clone();
    let paths = tokio::task::spawn_blocking(move || {
        session_view
            .plans()
            .plan_review_stale_paths(&plan_id, &digest)
    })
    .await??;
    sink.send_response(Response::success(request.id, StalePaths { paths })?)
        .await?;
    Ok(())
}

/// Apply a task command and send its receipt.
pub(super) async fn apply_command(
    handle: &SessionHandle,
    command: &SessionCommand,
    request_id: u64,
    sink: &MessageSender,
) -> Result<()> {
    let session_view = &handle.services.view;
    use crate::session::command::{Command, CommandId, CommandRequest, TaskCommand};
    let id = CommandId::new(command.operation_id.clone())?;
    let result = async {
        let current = handle.services.tasks.current().map_err(|_| {
            ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::StateUnavailable))
        })?;
        let source_plan = match (
            &command.action,
            TaskCommand::source_plan_id(&command.action),
        ) {
            (crate::session::tasks::command::SessionAction::Execute { selection }, _) => {
                let store =
                    crate::history::ReadStore::current(&session_view.data_root).map_err(|_| {
                        ExecuteCommandError::Failed(CommandError::Task(
                            TaskCommandError::StateUnavailable,
                        ))
                    })?;
                match selection.plan_id.as_deref() {
                    Some(id) => store.load_plan(id),
                    None => store
                        .list_plan(session_view.session_id())
                        .map(|plans| plans.into_iter().rev().find(|plan| plan.model_revision > 0)),
                }
                .map_err(|_| {
                    ExecuteCommandError::Failed(CommandError::Task(
                        TaskCommandError::StateUnavailable,
                    ))
                })?
            }

            (
                crate::session::tasks::command::SessionAction::RequestChanges { review }
                | crate::session::tasks::command::SessionAction::CancelPlan { review },
                _,
            ) => {
                let selected = review
                    .plan_id
                    .as_deref()
                    .or_else(|| current.as_ref().and_then(|task| task.plan_id()));
                match selected {
                    Some(id) => crate::history::ReadStore::current(&session_view.data_root)
                        .and_then(|store| {
                            store
                                .load_plan(id)
                                .map_err(forge_history::StorageError::from)
                        })
                        .map_err(|_| {
                            ExecuteCommandError::Failed(CommandError::Task(
                                TaskCommandError::StateUnavailable,
                            ))
                        })?,
                    None => None,
                }
            }
            (_, Some(plan)) => crate::history::ReadStore::current(&session_view.data_root)
                .and_then(|store| {
                    store
                        .load_plan(plan)
                        .map_err(forge_history::StorageError::from)
                })
                .map_err(|_| {
                    ExecuteCommandError::Failed(CommandError::Task(
                        TaskCommandError::StateUnavailable,
                    ))
                })?,
            (_, None) => None,
        };
        let mut action = command.action.clone();
        let mut prepare_sources = || -> Result<()> {
            use crate::session::tasks::command::SessionAction;
            let mut selected = Vec::new();
            match &mut action {
                SessionAction::NewGoal { text } | SessionAction::NewPlan { text } => {
                    if let Some(attachments) = &command.attachments {
                        selected.push((text, attachments.clone()));
                    }
                }
                SessionAction::RequestChanges { review } | SessionAction::CancelPlan { review } => {
                    if !review.attachments.is_empty() {
                        selected.push((
                            review.comment.get_or_insert_with(String::new),
                            std::mem::take(&mut review.attachments),
                        ));
                    }
                    for annotation in &mut review.annotations {
                        selected.push((
                            &mut annotation.body,
                            std::mem::take(&mut annotation.attachments),
                        ));
                    }
                }
                _ => {}
            }
            selected.retain(|(_, attachments)| !attachments.is_empty());
            if selected.is_empty() {
                return Ok(());
            }
            let store = crate::history::ReadStore::current(&session_view.data_root)?;
            let session = store
                .load_session(session_view.session_id())?
                .context("task session is missing")?;
            let workspace = std::path::Path::new(&session.workspace);
            for (text, selections) in selected {
                let attachments = crate::attachment::resolve_selections(workspace, selections)?;
                crate::attachment::validate_source_references(&attachments)?;
                if !text.is_empty() {
                    text.push_str("\n\n");
                }
                text.push_str(&crate::attachment::format_source_references(&attachments));
            }
            Ok(())
        };
        prepare_sources().map_err(|error| {
            let failure = TaskCommandError::rejected_with_cause(&error);
            ExecuteCommandError::Failed(CommandError::Task(failure))
        })?;
        let intent =
            TaskCommand::from_session_action(&action, current.as_ref(), source_plan.as_ref())
                .map_err(|error| ExecuteCommandError::Failed(CommandError::Task(error)))?;
        handle
            .execute_command(
                CommandRequest {
                    id,
                    command: Command::Task(intent),
                },
                sink,
            )
            .await
    }
    .await;
    let result = match result {
        Ok(result) => result,
        Err(error) => {
            let response = match &error {
                ExecuteCommandError::Failed(CommandError::Task(
                    TaskCommandError::CommandRejected { stale_paths, .. },
                )) if !stale_paths.is_empty() => Response::failure_with_details(
                    request_id,
                    error.code(),
                    error.to_string(),
                    crate::protocol::plan::StalePaths {
                        paths: stale_paths.clone(),
                    },
                )?,
                ExecuteCommandError::Failed(CommandError::Task(
                    TaskCommandError::AwaitingAnswer { question_set },
                )) => Response::failure_with_details(
                    request_id,
                    error.code(),
                    error.to_string(),
                    AwaitingAnswer { question_set },
                )?,
                _ => Response::failure(request_id, error.code(), error.to_string()),
            };
            sink.send_control_response(response).await?;
            return Ok(());
        }
    };
    let response = super::command::command_response(&result)?;
    sink.send_control_response(Response::success(request_id, response)?)
        .await?;
    Ok(())
}

/// Approve a plan after the user answers its review questions.
pub(super) async fn continue_questions(
    handle: &SessionHandle,
    request: &Request,
    sink: &MessageSender,
) -> Result<()> {
    use crate::session::command::{Command, CommandId, CommandRequest, TaskCommand};
    let ContinueQuestion {
        operation_id,
        target,
    } = request.decode_params()?;
    let id = CommandId::new(operation_id)?;
    let selection = select_answered_plan(handle, &target)?;
    let result = handle
        .execute_command(
            CommandRequest {
                id,
                command: Command::Task(TaskCommand::ExecutePlan(selection)),
            },
            sink,
        )
        .await;
    let response = match result {
        Ok(result) => Response::success(request.id, super::command::command_response(&result)?)?,
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    sink.send_control_response(response).await?;
    Ok(())
}

fn answers_target(selection: &PlanExecutionSelection, target: &PlanQuestionTarget) -> bool {
    selection.source().id().as_str() == target.id
        && selection
            .questions()
            .is_some_and(|questions| questions.id().as_str() == target.set_id)
}

fn select_answered_plan(
    handle: &SessionHandle,
    target: &PlanQuestionTarget,
) -> Result<PlanExecutionSelection> {
    let view = &handle.services.view;
    let plan = crate::history::ReadStore::current(&view.data_root)?
        .load_plan(&target.id)?
        .context("selected review plan is missing")?;
    ensure!(
        plan.session_id == view.session_id(),
        "plan belongs to another session"
    );
    let questions = PlanQuestionSetSelection::capture(
        plan.review_questions()
            .context("selected review questions are missing")?,
    )?;
    let current = handle.services.tasks.current()?;
    let selection = PlanExecutionSelection::capture_answered(&plan, current.as_ref(), questions)?;
    ensure!(
        answers_target(&selection, target),
        "selected question set changed"
    );
    Ok(selection)
}

/// Execute a plan edit and refresh the review document when present.
pub(super) async fn apply_plan_edit(
    handle: &SessionHandle,
    request: &Request,
    review: Option<CapturedReview>,
    sink: &MessageSender,
    syntax: &Arc<SourceAnalysis>,
) -> Result<()> {
    use crate::session::command::{Command, CommandId, CommandRequest, PlanEdit, TaskCommand};
    let intent = decode_plan_edit(request, review.as_ref())?;
    let id = CommandId::new(
        request
            .decode_params::<OperationIdentity>()
            .ok()
            .and_then(|identity| identity.operation_id)
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let plan = crate::history::ReadStore::current(&handle.services.view.data_root)?
        .load_plan(intent.plan.as_str())?
        .context("selected plan is missing")?;
    ensure!(
        plan.session_id == handle.services.view.session_id(),
        "plan belongs to another session"
    );
    let current = handle.services.tasks.current()?;
    let edit = PlanEdit::capture(&plan, current.as_ref(), intent)?;
    match handle
        .execute_command(
            CommandRequest {
                id,
                command: Command::Task(TaskCommand::EditPlan(edit)),
            },
            sink,
        )
        .await
    {
        Ok(result) => {
            use super::command::ReviewRefresh;
            let refresh = match &review {
                Some(review) => {
                    match refresh_edited_review(handle, &result, &review.document, syntax).await {
                        Ok(review) => ReviewRefresh::Updated {
                            review: Box::new(review),
                        },
                        Err(error) => ReviewRefresh::Failed {
                            review_error: format!(
                                "Plan changed, but the open review could not update: {error:#}"
                            ),
                        },
                    }
                }
                None => ReviewRefresh::None {},
            };
            let response = super::command::command_response_with_review(&result, refresh)?;
            sink.send_control_response(Response::success(request.id, response)?)
                .await?;
        }
        Err(error) => {
            sink.send_control_response(Response::failure(
                request.id,
                error.code(),
                error.to_string(),
            ))
            .await?
        }
    }
    Ok(())
}

#[derive(serde::Serialize)]
struct AwaitingAnswer<'a> {
    question_set: &'a str,
}

/// Decode a plan edit from its RPC method and fields, for the plan `review` shows when open.
fn decode_plan_edit(
    request: &Request,
    review: Option<&CapturedReview>,
) -> Result<crate::session::command::PlanEditRequest> {
    use crate::session::command::{PlanEditChange, PlanEditRequest, PlanId};
    #[derive(serde::Deserialize)]
    struct Fields {
        plan_id: Option<String>,
        expected_version: u64,
        digest: Option<String>,
        symbol: Option<String>,
        name: Option<String>,
        #[serde(default)]
        tests: Vec<crate::plan::PlanTestSelection>,
        invocations: Option<Vec<forge_protocol::checks::Invocation>>,
    }
    let Fields {
        plan_id,
        expected_version,
        digest,
        symbol,
        name,
        tests,
        invocations,
    } = request.decode_params()?;
    let (plan_id, digest) = match review {
        Some(review) => (
            review.submission.plan_id.clone(),
            review.submission.digest.clone(),
        ),
        None => (
            plan_id.context("plan_id is required")?,
            digest.context("digest is required")?,
        ),
    };
    let change = match request.method.as_str() {
        "session.active.plan.entity.rename" => PlanEditChange::RenameSymbol {
            symbol: symbol.context("symbol is required")?,
            name: name.context("a new symbol name is required")?,
        },
        "session.active.plan.test.delete" => PlanEditChange::DeleteTests { tests },
        "session.active.plan.check.update" => PlanEditChange::UpdateChecks { invocations, tests },
        _ => crate::error::bail!("unsupported plan edit method"),
    };
    Ok(PlanEditRequest {
        plan: PlanId::new(plan_id)?,
        expected_version,
        digest,
        change,
    })
}

/// Rebuild only the edited revision; a newer plan cannot be reported as its completion.
async fn refresh_edited_review(
    handle: &SessionHandle,
    result: &crate::session::command::CommandResult,
    document: &forge_buffer::identity::DocumentId,
    syntax: &Arc<SourceAnalysis>,
) -> Result<forge_plan_review::review_document::ReviewResponse> {
    let crate::session::command::CommandOutcome::Task(
        crate::session::command::TaskCommandOutcome::PlanEdited {
            source: selected,
            plan,
            ..
        },
    ) = &result.outcome
    else {
        crate::error::bail!("plan edit returned another command outcome");
    };
    let validate = || -> Result<()> {
        let current = crate::history::ReadStore::current(&handle.services.view.data_root)?
            .load_plan(&plan.id)?
            .context("edited plan is missing")?;
        selected.validate(&current)?;
        Ok(())
    };
    validate()?;
    let mut source = handle.services.view.plans().capture_plan_review(
        &plan.id,
        plan.review_digest
            .as_deref()
            .context("edited plan has no review digest")?,
    )?;
    source.execution_review = handle.services.view.execution_review(&plan.id).await?;
    let expected_version = handle.plan_review.prepare_update(document, &mut source)?;
    source.analyze(syntax, || Ok(validate()?)).await?;
    validate()?;
    handle
        .plan_review
        .update(document, source, expected_version)
        .map_err(crate::HarnessError::from)
}

/// The plan and comments shown by the open review that sent a request.
pub(super) struct CapturedReview {
    document: forge_buffer::identity::DocumentId,
    submission: forge_plan_review::review_document::ReviewSubmission,
}

impl CapturedReview {
    /// Save the open review's draft comments, then capture the plan and comments it shows.
    pub(super) fn capture(handle: &SessionHandle, request: &Request) -> Result<Option<Self>> {
        #[derive(Deserialize)]
        struct OpenReview {
            #[serde(default, deserialize_with = "supplied")]
            review: Option<forge_buffer::input::DocumentInput>,
            #[serde(default, deserialize_with = "supplied")]
            draft_annotation: Option<Vec<crate::plan::ReviewAnnotation>>,
            #[serde(default, deserialize_with = "advisory")]
            draft_source_digest: Option<String>,
        }
        let OpenReview {
            review,
            draft_annotation,
            draft_source_digest,
        } = request
            .decode_params()
            .context("plan review submission requires an object")?;
        let Some(input) = review else {
            return Ok(None);
        };
        if let Some(annotation) = draft_annotation {
            let digest = draft_source_digest
                .context("plan annotation capture requires its saved source digest")?;
            handle
                .plan_review
                .save_annotations(&input.document, &digest, annotation)?;
        }
        Ok(Some(Self {
            document: input.document.clone(),
            submission: handle.plan_review.submission(input)?,
        }))
    }

    /// Bind a review decision to the captured plan, replacing any identity the caller sent.
    pub(super) fn bind(self, command: &mut SessionCommand) {
        use crate::session::tasks::command::SessionAction;
        let submission = self.submission;
        match &mut command.action {
            SessionAction::Execute { selection } => {
                selection.plan_id = Some(submission.plan_id);
                selection.digest = Some(submission.digest);
                selection.saved_source_digest = Some(submission.saved_source_digest);
                selection.annotations = submission.annotations;
                selection.metadata = Default::default();
            }
            SessionAction::RequestChanges { review } | SessionAction::CancelPlan { review } => {
                review.plan_id = Some(submission.plan_id);
                review.digest = Some(submission.digest);
                review.saved_source_digest = Some(submission.saved_source_digest);
                review.annotations = submission.annotations;
                review.metadata = Default::default();
            }
            _ => unreachable!("only plan decisions carry a review"),
        }
    }
}
