use super::*;
use crate::protocol::question::{ContinueQuestion, PlanQuestionOwner};
use crate::session::command::ExchangeContinuationAuthority as _;
use crate::session::command::{CommandFailure, ExecuteCommandError, TaskCommandFailure};
use crate::session::tasks::command::SessionCommand;

/// Answer a review freshness check without admitting a task command.
pub(super) async fn respond_plan_freshness(
    controller: &SessionControl,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    use crate::protocol::plan::{PlanFreshness, StalePaths};
    let PlanFreshness { plan_id, digest } = request.decode_params()?;
    let observer = controller.observer.clone();
    let paths =
        tokio::task::spawn_blocking(move || observer.plan_review_stale_paths(&plan_id, &digest))
            .await??;
    sink.send_response(Response::success(request.id, StalePaths { paths })?)
        .await?;
    Ok(())
}

pub(super) async fn apply_task(
    controller: &SessionControl,
    method: RuntimeMethod,
    request: &Request,
    action: crate::session::tasks::command::TaskRoute,
    sink: &MessageSender,
) -> Result<()> {
    let command = SessionCommand::parse_request(method, request, action)?;
    apply_command(controller, &command, Some(request.id), sink).await
}

pub(super) async fn apply_command(
    controller: &SessionControl,
    command: &SessionCommand,
    request_id: Option<u64>,
    sink: &MessageSender,
) -> Result<()> {
    if matches!(
        command.action,
        crate::session::tasks::command::SessionAction::ReserveContinuation { .. }
    ) {
        return apply_legacy_continuation(controller, command, request_id, sink).await;
    }
    apply_owned_command(controller, command, request_id, sink).await
}

/// Normalize legacy task controls once, then await the owner's durable command result.
async fn apply_owned_command(
    controller: &SessionControl,
    command: &SessionCommand,
    request_id: Option<u64>,
    sink: &MessageSender,
) -> Result<()> {
    use crate::session::command::{Command, CommandId, CommandRequest, TaskCommand};
    let id = CommandId::new(command.operation_id.clone())?;
    let result = async {
        let previous = controller.executor.command_status(id.clone()).await?;
        let current = if previous.is_none() {
            controller.task_controller.current().map_err(|_| {
                ExecuteCommandError::Failed(CommandFailure::Task(
                    TaskCommandFailure::StateUnavailable,
                ))
            })?
        } else {
            None
        };
        let source_plan = if previous.is_none() {
            match (
                &command.action,
                TaskCommand::legacy_plan_id(&command.action),
            ) {
                (crate::session::tasks::command::SessionAction::Execute { selection }, _) => {
                    let store = crate::history::HistoryReader::current(&controller.data_root)
                        .map_err(|_| {
                            ExecuteCommandError::Failed(CommandFailure::Task(
                                TaskCommandFailure::StateUnavailable,
                            ))
                        })?;
                    match selection.plan_id.as_deref().filter(|id| *id != "last") {
                        Some(id) => store.load_plan(id),
                        None => store
                            .list_plan(controller.observer.session_id())
                            .map(|plans| {
                                plans.into_iter().rev().find(|plan| plan.model_revision > 0)
                            }),
                    }
                    .map_err(|_| {
                        ExecuteCommandError::Failed(CommandFailure::Task(
                            TaskCommandFailure::StateUnavailable,
                        ))
                    })?
                }

                (
                    crate::session::tasks::command::SessionAction::RequestChanges { review }
                    | crate::session::tasks::command::SessionAction::CancelPlan { review },
                    _,
                ) => {
                    let selected = review.plan_id.as_deref().or_else(|| {
                        current.as_ref().and_then(|task| match &task.workflow {
                            crate::session::tasks::WorkflowSnapshot::Plan { plan } => {
                                Some(plan.artifact.id.as_str())
                            }
                            crate::session::tasks::WorkflowSnapshot::Implement { execution } => {
                                Some(execution.record.plan_id.as_str())
                            }
                            crate::session::tasks::WorkflowSnapshot::Goal { .. } => None,
                        })
                    });
                    match selected {
                        Some(id) => crate::history::HistoryReader::current(&controller.data_root)
                            .and_then(|store| {
                                store
                                    .load_plan(id)
                                    .map_err(forge_history::StorageError::from)
                            })
                            .map_err(|_| {
                                ExecuteCommandError::Failed(CommandFailure::Task(
                                    TaskCommandFailure::StateUnavailable,
                                ))
                            })?,
                        None => None,
                    }
                }
                (_, Some(plan)) => crate::history::HistoryReader::current(&controller.data_root)
                    .and_then(|store| {
                        store
                            .load_plan(plan)
                            .map_err(forge_history::StorageError::from)
                    })
                    .map_err(|_| {
                        ExecuteCommandError::Failed(CommandFailure::Task(
                            TaskCommandFailure::StateUnavailable,
                        ))
                    })?,
                (_, None) => None,
            }
        } else {
            None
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
            // The command journal stores text. Retry normalization must still work
            // after a selected file changes or disappears.
            let store = crate::history::HistoryReader::current(&controller.data_root)?;
            let session = store
                .load_session(controller.observer.session_id())?
                .context("task session is missing")?;
            let workspace = std::path::Path::new(&session.workspace);
            for (text, selections) in selected {
                let attachments = crate::attachment::resolve_selections(workspace, selections)?;
                if previous.is_none() {
                    crate::attachment::validate_source_references(&attachments)?;
                }
                if !text.is_empty() {
                    text.push_str("\n\n");
                }
                text.push_str(&crate::attachment::format_source_references(&attachments));
            }
            Ok(())
        };
        prepare_sources().map_err(|error| {
            ExecuteCommandError::Failed(CommandFailure::Task(TaskCommandFailure::preparation(
                &error,
            )))
        })?;
        let intent = TaskCommand::from_session_action(
            &action,
            current.as_ref(),
            source_plan.as_ref(),
            previous.as_ref().map(|record| &record.request.command),
        )
        .map_err(|error| ExecuteCommandError::Failed(CommandFailure::Task(error)))?;
        let owned_command = Command::Task(intent);
        controller
            .execute_command(
                CommandRequest {
                    id,
                    command: owned_command.clone(),
                    input_control: crate::session::command::InputControl::AtExecution,
                },
                sink,
            )
            .await
            .map(|result| (owned_command, result))
    }
    .await;
    let (owned_command, result) = match result {
        Ok(result) => result,
        Err(error) => {
            if let Some(request_id) = request_id {
                let response = match &error {
                    ExecuteCommandError::Failed(CommandFailure::Task(
                        TaskCommandFailure::PreparationRefused { stale_paths, .. },
                    )) if !stale_paths.is_empty() => Response::failure_with_details(
                        request_id,
                        error.code(),
                        error.to_string(),
                        crate::protocol::plan::StalePaths {
                            paths: stale_paths.clone(),
                        },
                    )?,
                    ExecuteCommandError::Failed(CommandFailure::Task(
                        TaskCommandFailure::AwaitingAnswer { question_set },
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
            return Err(error.into());
        }
    };
    if let Some(request_id) = request_id {
        let response = controller.command_response(&owned_command, &result)?;
        sink.send_control_response(Response::success(request_id, response)?)
            .await?;
    }
    Ok(())
}

/// Normalize explicit question continuation before the root service chooses execution admission.
pub(super) async fn apply_continuation(
    controller: &SessionControl,
    request: &Request,
    sink: &MessageSender,
) -> Result<bool> {
    if request.method != "session.active.question.continue" {
        return Ok(false);
    }
    let mut intent: ContinueQuestion = request.decode_params()?;
    if intent.operation_id.is_none() {
        intent.operation_id = request
            .decode_params::<OperationIdentity>()
            .ok()
            .and_then(OperationIdentity::id);
    }
    submit_continuation(controller, intent, Some(request.id), sink).await?;
    Ok(true)
}

/// Route legacy resume and continue aliases through one immutable continuation envelope.
async fn apply_legacy_continuation(
    controller: &SessionControl,
    command: &SessionCommand,
    request_id: Option<u64>,
    sink: &MessageSender,
) -> Result<()> {
    let completed_turn = match &command.action {
        crate::session::tasks::command::SessionAction::ReserveContinuation { completed_turn } => {
            completed_turn.clone()
        }
        _ => unreachable!("continuation routing selects explicit continue"),
    };
    submit_continuation(
        controller,
        ContinueQuestion {
            operation_id: Some(command.operation_id.clone()),
            target: None,
            message: None,
            completed_turn,
        },
        request_id,
        sink,
    )
    .await
}

/// Capture once for fresh admission; retries compare caller intent before reading mutable sources.
async fn submit_continuation(
    controller: &SessionControl,
    ingress: ContinueQuestion,
    request_id: Option<u64>,
    sink: &MessageSender,
) -> Result<()> {
    use crate::session::command::{Command, CommandId, CommandRequest, InputControl};
    let id = CommandId::new(
        ingress
            .operation_id
            .clone()
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let previous = controller.executor.command_status(id.clone()).await?;
    let request = if let Some(previous) = previous {
        let Command::ContinueWorkflow(request) = previous.request.command else {
            crate::error::bail!("command identity was reused for a different intent");
        };
        ensure!(
            continuation_matches(&ingress, &request),
            "command identity was reused for a different continuation"
        );
        request
    } else {
        capture_continuation(controller, &ingress)?
    };
    let command = Command::ContinueWorkflow(request);
    let result = controller
        .execute_command(
            CommandRequest {
                id,
                command: command.clone(),
                input_control: InputControl::AtExecution,
            },
            sink,
        )
        .await;
    match result {
        Ok(result) => {
            if let Some(request_id) = request_id {
                sink.send_control_response(Response::success(
                    request_id,
                    controller.command_response(&command, &result)?,
                )?)
                .await?;
            }
        }
        Err(error) => {
            if let Some(request_id) = request_id {
                sink.send_control_response(Response::failure(
                    request_id,
                    error.code(),
                    error.to_string(),
                ))
                .await?;
            } else {
                return Err(error.into());
            }
        }
    }
    Ok(())
}

/// Compare only caller-supplied intent while retaining the original captured authority on retries.
fn continuation_matches(
    ingress: &ContinueQuestion,
    request: &crate::session::command::WorkflowContinuationRequest,
) -> bool {
    use crate::session::command::{QuestionWorkflow, WorkflowContinuationTarget};
    if ingress.message != request.message {
        return false;
    }
    if let Some(completed) = &ingress.completed_turn {
        let WorkflowContinuationTarget::Exchange(selection) = &request.target else {
            return false;
        };
        if selection.completed_turn() != completed {
            return false;
        }
    }
    match (&ingress.target, &request.target) {
        (None, WorkflowContinuationTarget::Plan(_) | WorkflowContinuationTarget::Exchange(_)) => {
            true
        }
        (Some(target), WorkflowContinuationTarget::Questions(selection)) => {
            let matches_owner = match target.owner {
                PlanQuestionOwner::PlanReview => {
                    matches!(selection.workflow, QuestionWorkflow::PlanReview(_))
                }
                PlanQuestionOwner::Plan => {
                    matches!(selection.workflow, QuestionWorkflow::Plan { .. })
                }
                PlanQuestionOwner::Interaction => {
                    matches!(selection.workflow, QuestionWorkflow::Exchange(_))
                }
            };
            let source_id = match &selection.workflow {
                QuestionWorkflow::PlanReview(execution) => execution.source().id().as_str(),
                QuestionWorkflow::Plan { source, .. } => source.id().as_str(),
                QuestionWorkflow::Exchange(exchange) => exchange.id().as_str(),
            };
            matches_owner
                && target.id == source_id
                && target.set_id == selection.questions.id().as_str()
                && target.revision == selection.questions.revision()
        }
        _ => false,
    }
}

/// Bind the current source once while preserving explicit plan, question, and turn constraints.
fn capture_continuation(
    controller: &SessionControl,
    ingress: &ContinueQuestion,
) -> Result<crate::session::command::WorkflowContinuationRequest> {
    use crate::session::command::{
        ExchangeContinuationSelection, PlanExecutionSelection, PlanQuestionSetSelection,
        PlanSelection, QuestionContinuationSelection, QuestionWorkflow, TaskSelection,
        WorkflowContinuationRequest, WorkflowContinuationTarget,
    };
    struct ExchangeSource {
        selection: ExchangeContinuationSelection,
        questions:
            Option<Result<PlanQuestionSetSelection, crate::session::command::TaskCommandFailure>>,
    }
    ensure!(
        ingress
            .message
            .as_ref()
            .is_none_or(|message| !message.trim().is_empty()),
        "continuation message must be nonempty"
    );
    let snapshot = controller.observer.snapshot()?;
    let current = snapshot.session.active_task.as_ref();
    let store = crate::history::HistoryReader::current(&controller.data_root)?;
    let indexed_exchange = |id: &str| -> Result<Option<ExchangeSource>> {
        store.read_snapshot(|| {
            if !store.is_root_exchange(&snapshot.session.id, id)? {
                return Ok(None);
            }
            store
                .load_exchange_metadata(id)?
                .as_ref()
                .map(|exchange| {
                    Ok(ExchangeSource {
                        selection: ExchangeContinuationSelection::capture(exchange, current)?,
                        questions: exchange
                            .elicitation()
                            .map(PlanQuestionSetSelection::capture),
                    })
                })
                .transpose()
        })
    };
    let target = if let Some(target) = &ingress.target {
        let (id, set_id, revision) = (&target.id, &target.set_id, target.revision);
        let (questions, workflow) = match target.owner {
            PlanQuestionOwner::PlanReview => {
                let plan = store
                    .load_plan(id)?
                    .context("selected review plan is missing")?;
                ensure!(
                    plan.session_id == snapshot.session.id,
                    "plan belongs to another session"
                );
                let questions = PlanQuestionSetSelection::capture(
                    plan.review_questions()
                        .context("selected review questions are missing")?,
                )?;
                let execution = PlanExecutionSelection::capture(
                    &plan,
                    current,
                    crate::session::tasks::command::ExecuteSelection {
                        plan_id: Some(id.clone()),
                        ..Default::default()
                    },
                )?;
                (questions, QuestionWorkflow::PlanReview(Box::new(execution)))
            }
            PlanQuestionOwner::Plan => {
                let plan = store.load_plan(id)?.context("selected plan is missing")?;
                let task = current.context("selected plan task is missing")?;
                ensure!(
                    matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan: selected } if selected.artifact.id == *id),
                    "selected plan task changed"
                );
                let questions = PlanQuestionSetSelection::capture(
                    plan.elicitation
                        .as_ref()
                        .context("selected planning questions are missing")?,
                )?;
                (
                    questions,
                    QuestionWorkflow::Plan {
                        source: PlanSelection::capture(&plan)?,
                        task: TaskSelection::capture(task),
                    },
                )
            }
            PlanQuestionOwner::Interaction => {
                let retained;
                let exchange = {
                    retained = indexed_exchange(id)?;
                    retained.as_ref()
                }
                .context("selected question exchange is missing")?;
                let questions = exchange
                    .questions
                    .clone()
                    .context("selected exchange questions are missing")??;
                (
                    questions,
                    QuestionWorkflow::Exchange(exchange.selection.clone()),
                )
            }
        };
        ensure!(
            questions.id().as_str() == set_id && questions.revision() == revision,
            "selected question set changed"
        );
        WorkflowContinuationTarget::Questions(QuestionContinuationSelection {
            questions,
            workflow,
        })
    } else if let Some(crate::session::tasks::WorkflowSnapshot::Plan { plan }) =
        current.map(|task| &task.workflow)
        && matches!(
            plan.artifact.state,
            crate::session::planning::PlanState::AwaitingReview
                | crate::session::planning::PlanState::Accepted
        )
    {
        WorkflowContinuationTarget::Plan(Box::new(PlanExecutionSelection::capture(
            &plan.artifact,
            current,
            Default::default(),
        )?))
    } else {
        crate::error::bail!("Continue requires a question target or a plan awaiting review");
    };
    Ok(WorkflowContinuationRequest {
        target,
        message: ingress.message.clone(),
    })
}

/// Identify the direct document edits owned by the task command FIFO.
pub(super) fn is_plan_edit_method(method: &str) -> bool {
    matches!(
        method,
        "session.active.plan.entity.rename"
            | "session.active.plan.test.delete"
            | "session.active.plan.check.update"
    )
}

/// Normalize a direct review edit and retain its selected source before command admission.
pub(super) async fn apply_plan_edit(
    controller: &SessionControl,
    request: &Request,
    sink: &MessageSender,
) -> Result<()> {
    apply_plan_edit_inner(controller, request, sink, None).await
}

/// Execute direct plan edits and optionally refresh the existing read-only review projection.
pub(super) async fn apply_plan_edit_review(
    controller: &SessionControl,
    request: &Request,
    sink: &MessageSender,
    syntax: &Arc<SourceAnalysis>,
) -> Result<bool> {
    if !is_plan_edit_method(&request.method) {
        return Ok(false);
    }
    apply_plan_edit_inner(controller, request, sink, Some(syntax)).await?;
    Ok(true)
}

/// Preserve the edit's durable result independently of an optional presentation refresh.
async fn apply_plan_edit_inner(
    controller: &SessionControl,
    request: &Request,
    sink: &MessageSender,
    syntax: Option<&Arc<SourceAnalysis>>,
) -> Result<()> {
    use crate::session::command::{
        Command, CommandId, CommandRequest, InputControl, PlanEdit, TaskCommand,
    };
    let intent = decode_plan_edit(request)?;
    let id = CommandId::new(
        request
            .decode_params::<OperationIdentity>()
            .ok()
            .and_then(OperationIdentity::id)
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let previous = controller.executor.command_status(id.clone()).await?;
    let edit = if let Some(previous) = previous {
        let Command::Task(TaskCommand::EditPlan(edit)) = previous.request.command else {
            crate::error::bail!("command identity was reused for a different edit");
        };
        ensure!(
            edit.request() == &intent,
            "command identity was reused for a different edit"
        );
        edit
    } else {
        let plan = crate::history::HistoryReader::current(&controller.data_root)?
            .load_plan(intent.plan.as_str())?
            .context("selected plan is missing")?;
        ensure!(
            plan.session_id == controller.observer.session_id(),
            "plan belongs to another session"
        );
        let current = controller.task_controller.current()?;
        PlanEdit::capture(&plan, current.as_ref(), intent)?
    };
    let command = Command::Task(TaskCommand::EditPlan(edit));
    match controller
        .execute_command(
            CommandRequest {
                id,
                command: command.clone(),
                input_control: InputControl::AtExecution,
            },
            sink,
        )
        .await
    {
        Ok(result) => {
            use super::command::ReviewRefresh;
            #[derive(Deserialize)]
            struct ReviewPresentation {
                #[serde(default, deserialize_with = "supplied")]
                review_document: Option<forge_buffer::identity::DocumentId>,
            }
            let refresh = if let Some(syntax) = syntax
                && let Some(document) = request
                    .decode_params::<ReviewPresentation>()?
                    .review_document
            {
                match refresh_edited_review(controller, &result, &document, syntax).await {
                    Ok(review) => ReviewRefresh::Updated {
                        review: Box::new(review),
                    },
                    Err(error) => ReviewRefresh::Reload {
                        review_reload_required: true,
                        review_error: Some(format!(
                            "Plan changed, but the open review could not update: {error:#}"
                        )),
                    },
                }
            } else {
                ReviewRefresh::Reload {
                    review_reload_required: true,
                    review_error: None,
                }
            };
            let response = controller.command_response_with_review(&command, &result, refresh)?;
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

#[derive(serde::Serialize)]
struct ReviewRetry<'a> {
    plan_id: &'a crate::session::command::PlanId,
    expected_version: Option<u64>,
    digest: Option<&'a str>,
    #[serde(flatten)]
    change: ReviewChange<'a>,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum ReviewChange<'a> {
    RenameSymbol {
        symbol: &'a str,
        name: &'a str,
    },
    RenameEntity {
        entity_name: &'a str,
        name: &'a str,
    },
    DeleteTests {
        tests: &'a [crate::session::planning::PlanTestSelection],
    },
    UpdateChecks {
        #[serde(skip_serializing_if = "Option::is_none")]
        invocations: Option<&'a [forge_protocol::checks::Invocation]>,
        enabled: &'a std::collections::BTreeMap<String, bool>,
        test_scopes:
            &'a std::collections::BTreeMap<String, crate::session::planning::PlanTestScope>,
        tests: &'a [crate::session::planning::PlanTestSelection],
    },
}

/// Parse the legacy RPC vocabulary only at its transport boundary.
fn decode_plan_edit(request: &Request) -> Result<crate::session::command::PlanEditRequest> {
    use crate::session::command::{PlanEditChange, PlanEditRequest, PlanEntitySelection, PlanId};
    #[derive(serde::Deserialize)]
    struct Fields {
        plan_id: String,
        expected_version: Option<u64>,
        digest: Option<String>,
        symbol: Option<String>,
        entity_name: Option<String>,
        name: Option<String>,
        #[serde(default)]
        tests: Vec<crate::session::planning::PlanTestSelection>,
        invocations: Option<Vec<forge_protocol::checks::Invocation>>,
        #[serde(default)]
        enabled: std::collections::BTreeMap<String, bool>,
        #[serde(default)]
        test_scopes: std::collections::BTreeMap<String, crate::session::planning::PlanTestScope>,
    }
    let Fields {
        plan_id,
        expected_version,
        digest,
        symbol,
        entity_name,
        name,
        tests,
        invocations,
        enabled,
        test_scopes,
    } = request.decode_params()?;
    let change = match request.method.as_str() {
        "session.active.plan.entity.rename" => PlanEditChange::RenameEntity {
            target: match symbol {
                Some(symbol) => PlanEntitySelection::Symbol(symbol),
                None => PlanEntitySelection::AddedEntity(
                    entity_name.context("entity_name is required")?,
                ),
            },
            name: name.context("new entity name is required")?,
        },
        "session.active.plan.test.delete" => PlanEditChange::DeleteTests { tests },
        "session.active.plan.check.update" => PlanEditChange::UpdateChecks {
            invocations,
            enabled,
            test_scopes,
            tests,
        },
        _ => crate::error::bail!("unsupported plan edit method"),
    };
    Ok(PlanEditRequest {
        plan: PlanId::new(plan_id)?,
        expected_version,
        digest,
        change,
    })
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum RetainedReview<'a> {
    Execution(&'a crate::session::tasks::command::ExecuteSelection),
    Review(crate::session::tasks::command::PlanReviewRequest),
    Edit(ReviewRetry<'a>),
}

/// Rehydrate an identified review retry from its original intent before reading or saving UI documents.
async fn normalize_review_retry(
    controller: &SessionControl,
    request: &mut Request,
) -> Result<bool> {
    use crate::session::command::{
        Command, CommandId, PlanEditChange, PlanEntitySelection, TaskCommand,
    };
    let Some(id) = request
        .decode_params::<OperationIdentity>()
        .ok()
        .and_then(OperationIdentity::id)
    else {
        return Ok(false);
    };
    let Some(record) = controller
        .executor
        .command_status(CommandId::new(id)?)
        .await?
    else {
        return Ok(false);
    };
    let (method, original) = match &record.request.command {
        Command::Task(TaskCommand::ExecutePlan(selection)) => (
            "session.active.plan.accept",
            RetainedReview::Execution(selection.request()),
        ),
        Command::Task(TaskCommand::RequestPlanChanges(selection)) => (
            "session.active.plan.changes.request",
            RetainedReview::Review(selection.selection().request()),
        ),
        Command::Task(TaskCommand::CancelPlan(selection)) => (
            "session.active.plan.cancel",
            RetainedReview::Review(selection.selection().request()),
        ),
        Command::Task(TaskCommand::EditPlan(edit)) => {
            let intent = edit.request();
            let (method, change) = match &intent.change {
                PlanEditChange::RenameEntity { target, name } => {
                    let change = match target {
                        PlanEntitySelection::Symbol(symbol) => {
                            ReviewChange::RenameSymbol { symbol, name }
                        }
                        PlanEntitySelection::AddedEntity(entity_name) => {
                            ReviewChange::RenameEntity { entity_name, name }
                        }
                    };
                    ("session.active.plan.entity.rename", change)
                }
                PlanEditChange::DeleteTests { tests } => (
                    "session.active.plan.test.delete",
                    ReviewChange::DeleteTests { tests },
                ),
                PlanEditChange::UpdateChecks {
                    invocations,
                    enabled,
                    test_scopes,
                    tests,
                } => (
                    "session.active.plan.check.update",
                    ReviewChange::UpdateChecks {
                        invocations: invocations.as_deref(),
                        enabled,
                        test_scopes,
                        tests,
                    },
                ),
            };
            (
                method,
                RetainedReview::Edit(ReviewRetry {
                    plan_id: &intent.plan,
                    expected_version: intent.expected_version,
                    digest: intent.digest.as_deref(),
                    change,
                }),
            )
        }
        _ => crate::error::bail!("command identity was reused for a different intent"),
    };
    ensure!(
        request.method == method
            || (method == "session.active.plan.accept"
                && request.method == "session.active.command.apply"
                && requested_action(request) == Some("execute")),
        "command identity was reused for a different review action"
    );
    let ReviewRequest { review } = request
        .decode_params()
        .context("review request requires an object")?;
    detach_review(request);
    discard_review_draft(request);
    bind_review(
        request,
        ReviewedCommand {
            selection: original,
            review_document: review.map(|presentation| presentation.document),
        },
        ReviewSource::Retained,
    )?;
    Ok(true)
}

/// Rebuild only the retained edit revision; a newer plan cannot be reported as its completion.
async fn refresh_edited_review(
    controller: &SessionControl,
    result: &crate::session::command::CommandResult,
    document: &forge_buffer::identity::DocumentId,
    syntax: &Arc<SourceAnalysis>,
) -> Result<forge_plan_review::review_document::ReviewDelivery> {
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
        let current = crate::history::HistoryReader::current(&controller.data_root)?
            .load_plan(&plan.id)?
            .context("edited plan is missing")?;
        selected.validate(&current)?;
        Ok(())
    };
    validate()?;
    let source = controller.observer.capture_plan_review(
        &plan.id,
        plan.review_digest
            .as_deref()
            .context("edited plan has no review digest")?,
    )?;
    let mut source =
        crate::session::planning::review_source::EditableReviewSource::try_from(source)?;
    let expected_version = controller
        .plan_review
        .prepare_update(document, &mut source)?;
    analyze_plan_source(&mut source, syntax, &validate).await?;
    validate()?;
    controller
        .plan_review
        .update(document, source, expected_version)
        .map_err(crate::HarnessError::from)
}

/// A draft belongs to the open review document, never to the retained command intent.
#[derive(Deserialize)]
struct ReviewRequest {
    #[serde(default, deserialize_with = "supplied")]
    review: Option<forge_buffer::input::DocumentInput>,
}

#[derive(serde::Serialize)]
struct ReviewedCommand<Review> {
    #[serde(skip_serializing_if = "Option::is_none")]
    review_document: Option<forge_buffer::identity::DocumentId>,
    #[serde(flatten)]
    selection: Review,
}

/// Resolve retries before reading or saving an open review.
pub(super) async fn normalize_review(
    controller: &SessionControl,
    request: &mut Request,
    method: RuntimeMethod,
    reviewed_execute: bool,
) -> Result<()> {
    if normalize_review_retry(controller, request).await? {
        return Ok(());
    }
    let ReviewRequest { review } = request
        .decode_params()
        .context("plan review submission requires an object")?;
    detach_review(request);
    let Some(input) = review else {
        return Ok(());
    };
    save_review_draft(controller, request, &input.document)?;
    let review_document = matches!(
        method,
        RuntimeMethod::SessionPlanEntityRename
            | RuntimeMethod::SessionPlanTestDelete
            | RuntimeMethod::SessionPlanCheckUpdate
    )
    .then(|| input.document.clone());
    let captured = controller.plan_review.submission(input)?;
    let source = ReviewSource::Editor;
    if reviewed_execute {
        #[derive(serde::Serialize)]
        struct ReviewedPlan {
            plan_id: String,
            digest: String,
        }
        return bind_review(
            request,
            ReviewedCommand {
                review_document,
                selection: ReviewedPlan {
                    plan_id: captured.plan_id,
                    digest: captured.digest,
                },
            },
            source,
        );
    }
    bind_review(
        request,
        ReviewedCommand {
            review_document,
            selection: captured,
        },
        source,
    )
}

fn save_review_draft(
    controller: &SessionControl,
    request: &mut Request,
    document: &forge_buffer::identity::DocumentId,
) -> Result<()> {
    #[derive(Deserialize)]
    struct Draft {
        #[serde(default, deserialize_with = "supplied")]
        draft_annotation: Option<Vec<crate::session::planning::ReviewAnnotation>>,
        #[serde(default, deserialize_with = "advisory")]
        draft_source_digest: Option<String>,
    }
    let draft: Draft = request.decode_params()?;
    let Some(annotation) = draft.draft_annotation else {
        return Ok(());
    };
    let digest = draft
        .draft_source_digest
        .context("plan annotation capture requires its saved source digest")?;
    controller
        .plan_review
        .save_annotations(document, &digest, annotation)?;
    discard_review_draft(request);
    Ok(())
}

/// Choose precedence when combining captured review data with explicit arguments.
enum ReviewSource {
    Editor,
    Retained,
}

/// Open editor state never belongs to the normalized command.
fn detach_review(request: &mut Request) {
    if let Some(fields) = request.params.as_object_mut() {
        fields.remove("review");
        fields.remove("review_document");
    }
}

/// Discard annotations only after saving them or finding an existing admission.
fn discard_review_draft(request: &mut Request) {
    if let Some(fields) = request.params.as_object_mut() {
        fields.remove("draft_annotation");
        fields.remove("draft_source_digest");
    }
}

/// A fresh editor selection supersedes caller hints. On retry explicit arguments
/// take precedence so the owner can reject conflicts with the retained selection.
fn bind_review(
    request: &mut Request,
    selection: impl serde::Serialize,
    source: ReviewSource,
) -> Result<()> {
    let Value::Object(mut captured) = serde_json::to_value(selection)? else {
        crate::error::bail!("review selection must be an object");
    };
    let fields = request.params.as_object_mut().ok_or_else(|| {
        <serde_json::Error as serde::de::Error>::custom("review request requires an object")
    })?;
    match source {
        ReviewSource::Editor => fields.append(&mut captured),
        ReviewSource::Retained => {
            captured.append(fields);
            *fields = captured;
        }
    }
    Ok(())
}
