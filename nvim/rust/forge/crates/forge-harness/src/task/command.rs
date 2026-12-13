use std::collections::BTreeMap;

use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

use crate::protocol::RuntimeMethod;
use forge_protocol::message::Request;

#[derive(Clone, Debug, Serialize)]
pub struct SessionCommand {
    pub(crate) operation_id: String,
    #[serde(flatten)]
    pub(crate) action: SessionAction,
    #[serde(rename = "_command_response")]
    pub(crate) response: CommandResponse,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) display_text: Option<String>,
    #[serde(rename = "_command", skip_serializing_if = "Option::is_none")]
    pub(crate) command: Option<crate::command::CommandIdentity>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) attachments: Option<Vec<crate::attachment::AttachmentSelection>>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum CommandResponse {
    #[default]
    Receipt,
    Snapshot,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "action")]
pub(crate) enum SessionAction {
    #[serde(rename = "goal")]
    NewGoal { text: String },
    #[serde(rename = "plan")]
    NewPlan { text: String },
    /// Change acceptance policy without replacing or interrupting the task.
    #[serde(rename = "plan_accept")]
    PlanAccept { enabled: bool },
    #[serde(rename = "execute")]
    Execute {
        #[serde(flatten)]
        selection: ExecuteSelection,
    },
    #[serde(rename = "attach_plan")]
    Attach { plan_id: String },
    #[serde(rename = "fork")]
    Fork { plan_id: String },
    #[serde(rename = "replan")]
    Replan { plan_id: String, revision: u32 },
    #[serde(rename = "pause")]
    Pause,
    #[serde(rename = "resume")]
    Resume {
        #[serde(flatten)]
        request: ResumeRequest,
    },
    #[serde(rename = "clear")]
    Clear,
    #[serde(rename = "continue")]
    ReserveContinuation {
        #[serde(
            default,
            alias = "completed_turn_id",
            alias = "source",
            skip_serializing_if = "Option::is_none"
        )]
        completed_turn: Option<crate::task::TaskTurnId>,
    },
    #[serde(rename = "request_changes")]
    RequestChanges {
        #[serde(flatten)]
        review: PlanReviewRequest,
    },
    #[serde(rename = "cancel_plan")]
    CancelPlan {
        #[serde(flatten)]
        review: PlanReviewRequest,
    },
}

/// Carry the editor's open review through command normalization until the service
/// captures its immutable plan selection and saves any draft annotations.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ReviewMetadata {
    #[serde(
        default,
        deserialize_with = "specified",
        skip_serializing_if = "Option::is_none"
    )]
    review: Option<Box<forge_buffer::input::DocumentInput>>,
    #[serde(
        default,
        deserialize_with = "specified",
        skip_serializing_if = "Option::is_none"
    )]
    draft_annotation: Option<Vec<crate::plan::ReviewAnnotation>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    draft_source_digest: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ExecuteSelection {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub plan_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub digest: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub saved_source_digest: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub approval_mode: Option<crate::session::ApprovalMode>,
    #[serde(default, alias = "executor", skip_serializing_if = "Option::is_none")]
    pub plan_executor: Option<crate::session::PlanExecutor>,
    #[serde(default, alias = "compact", skip_serializing_if = "Option::is_none")]
    pub plan_compact: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub comment: Option<String>,
    /// Ordered source selections for the overall decision comment.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<crate::attachment::AttachmentSelection>,
    /// Retain inline review feedback for revision before execution admission.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<crate::plan::PlanAnnotationInput>,
    /// Capture the editor selection before the command owner validates execution.
    #[serde(flatten)]
    pub metadata: ReviewMetadata,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct PlanReviewRequest {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub plan_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub digest: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub saved_source_digest: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub approval_mode: Option<crate::session::ApprovalMode>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub comment: Option<String>,
    /// Ordered source selections for the overall decision comment.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<crate::attachment::AttachmentSelection>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<crate::plan::PlanAnnotationInput>,
    #[serde(flatten)]
    pub metadata: ReviewSubmission,
}

/// Keep editor input through command normalization until the service captures it.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ReviewSubmission {
    #[serde(flatten)]
    editor: ReviewMetadata,
    #[serde(flatten, skip_serializing)]
    unsupported: BTreeMap<String, serde::de::IgnoredAny>,
}

impl ReviewSubmission {
    pub(crate) fn is_empty(&self) -> bool {
        self.editor == ReviewMetadata::default() && self.unsupported.is_empty()
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(crate) struct ResumeRequest {
    #[serde(default, alias = "text", skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lifecycle: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub continuation: Option<String>,
    /// Only unsupported field names matter for admission.
    #[serde(flatten, skip_serializing)]
    pub metadata: BTreeMap<String, serde::de::IgnoredAny>,
}

/// A committed command can still report that its interrupted invocation failed to resume.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum CommandCompletionState {
    Completed,
    Failed { error: String, error_code: String },
}

#[derive(Debug, Deserialize)]
pub struct TaskReceipt {
    pub id: String,
    #[serde(flatten)]
    pub state: CommandCompletionState,
}

impl forge_protocol::RpcRequest for SessionCommand {
    const METHOD: &'static str = "session.active.command.apply";
    type Response = TaskReceipt;
}

#[derive(Deserialize, Default)]
struct CommandParameters<T> {
    operation_id: Option<String>,
    #[serde(rename = "_command")]
    command: Option<crate::command::CommandIdentity>,
    #[serde(default, rename = "_command_response", deserialize_with = "specified")]
    response: Option<CommandResponse>,
    display_text: Option<String>,
    #[serde(rename = "action")]
    _action: Option<serde::de::IgnoredAny>,
    #[serde(flatten)]
    payload: T,
}

impl<T: serde::de::DeserializeOwned + Default> CommandParameters<T> {
    fn parse(request: &Request) -> Result<Self> {
        Ok(request.decode_params::<Option<Self>>()?.unwrap_or_default())
    }
}

#[derive(Deserialize, Default)]
struct TaskObjective {
    text: Option<String>,
    objective: Option<String>,
    #[serde(default, deserialize_with = "specified")]
    attachments: Option<Vec<crate::attachment::AttachmentSelection>>,
}

// Only omission selects a default. Explicit null is an invalid command option.
fn specified<'de, T: Deserialize<'de>, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

impl SessionCommand {
    fn new(operation_id: impl Into<String>, action: SessionAction) -> Self {
        Self {
            operation_id: operation_id.into(),
            action,
            response: CommandResponse::Receipt,
            display_text: None,
            command: None,
            attachments: None,
        }
    }

    pub fn goal(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self::new(id, SessionAction::NewGoal { text: text.into() })
    }

    pub fn plan(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self::new(id, SessionAction::NewPlan { text: text.into() })
    }

    pub fn pause(id: impl Into<String>) -> Self {
        Self::new(id, SessionAction::Pause)
    }

    pub fn resume(id: impl Into<String>) -> Self {
        Self::new(
            id,
            SessionAction::Resume {
                request: ResumeRequest::default(),
            },
        )
    }

    pub fn clear(id: impl Into<String>) -> Self {
        Self::new(id, SessionAction::Clear)
    }

    pub fn automatic_acceptance(id: impl Into<String>, enabled: bool) -> Self {
        Self::new(id, SessionAction::PlanAccept { enabled })
    }

    pub fn fork(id: impl Into<String>, plan_id: impl Into<String>) -> Self {
        Self::new(
            id,
            SessionAction::Fork {
                plan_id: plan_id.into(),
            },
        )
    }

    pub fn execute(id: impl Into<String>, selection: ExecuteSelection) -> Self {
        Self::new(id, SessionAction::Execute { selection })
    }

    pub fn request_changes(id: impl Into<String>, review: PlanReviewRequest) -> Self {
        let mut command = Self::new(id, SessionAction::RequestChanges { review });
        command.response = CommandResponse::Snapshot;
        command
    }

    /// Get the acceptance a reviewer already decided for the submission now in review.
    ///
    /// An acceptance recorded while the task was paused, or one that first sent saved comments
    /// back for revision, runs once the task can act on it, with the decision the reviewer
    /// already made. A refused acceptance clears the record, so it never runs twice.
    pub(crate) fn recorded_acceptance(task: &super::Task) -> Option<&ExecuteSelection> {
        let super::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return None;
        };
        if plan.paused || plan.artifact.state != crate::plan::PlanState::AwaitingReview {
            return None;
        }
        plan.artifact
            .review
            .as_ref()
            .and_then(|review| review.execution_request.as_ref())
            .filter(|request| request.approval_mode.is_some())
    }

    /// Reconstruct an explicit reviewer's recorded decision for delivery.
    pub(crate) fn recorded_acceptance_command(task: &super::Task) -> Option<Self> {
        let super::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return None;
        };
        let request = Self::recorded_acceptance(task)?;
        Some(Self {
            operation_id: format!(
                "recorded-acceptance:{}:{}:{}",
                plan.artifact.id, plan.artifact.user_revision, plan.artifact.model_revision
            ),
            action: SessionAction::Execute {
                selection: request.clone(),
            },
            response: CommandResponse::Snapshot,
            display_text: None,
            command: None,
            attachments: None,
        })
    }

    /// Decode a task operation from its structured RPC parameters.
    pub(crate) fn parse_request(request: &Request) -> Result<Option<Self>> {
        #[derive(Clone, Copy, Deserialize)]
        #[serde(rename_all = "snake_case")]
        enum Route {
            Goal,
            Plan,
            Pause,
            Resume,
            Clear,
            Execute,
            RequestChanges,
            CancelPlan,
            #[serde(
                rename = "plan_accept",
                alias = "attach_plan",
                alias = "fork",
                alias = "replan",
                alias = "continue"
            )]
            Task,
            #[serde(other)]
            Other,
        }
        #[derive(Deserialize)]
        struct ActionName<'a> {
            action: &'a str,
        }
        let Ok(method) = RuntimeMethod::decode(&request.method) else {
            return Ok(None);
        };
        let action = match method {
            RuntimeMethod::SessionCommandApply => {
                let action = request
                    .decode_params::<ActionName>()
                    .context("task action is required")?
                    .action;
                Route::deserialize(
                    serde::de::value::StrDeserializer::<serde::de::value::Error>::new(action),
                )?
            }
            RuntimeMethod::SessionGoalSet => Route::Goal,
            RuntimeMethod::SessionGoalPause => Route::Pause,
            RuntimeMethod::SessionGoalResume => Route::Resume,
            RuntimeMethod::SessionGoalClear => Route::Clear,
            RuntimeMethod::SessionPlanAccept => Route::Execute,
            RuntimeMethod::SessionPlanChangesRequest => Route::RequestChanges,
            RuntimeMethod::SessionPlanCancel => Route::CancelPlan,
            _ => return Ok(None),
        };
        let default_response = if method == RuntimeMethod::SessionPlanAccept
            || matches!(action, Route::RequestChanges | Route::CancelPlan)
        {
            CommandResponse::Snapshot
        } else {
            CommandResponse::Receipt
        };
        let command = match action {
            Route::Execute => {
                let fields = CommandParameters::<ExecuteSelection>::parse(request)?;
                fields.into_command(default_response, |mut selection| {
                    if selection.plan_id.as_deref() == Some("last") {
                        selection.plan_id = None;
                    }
                    SessionAction::Execute { selection }
                })
            }
            Route::RequestChanges | Route::CancelPlan => {
                let fields = CommandParameters::<PlanReviewRequest>::parse(request)?;
                fields.into_command(default_response, |review| {
                    if matches!(action, Route::RequestChanges) {
                        SessionAction::RequestChanges { review }
                    } else {
                        SessionAction::CancelPlan { review }
                    }
                })
            }
            Route::Resume => CommandParameters::<ResumeRequest>::parse(request)?
                .into_command(default_response, |request| SessionAction::Resume {
                    request,
                }),
            Route::Goal | Route::Plan => {
                let mut fields = CommandParameters::<TaskObjective>::parse(request)?;
                let attachments = fields.payload.attachments.take();
                let mut command = fields.into_command(default_response, |payload| {
                    if matches!(action, Route::Goal) {
                        SessionAction::NewGoal {
                            text: payload.text.or(payload.objective).unwrap_or_default(),
                        }
                    } else {
                        SessionAction::NewPlan {
                            text: payload.text.unwrap_or_default(),
                        }
                    }
                });
                command.attachments = attachments;
                command
            }
            Route::Pause | Route::Clear | Route::Task => {
                #[derive(Deserialize, Default)]
                struct Empty {}
                let fields = CommandParameters::<Empty>::parse(request)?;
                let action = match action {
                    Route::Pause => SessionAction::Pause,
                    Route::Clear => SessionAction::Clear,
                    _ => request.decode_params()?,
                };
                fields.into_command(default_response, |_| action)
            }
            Route::Other => return Ok(None),
        };
        command.action.validate()?;
        Ok(Some(command))
    }

    pub(crate) fn to_request(&self, request_id: u64) -> Result<Request> {
        Ok(Request::new(request_id, self.action.method(), self)?)
    }
}

impl SessionAction {
    pub(crate) fn name(&self) -> &'static str {
        match self {
            Self::NewGoal { .. } => "goal",
            Self::NewPlan { .. } => "plan",
            Self::PlanAccept { .. } => "plan_accept",
            Self::Execute { .. } => "execute",
            Self::Attach { .. } => "attach_plan",
            Self::Fork { .. } => "fork",
            Self::Replan { .. } => "replan",
            Self::Pause => "pause",
            Self::Resume { .. } => "resume",
            Self::Clear => "clear",
            Self::ReserveContinuation { .. } => "continue",
            Self::RequestChanges { .. } => "request_changes",
            Self::CancelPlan { .. } => "cancel_plan",
        }
    }

    /// Report the committed review outcome rather than the requested acceptance action.
    pub(crate) fn event_name(
        &self,
        lifecycle: Option<crate::plan::PlanLifecycleKind>,
    ) -> Option<forge_protocol::contract::SessionEventName> {
        use forge_protocol::contract::SessionEventName;
        if lifecycle == Some(crate::plan::PlanLifecycleKind::ChangesRequested) {
            return Some(SessionEventName::PlanChangesRequested);
        }
        match self {
            Self::RequestChanges { .. } => Some(SessionEventName::PlanChangesRequested),
            Self::CancelPlan { .. } => Some(SessionEventName::PlanCancelled),
            Self::Execute { .. } => Some(SessionEventName::PlanAccepted),
            _ => None,
        }
    }

    fn method(&self) -> &'static str {
        match self {
            Self::RequestChanges { .. } => "session.active.plan.changes.request",
            Self::CancelPlan { .. } => "session.active.plan.cancel",
            _ => "session.active.command.apply",
        }
    }

    fn validate(&self) -> Result<()> {
        match self {
            Self::NewGoal { text } | Self::NewPlan { text } => {
                ensure!(!text.trim().is_empty(), "task objective is required")
            }
            Self::Attach { plan_id } | Self::Fork { plan_id } => {
                ensure!(!plan_id.trim().is_empty(), "plan identity is required")
            }
            Self::Replan { plan_id, revision } => ensure!(
                !plan_id.trim().is_empty() && *revision > 0,
                "replan requires a plan identity and positive selected revision"
            ),
            _ => {}
        }
        Ok(())
    }
}

impl<T> CommandParameters<T> {
    fn into_command(
        self,
        default_response: CommandResponse,
        action: impl FnOnce(T) -> SessionAction,
    ) -> SessionCommand {
        let operation_id = self
            .operation_id
            .or_else(|| self.command.as_ref().map(|command| command.id.clone()))
            .filter(|id| !id.is_empty())
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
        SessionCommand {
            operation_id,
            action: action(self.payload),
            response: self.response.unwrap_or(default_response),
            display_text: self.display_text,
            command: self.command,
            attachments: None,
        }
    }
}
