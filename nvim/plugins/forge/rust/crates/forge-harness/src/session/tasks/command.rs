use crate::error::{Result, ensure};
use crate::task::{ExecuteSelection, ReviewMetadata, specified};
use serde::{Deserialize, Serialize};

use forge_protocol::message::Request;

#[derive(Clone, Debug, Serialize)]
pub struct SessionCommand {
    pub(crate) operation_id: String,
    #[serde(flatten)]
    pub(crate) action: SessionAction,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) display_text: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) attachments: Option<Vec<crate::attachment::AttachmentSelection>>,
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
    #[serde(rename = "pause")]
    Pause,
    #[serde(rename = "resume")]
    Resume {
        #[serde(flatten)]
        request: ResumeRequest,
    },
    #[serde(rename = "clear")]
    Clear,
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

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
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
    pub metadata: ReviewMetadata,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(crate) struct ResumeRequest {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) message: Option<String>,
}

/// A committed command can still report that its interrupted invocation failed to resume.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum TaskCommandStatus {
    Completed,
    Failed { error: String, error_code: String },
}

#[derive(Debug, Deserialize)]
pub struct TaskReceipt {
    pub id: String,
    #[serde(flatten)]
    pub state: TaskCommandStatus,
}

impl forge_protocol::RpcRequest for SessionCommand {
    const METHOD: &'static str = "session.active.command.apply";
    type Response = TaskReceipt;
}

#[derive(Deserialize, Default)]
struct CommandParameters<T> {
    operation_id: Option<String>,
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

impl SessionCommand {
    pub fn goal(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self {
            operation_id: id.into(),
            action: SessionAction::NewGoal { text: text.into() },
            display_text: None,
            attachments: None,
        }
    }

    /// Get the acceptance a reviewer already decided for the submission now in review.
    ///
    /// An acceptance recorded while the task was paused, or one that first sent saved comments
    /// back for revision, runs once the task can act on it, with the decision the reviewer
    /// already made. A refused acceptance clears the record, so it never runs twice.
    pub(crate) fn recorded_acceptance(task: &crate::task::Task) -> Option<&ExecuteSelection> {
        let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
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
    pub(crate) fn recorded_acceptance_command(task: &crate::task::Task) -> Option<Self> {
        let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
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
            display_text: None,
            attachments: None,
        })
    }

    /// Decode the payload using the action selected at admission.
    pub(crate) fn parse_request(request: &Request, action: TaskRoute) -> Result<Self> {
        let command = match action {
            TaskRoute::Execute => {
                let fields = CommandParameters::<ExecuteSelection>::parse(request)?;
                fields.into_command(|selection| SessionAction::Execute { selection })
            }
            TaskRoute::RequestChanges | TaskRoute::CancelPlan => {
                let fields = CommandParameters::<PlanReviewRequest>::parse(request)?;
                fields.into_command(|review| {
                    if matches!(action, TaskRoute::RequestChanges) {
                        SessionAction::RequestChanges { review }
                    } else {
                        SessionAction::CancelPlan { review }
                    }
                })
            }
            TaskRoute::Resume => CommandParameters::<ResumeRequest>::parse(request)?
                .into_command(|request| SessionAction::Resume { request }),
            TaskRoute::Goal | TaskRoute::Plan => {
                let mut fields = CommandParameters::<TaskObjective>::parse(request)?;
                let attachments = fields.payload.attachments.take();
                let mut command = fields.into_command(|payload| {
                    if matches!(action, TaskRoute::Goal) {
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
            TaskRoute::Pause
            | TaskRoute::Clear
            | TaskRoute::PlanAccept
            | TaskRoute::AttachPlan
            | TaskRoute::Fork => {
                #[derive(Deserialize, Default)]
                struct Empty {}
                let fields = CommandParameters::<Empty>::parse(request)?;
                let action = match action {
                    TaskRoute::Pause => SessionAction::Pause,
                    TaskRoute::Clear => SessionAction::Clear,
                    _ => request.decode_params()?,
                };
                fields.into_command(|_| action)
            }
            TaskRoute::Other => unreachable!("unclassified task command"),
        };
        command.action.validate()?;
        Ok(command)
    }
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum TaskRoute {
    Goal,
    Plan,
    Pause,
    Resume,
    Clear,
    Execute,
    RequestChanges,
    CancelPlan,
    PlanAccept,
    AttachPlan,
    Fork,
    #[serde(other)]
    Other,
}

impl SessionAction {
    fn validate(&self) -> Result<()> {
        match self {
            Self::NewGoal { text } | Self::NewPlan { text } => {
                ensure!(!text.trim().is_empty(), "task objective is required")
            }
            Self::Attach { plan_id } | Self::Fork { plan_id } => {
                ensure!(!plan_id.trim().is_empty(), "plan identity is required")
            }
            _ => {}
        }
        Ok(())
    }
}

impl<T> CommandParameters<T> {
    fn into_command(self, action: impl FnOnce(T) -> SessionAction) -> SessionCommand {
        let operation_id = self
            .operation_id
            .filter(|id| !id.is_empty())
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
        SessionCommand {
            operation_id,
            action: action(self.payload),
            display_text: self.display_text,
            attachments: None,
        }
    }
}
