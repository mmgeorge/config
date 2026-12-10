use std::collections::BTreeMap;

use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

use forge_protocol::message::Request;

#[derive(Clone, Debug)]
pub(crate) struct SessionCommand {
    pub operation_id: String,
    pub action: SessionAction,
    pub response: CommandResponse,
    pub display_text: Option<String>,
    pub metadata: BTreeMap<String, Value>,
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

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ExecuteSelection {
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
    #[serde(flatten)]
    pub metadata: BTreeMap<String, Value>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(crate) struct PlanReviewRequest {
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
    pub metadata: BTreeMap<String, Value>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(crate) struct ResumeRequest {
    #[serde(default, alias = "text", skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lifecycle: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub continuation: Option<String>,
    #[serde(flatten)]
    pub metadata: BTreeMap<String, Value>,
}

impl SessionCommand {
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
            metadata: BTreeMap::new(),
        })
    }

    /// Decode a task operation from its structured RPC parameters.
    pub(crate) fn parse_request(request: &Request) -> Result<Option<Self>> {
        let action = match request.method.as_str() {
            "session.active.command.apply" => request.params["action"]
                .as_str()
                .context("task action is required")?,
            "session.active.goal.set" => "goal",
            "session.active.goal.pause" => "pause",
            "session.active.goal.resume" => "resume",
            "session.active.goal.clear" => "clear",
            "session.active.plan.accept" => "execute",
            "session.active.plan.changes.request" => "request_changes",
            "session.active.plan.cancel" => "cancel_plan",
            _ => return Ok(None),
        };
        if !matches!(
            action,
            "goal"
                | "plan"
                | "plan_accept"
                | "execute"
                | "attach_plan"
                | "fork"
                | "replan"
                | "pause"
                | "resume"
                | "clear"
                | "continue"
                | "request_changes"
                | "cancel_plan"
        ) {
            return Ok(None);
        }
        let mut params = if request.params.is_null() {
            serde_json::Map::new()
        } else {
            request
                .params
                .as_object()
                .cloned()
                .context("session command parameters must be an object")?
        };
        let id = operation_id(&request.params)
            .map(str::to_owned)
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
        let display_text = params
            .remove("display_text")
            .and_then(|value| value.as_str().map(str::to_owned));
        let response = params
            .remove("_command_response")
            .map(serde_json::from_value)
            .transpose()?
            .unwrap_or(
                if request.method == "session.active.plan.accept"
                    || matches!(action, "request_changes" | "cancel_plan")
                {
                    CommandResponse::Snapshot
                } else {
                    CommandResponse::Receipt
                },
            );
        params.remove("operation_id");
        params.insert("action".into(), json!(action));
        if action == "goal"
            && !params.contains_key("text")
            && let Some(objective) = params.remove("objective")
        {
            params.insert("text".into(), objective);
        }
        if action == "execute" && params.get("plan_id").and_then(Value::as_str) == Some("last") {
            params.remove("plan_id");
        }
        let mut metadata = params
            .remove("_command")
            .map(|value| BTreeMap::from([("_command".into(), value)]))
            .unwrap_or_default();
        if matches!(action, "goal" | "plan")
            && let Some(attachments) = params.remove("attachments")
        {
            metadata.insert("attachments".into(), attachments);
        }
        let action: SessionAction = serde_json::from_value(Value::Object(params))?;
        action.validate()?;
        Ok(Some(Self {
            operation_id: id,
            action,
            response,
            display_text,
            metadata,
        }))
    }

    pub(crate) fn to_request(&self, request_id: u64) -> Result<Request> {
        let mut params = self.action.to_params()?;
        let object = params
            .as_object_mut()
            .context("session command is not an object")?;
        object.extend(self.metadata.clone());
        object.insert("operation_id".into(), json!(self.operation_id));
        object.insert(
            "_command_response".into(),
            serde_json::to_value(self.response)?,
        );
        if let Some(display_text) = &self.display_text {
            object.insert("display_text".into(), json!(display_text));
        }
        Ok(Request {
            id: request_id,
            method: self.action.method().into(),
            params,
        })
    }
}

impl SessionAction {
    pub(crate) fn to_params(&self) -> Result<Value> {
        Ok(serde_json::to_value(self)?)
    }

    /// Report the committed review outcome rather than the requested acceptance action.
    pub(crate) fn event_name(
        &self,
        lifecycle: Option<crate::plan::PlanLifecycleKind>,
    ) -> Option<&'static str> {
        if lifecycle == Some(crate::plan::PlanLifecycleKind::ChangesRequested) {
            return Some("plan_changes_requested");
        }
        match self {
            Self::RequestChanges { .. } => Some("plan_changes_requested"),
            Self::CancelPlan { .. } => Some("plan_cancelled"),
            Self::Execute { .. } => Some("plan_accepted"),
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

fn operation_id(params: &Value) -> Option<&str> {
    params["operation_id"]
        .as_str()
        .or_else(|| params.pointer("/_command/id").and_then(Value::as_str))
        .filter(|id| !id.is_empty())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_operation_id_resolves_from_the_original_request() -> Result<()> {
        let mut request = Request {
            id: 1,
            method: "session.active.command.apply".into(),
            params: json!({"action":"pause", "_command":{"id":"nested"}}),
        };
        let command = SessionCommand::parse_request(&request)?.unwrap();
        assert_eq!(command.operation_id, "nested");
        assert_eq!(command.metadata["_command"]["id"], "nested");
        assert!(request.params.get("operation_id").is_none());

        request.params["operation_id"] = json!("explicit");
        let command = SessionCommand::parse_request(&request)?.unwrap();
        assert_eq!(command.operation_id, "explicit");
        Ok(())
    }

    /// Do not derive an approval command from a submitted revision and the automatic policy.
    #[test]
    fn automatic_policy_does_not_create_review_command() -> Result<()> {
        let record: crate::plan::PlanRecord = serde_json::from_value(json!({
            "id":"plan","session_id":"session","request":"Review","title":"Review",
            "state":"awaiting_review","working_path":"","document_version":2,
            "submitted_version":2,"review_digest":"submitted",
            "model_revision":1,"user_revision":1,"created_at_ms":1,"updated_at_ms":1
        }))?;
        let mut task = super::super::TaskSnapshot::plan(record, 1);
        task.auto_accept_plan = true;
        task.request_entry("Apply feedback".into(), 1)?;
        task.entry.as_mut().unwrap().delivery = super::super::TaskInputDelivery::Accepted;
        let task = super::super::Task::try_from(task)?;
        assert!(SessionCommand::recorded_acceptance_command(&task).is_none());
        Ok(())
    }
}
