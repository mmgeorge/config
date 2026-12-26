use std::sync::Arc;

use forge_plan::PlanAnnotation;
use serde::{Deserialize, Serialize};

/// Represents one durable item at a fixed position in an interaction timeline.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ExchangeNode {
    /// Keep a session event at its captured source boundary.
    SessionEvent {
        event: Arc<crate::timeline::SessionEventRecord>,
    },
    /// Keep confirmed instruction reads beside commentary.
    InstructionRead {
        /// Stable identity derived from the owning turn and full source path.
        id: String,
        /// Preserve the provider turn that read the file.
        turn_id: String,
        /// Retain the full source path independently of its displayed filename.
        read: forge_provider_api::InstructionRead,
    },
    /// Keep a child interaction in the owning turn's commentary.
    AgentInteraction {
        id: String,
        turn_id: String,
        /// Provider identity of the receiving agent.
        target_id: forge_provider_api::AgentId,
        interaction: forge_provider_api::agent::AgentInteraction,
        #[serde(rename = "observed_at_ms")]
        received_at_ms: i64,
    },
    /// Retains provider context replacement separately from model text and tool calls.
    Compaction {
        id: String,
        compaction: Box<forge_provider_api::Compaction>,
    },
    ImplementationReport {
        id: String,
        reference: forge_plan::implementation_report::ImplementationReportRef,
        #[serde(skip)]
        report: Option<std::sync::Arc<forge_plan::implementation_report::ImplementationReport>>,
    },
    QuestionPresented {
        id: String,
        question: Arc<forge_plan::PlanQuestionSet>,
        answer: Option<Arc<str>>,
    },
    PlanEvent {
        event: Arc<forge_plan::ExchangePlanEvent>,
    },
    TurnContent {
        id: String,
        turn_id: String,
        item: crate::turn::TurnItem,
    },
    ExchangeInput {
        prompt: ExchangeInput,
    },
    PlanCommentResolution {
        resolution: PlanCommentResolution,
    },
    ArtifactChange {
        change: ArtifactChange,
    },
}

impl PartialEq for ExchangeNode {
    /// Report content loads independently. Its durable reference identifies the published node.
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::SessionEvent { event }, Self::SessionEvent { event: other_event }) => {
                event == other_event
            }
            (
                Self::InstructionRead { id, turn_id, read },
                Self::InstructionRead {
                    id: other_id,
                    turn_id: other_turn_id,
                    read: other_read,
                },
            ) => id == other_id && turn_id == other_turn_id && read == other_read,
            (
                Self::AgentInteraction {
                    id,
                    turn_id,
                    target_id,
                    interaction,
                    received_at_ms,
                },
                Self::AgentInteraction {
                    id: other_id,
                    turn_id: other_turn_id,
                    target_id: other_target_id,
                    interaction: other_interaction,
                    received_at_ms: other_received_at_ms,
                },
            ) => {
                id == other_id
                    && turn_id == other_turn_id
                    && target_id == other_target_id
                    && interaction == other_interaction
                    && received_at_ms == other_received_at_ms
            }
            (
                Self::Compaction { id, compaction },
                Self::Compaction {
                    id: other_id,
                    compaction: other_compaction,
                },
            ) => id == other_id && compaction == other_compaction,
            (
                Self::ImplementationReport {
                    id,
                    reference,
                    report: _,
                },
                Self::ImplementationReport {
                    id: other_id,
                    reference: other_reference,
                    report: _,
                },
            ) => id == other_id && reference == other_reference,
            (
                Self::QuestionPresented {
                    id,
                    question,
                    answer,
                },
                Self::QuestionPresented {
                    id: other_id,
                    question: other_question,
                    answer: other_answer,
                },
            ) => id == other_id && question == other_question && answer == other_answer,
            (Self::PlanEvent { event }, Self::PlanEvent { event: other_event }) => {
                event == other_event
            }
            (
                Self::TurnContent { id, turn_id, item },
                Self::TurnContent {
                    id: other_id,
                    turn_id: other_turn_id,
                    item: other_item,
                },
            ) => id == other_id && turn_id == other_turn_id && item == other_item,
            (
                Self::ExchangeInput { prompt },
                Self::ExchangeInput {
                    prompt: other_prompt,
                },
            ) => prompt == other_prompt,
            (
                Self::PlanCommentResolution { resolution },
                Self::PlanCommentResolution {
                    resolution: other_resolution,
                },
            ) => resolution == other_resolution,
            (
                Self::ArtifactChange { change },
                Self::ArtifactChange {
                    change: other_change,
                },
            ) => change == other_change,
            _ => false,
        }
    }
}

/// Prefixes the identity of a question row created from a question snapshot.
///
/// Stored question rows take their exchange's identity as prefix, so the two never collide.
const QUESTION_ROW_PREFIX: &str = "question:";

impl ExchangeNode {
    pub fn instruction_read(turn_id: &str, read: forge_provider_api::InstructionRead) -> Self {
        Self::InstructionRead {
            id: format!("{turn_id}:instruction:{}", read.path),
            turn_id: turn_id.to_owned(),
            read,
        }
    }

    /// Create the first row for a compaction in this exchange.
    pub fn compaction(
        exchange_id: &str,
        compaction: forge_provider_api::Compaction,
        now_ms: i64,
    ) -> Self {
        Self::Compaction {
            id: Self::compaction_id(exchange_id, &compaction),
            compaction: Box::new(compaction.with_event_time(now_ms)),
        }
    }

    /// Name the first committed compaction row in its exchange.
    pub fn compaction_id(exchange_id: &str, compaction: &forge_provider_api::Compaction) -> String {
        format!(
            "{exchange_id}:compaction:{}:{}",
            compaction.thread_id, compaction.id
        )
    }

    pub(crate) fn question_replies(&self) -> &[crate::input::QuestionReplyContent] {
        match self {
            Self::ExchangeInput { prompt } => prompt.content.question_replies(),
            _ => &[],
        }
    }

    /// Identify the run whose result this node delivered.
    pub(crate) fn check_result_run_id(&self) -> Option<&str> {
        let Self::ExchangeInput { prompt } = self else {
            return None;
        };
        let crate::input::UserInputContent::CheckResult { result } = &prompt.content else {
            return None;
        };
        Some(&result.run_id)
    }

    /// Build the question row a question snapshot places into a copy of its exchange.
    ///
    /// The row is presentation only: the exchange record never stores it, so plan event anchors,
    /// which count stored nodes, do not count it either.
    pub fn question_row(
        question_id: &str,
        question: forge_plan::PlanQuestionSet,
        answer: Option<String>,
    ) -> Self {
        Self::QuestionPresented {
            id: format!("{QUESTION_ROW_PREFIX}{question_id}"),
            question: Arc::new(question),
            answer: answer.map(Arc::from),
        }
    }

    /// Report a question row derived from the snapshot.
    pub fn is_question_row(&self) -> bool {
        matches!(self, Self::QuestionPresented { id, .. } if id.starts_with(QUESTION_ROW_PREFIX))
    }

    /// Report a node the exchange record does not store: planning and session events attached
    /// from their own records, and derived question rows.
    pub fn is_derived(&self) -> bool {
        matches!(self, Self::PlanEvent { .. } | Self::SessionEvent { .. }) || self.is_question_row()
    }

    pub fn id(&self) -> &str {
        match self {
            Self::SessionEvent { event } => &event.id,
            Self::InstructionRead { id, .. } => id,
            Self::AgentInteraction { id, .. } => id,
            Self::Compaction { id, .. } => id,
            Self::ImplementationReport { id, .. } => id,
            Self::QuestionPresented { id, .. } => id,
            Self::PlanEvent { event } => &event.id,
            Self::TurnContent { id, .. } => id,
            Self::ExchangeInput { prompt } => &prompt.id,
            Self::PlanCommentResolution { resolution } => &resolution.id,
            Self::ArtifactChange { change } => &change.id,
        }
    }
}

/// Represents inline review comments resolved by one submitted plan revision.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanCommentResolution {
    pub id: String,
    pub annotation: Vec<PlanAnnotation>,
    pub created_at_ms: i64,
}

/// Represents one canonical artifact delta produced by an interaction.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct ArtifactChange {
    pub id: String,
    pub path: String,
    pub diff_text: String,
    pub created_at_ms: i64,
    #[serde(default)]
    pub revision_request: bool,
    pub declaration: DeclarationRevision,
}

/// Source nodes produced together by a submitted Plan revision.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanSubmissionNodes {
    pub resolution: Option<PlanCommentResolution>,
    pub artifact: ArtifactChange,
}

impl PlanSubmissionNodes {
    pub fn append_to(self, mut append: impl FnMut(ExchangeNode)) {
        if let Some(resolution) = self.resolution {
            append(ExchangeNode::PlanCommentResolution { resolution });
        }
        append(ExchangeNode::ArtifactChange {
            change: self.artifact,
        });
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
/// Identifies immutable declaration revisions and their separate task and description delta.
pub struct DeclarationRevision {
    /// Rationale supplied with this revision.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<String>,
    pub plan_id: String,
    pub revision: u32,
    pub document_diff: String,
    /// Selects newly captured source baselines instead of the preceding proposal.
    #[serde(default, skip_serializing_if = "std::collections::BTreeSet::is_empty")]
    pub baseline_paths: std::collections::BTreeSet<String>,
}

/// Distinguishes user input that extends an existing exchange.
/// Retains acknowledged user input in exchange order.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ExchangeInput {
    /// Durable observation that owns a hydrated provider steer.
    #[serde(skip)]
    pub saved_steer_id: Option<i64>,
    /// Filesystem access label of the turn that accepted this input.
    #[serde(skip)]
    pub access_label: Option<String>,
    /// Retained attachments of a queue-only steer adopted before native dispatch.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub adopted_attachments: Option<Vec<crate::input::InputAttachment>>,
    /// Files carried by the provider-accepted live steering attempt.
    #[serde(skip)]
    pub steering_attachments: Vec<crate::input::InputAttachment>,
    /// Structured input, independent of the route that sent it.
    pub content: crate::input::UserInputContent,
    pub id: String,
    pub text: String,
    pub created_at_ms: i64,
    /// The provider submission that delivered this input, which its native echo carries.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub submission_id: Option<forge_provider_api::SubmissionId>,
    /// Replacement submission whose model-facing input also carries this message.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub restarted_submission: Option<forge_provider_api::SubmissionId>,
    /// What the provider has reported about this input joining its running turn.
    #[serde(default, skip_serializing_if = "InputConsumption::is_consumed")]
    pub consumption: InputConsumption,
}

impl PartialEq for ExchangeInput {
    /// Compare published fields independently of cached state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            saved_steer_id: _,
            access_label: _,
            adopted_attachments,
            steering_attachments: _,
            content,
            id,
            text,
            created_at_ms,
            submission_id,
            restarted_submission,
            consumption,
        } = self;
        *adopted_attachments == other.adopted_attachments
            && *content == other.content
            && *id == other.id
            && *text == other.text
            && *created_at_ms == other.created_at_ms
            && *submission_id == other.submission_id
            && *restarted_submission == other.restarted_submission
            && *consumption == other.consumption
    }
}

impl ExchangeInput {
    /// Get the files owned by this input before a native continuation.
    pub fn restart_attachments(&self) -> &[crate::input::InputAttachment] {
        self.adopted_attachments
            .as_deref()
            .unwrap_or(&self.steering_attachments)
    }

    pub fn is_check_result(&self) -> bool {
        matches!(
            self.content,
            crate::input::UserInputContent::CheckResult { .. }
        )
    }

    /// Report whether the user typed this input, rather than answering a question or a check.
    pub fn is_user_text(&self) -> bool {
        matches!(
            self.content,
            crate::input::UserInputContent::UserText { .. }
        )
    }

    /// Report whether this input waits in the status area for its provider's consumption report.
    pub fn is_awaiting_consumption(&self) -> bool {
        matches!(
            self.consumption,
            InputConsumption::AwaitingConsumption { .. }
        )
    }
}

/// Distinguishes acknowledged provider steering from steering the model has received.
///
/// A provider acknowledges steering when it owns the message, which can precede the model call
/// that reads it by the remainder of the current call. Only positive evidence that the input
/// joined processing, such as its native user item, establishes consumption; acceptance and a
/// turn's covered inputs do not.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputConsumption {
    /// The provider reported the input inside its turn, or the input needed no report.
    #[default]
    Consumed,
    /// The provider acknowledged receipt under this invocation and has not reported consumption.
    AwaitingConsumption {
        invocation: forge_provider_api::InvocationScope,
    },
    /// The exchange settled, or its provider can no longer report, without a consumption report.
    Unconfirmed,
}

impl InputConsumption {
    pub fn is_consumed(&self) -> bool {
        matches!(self, Self::Consumed)
    }
}
