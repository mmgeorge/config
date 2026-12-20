use std::sync::Arc;

use forge_plan::PlanAnnotation;
use serde::{Deserialize, Serialize};

/// Represents one durable item at a fixed position in an interaction timeline.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ExchangeNode {
    /// Keeps an owned check or session event at its captured source boundary.
    TimelineEvent {
        event: Arc<crate::timeline::TimelineEvent>,
    },
    /// Records one successful selected-skill read per provider turn.
    SkillRead {
        id: String,
        turn_id: String,
        read: SkillRead,
    },
    /// Keep confirmed instruction reads beside commentary and selected-skill reads.
    InstructionRead {
        /// Stable identity derived from the owning turn and full source path.
        id: String,
        /// Preserve the provider turn that observed the read.
        turn_id: String,
        /// Retain the full source path independently of its displayed filename.
        read: forge_provider_api::InstructionRead,
    },
    /// Keep a child interaction in the owning turn's commentary.
    AgentInteraction {
        id: String,
        turn_id: String,
        interaction: forge_provider_api::agent::AgentInteraction,
        observed_at_ms: i64,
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
    VerificationResult {
        id: String,
        result: Box<VerificationResult>,
    },
    QuestionPresented {
        id: String,
        question: Arc<forge_plan::PlanQuestionSet>,
        answer: Option<Arc<str>>,
    },
    QuestionWithdrawn {
        id: String,
        question: forge_plan::PlanQuestionSet,
        reason: String,
        #[serde(default)]
        answer: Vec<forge_plan::PlanQuestionAnswer>,
    },
    PlanEvent {
        event: Arc<forge_plan::ExchangePlanEvent>,
    },
    TurnContent {
        id: String,
        turn_id: String,
        item: crate::turn::TurnItem,
    },
    AgentReference {
        agent: Delegation,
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
            (Self::TimelineEvent { event }, Self::TimelineEvent { event: other_event }) => {
                event == other_event
            }
            (
                Self::SkillRead { id, turn_id, read },
                Self::SkillRead {
                    id: other_id,
                    turn_id: other_turn_id,
                    read: other_read,
                },
            ) => id == other_id && turn_id == other_turn_id && read == other_read,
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
                    interaction,
                    observed_at_ms,
                },
                Self::AgentInteraction {
                    id: other_id,
                    turn_id: other_turn_id,
                    interaction: other_interaction,
                    observed_at_ms: other_observed_at_ms,
                },
            ) => id == other_id
                && turn_id == other_turn_id
                && interaction == other_interaction
                && observed_at_ms == other_observed_at_ms,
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
                Self::VerificationResult { id, result },
                Self::VerificationResult {
                    id: other_id,
                    result: other_result,
                },
            ) => id == other_id && result == other_result,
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
            (
                Self::QuestionWithdrawn {
                    id,
                    question,
                    reason,
                    answer,
                },
                Self::QuestionWithdrawn {
                    id: other_id,
                    question: other_question,
                    reason: other_reason,
                    answer: other_answer,
                },
            ) => {
                id == other_id
                    && question == other_question
                    && reason == other_reason
                    && answer == other_answer
            }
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
            (Self::AgentReference { agent }, Self::AgentReference { agent: other_agent }) => {
                agent == other_agent
            }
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

/// Prefixes the identity of a question row a question snapshot projects into an exchange.
///
/// Stored question rows take their exchange's identity as prefix, so the two never collide.
const PROJECTED_QUESTION_PREFIX: &str = "question:";

impl ExchangeNode {
    pub fn instruction_read(turn_id: &str, read: forge_provider_api::InstructionRead) -> Self {
        Self::InstructionRead {
            id: format!("{turn_id}:instruction:{}", read.path),
            turn_id: turn_id.to_owned(),
            read,
        }
    }

    pub fn skill_read(turn_id: &str, read: SkillRead) -> Self {
        Self::SkillRead {
            id: format!("{turn_id}:skill:{}", read.resource_id),
            turn_id: turn_id.to_owned(),
            read,
        }
    }

    /// Create the first observed row for one exchange-owned compaction.
    pub fn observed_compaction(
        exchange_id: &str,
        compaction: forge_provider_api::Compaction,
        now_ms: i64,
    ) -> Self {
        Self::Compaction {
            id: Self::compaction_id(exchange_id, &compaction),
            compaction: Box::new(compaction.observed(now_ms)),
        }
    }

    /// Name the first committed compaction row in its exchange.
    pub fn compaction_id(exchange_id: &str, compaction: &forge_provider_api::Compaction) -> String {
        format!(
            "{exchange_id}:compaction:{}:{}",
            compaction.thread_id, compaction.id
        )
    }

    pub fn question_replies(&self) -> &[crate::input::QuestionReplyContent] {
        match self {
            Self::ExchangeInput { prompt } => match &prompt.intent {
                InputIntent::User { content } => content.question_replies(),
                _ => &[],
            },
            _ => &[],
        }
    }

    /// Identify the complete results included in one accepted check delivery.
    pub fn complete_check_results(&self) -> impl Iterator<Item = &str> {
        let results = match self {
            Self::ExchangeInput { prompt } => match &prompt.intent {
                InputIntent::User {
                    content:
                        crate::input::UserInputContent::CheckResult {
                            result,
                            additional_results,
                        },
                } => Some(std::iter::once(result.as_ref()).chain(additional_results)),
                _ => None,
            },
            _ => None,
        };
        results
            .into_iter()
            .flatten()
            .filter_map(|result| result.complete.then_some(result.run_id.as_str()))
    }

    /// Build the question row a question snapshot places into a copy of its exchange.
    ///
    /// The row is presentation only: the exchange record never stores it, so plan event anchors,
    /// which count stored nodes, do not count it either.
    pub fn projected_question(
        question_id: &str,
        question: forge_plan::PlanQuestionSet,
        answer: Option<String>,
    ) -> Self {
        Self::QuestionPresented {
            id: format!("{PROJECTED_QUESTION_PREFIX}{question_id}"),
            question: Arc::new(question),
            answer: answer.map(Arc::from),
        }
    }

    /// Report a question row a question snapshot projected rather than the exchange stored.
    pub fn is_projected_question(&self) -> bool {
        matches!(self, Self::QuestionPresented { id, .. } if id.starts_with(PROJECTED_QUESTION_PREFIX))
    }

    /// Report a node the exchange record does not store: planning and timeline events attached
    /// from their own records, and projected question rows.
    pub fn is_derived(&self) -> bool {
        matches!(self, Self::PlanEvent { .. } | Self::TimelineEvent { .. })
            || self.is_projected_question()
    }

    pub fn id(&self) -> &str {
        match self {
            Self::TimelineEvent { event } => event.id(),
            Self::SkillRead { id, .. } => id,
            Self::InstructionRead { id, .. } => id,
            Self::AgentInteraction { id, .. } => id,
            Self::Compaction { id, .. } => id,
            Self::ImplementationReport { id, .. } => id,
            Self::VerificationResult { id, .. } => id,
            Self::QuestionPresented { id, .. } => id,
            Self::QuestionWithdrawn { id, .. } => id,
            Self::PlanEvent { event } => &event.id,
            Self::TurnContent { id, .. } => id,
            Self::AgentReference { agent } => &agent.id,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub declaration: Option<DeclarationRevision>,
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

/// Owns published verification evidence independently of the current execution task.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct VerificationResult {
    pub status: forge_plan::VerificationStatus,
    /// Holds the summary the agent passed to `plan_complete`.
    pub phase_summary: Option<String>,
    #[serde(default)]
    pub findings: Vec<String>,
    pub report: Option<forge_plan::VerificationReport>,
    #[serde(default)]
    pub declaration_findings: Vec<String>,
    #[serde(default)]
    pub declaration_changes: Vec<forge_plan::DeclarationMismatch>,
    /// Maps each cited evidence ID to the tool call that produced it.
    #[serde(default)]
    pub evidence_sources: std::collections::BTreeMap<String, crate::turn::ToolAddress>,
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
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputIntent {
    /// Preserve structured question content independently of its active-turn delivery route.
    User {
        content: crate::input::UserInputContent,
    },
    Clarification,
    Answer,
}

impl InputIntent {
    pub fn user_text(text: String) -> Self {
        Self::User {
            content: crate::input::UserInputContent::UserText { text },
        }
    }
}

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
    #[serde(default)]
    pub question: Option<QuestionInput>,
    pub intent: InputIntent,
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
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            saved_steer_id: _,
            access_label: _,
            adopted_attachments,
            steering_attachments: _,
            question,
            intent,
            id,
            text,
            created_at_ms,
            submission_id,
            restarted_submission,
            consumption,
        } = self;
        *adopted_attachments == other.adopted_attachments
            && *question == other.question
            && *intent == other.intent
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
            &self.intent,
            InputIntent::User {
                content: crate::input::UserInputContent::CheckResult { .. }
            }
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

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
/// Retains the question identity and submitted decisions independently of picker focus.
pub struct QuestionInput {
    pub set_id: String,
    pub question_id: Option<String>,
    #[serde(default)]
    pub answer: Vec<forge_plan::PlanQuestionAnswer>,
}

/// Tracks transient waiting chrome without adding it to durable history.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ActiveWait {
    pub exchange_id: String,
    pub started_at_ms: i64,
    pub agent_count: usize,
}

/// Records the task and causal exchange independently of the reusable child identity.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct Delegation {
    pub id: String,
    pub parent_exchange_id: String,
    pub parent_turn_id: Option<String>,
    pub child_agent_id: String,
    pub child_exchange_id: String,
    pub task: String,
    pub created_at_ms: i64,
}

impl Delegation {
    pub fn reference_id(parent_exchange_id: &str, agent_id: &str, operation_id: &str) -> String {
        format!("{parent_exchange_id}:agent:{agent_id}:{operation_id}")
    }
}

#[derive(Clone, Debug, serde::Deserialize, serde::Serialize, PartialEq)]
/// Retains a confirmed selected-skill read and its originating provider tool.
pub struct SkillRead {
    /// Identifies the selected catalog definition, independently of profile aliases.
    pub resource_id: String,
    /// Names the skill displayed in the timeline.
    pub name: String,
    /// Opens the canonical skill definition after runtime profiles are removed.
    pub path: String,
    /// Identifies the provider tool within its owning turn.
    pub tool_id: String,
}

/// Evidence of reads observed on a provider turn.
pub enum ReadEvidence<'event> {
    Instruction(&'event forge_provider_api::InstructionRead),
    Skills(&'event [SkillRead]),
}
