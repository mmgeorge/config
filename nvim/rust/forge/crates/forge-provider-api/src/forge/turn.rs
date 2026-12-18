//! One input's Harness content: why the turn happens and the elements that reason implies.
//!
//! A [`TurnInput`] holds exactly one [`TurnKind`]. The kind decides which elements render and
//! which fixed `<instructions>` accompany them, so callers never write instruction text and cannot
//! combine elements that do not belong together. User text exists only in the kinds where the
//! user typed something, and it is never wrapped.

use serde::{Deserialize, Serialize};

use super::{instructions, writer::Writer};
use crate::input::{PromptInput, QuestionReply, QuestionReplyResponse};

/// Harness content of one logical input.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnInput {
    /// Boxed so the many queues and records that carry an input stay small.
    kind: Box<TurnKind>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    notices: Vec<Notice>,
    /// Review comments and edits still pending on the plan a discussion message concerns.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pending_review: Option<PendingPlanReview>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    child_results: Vec<AgentResult>,
    /// Other collected checks delivered with the primary check result.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    additional_check_results: Vec<super::CheckResult>,
    /// User messages carried forward because the interrupted invocation did not confirm them.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    restarted_steering: Vec<(String, String)>,
    /// Current open questions captured when this message is submitted.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    open_questions: Option<PendingQuestions>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    plan_completion_refusal: Option<Box<PlanCompletionRefusal>>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(transparent)]
struct PlanCompletionRefusal(String);

/// Why one turn happens.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TurnKind {
    /// The user typed a message, including the first planning request and planning feedback.
    UserMessage { input: PromptInput },
    /// The user typed while a submitted plan awaits review.
    PlanDiscussion { input: PromptInput },
    /// The user asked for a plan, but the project's checks must be configured first.
    ChecksSetup { input: PromptInput },
    /// The user typed in chat while questions are still open.
    PendingQuestions {
        input: PromptInput,
        questions: PendingQuestions,
        scope: PendingScope,
    },
    /// The user asked about or requested edits to a captured Status diff.
    StatusDiff {
        input: PromptInput,
        action: StatusDiffAction,
        context: StatusDiffContext,
    },
    /// Questions were answered, and the original request without a task continues.
    QuestionsResolved { original: PromptInput },
    /// The user responded to one question in the question UI.
    QuestionResponse { response: QuestionReply },
    /// Carry a complete set of question answers in one provider input.
    QuestionBatch { responses: Vec<QuestionReply> },
    /// Recorded planning answers resume planning.
    PlanFeedback { feedback: PlanFeedback },
    /// Recorded answers continue a task's original request.
    WorkflowAnswers { answers: ResolvedQuestions },
    /// The user decided on a submitted plan.
    PlanReview { review: PlanReview },
    /// Saved checks block task completion.
    CheckRepair { repair: CheckRepair },
    /// A requested check completed and its collected result is ready.
    CheckResult { result: super::CheckResult },
    /// Settled child results continue the parent's unfinished request.
    ChildResults,
    /// A parent sent a child agent an assignment.
    AgentTask { task: AgentTask },
    /// A parent sent information to the child's running assignment.
    AgentMessage { message: AgentMessage },
    /// Another session, such as an aside, sent this session a message.
    SessionMessage { message: SessionMessage },
    /// An approval request timed out while no task could continue.
    PermissionTimeout { feedback: String },
    /// Harness starts or resumes a task step on its own.
    TaskStep { step: TaskStep },
    /// A Background generation request: plain text, outside the `<forge>` protocol.
    Background { input: PromptInput },
}

/// Select the fixed instruction for one Status diff request.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum StatusDiffAction {
    /// Make the requested changes within the session's permissions.
    RequestChanges,
}

/// Side of the original Status comparison captured for a discussion.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum StatusDiffSide {
    /// File before the change.
    Old,
    /// File after the change.
    New,
}

/// Evidence captured from the Status view for one turn, not an instruction source.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StatusDiffContext {
    /// Repository and diff location described by the view.
    pub location: String,
    /// Captured lines from the original diff.
    pub excerpt: Vec<String>,
    /// Still-unchanged quote inserted by the editor from the current Visual selection.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub quote: Option<String>,
    /// Earlier messages on this discussion branch, oldest first.
    pub thread: Vec<StatusDiffExchange>,
    /// Identity of the Status anchor that will link to the admitted request.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source: Option<StatusDiffSource>,
}

/// Address of a change request within one Status comparison.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StatusDiffSource {
    /// Scope branch-review handoffs without changing ordinary Status history.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub checkout: Option<String>,
    pub workspace: String,
    pub base: String,
    pub path: String,
    pub fingerprint: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub discussion_session_id: Option<String>,
    /// Original file and selection used to reposition the card after edits.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub snapshot: Option<StatusDiffSnapshot>,
}

/// Immutable placement evidence shared by Status discussions and change requests.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StatusDiffSnapshot {
    /// Git object ID of the captured file in Forge's private object store.
    pub blob: String,
    /// Comparison side that supplied the file.
    pub side: StatusDiffSide,
    /// One-based inclusive selection in the captured file. File headings omit it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line_range: Option<[u64; 2]>,
}

/// A prior request and its replies on a Status discussion branch.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StatusDiffExchange {
    /// Earlier user request.
    pub request: String,
    /// Earlier assistant replies in display order.
    pub replies: Vec<String>,
}

/// Harness-started task steps, each with fixed instruction text.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "step", rename_all = "snake_case")]
pub enum TaskStep {
    ExecuteStart,
    ExecuteContinue,
    ExecuteResume,
    GoalStart,
    GoalContinue,
    GoalResume,
    PlanResume,
    PlanContinue {
        turn: u32,
        max_turns: u32,
    },
    ChecksSaved {
        revision: String,
    },
    AnswersResolved,
    ContinueRequest,
    /// Continue accepted work after a transient provider failure ended its execution.
    RetryContinue,
}

/// Which workflow a pending-question discussion belongs to.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PendingScope {
    /// The questions belong to a Plan task, which must not continue during the discussion.
    Plan,
    /// The questions belong to an ordinary request, which must not continue during the discussion.
    Conversation,
}

/// Open questions shown while the user discusses them instead of answering.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PendingQuestions {
    pub questions: Vec<PendingQuestion>,
}

/// One open question with its choices and any answer already recorded.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PendingQuestion {
    pub id: String,
    /// Current revision required by question tools, absent for legacy plan elicitation.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub revision: Option<u64>,
    pub header: String,
    pub question: String,
    pub options: Vec<QuestionOption>,
    pub allow_freeform: bool,
    /// The response recorded so far, if any.
    pub answer: Option<String>,
}

/// One choice offered for a question.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct QuestionOption {
    pub label: String,
    pub description: String,
    pub recommended: bool,
}

/// Answers Harness recorded for a question set.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ResolvedQuestions {
    answers: Vec<RecordedAnswer>,
    timed_out: bool,
}

impl ResolvedQuestions {
    /// Build a non-empty answer set; `timed_out` marks a set that an elapsed deadline submitted.
    pub fn new(answers: Vec<RecordedAnswer>, timed_out: bool) -> Option<Self> {
        (!answers.is_empty()).then_some(Self { answers, timed_out })
    }

    /// Report whether an elapsed deadline submitted the set.
    pub fn timed_out(&self) -> bool {
        self.timed_out
    }
}

/// One recorded answer.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RecordedAnswer {
    pub question: String,
    pub answer: AnswerValue,
    /// Whether an elapsed deadline, not the user, supplied this answer.
    pub automatic: bool,
}

/// The value of one recorded answer.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum AnswerValue {
    Selected {
        option: String,
        feedback: Option<String>,
    },
    Other {
        text: String,
    },
    Skipped,
}

/// Planning input that resumes a paused plan.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum PlanFeedback {
    /// The user answered the planning questions.
    Answers { answers: ResolvedQuestions },
    /// The model withdrew its questions.
    Withdrawn { reason: String },
}

/// The user's decision on a submitted plan.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "decision", rename_all = "snake_case")]
pub enum PlanReview {
    Accepted {
        /// Accepted semantic revision the implementer will use.
        revision: u32,
        #[serde(default)]
        edits: Vec<PlanEdit>,
    },
    ChangesRequested {
        feedback: ReviewFeedback,
        #[serde(default)]
        edits: Vec<PlanEdit>,
    },
}

/// A change request's overall comment and annotated review excerpt.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ReviewFeedback {
    overall: Option<String>,
    comments: String,
}

impl ReviewFeedback {
    /// Build feedback with an overall comment, review comments, or both.
    pub fn new(overall: Option<String>, comments: String) -> Option<Self> {
        let overall = overall.filter(|text| !text.trim().is_empty());
        (overall.is_some() || !comments.trim().is_empty()).then_some(Self { overall, comments })
    }
}

/// Review comments the user saved and edits the user applied to a plan under review, before
/// any decision on it.
///
/// A plan discussion carries them in the form a revision request uses, so a revision the
/// discussion leads to keeps the edits and answers the comments.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PendingPlanReview {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    feedback: Option<ReviewFeedback>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    edits: Vec<PlanEdit>,
}

impl PendingPlanReview {
    /// Build pending review content, or `None` when there are neither comments nor edits.
    pub fn new(feedback: Option<ReviewFeedback>, edits: Vec<PlanEdit>) -> Option<Self> {
        (feedback.is_some() || !edits.is_empty()).then_some(Self { feedback, edits })
    }
}

/// Test coverage chosen by a reviewer for one plan check.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanTestScope {
    Planned,
    WholeSuite,
}

impl PlanTestScope {
    /// Get the stable protocol spelling used in review instructions.
    fn as_str(self) -> &'static str {
        match self {
            Self::Planned => "planned",
            Self::WholeSuite => "whole_suite",
        }
    }
}

/// One edit the user applied with the review tools.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum PlanEdit {
    Rename {
        from: String,
        to: String,
    },
    RemoveTest {
        file: String,
        name: String,
    },
    SetCheck {
        id: String,
        enabled: bool,
    },
    SetCheckInvocations {
        invocations: Vec<forge_protocol::checks::Invocation>,
    },
    SetTestScope {
        id: String,
        scope: PlanTestScope,
    },
}

impl std::fmt::Display for PlanEdit {
    /// Describe the edit in one line for transcripts and tool responses.
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Rename { from, to } => write!(formatter, "Renamed {from} to {to}"),
            Self::RemoveTest { file, name } => {
                write!(formatter, "Removed planned test {file}::{name}")
            }
            Self::SetCheckInvocations { invocations } => write!(
                formatter,
                "Set {} explicit plan check invocations",
                invocations.len()
            ),
            Self::SetCheck { id, enabled } => write!(
                formatter,
                "{} plan check {id}",
                if *enabled { "Enabled" } else { "Disabled" }
            ),
            Self::SetTestScope { id, scope } => {
                write!(formatter, "Set plan check {id} tests to {}", scope.as_str())
            }
        }
    }
}

/// Failing checks that block task completion.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckRepair {
    failures: Vec<CheckFailure>,
}

impl CheckRepair {
    /// Build a repair for at least one failure.
    pub fn new(failures: Vec<CheckFailure>) -> Option<Self> {
        (!failures.is_empty()).then_some(Self { failures })
    }
}

/// One failing check command.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckFailure {
    /// The command that failed.
    pub check: String,
    pub state: String,
    pub exit_code: Option<i32>,
    pub error: Option<String>,
    /// Run ID for commands that produced output. Raw logs remain available to the live owner.
    pub output_run_id: Option<String>,
}

/// A finished child agent's report, rendered as `<agent_message type="final_answer">`.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentResult {
    /// Path of the child that answered.
    pub agent: String,
    pub task_id: String,
    pub status: String,
    pub response: Option<String>,
    pub error: Option<String>,
}

/// One task a parent assigned a child agent, with information the parent queued for it before
/// the task started.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentTask {
    pub task_id: String,
    /// Unix milliseconds at assignment admission, when recorded.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sent_at_ms: Option<i64>,
    /// Path of the parent that assigned the task.
    pub from: String,
    pub text: String,
    /// Instructions prepared by Forge for this built-in assignment.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub builtin_prompt: Option<String>,
    /// Messages the parent sent before the task started, in arrival order.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub messages: Vec<AgentMessage>,
}

/// Information one agent sent another about a task.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentMessage {
    /// Assignment already admitted when the message entered the inbox, if any.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub task_id: Option<String>,
    /// Unix milliseconds at message admission, when recorded.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sent_at_ms: Option<i64>,
    /// Path of the sending agent.
    pub from: String,
    pub text: std::sync::Arc<String>,
}

/// A message another session sent this one.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionMessage {
    pub from_session_id: String,
    /// The sender's display name; empty when it has none.
    pub from_session_name: String,
    pub text: String,
}

impl SessionMessage {
    /// Name the sender for transcripts: its display name with its ID, or its ID alone.
    fn sender(&self) -> String {
        if self.from_session_name.is_empty() {
            self.from_session_id.clone()
        } else {
            format!("\"{}\" ({})", self.from_session_name, self.from_session_id)
        }
    }
}

/// A side condition any turn can carry.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum Notice {
    /// This turn starts a task; `label` names its kind, such as `Plan` or `Goal`.
    TaskStarted { label: String, title: String },
    /// The user resumed the task with a message of their own; the step says how to resume.
    TaskResumed { step: TaskStep },
    /// Approval requests timed out during the previous turn.
    PermissionTimeout { feedback: String },
    /// A rejected tool ended the previous turn before the model could answer.
    PermissionDenied { reason: String },
    /// The provider removed an interrupted tool-call suffix from its history.
    HistoryRepaired,
    /// A saved conversation resumed in a different checkout.
    WorkspaceChanged { previous: String, current: String },
    /// The user cancelled or rejected the previous plan in this conversation, so the new plan
    /// must not continue it.
    PlanAbandoned { title: String },
    /// Harness refused the goal completion the previous turn requested; the goal is still active.
    GoalCompletionRefused { reason: String },
    /// Harness stopped this turn before it finished, for example to compact the conversation or
    /// to apply a configuration change, and runs it again with the same input. `reason` says
    /// how to continue, such as which permissions changed.
    TurnRestarted { reason: String },
}

impl TurnInput {
    pub fn plan_completion_refusal(&self) -> Option<&str> {
        self.plan_completion_refusal
            .as_deref()
            .map(|refusal| refusal.0.as_str())
    }

    /// Build input for one turn kind.
    pub fn new(kind: TurnKind) -> Self {
        debug_assert!(
            !matches!(kind, TurnKind::ChildResults),
            "child continuations are built with child_continuation"
        );
        Self {
            kind: Box::new(kind),
            notices: Vec::new(),
            pending_review: None,
            child_results: Vec::new(),
            additional_check_results: Vec::new(),
            restarted_steering: Vec::new(),
            open_questions: None,
            plan_completion_refusal: None,
        }
    }

    /// Build ordinary user input.
    pub fn user(input: PromptInput) -> Self {
        Self::new(TurnKind::UserMessage { input })
    }

    /// Build a parent continuation for at least one settled child result.
    pub fn child_continuation(results: Vec<AgentResult>) -> Option<Self> {
        (!results.is_empty()).then_some(Self {
            kind: Box::new(TurnKind::ChildResults),
            notices: Vec::new(),
            pending_review: None,
            child_results: results,
            additional_check_results: Vec::new(),
            restarted_steering: Vec::new(),
            open_questions: None,
            plan_completion_refusal: None,
        })
    }

    /// Get the turn kind.
    pub fn kind(&self) -> &TurnKind {
        &self.kind
    }

    /// Refresh open decisions without changing the message's purpose or continuation rules.
    pub fn with_open_questions(mut self, questions: PendingQuestions) -> Self {
        self.set_open_questions(questions);
        self
    }

    /// Get the open decisions attached to the current input.
    pub fn open_questions(&self) -> Option<&PendingQuestions> {
        self.open_questions.as_ref()
    }

    /// Refresh or clear the input's open decisions without replacing its message.
    pub fn set_open_questions(&mut self, questions: PendingQuestions) {
        self.open_questions = (!questions.questions.is_empty()).then_some(questions);
    }

    /// Reclassify ordinary user input without dropping restart steering or other turn context.
    pub fn retype_user_message(mut self, kind: impl FnOnce(PromptInput) -> TurnKind) -> Self {
        let mut source = self.kind;
        if let TurnKind::UserMessage { input } = *source {
            *source = kind(input);
        }
        self.kind = source;
        self
    }

    /// Get the side conditions this turn carries.
    pub fn notices(&self) -> &[Notice] {
        &self.notices
    }

    /// Explain why the previous exchange did not complete the accepted plan.
    pub fn plan_completion_refusal_record(&mut self, reason: String) {
        self.plan_completion_refusal = Some(Box::new(PlanCompletionRefusal(reason)));
    }

    /// Carry the review comments and edits still pending on the plan under review.
    ///
    /// Only a plan discussion concerns a plan under review; a decision carries its own
    /// `PlanReview`, so every other kind is returned unchanged.
    pub fn with_pending_review(mut self, review: Option<PendingPlanReview>) -> Self {
        if matches!(*self.kind, TurnKind::PlanDiscussion { .. }) {
            self.pending_review = review;
        }
        self
    }

    /// Get the review comments and edits a plan discussion carries.
    pub fn pending_review(&self) -> Option<&PendingPlanReview> {
        self.pending_review.as_ref()
    }

    /// Get the child results this turn reports.
    pub fn child_results(&self) -> &[AgentResult] {
        &self.child_results
    }

    /// Replace the steering accompanying a restart, in original delivery order.
    pub fn set_restarted_steering(&mut self, messages: Vec<(String, String)>) {
        self.restarted_steering = messages;
    }

    /// Get the logical input identities included in this replacement request.
    pub fn restarted_steering_ids(&self) -> impl Iterator<Item = &str> {
        self.restarted_steering.iter().map(|(id, _)| id.as_str())
    }

    /// Attach collected checks to the same input while retaining each run's identity.
    pub fn push_check_results(&mut self, results: impl IntoIterator<Item = super::CheckResult>) {
        self.additional_check_results.extend(results);
    }

    /// Get the checks delivered together, including the primary result.
    pub fn check_results(&self) -> impl Iterator<Item = &super::CheckResult> {
        let primary = match self.kind() {
            TurnKind::CheckResult { result } => Some(result),
            _ => None,
        };
        primary.into_iter().chain(&self.additional_check_results)
    }

    /// Add a side condition.
    pub fn push_notice(&mut self, notice: Notice) {
        if !self.notices.contains(&notice) {
            self.notices.push(notice);
        }
    }

    /// Report child results with this turn.
    pub fn push_child_results(&mut self, results: impl IntoIterator<Item = AgentResult>) {
        self.child_results.extend(results);
    }

    /// Get the user's own input, which adapters send unwrapped after the turn's blocks.
    pub fn user_input(&self) -> Option<&PromptInput> {
        match self.kind.as_ref() {
            TurnKind::UserMessage { input }
            | TurnKind::PlanDiscussion { input }
            | TurnKind::ChecksSetup { input }
            | TurnKind::PendingQuestions { input, .. }
            | TurnKind::StatusDiff { input, .. }
            | TurnKind::Background { input }
            | TurnKind::QuestionsResolved { original: input } => Some(input),
            TurnKind::QuestionResponse { .. }
            | TurnKind::QuestionBatch { .. }
            | TurnKind::PlanFeedback { .. }
            | TurnKind::WorkflowAnswers { .. }
            | TurnKind::PlanReview { .. }
            | TurnKind::CheckRepair { .. }
            | TurnKind::CheckResult { .. }
            | TurnKind::ChildResults
            | TurnKind::AgentTask { .. }
            | TurnKind::AgentMessage { .. }
            | TurnKind::SessionMessage { .. }
            | TurnKind::PermissionTimeout { .. }
            | TurnKind::TaskStep { .. } => None,
        }
    }

    /// Replace the user's own input, keeping the kind; used to neutralize user text.
    pub fn map_user_input(&mut self, map: impl FnOnce(PromptInput) -> PromptInput) {
        let slot = match self.kind.as_mut() {
            TurnKind::UserMessage { input }
            | TurnKind::PlanDiscussion { input }
            | TurnKind::ChecksSetup { input }
            | TurnKind::PendingQuestions { input, .. }
            | TurnKind::StatusDiff { input, .. }
            | TurnKind::Background { input }
            | TurnKind::QuestionsResolved { original: input } => input,
            _ => return,
        };
        let input = std::mem::replace(slot, PromptInput::Text(String::new()));
        *slot = map(input);
    }

    /// Report whether this is a Background request, which renders outside the protocol.
    pub fn is_background(&self) -> bool {
        matches!(*self.kind, TurnKind::Background { .. })
    }

    /// Report whether this turn answers a question.
    pub fn is_question_response(&self) -> bool {
        matches!(
            *self.kind,
            TurnKind::QuestionResponse { .. } | TurnKind::QuestionBatch { .. }
        )
    }

    /// Describe the turn for transcripts and logs: the user's text, or a short label.
    pub fn label(&self) -> String {
        match self.kind.as_ref() {
            TurnKind::UserMessage { input }
            | TurnKind::PlanDiscussion { input }
            | TurnKind::ChecksSetup { input }
            | TurnKind::PendingQuestions { input, .. }
            | TurnKind::StatusDiff { input, .. }
            | TurnKind::Background { input } => input.display_text(),
            TurnKind::QuestionsResolved { .. } => "Questions resolved".into(),
            TurnKind::QuestionBatch { responses } => Self::question_batch_label(responses.iter()),
            TurnKind::QuestionResponse { response } => reply_text(response).to_owned(),
            TurnKind::PlanFeedback { .. } => "Planning answers recorded".into(),
            TurnKind::WorkflowAnswers { .. } => "Questions resolved".into(),
            TurnKind::PlanReview {
                review: PlanReview::Accepted { .. },
            } => "Plan accepted".into(),
            TurnKind::PlanReview {
                review: PlanReview::ChangesRequested { .. },
            } => "Revision requested".into(),
            TurnKind::CheckRepair { .. } => "Automatic check repair".into(),
            TurnKind::CheckResult { result } => Self::check_result_label(
                &result.run_id,
                result.state,
                self.additional_check_results.len() + 1,
            ),
            TurnKind::ChildResults => "Child results".into(),
            TurnKind::AgentTask { task } => task.text.clone(),
            TurnKind::AgentMessage { message } => message.text.as_ref().clone(),
            TurnKind::SessionMessage { message } => format!(
                "Message from aside session {}:\n\n{}",
                message.sender(),
                message.text
            ),
            TurnKind::PermissionTimeout { .. } => "An approval timed out".into(),
            TurnKind::TaskStep { step } => match step {
                TaskStep::ExecuteStart => "Implement started",
                TaskStep::ExecuteContinue => "Implement continued",
                TaskStep::ExecuteResume => "Implement resumed",
                TaskStep::GoalStart => "Goal started",
                TaskStep::GoalContinue => "Goal continued",
                TaskStep::GoalResume => "Goal resumed",
                TaskStep::PlanResume => "Planning resumed",
                TaskStep::PlanContinue { .. } => "Planning continued",
                TaskStep::ChecksSaved { .. } => "Project checks saved",
                TaskStep::AnswersResolved => "Questions resolved",
                TaskStep::ContinueRequest => "Request continued",
                TaskStep::RetryContinue => "Request retried",
            }
            .into(),
        }
    }

    /// Describe one check result or the total number of results delivered together.
    pub fn check_result_label(
        run_id: &str,
        state: super::CheckResultState,
        count: usize,
    ) -> String {
        if count == 1 {
            format!("Check {run_id} {}", state.as_str())
        } else {
            format!("{count} check runs finished")
        }
    }

    /// Describe an ordered batch using its question headings and reply text.
    pub fn question_batch_label<'reply>(
        replies: impl IntoIterator<Item = &'reply QuestionReply>,
    ) -> String {
        let mut label = String::new();
        for (index, reply) in replies.into_iter().enumerate() {
            if index != 0 {
                label.push_str("\n\n");
            }
            label.push_str(&reply.question);
            label.push_str(": ");
            label.push_str(reply_text(reply));
        }
        label
    }

    /// Write the elements that carry instruction authority: `<instructions>` only.
    pub(crate) fn write_instructions(&self, writer: &mut Writer) {
        let mut parts = Vec::new();
        if let Some(text) = instructions::for_kind(&self.kind) {
            parts.push(text);
        }
        if let TurnKind::AgentTask { task } = self.kind.as_ref()
            && let Some(prompt) = &task.builtin_prompt
        {
            parts.push(prompt.clone());
        }
        if self.pending_review.is_some() {
            parts.push(instructions::PENDING_REVIEW.into());
        }
        if self.open_questions.is_some() {
            parts.push(instructions::RECONCILE_QUESTIONS.into());
        }
        for notice in &self.notices {
            parts.push(instructions::for_notice(notice));
        }
        if let Some(PlanCompletionRefusal(reason)) = self.plan_completion_refusal.as_deref() {
            parts.push(format!(
                "Harness refused the previous plan_complete request. Address the reason below before requesting completion again:\n{reason}"
            ));
        }
        if !self.restarted_steering.is_empty() {
            parts.push("Apply the user's steering messages in order to the interrupted request. They may already have reached the previous turn; do not repeat completed actions.".into());
        }
        writer.element("instructions", &[], &parts.join("\n\n"));
    }

    /// Write the elements that report what the user said or what happened.
    pub(crate) fn write_data(&self, writer: &mut Writer) {
        if let Some(questions) = &self.open_questions {
            questions.write(writer);
        }
        for (_, text) in &self.restarted_steering {
            writer.element("steering_message", &[], text);
        }
        match self.kind.as_ref() {
            TurnKind::PendingQuestions { questions, .. } => {
                if self.open_questions.is_none() {
                    questions.write(writer);
                }
            }
            TurnKind::StatusDiff { context, .. } => {
                writer.open("status_diff", &[]);
                writer.element("location", &[], &context.location);
                writer.element("excerpt", &[], &context.excerpt.join("\n"));
                if let Some(quote) = &context.quote {
                    writer.element("quote", &[], quote);
                }
                for exchange in &context.thread {
                    writer.open("earlier_exchange", &[]);
                    writer.element("request", &[], &exchange.request);
                    for reply in &exchange.replies {
                        writer.element("reply", &[], reply);
                    }
                    writer.close();
                }
                writer.close();
            }
            TurnKind::QuestionResponse { response } => write_question_response(response, writer),
            TurnKind::QuestionBatch { responses } => {
                for response in responses {
                    write_question_response(response, writer);
                }
            }
            TurnKind::PlanFeedback { feedback } => match feedback {
                PlanFeedback::Answers { answers } => answers.write(writer),
                PlanFeedback::Withdrawn { reason } => {
                    writer.element("questions_withdrawn", &[], reason)
                }
            },
            TurnKind::WorkflowAnswers { answers } => answers.write(writer),
            TurnKind::PlanReview { review } => review.write(writer),
            TurnKind::CheckRepair { repair } => repair.write(writer),
            TurnKind::CheckResult { result } => result.write(writer),
            TurnKind::AgentTask { task } => task.write(writer),
            TurnKind::AgentMessage { message } => message.write(writer),
            TurnKind::SessionMessage { message } => message.write(writer),
            TurnKind::UserMessage { .. }
            | TurnKind::PlanDiscussion { .. }
            | TurnKind::ChecksSetup { .. }
            | TurnKind::QuestionsResolved { .. }
            | TurnKind::ChildResults
            | TurnKind::PermissionTimeout { .. }
            | TurnKind::TaskStep { .. }
            | TurnKind::Background { .. } => {}
        }
        if let Some(review) = &self.pending_review {
            write_plan_review(writer, "pending", review.feedback.as_ref(), &review.edits);
        }
        for result in &self.child_results {
            result.write(writer);
        }
        for result in &self.additional_check_results {
            result.write(writer);
        }
    }
}

impl From<String> for TurnInput {
    /// Build ordinary user text input.
    fn from(text: String) -> Self {
        Self::user(PromptInput::Text(text))
    }
}

impl From<&str> for TurnInput {
    /// Build ordinary user text input.
    fn from(text: &str) -> Self {
        Self::user(PromptInput::Text(text.to_owned()))
    }
}

impl PendingQuestions {
    fn write(&self, writer: &mut Writer) {
        writer.open("pending_questions", &[]);
        for question in &self.questions {
            let mut attributes = vec![
                ("id", question.id.clone()),
                ("header", question.header.clone()),
            ];
            if let Some(revision) = question.revision {
                attributes.push(("revision", revision.to_string()));
            }
            if !question.allow_freeform {
                attributes.push(("freeform", "false".into()));
            }
            writer.open("question", &attributes);
            writer.text(&question.question);
            for option in &question.options {
                let mut attributes = vec![("label", option.label.clone())];
                if option.recommended {
                    attributes.push(("recommended", "true".into()));
                }
                if option.description.trim().is_empty() {
                    writer.empty("option", &attributes);
                } else {
                    writer.element("option", &attributes, &option.description);
                }
            }
            if let Some(answer) = &question.answer {
                writer.element("answer", &[], answer);
            }
            writer.close();
        }
        writer.close();
    }
}

impl ResolvedQuestions {
    fn write(&self, writer: &mut Writer) {
        let attributes = if self.timed_out {
            vec![("timed_out", "true".to_owned())]
        } else {
            Vec::new()
        };
        writer.open("recorded_answers", &attributes);
        for answer in &self.answers {
            let mut attributes = vec![("question", answer.question.clone())];
            if answer.automatic {
                attributes.push(("source", "timeout".into()));
            }
            match &answer.answer {
                AnswerValue::Selected { option, feedback } => {
                    attributes.push(("option", option.clone()));
                    match feedback.as_deref().filter(|text| !text.trim().is_empty()) {
                        Some(feedback) => writer.element("answer", &attributes, feedback),
                        None => writer.empty("answer", &attributes),
                    }
                }
                AnswerValue::Other { text } => writer.element("answer", &attributes, text),
                AnswerValue::Skipped => {
                    attributes.push(("skipped", "true".into()));
                    writer.empty("answer", &attributes);
                }
            }
        }
        writer.close();
    }
}

impl PlanReview {
    fn write(&self, writer: &mut Writer) {
        match self {
            Self::Accepted { edits, .. } => write_plan_review(writer, "accepted", None, edits),
            Self::ChangesRequested { feedback, edits } => {
                write_plan_review(writer, "changes_requested", Some(feedback), edits)
            }
        }
    }

    /// Report whether the user applied review edits.
    pub fn has_edits(&self) -> bool {
        match self {
            Self::Accepted { edits, .. } | Self::ChangesRequested { edits, .. } => {
                !edits.is_empty()
            }
        }
    }
}

/// Write one `<plan_review>` element with its comments and the edits the user applied.
fn write_plan_review(
    writer: &mut Writer,
    decision: &str,
    feedback: Option<&ReviewFeedback>,
    edits: &[PlanEdit],
) {
    writer.open("plan_review", &[("decision", decision.into())]);
    if let Some(feedback) = feedback {
        if let Some(overall) = &feedback.overall {
            writer.element("overall", &[], overall);
        }
        writer.element("comments", &[], &feedback.comments);
    }
    if !edits.is_empty() {
        writer.open("plan_edits", &[]);
        for edit in edits {
            match edit {
                PlanEdit::Rename { from, to } => {
                    writer.empty("rename", &[("from", from.clone()), ("to", to.clone())])
                }
                PlanEdit::RemoveTest { file, name } => writer.empty(
                    "remove_test",
                    &[("file", file.clone()), ("name", name.clone())],
                ),
                PlanEdit::SetCheck { id, enabled } => writer.empty(
                    "set_check",
                    &[("id", id.clone()), ("enabled", enabled.to_string())],
                ),
                PlanEdit::SetCheckInvocations { invocations } => writer.element(
                    "set_check_invocations",
                    &[],
                    &serde_json::to_string(invocations).expect("serializable check invocations"),
                ),
                PlanEdit::SetTestScope { id, scope } => writer.empty(
                    "set_test_scope",
                    &[("id", id.clone()), ("scope", scope.as_str().to_owned())],
                ),
            }
        }
        writer.close();
    }
    writer.close();
}

impl CheckRepair {
    fn write(&self, writer: &mut Writer) {
        writer.open("check_failures", &[]);
        for failure in &self.failures {
            let mut attributes = vec![
                ("check", failure.check.clone()),
                ("state", failure.state.clone()),
            ];
            if let Some(code) = failure.exit_code {
                attributes.push(("exit_code", code.to_string()));
            }
            let error = failure
                .error
                .as_deref()
                .filter(|error| !error.trim().is_empty());
            let output = match &failure.output_run_id {
                Some(run_id) => format!(
                    "Use check_detail(run_id={run_id:?}) for structured evidence and live output."
                ),
                None => "The command printed nothing on standard output or standard error.".into(),
            };
            let text = error.map_or_else(|| output.clone(), |error| format!("{error}\n{output}"));
            writer.element("failure", &attributes, &text);
        }
        writer.close();
    }
}

/// Element that carries text one agent wrote to another.
const AGENT_MESSAGE: &str = "agent_message";

impl AgentResult {
    fn write(&self, writer: &mut Writer) {
        writer.open(
            AGENT_MESSAGE,
            &[
                ("type", "final_answer".into()),
                ("from", self.agent.clone()),
                ("assignment_id", self.task_id.clone()),
                ("status", self.status.clone()),
            ],
        );
        if let Some(response) = self.response.as_deref() {
            writer.text(response);
        }
        if let Some(error) = self.error.as_deref() {
            writer.element("error", &[], error);
        }
        writer.close();
    }
}

impl AgentTask {
    /// Keep inbox order across the assignment boundary even when send times tie.
    fn write(&self, writer: &mut Writer) {
        let boundary = self
            .messages
            .iter()
            .position(|message| message.task_id.as_deref() == Some(self.task_id.as_str()))
            .unwrap_or(self.messages.len());
        let (earlier, later) = self.messages.split_at(boundary);
        for message in earlier {
            message.write(writer);
        }
        let mut attributes = vec![
            ("type", "assignment".into()),
            ("from", self.from.clone()),
            ("assignment_id", self.task_id.clone()),
        ];
        if let Some(time) = self.sent_at_ms {
            attributes.push(("sent_at_ms", time.to_string()));
        }
        writer.element(AGENT_MESSAGE, &attributes, &self.text);
        for message in later {
            message.write(writer);
        }
    }
}

impl AgentMessage {
    /// Render the original sender and send time on both live and deferred input.
    fn write(&self, writer: &mut Writer) {
        let mut attributes = vec![("type", "message".into()), ("from", self.from.clone())];
        if let Some(id) = &self.task_id {
            attributes.push(("assignment_id", id.clone()));
        }
        if let Some(time) = self.sent_at_ms {
            attributes.push(("sent_at_ms", time.to_string()));
        }
        writer.element(AGENT_MESSAGE, &attributes, &self.text);
    }
}

impl SessionMessage {
    fn write(&self, writer: &mut Writer) {
        let mut attributes = vec![("from_session_id", self.from_session_id.clone())];
        if !self.from_session_name.is_empty() {
            attributes.push(("from_session_name", self.from_session_name.clone()));
        }
        writer.element("session_message", &attributes, &self.text);
    }
}

/// Write one `<question_response>`.
fn reply_text(reply: &QuestionReply) -> &str {
    match &reply.response {
        QuestionReplyResponse::Answer { answer, .. }
        | QuestionReplyResponse::Correction { answer, .. } => answer,
        QuestionReplyResponse::Clarification { text, .. } => text,
    }
}

fn write_question_response(reply: &QuestionReply, writer: &mut Writer) {
    let kind = match &reply.response {
        QuestionReplyResponse::Answer { .. } => "answer",
        QuestionReplyResponse::Correction { .. } => "correction",
        QuestionReplyResponse::Clarification { .. } => "clarification",
    };
    writer.open(
        "question_response",
        &[
            ("id", reply.question_id.clone()),
            ("revision", reply.revision.to_string()),
            ("kind", kind.into()),
        ],
    );
    writer.element("question", &[], &reply.question);
    match &reply.response {
        QuestionReplyResponse::Answer { answer, .. }
        | QuestionReplyResponse::Correction { answer, .. } => {
            writer.element("answer", &[], answer);
        }
        QuestionReplyResponse::Clarification { options, text, .. } => {
            writer.open("options", &[]);
            for option in options {
                let mut attributes =
                    vec![("id", option.id.clone()), ("label", option.label.clone())];
                if option.recommended {
                    attributes.push(("recommended", "true".into()));
                }
                if option.description.trim().is_empty() {
                    writer.empty("option", &attributes);
                } else {
                    writer.element("option", &attributes, &option.description);
                }
            }
            writer.close();
            writer.element("clarification", &[], text);
        }
    }
    writer.close();
}
