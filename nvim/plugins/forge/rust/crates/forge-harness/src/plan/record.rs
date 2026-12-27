use super::state_machine::{PlanEvent, PlanStateMachine};
use super::{
    PlanAnnotationInput, PlanElicitation, PlanQuestion, PlanQuestionOption, PlanQuestionResponse,
    PlanQuestionSet, PlanState,
};
use crate::error::{Context, Result};
use crate::task::{ExecuteSelection, TurnBudget};
use forge_plan::PlanDocument;
use forge_provider_api::approval::ApprovalMode;
use forge_provider_api::forge::PlanEdit;
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

/// One durable plan and the exact digest under review.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanRecord {
    pub id: String,
    pub session_id: String,
    pub request: String,
    #[serde(default)]
    pub title: String,
    pub state: PlanState,
    pub working_path: String,
    #[serde(default)]
    pub document_version: u64,
    pub model_revision: u32,
    #[serde(default)]
    pub submitted_version: Option<u64>,
    #[serde(default)]
    pub accepted_revision: Option<u32>,
    pub user_revision: u32,
    #[serde(default)]
    /// Retains ordered edits the user applied with the review tools to the current model
    /// revision. Every prompt to the planner while they are pending reports them, and a later
    /// model revision retires the ones a prompt delivered.
    pub manual_changes: Vec<forge_provider_api::forge::PlanEdit>,
    /// Saved review comments that no prompt delivered and whose lines a later model revision no
    /// longer has. They stay pending, without a line, until a prompt to the planner carries them.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub unplaced_review_comments: Vec<String>,
    pub review_digest: Option<String>,
    pub accepted_digest: Option<String>,
    /// Retain revision-scoped review evidence without creating a separate approval lifecycle.
    #[serde(default)]
    pub review: Option<PlanReview>,
    #[serde(default)]
    pub generation: PlanGeneration,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

impl PlanRecord {
    /// Identify the frozen copy to review when the working version still matches it.
    pub(crate) fn reviewed_revision(&self) -> Option<u32> {
        if self.submitted_version != Some(self.document_version) {
            return None;
        }
        Some(match self.state {
            PlanState::Accepted => self.accepted_revision.unwrap_or(self.model_revision),
            _ => self.model_revision,
        })
    }

    /// Compare the active implementation contract with the frozen revision read from disk.
    pub(crate) fn matches_accepted(&self, revision: u32, document: &PlanDocument) -> Result<bool> {
        Ok(self.accepted_revision == Some(revision)
            && self.accepted_digest.as_deref() == Some(forge_plan::digest_serialized(document)?.as_str()))
    }

    /// Restore the accepted contract after the reviewer rejected its replacement.
    pub(crate) fn restore_accepted(&mut self, accepted: PlanDocument) {
        self.state = PlanState::Accepted;
        self.document_version = accepted.version;
        self.title = accepted.title;
        self.review_digest = self.accepted_digest.clone();
        self.review = None;
    }

    /// Bind the decision to a retained submission, or allocate a revision for changed work.
    /// The caller must publish the reviewed document when a new revision is allocated.
    pub(crate) fn freeze_review(
        &mut self,
        reviewed: &PlanDocument,
        previous: Option<&PlanDocument>,
    ) -> Result<Option<String>> {
        if self.submitted_version == Some(reviewed.version) {
            return Ok(Some(self.review_digest.clone().context("submitted plan digest is missing")?));
        }
        if let Some(previous) = previous
            && previous.plans_same_work(reviewed)?
        {
            return Ok(Some(forge_plan::digest_serialized(previous)?));
        }
        crate::error::ensure!(
            self.document_version == reviewed.version,
            "plan version changed before review decision"
        );
        self.model_revision = self.model_revision.checked_add(1).context("plan revision exhausted")?;
        self.submitted_version = Some(reviewed.version);
        Ok(None)
    }

    /// Authorize a decision against the current review, including an optional editor guard.
    pub(crate) fn require_review(
        &self,
        session_id: &str,
        expected: Option<&str>,
        changed: &str,
    ) -> Result<&str> {
        crate::error::ensure!(
            self.session_id == session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            matches!(self.state, PlanState::AwaitingReview | PlanState::Accepted),
            "plan does not await review"
        );
        let digest = self.review_digest.as_deref().context("submitted plan digest is missing")?;
        crate::error::ensure!(expected.is_none_or(|expected| expected == digest), "{changed}");
        Ok(digest)
    }

    /// Advance the submitted revision and retire only feedback a planner prompt carried.
    /// Report whether every comment and edit has reached the planner.
    pub(crate) fn replace_submission(
        &mut self,
        revision: u32,
        version: u64,
        digest: String,
        mut history: ReviewCommentHistory,
        unplaced: Vec<String>,
        has_unsent_comment: bool,
    ) -> bool {
        self.manual_changes.retain(|edit| {
            match history.edits.iter().position(|candidate| candidate == edit) {
                Some(index) => {
                    history.edits.remove(index);
                    false
                }
                None => true,
            }
        });
        self.unplaced_review_comments
            .retain(|body| !history.unplaced.contains(body));
        self.unplaced_review_comments.extend(unplaced);
        self.model_revision = revision;
        self.document_version = version;
        self.submitted_version = Some(version);
        self.review_digest = Some(digest);
        !has_unsent_comment
            && self.manual_changes.is_empty()
            && self.unplaced_review_comments.is_empty()
    }

    /// Summarize the plan for the artifact picker when it has a working file and remains visible.
    /// Cancelled plans remain accessible from their transcript rows.
    pub(crate) fn artifact_summary(&self) -> Option<ArtifactSummary> {
        if self.working_path.is_empty() || self.state == PlanState::Cancelled {
            return None;
        }
        Some(ArtifactSummary {
            id: self.id.clone(),
            title: self.title.clone(),
            state: self.state,
            working_path: self.working_path.clone(),
            created_at_ms: self.created_at_ms,
            updated_at_ms: self.updated_at_ms,
        })
    }

    /// Get retained user-review questions only while this plan is awaiting review.
    /// Answered questions remain available for reopening and an explicit execute/continue action.
    pub fn review_questions(&self) -> Option<&PlanElicitation> {
        if self.state != PlanState::AwaitingReview {
            return None;
        }
        self.review
            .as_ref()
            .map(|review| &review.elicitation)
            .filter(|questions| !questions.question_set.questions.is_empty())
    }


    /// Accept the current model revision under its submitted digest and retire its review.
    ///
    /// An accepted plan can be accepted again, which keeps its state.
    pub(crate) fn accept(&mut self, digest: String, now_ms: i64) -> Result<()> {
        if self.state != PlanState::Accepted {
            PlanStateMachine::apply(self, PlanEvent::Accepted, now_ms)?;
        }
        self.accepted_digest = Some(digest);
        self.accepted_revision = Some(self.model_revision);
        self.review = None;
        Ok(())
    }
}

/// Turn allowance spent drafting the plan.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanGeneration {
    #[serde(flatten)]
    pub budget: TurnBudget,
}

/// Review evidence and questions for one plan revision.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanReview {
    pub(crate) review_digest: String,
    /// Identify the approval question without interpreting opaque set or question identities.
    approval_question_id: String,
    /// Inline feedback captured with the approved source snapshot.
    #[serde(default)]
    pub(crate) annotations: Vec<PlanAnnotationInput>,
    /// The reviewer's optional acceptance note.
    #[serde(default)]
    pub(crate) overall_comment: Option<String>,
    #[serde(default)]
    pub(crate) saved_source_digest: Option<String>,
    pub(crate) approval_mode_list: Vec<ApprovalMode>,
    /// Preserve execution configuration selected before review questions are answered.
    #[serde(default)]
    pub(crate) execution_request: Option<ExecuteSelection>,
    pub(crate) elicitation: PlanElicitation,
}

impl PlanReview {
    /// Create review questions from the normalized execution approval modes.
    pub(crate) fn new(review_digest: String, approval_mode_list: &[ApprovalMode]) -> Result<Self> {
        crate::error::ensure!(
            !approval_mode_list.is_empty(),
            "the active provider exposes no execution mode"
        );
        let identity = uuid::Uuid::new_v4();
        let approval_question_id = format!("review-execution-mode:{identity}");
        let question = PlanQuestion {
            id: approval_question_id.clone(),
            header: "Tool approval".into(),
            question: "How should execution handle tool approval?".into(),
            options: approval_mode_list
                .iter()
                .copied()
                .map(|mode| PlanQuestionOption {
                    recommended: false,
                    label: approval_mode_option_label(mode).into(),
                    description: approval_mode_option_description(mode).into(),
                })
                .collect(),
            allow_freeform: false,
        };
        let question_set = PlanQuestionSet {
            id: format!("plan-review:{identity}"),
            questions: vec![question],
        };
        Ok(Self {
            review_digest,
            approval_question_id,
            annotations: Vec::new(),
            overall_comment: None,
            saved_source_digest: None,
            approval_mode_list: approval_mode_list.to_vec(),
            execution_request: None,
            elicitation: PlanElicitation::new(question_set),
        })
    }

    /// Resolve execution approval from the committed answers to this review question set.
    pub(crate) fn approval_mode(&self) -> Result<ApprovalMode> {
        if self.approval_mode_list.len() == 1 {
            return Ok(self.approval_mode_list[0]);
        }
        match selected_option(&self.elicitation, &self.approval_question_id)? {
            "ask" => Ok(ApprovalMode::Ask),
            "deny" => Ok(ApprovalMode::Deny),
            "allow" => Ok(ApprovalMode::Allow),
            option => crate::error::bail!("unsupported execution access choice {option:?}"),
        }
    }
}

/// Plan information for the Harness picker and winbar.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ArtifactSummary {
    pub id: String,
    pub(crate) title: String,
    pub(crate) state: PlanState,
    pub(crate) working_path: String,
    pub(crate) created_at_ms: i64,
    pub(crate) updated_at_ms: i64,
}

/// The comments and edits prompts carried to the planner for one model revision.
#[derive(Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ReviewCommentHistory {
    /// The model revision addressed by the prompts.
    pub(super) model_revision: u32,
    /// The edits pending when the latest prompt carried them, in their recorded order.
    edits: Vec<PlanEdit>,
    /// Saved comments any prompt carried, by annotation identity.
    comment_ids: BTreeSet<String>,
    /// Comments without rows that the latest prompt carried.
    unplaced: Vec<String>,
}

impl ReviewCommentHistory {
    /// Record what a prompt carried for this revision, including saved comment identities.
    pub(super) fn record_prompt(
        &mut self,
        plan: &PlanRecord,
        comment_ids: impl IntoIterator<Item = String>,
    ) {
        self.model_revision = plan.model_revision;
        self.edits.clone_from(&plan.manual_changes);
        self.unplaced.clone_from(&plan.unplaced_review_comments);
        self.comment_ids.extend(comment_ids);
    }

    /// Check whether a prompt already carried this comment.
    pub(super) fn contains_comment(&self, id: &str) -> bool {
        self.comment_ids.contains(id)
    }
}

fn selected_option<'a>(elicitation: &'a PlanElicitation, question_id: &str) -> Result<&'a str> {
    let answer = elicitation
        .answer
        .iter()
        .find(|answer| answer.question_id == question_id)
        .with_context(|| format!("review question {question_id:?} has no answer"))?;
    match &answer.response {
        PlanQuestionResponse::Selected { option, .. } => Ok(option),
        PlanQuestionResponse::Other { .. } | PlanQuestionResponse::Skipped => {
            crate::error::bail!("review question {question_id:?} requires a selected option")
        }
    }
}

const fn approval_mode_option_label(mode: ApprovalMode) -> &'static str {
    match mode {
        ApprovalMode::Ask => "ask",
        ApprovalMode::Deny => "deny",
        ApprovalMode::Allow => "allow",
    }
}

const fn approval_mode_option_description(mode: ApprovalMode) -> &'static str {
    match mode {
        ApprovalMode::Ask => "Apply saved rules and ask for remaining requests.",
        ApprovalMode::Deny => "Reject requests that require approval.",
        ApprovalMode::Allow => "Approve remaining requests once, preserving explicit denies.",
    }
}

/// Build a generating plan with no submitted revision or pending review changes.
#[cfg(test)]
pub(crate) fn fixture_plan(id: &str, request: &str) -> PlanRecord {
    PlanRecord {
        id: id.into(),
        session_id: "session".into(),
        request: request.into(),
        title: String::new(),
        state: PlanState::Generating,
        working_path: "working.json".into(),
        document_version: 0,
        model_revision: 0,
        submitted_version: None,
        accepted_revision: None,
        user_revision: 0,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        review_digest: None,
        accepted_digest: None,
        review: None,
        generation: Default::default(),
        created_at_ms: 1,
        updated_at_ms: 1,
    }
}
