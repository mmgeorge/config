use super::review_annotation::ReviewAnnotation;
use super::{
    ElicitationPurpose, PlanAnnotationInput, PlanElicitation, PlanQuestion, PlanQuestionLedger,
    PlanQuestionOption, PlanQuestionResponse, PlanQuestionSet, PlanState, PlanViolation,
};
use crate::error::{Context, Result};
use crate::session::{ApprovalMode, continuation::ContinuationBudget};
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
    #[serde(default)]
    pub elicitation: Option<PlanElicitation>,
    /// Retain revision-scoped review evidence without creating a separate approval lifecycle.
    #[serde(default, alias = "acceptance")]
    pub review: Option<PlanReview>,
    #[serde(default)]
    pub question_ledger: PlanQuestionLedger,
    #[serde(default)]
    pub generation: PlanGeneration,
    #[serde(default)]
    pub validation_warning: Vec<PlanViolation>,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

impl PlanRecord {
    /// Summarize the plan for the artifact picker when it has a working file and remains visible.
    /// Cancelled and rejected plans remain accessible from their transcript rows.
    pub(crate) fn artifact_summary(&self) -> Option<ArtifactSummary> {
        if self.working_path.is_empty()
            || matches!(self.state, PlanState::Cancelled | PlanState::Rejected)
        {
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

    /// Retire the review feedback prompts carried for the replaced revision.
    ///
    /// The edits and row-less comments a prompt carried leave the record; the ones recorded after
    /// the latest prompt stay pending, and `unplaced` adds the carried comments the new revision
    /// has no rows for.
    pub(crate) fn retire_sent_review(
        &mut self,
        mut history: ReviewCommentHistory,
        unplaced: Vec<String>,
    ) {
        self.manual_changes.retain(|edit| {
            match history
                .edits
                .iter()
                .position(|candidate| candidate == edit)
            {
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
    }
}

/// Plan generation attempts and canonical document progress.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanGeneration {
    #[serde(flatten)]
    pub budget: ContinuationBudget,
    pub canonical_revision: u32,
}

impl PlanGeneration {
    /// Count one completed response and allow continuation while its progress budget remains.
    pub fn observe(&mut self, canonical_progress: bool) -> bool {
        self.budget.observe(canonical_progress)
    }

    /// Reset the bounded continuation budget while retaining plan and question state.
    pub fn reset(&mut self) {
        self.budget.reset();
    }

    /// Start a new progress interval after the user resolves pending input.
    pub fn reset_no_progress(&mut self) {
        self.budget.reset_no_progress();
    }
}

/// Review evidence and questions for one plan revision.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanReview {
    pub review_digest: String,
    /// Identify the approval question without interpreting opaque set or question identities.
    #[serde(default = "legacy_approval_question_id")]
    approval_question_id: String,
    /// Inline feedback captured with the approved source snapshot.
    #[serde(default)]
    pub annotations: Vec<PlanAnnotationInput>,
    /// The reviewer's optional acceptance note.
    #[serde(default)]
    pub overall_comment: Option<String>,
    #[serde(default)]
    pub saved_source_digest: Option<String>,
    pub approval_mode_list: Vec<ApprovalMode>,
    /// Preserve execution configuration selected before review questions are answered.
    #[serde(default)]
    pub(crate) execution_request: Option<crate::session::tasks::command::ExecuteSelection>,
    #[serde(deserialize_with = "deserialize_review_elicitation")]
    pub elicitation: PlanElicitation,
}

impl PlanReview {
    /// Create review questions from the normalized execution approval modes.
    pub fn new(review_digest: String, approval_mode_list: &[ApprovalMode]) -> Result<Self> {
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
        }
        .normalize_for(ElicitationPurpose::PlanReview)?;
        let mut elicitation = PlanElicitation::new(question_set);
        elicitation.require_review_confirmation();
        Ok(Self {
            review_digest,
            approval_question_id,
            annotations: Vec::new(),
            overall_comment: None,
            saved_source_digest: None,
            approval_mode_list: approval_mode_list.to_vec(),
            execution_request: None,
            elicitation,
        })
    }

    /// Resolve execution approval from the committed answers to this review question set.
    pub fn approval_mode(&self) -> Result<ApprovalMode> {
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
pub struct ArtifactSummary {
    pub id: String,
    pub title: String,
    pub state: PlanState,
    pub working_path: String,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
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

    /// Check for feedback that no prompt has carried.
    pub(super) fn is_unsent(&self, annotation: &ReviewAnnotation) -> bool {
        (!annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty())
            && !self.comment_ids.contains(&annotation.id)
    }
}

/// Append review edits to a plan's manual change list, keeping check selections as the net
/// difference from the submitted revision.
///
/// Review tools send only the choices that change the visible selection, and both check
/// selection and test coverage scope are binary, so an earlier entry for the same id records the
/// submitted value's opposite. A later entry for that id with a different value therefore
/// restores the submitted choice, and both entries leave the list.
pub(crate) fn record_manual_changes(
    changes: &mut Vec<PlanEdit>,
    edits: impl IntoIterator<Item = PlanEdit>,
) {
    for edit in edits {
        let earlier = changes.iter().position(|change| match (change, &edit) {
            (PlanEdit::SetCheck { id: earlier, .. }, PlanEdit::SetCheck { id, .. })
            | (PlanEdit::SetTestScope { id: earlier, .. }, PlanEdit::SetTestScope { id, .. }) => {
                earlier == id
            }
            _ => false,
        });
        match earlier {
            Some(index) if changes[index] == edit => {}
            Some(index) => {
                changes.remove(index);
            }
            None => changes.push(edit),
        }
    }
}

/// Require explicit confirmation when loading saved review questions.
fn deserialize_review_elicitation<'de, D>(
    deserializer: D,
) -> std::result::Result<PlanElicitation, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let mut elicitation = PlanElicitation::deserialize(deserializer)?;
    elicitation.require_review_confirmation();
    Ok(elicitation)
}

/// Preserve the approval question identity used by existing stored review data.
fn legacy_approval_question_id() -> String {
    "acceptance-execution-mode".into()
}

fn selected_option<'a>(elicitation: &'a PlanElicitation, question_id: &str) -> Result<&'a str> {
    let answer = elicitation
        .answer
        .iter()
        .find(|answer| answer.question_id == question_id)
        .with_context(|| format!("review question {question_id:?} has no answer"))?;
    crate::error::ensure!(
        answer.source == crate::session::ResolutionSource::User,
        "review approval requires an explicit user decision"
    );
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
        elicitation: None,
        review: None,
        question_ledger: Default::default(),
        generation: Default::default(),
        validation_warning: Vec::new(),
        created_at_ms: 1,
        updated_at_ms: 1,
    }
}
