use super::*;
use crate::error::{Context, Result};

/// Tracks an unresolved planning decision set across answers and clarification turns.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanElicitation {
    #[serde(default, skip_serializing_if = "ElicitationPurpose::is_workflow")]
    purpose: ElicitationPurpose,
    #[serde(default)]
    /// Retains the original deadline across navigation and host recovery.
    pub deadline: Option<forge_protocol::timeout::InputDeadline>,
    #[serde(default)]
    /// Records automatic submission even when every answer was already confirmed.
    pub resolution_source: forge_protocol::ResolutionSource,
    pub question_set: PlanQuestionSet,
    pub revision: u32,
    #[serde(default)]
    pub answer_revision: u64,
    #[serde(default)]
    pub answer_order: std::collections::BTreeMap<String, (String, u64)>,
    #[serde(default)]
    pub answer: Vec<PlanQuestionAnswer>,
    #[serde(default)]
    pub current_index: usize,
    #[serde(default)]
    pub clarification_active: bool,
}

impl PlanElicitation {
    /// Require explicit review confirmation independently of legacy question identifiers.
    pub fn require_review_confirmation(&mut self) {
        self.purpose = ElicitationPurpose::PlanReview;
        self.deadline = None;
    }

    /// Report unresolved decisions from their identities rather than the presentation cursor.
    pub fn has_pending_decisions(&self) -> bool {
        self.question_set.questions.iter().any(|question| {
            !self
                .answer
                .iter()
                .any(|answer| answer.question_id == question.id)
        })
    }

    /// Capture a workflow deadline while preserving explicit review confirmation.
    pub fn start_timeout(
        &mut self,
        timeout: forge_protocol::timeout::InputTimeout,
        now_ms: i64,
    ) -> Result<()> {
        if self.purpose == ElicitationPurpose::Workflow {
            self.deadline = timeout.deadline(now_ms)?;
        }
        Ok(())
    }

    /// Preserve confirmed responses and fill only unanswered questions before automatic submission.
    pub fn expire(&mut self) -> Result<()> {
        crate::error::ensure!(
            self.purpose != ElicitationPurpose::PlanReview,
            "plan review requires explicit confirmation"
        );
        for question in self.question_set.questions.clone() {
            if self
                .answer
                .iter()
                .any(|answer| answer.question_id == question.id)
            {
                continue;
            }
            let selected = question
                .options
                .iter()
                .find(|option| option.recommended)
                .or_else(|| question.options.first());
            let response = selected.map_or(PlanQuestionResponse::Skipped, |option| {
                PlanQuestionResponse::Selected {
                    option: option.label.clone(),
                    feedback: None,
                }
            });
            self.record_answer(
                &question.id,
                response,
                forge_protocol::ResolutionSource::Timeout,
            )?;
        }
        self.resolution_source = forge_protocol::ResolutionSource::Timeout;
        self.deadline = None;
        Ok(())
    }

    /// Build unresolved elicitation state from a normalized provider question set.
    pub fn new(question_set: PlanQuestionSet) -> Self {
        Self {
            purpose: ElicitationPurpose::Workflow,
            question_set,
            deadline: None,
            resolution_source: forge_protocol::ResolutionSource::User,
            revision: 1,
            answer_revision: 0,
            answer_order: Default::default(),
            answer: Vec::new(),
            current_index: 0,
            clarification_active: false,
        }
    }

    /// Replace provider questions while preserving responses that remain structurally valid.
    pub fn replace_question_set(&mut self, question_set: PlanQuestionSet) {
        self.answer.retain(|answer| {
            question_set
                .questions
                .iter()
                .find(|question| question.id == answer.question_id)
                .is_some_and(|question| validate_response(question, &answer.response).is_ok())
        });
        self.question_set = question_set;
        self.revision = self.revision.saturating_add(1);
        self.current_index = self
            .question_set
            .questions
            .iter()
            .position(|question| {
                !self
                    .answer
                    .iter()
                    .any(|answer| answer.question_id == question.id)
            })
            .unwrap_or(self.question_set.questions.len());
        self.clarification_active = false;
    }

    /// Resolve the question currently presented by the review UI.
    pub fn current_question(&self) -> Option<&PlanQuestion> {
        self.question_set.questions.get(self.current_index)
    }

    /// Resolve a question by its durable identifier for non-linear review navigation.
    pub fn question(&self, question_id: &str) -> Option<&PlanQuestion> {
        self.question_set
            .questions
            .iter()
            .find(|question| question.id == question_id)
    }

    /// Reopen a reviewed decision without consuming its prior selection as user feedback.
    pub fn begin_clarification(&mut self, question_id: &str) -> Result<()> {
        let question_index = if question_id == self.question_set.id {
            self.current_index
                .min(self.question_set.questions.len().saturating_sub(1))
        } else {
            self.question_set
                .questions
                .iter()
                .position(|question| question.id == question_id)
                .context("clarification question not found")?
        };
        let question = self
            .question_set
            .questions
            .get(question_index)
            .context("clarification requires a question")?;
        self.answer
            .retain(|answer| answer.question_id != question.id);
        self.current_index = question_index;
        self.revision = self.revision.saturating_add(1);
        self.clarification_active = true;
        Ok(())
    }

    /// Commit one response and advance presentation to the next question.
    pub fn answer(&mut self, question_id: &str, response: PlanQuestionResponse) -> Result<()> {
        self.record_answer(
            question_id,
            response,
            forge_protocol::ResolutionSource::User,
        )
    }

    fn record_answer(
        &mut self,
        question_id: &str,
        response: PlanQuestionResponse,
        source: forge_protocol::ResolutionSource,
    ) -> Result<()> {
        let question_index = self
            .question_set
            .questions
            .iter()
            .position(|question| question.id == question_id)
            .context("planning question not found")?;
        validate_response(&self.question_set.questions[question_index], &response)?;
        self.answer
            .retain(|answer| answer.question_id != question_id);
        self.answer.push(PlanQuestionAnswer {
            source,
            question_id: question_id.to_owned(),
            response,
        });
        self.answer_revision += 1;
        self.current_index = self
            .question_set
            .questions
            .iter()
            .position(|question| {
                !self
                    .answer
                    .iter()
                    .any(|answer| answer.question_id == question.id)
            })
            .unwrap_or(self.question_set.questions.len());
        self.clarification_active = false;
        Ok(())
    }

    /// Commit an explicit conversational answer and reopen presentation at the next decision.
    pub fn answer_from_model(
        &mut self,
        question_id: &str,
        response: PlanQuestionResponse,
    ) -> Result<()> {
        self.answer(question_id, response)?;
        self.revision = self.revision.saturating_add(1);
        Ok(())
    }

    /// Serialize every decision for the planning continuation contract.
    pub fn feedback(&self) -> String {
        let mut line_list = vec!["Planning feedback:".to_owned()];
        for question in &self.question_set.questions {
            let answer = self
                .answer
                .iter()
                .find(|answer| answer.question_id == question.id);
            let value = match answer.map(|answer| &answer.response) {
                Some(PlanQuestionResponse::Selected { option, feedback }) => feedback
                    .as_ref()
                    .filter(|feedback| !feedback.trim().is_empty())
                    .map(|feedback| format!("{option} — {feedback}"))
                    .unwrap_or_else(|| option.clone()),
                Some(PlanQuestionResponse::Other { text }) => text.clone(),
                Some(PlanQuestionResponse::Skipped) | None => {
                    "[intentionally unanswered; continue with best judgment]".into()
                }
            };
            let provenance = if answer
                .is_some_and(|answer| answer.source == forge_protocol::ResolutionSource::Timeout)
            {
                " [automatic timeout]"
            } else {
                ""
            };
            line_list.push(format!("- {}{provenance}: {value}", question.header));
        }
        if self.resolution_source == forge_protocol::ResolutionSource::Timeout {
            line_list.insert(0, "The questions timed out, and the user may be unavailable. Harness kept the answers the user confirmed, selected defaults for the rest, and skipped questions without options. Automatic selections are not user answers. Continue cautiously with the available context and existing permissions.".into());
        }
        line_list.join("\n")
    }
}

fn validate_response(question: &PlanQuestion, response: &PlanQuestionResponse) -> Result<()> {
    match response {
        PlanQuestionResponse::Selected { option, .. } => crate::error::ensure!(
            question
                .options
                .iter()
                .any(|choice| choice.label == *option),
            "selected planning option does not exist"
        ),
        PlanQuestionResponse::Other { text } => {
            crate::error::ensure!(
                question.allow_freeform,
                "planning question forbids free-form answers"
            );
            crate::error::ensure!(
                !text.trim().is_empty(),
                "free-form planning answer cannot be empty"
            );
        }
        PlanQuestionResponse::Skipped => {}
    }
    Ok(())
}
use serde::{Deserialize, Serialize};
/// Represents one selectable answer for a planning question.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestionOption {
    #[serde(default)]
    /// Marks the provider-recommended default for automatic answering.
    pub recommended: bool,
    pub label: String,
    pub description: String,
}

/// Represents one structured decision requested while creating a plan.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestion {
    #[serde(default)]
    pub id: String,
    pub header: String,
    pub question: String,
    #[serde(default)]
    pub options: Vec<PlanQuestionOption>,
    #[serde(default = "default_allow_freeform")]
    pub allow_freeform: bool,
}

/// Represents one atomic set of planning decisions presented to the user.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestionSet {
    #[serde(default)]
    pub id: String,
    pub questions: Vec<PlanQuestion>,
}

/// Defines one committed response to a planning question.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum PlanQuestionResponse {
    Selected {
        option: String,
        feedback: Option<String>,
    },
    Other {
        text: String,
    },
    Skipped,
}

/// Defines how one planning question left the pending decision set.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanQuestionResolutionKind {
    Answered,
    Skipped,
    Withdrawn,
}

/// Stores one immutable planning decision so resolved questions cannot become pending again.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestionResolution {
    pub question_id: String,
    pub content_digest: String,
    pub kind: PlanQuestionResolutionKind,
    pub response: Option<PlanQuestionResponse>,
    pub resolved_at_ms: i64,
}

/// Owns durable planning decisions independently from transient elicitation presentation.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestionLedger {
    #[serde(default)]
    pub resolution: Vec<PlanQuestionResolution>,
}

impl PlanQuestionLedger {
    /// Record one terminal decision without allowing its identity to resolve twice.
    pub fn resolve(
        &mut self,
        question: &PlanQuestion,
        response: Option<PlanQuestionResponse>,
        resolved_at_ms: i64,
    ) {
        let content_digest = question.content_digest();
        if self
            .resolution
            .iter()
            .any(|item| item.question_id == question.id || item.content_digest == content_digest)
        {
            return;
        }
        let kind = match response.as_ref() {
            Some(PlanQuestionResponse::Skipped) => PlanQuestionResolutionKind::Skipped,
            Some(_) => PlanQuestionResolutionKind::Answered,
            None => PlanQuestionResolutionKind::Withdrawn,
        };
        self.resolution.push(PlanQuestionResolution {
            question_id: question.id.clone(),
            content_digest,
            kind,
            response,
            resolved_at_ms,
        });
    }

    /// Remove questions whose logical identifier or canonical content already resolved.
    pub fn unresolved(&self, mut question_set: PlanQuestionSet) -> Option<PlanQuestionSet> {
        question_set.questions.retain(|question| {
            let content_digest = question.content_digest();
            !self.resolution.iter().any(|item| {
                item.question_id == question.id || item.content_digest == content_digest
            })
        });
        (!question_set.questions.is_empty()).then_some(question_set)
    }
}

/// Associates one durable response with its planning question.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestionAnswer {
    #[serde(default)]
    /// Records whether the user or an elapsed deadline supplied this response.
    pub source: forge_protocol::ResolutionSource,
    pub question_id: String,
    pub response: PlanQuestionResponse,
}

/// Represents one model-reported reason that no pending user decision remains.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanQuestionWithdrawal {
    pub reason: String,
}

/// Distinguish time-bounded workflow questions from review decisions requiring explicit confirmation.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ElicitationPurpose {
    #[default]
    Workflow,
    PlanReview,
}

impl ElicitationPurpose {
    /// Preserve the established wire shape for ordinary workflow elicitation.
    pub fn is_workflow(&self) -> bool {
        *self == Self::Workflow
    }
}
impl PlanQuestionSet {
    /// Build a free-form fallback from an ordinary assistant question.
    pub fn freeform(question: String) -> Self {
        Self {
            id: String::new(),
            questions: vec![PlanQuestion {
                id: String::new(),
                header: "Planning feedback".into(),
                question,
                options: Vec::new(),
                allow_freeform: true,
            }],
        }
    }

    /// Assign durable identifiers and validate the question set before persistence.
    pub fn normalize(self) -> Result<Self> {
        self.normalize_for(ElicitationPurpose::Workflow)
    }

    /// Validate option limits from the question's domain purpose instead of an opaque identifier.
    pub fn normalize_for(mut self, purpose: ElicitationPurpose) -> Result<Self> {
        crate::error::ensure!(
            !self.questions.is_empty() && self.questions.len() <= 3,
            "planning feedback must contain between one and three questions"
        );
        if self.id.is_empty() {
            self.id = self.content_digest();
        }
        for (index, question) in self.questions.iter_mut().enumerate() {
            crate::error::ensure!(
                !question.question.trim().is_empty(),
                "planning question text cannot be empty"
            );
            let option_count = match purpose {
                ElicitationPurpose::Workflow => 2..=3,
                ElicitationPurpose::PlanReview => 1..=4,
            };
            crate::error::ensure!(
                question.options.is_empty() || option_count.contains(&question.options.len()),
                "workflow questions require two or three choices; review questions require one to four"
            );
            for option in &mut question.options {
                option.recommended |= option.label.to_ascii_lowercase().contains("(recommended)");
                crate::error::ensure!(
                    !option.label.trim().is_empty() && !option.description.trim().is_empty(),
                    "planning question choices require labels and descriptions"
                );
            }
            if question.id.is_empty() {
                question.id = question.content_digest();
            }
            if question.header.trim().is_empty() {
                question.header = format!("Question {}", index + 1);
            }
        }
        Ok(self)
    }
}

impl PlanQuestion {
    /// Build a stable identity from the user-visible decision content.
    pub fn content_digest(&self) -> String {
        let mut digest = Sha256::new();
        digest.update(self.question.trim().as_bytes());
        digest.update([0]);
        digest.update([u8::from(self.allow_freeform)]);
        for option in &self.options {
            digest.update([0]);
            digest.update(option.label.trim().as_bytes());
            digest.update([0]);
            digest.update(option.description.trim().as_bytes());
        }
        format!("{:x}", digest.finalize())
    }
}

impl PlanQuestionSet {
    /// Build a stable set identity from ordered question content.
    fn content_digest(&self) -> String {
        let mut digest = Sha256::new();
        for question in &self.questions {
            digest.update(question.content_digest().as_bytes());
            digest.update([0]);
        }
        format!("{:x}", digest.finalize())
    }
}

fn default_allow_freeform() -> bool {
    true
}
