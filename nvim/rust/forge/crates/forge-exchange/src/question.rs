//! Record user decisions and the task and exchange that requested them.
pub use crate::input::{QuestionId, QuestionMessageKind};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

/// Explain why a question lost its task authority.
pub const TASK_QUESTION_RETIRED_REASON: &str =
    "The owning task was cancelled, cleared, or replaced";

/// Specify whether unresolved input blocks execution.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum QuestionRequirement {
    #[default]
    Optional,
    Required,
}

/// Select whether an answer resumes a waiting tool or enters the input journal.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum QuestionDelivery {
    #[default]
    Message,
    ToolResult,
}

/// Describe a choice independently of its user-visible label.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QuestionOption {
    pub id: String,
    pub label: String,
    pub description: String,
    #[serde(default)]
    pub recommended: bool,
}

/// Preserve one immutable version of a question's wording and choices.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QuestionContent {
    pub revision: u64,
    pub header: String,
    pub question: String,
    pub options: Vec<QuestionOption>,
}

/// Preserve an explicit user answer without treating a recommendation as consent.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum QuestionAnswer {
    Selected {
        option_id: String,
        feedback: Option<String>,
    },
    Other {
        text: String,
    },
}

/// Record why a question no longer needs an answer.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum QuestionResolution {
    Pending,
    Answered {
        answer: QuestionAnswer,
        message_id: String,
    },
    Dismissed,
    Withdrawn {
        reason: String,
    },
    Retired {
        reason: String,
    },
}

/// Preserve an attributed discussion item and its delivery identity.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QuestionMessage {
    pub id: String,
    pub kind: QuestionMessageKind,
    pub text: String,
    pub reply_to: Option<String>,
}

/// Retain a question across exchanges while keeping its original task attribution.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QuestionRecord {
    pub id: QuestionId,
    pub exchange_id: String,
    pub task_id: Option<String>,
    pub phase: Option<crate::task::TaskPhase>,
    pub requirement: QuestionRequirement,
    /// Answer destination chosen when the question was created.
    #[serde(default)]
    pub delivery: QuestionDelivery,
    pub content: QuestionContent,
    pub previous: Vec<QuestionContent>,
    pub resolution: QuestionResolution,
    pub discussion: Vec<QuestionMessage>,
}

impl QuestionRecord {
    /// Check whether this question still needs a decision.
    pub fn pending(&self) -> bool {
        matches!(self.resolution, QuestionResolution::Pending)
    }
}

/// Publish the authoritative question list independently of transient execution state.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct QuestionSnapshot {
    pub revision: u64,
    pub questions: Vec<QuestionRecord>,
}

impl QuestionSnapshot {
    /// Capture open question identities and current wording for the next provider message.
    pub fn prompt_questions(&self) -> forge_provider_api::forge::PendingQuestions {
        use forge_provider_api::forge::{PendingQuestion, PendingQuestions, QuestionOption};
        PendingQuestions {
            questions: self
                .questions
                .iter()
                .filter(|question| question.pending())
                .map(|question| PendingQuestion {
                    id: question.id.as_str().to_owned(),
                    revision: Some(question.content.revision),
                    header: question.content.header.clone(),
                    question: question.content.question.clone(),
                    options: question
                        .content
                        .options
                        .iter()
                        .map(|option| QuestionOption {
                            label: option.label.clone(),
                            description: option.description.clone(),
                            recommended: option.recommended,
                        })
                        .collect(),
                    allow_freeform: true,
                    answer: None,
                })
                .collect(),
        }
    }

    /// Preserve the turn's required-input stop even after a fast answer resolves the gate.
    pub fn required_in_exchange(&self, exchange_id: &str) -> bool {
        self.questions.iter().any(|question| {
            question.exchange_id == exchange_id
                && question.requirement == QuestionRequirement::Required
                && question.delivery == QuestionDelivery::Message
        })
    }

    /// Check the required-input gate without interpreting optional questions as waits.
    pub fn required_pending(&self) -> bool {
        self.questions.iter().any(|question| {
            question.pending() && question.requirement == QuestionRequirement::Required
        })
    }
}

/// Format the exact authored answer for delivery and historical display.
pub fn answer_text(content: &QuestionContent, answer: &QuestionAnswer) -> Result<String> {
    match answer {
        QuestionAnswer::Selected {
            option_id,
            feedback,
        } => {
            let option = content
                .options
                .iter()
                .find(|option| &option.id == option_id)
                .context("selected choice does not belong to this question revision")?;
            Ok(format!(
                "{}{}",
                option.label,
                feedback
                    .as_ref()
                    .map(|text| format!("\n{text}"))
                    .unwrap_or_default()
            ))
        }
        QuestionAnswer::Other { text } => {
            ensure!(!text.trim().is_empty(), "answer is empty");
            Ok(text.clone())
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn saved_required_question_preserves_the_stop_after_an_answer() -> Result<()> {
        let mut snapshot: QuestionSnapshot = serde_json::from_value(serde_json::json!({
            "revision": 4,
            "questions": [{
                "id": "question",
                "exchange_id": "exchange",
                "task_id": "task",
                "phase": "review",
                "requirement": "required",
                "content": {
                    "revision": 1, "header": "Strategy", "question": "Which path?", "options": []
                },
                "previous": [],
                "resolution": {"kind": "pending"},
                "discussion": []
            }]
        }))?;
        assert!(snapshot.required_pending());
        assert_eq!(snapshot.questions[0].delivery, QuestionDelivery::Message);
        assert_eq!(
            snapshot.questions[0].phase,
            Some(crate::task::TaskPhase::Review)
        );
        snapshot.questions[0].resolution = QuestionResolution::Answered {
            answer: QuestionAnswer::Other {
                text: "North".into(),
            },
            message_id: "answer".into(),
        };
        assert!(!snapshot.required_pending());
        assert!(snapshot.required_in_exchange("exchange"));
        assert!(!snapshot.required_in_exchange("other"));
        assert!(snapshot.prompt_questions().questions.is_empty());
        Ok(())
    }
}
