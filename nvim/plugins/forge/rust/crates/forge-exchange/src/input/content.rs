/// Preserve message meaning independently of the active-turn route.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum UserInputContent {
    UserText {
        text: String,
    },
    /// Link the admitted request back to its Status source.
    StatusChange {
        text: String,
        context: Box<forge_provider_api::forge::StatusDiffContext>,
    },
    /// Preserve host check evidence through steering and transcript replay.
    CheckResult {
        result: Box<forge_provider_api::forge::CheckResult>,
    },
    QuestionResponse {
        responses: Vec<QuestionReplyContent>,
    },
}

impl UserInputContent {
    pub fn user_text(text: String) -> Self {
        Self::UserText { text }
    }

    pub fn label(&self) -> String {
        match self {
            Self::UserText { text } | Self::StatusChange { text, .. } => text.clone(),
            Self::CheckResult { result } => {
                forge_provider_api::forge::TurnInput::check_result_label(
                    &result.run_id,
                    result.state,
                )
            }
            Self::QuestionResponse { responses } => {
                forge_provider_api::forge::TurnInput::question_batch_label(
                    responses.iter().map(|response| &response.reply),
                )
            }
        }
    }

    pub fn question_replies(&self) -> &[QuestionReplyContent] {
        match self {
            Self::UserText { .. } | Self::StatusChange { .. } | Self::CheckResult { .. } => &[],
            Self::QuestionResponse { responses } => responses,
        }
    }

    pub(crate) fn is_question_reply(&self) -> bool {
        matches!(self, Self::QuestionResponse { .. })
    }
}

/// Freeze the answered revision and its display value with the exact provider reply.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct QuestionReplyContent {
    pub reply: forge_provider_api::QuestionReply,
    pub question: forge_plan::PlanQuestion,
    pub value: forge_plan::PlanQuestionResponse,
}
