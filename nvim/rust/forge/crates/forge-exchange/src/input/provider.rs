use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// One logical input: its typed Harness content and the files admitted with it.
///
/// [`forge_provider_api::forge::TurnInput`] decides which `<forge>` elements and instructions the
/// turn carries; the user's own words exist only in the kinds where the user typed something.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(transparent)]
pub struct ProviderInput(Arc<ProviderInputContent>);

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct ProviderInputContent {
    turn: forge_provider_api::forge::TurnInput,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// Files explicitly admitted with this input, never discovered from its contents.
    attachments: Vec<super::InputAttachment>,
    #[serde(skip)]
    authored_prompt_id: Option<super::PromptId>,
}

impl ProviderInput {
    /// Build input for one typed turn.
    pub fn new(turn: forge_provider_api::forge::TurnInput) -> Self {
        Self(Arc::new(ProviderInputContent {
            turn,
            attachments: Vec::new(),
            authored_prompt_id: None,
        }))
    }

    /// Build input for one turn kind.
    pub fn kind(kind: forge_provider_api::forge::TurnKind) -> Self {
        Self::new(forge_provider_api::forge::TurnInput::new(kind))
    }

    /// Build ordinary provider input from admitted user text.
    pub fn from_user_text(text: impl Into<String>) -> Self {
        Self::new(forge_provider_api::forge::TurnInput::user(
            forge_provider_api::PromptInput::Text(text.into()),
        ))
    }

    /// Build input for one queued message: its typed Harness input, or the user's text.
    pub fn from_message(message: &crate::input::InputMessage) -> Self {
        let input = match message.turn() {
            Some(turn) => Self::new(turn.clone()),
            None => Self::from_user_text(message.text.clone()),
        };
        input.with_authored_prompt_id(message.prompt_id())
    }

    /// Attach the saved authored prompt without changing the effective model input.
    pub fn with_authored_prompt_id(mut self, prompt_id: Option<super::PromptId>) -> Self {
        Arc::make_mut(&mut self.0).authored_prompt_id = prompt_id;
        self
    }

    /// Get the original immutable authored prompt carried by the live input.
    pub fn authored_prompt_id(&self) -> Option<super::PromptId> {
        self.0.authored_prompt_id
    }

    /// Build a structured response to one of the model's questions.
    pub fn question_reply(response: forge_provider_api::QuestionReply) -> Self {
        Self::kind(forge_provider_api::forge::TurnKind::QuestionResponse { response })
    }

    /// Build one provider turn while preserving every response in a committed group.
    pub fn question_replies(
        response: &forge_provider_api::QuestionReply,
        additional: &[forge_provider_api::QuestionReply],
    ) -> Self {
        if additional.is_empty() {
            return Self::question_reply(response.clone());
        }
        let mut responses = Vec::with_capacity(additional.len() + 1);
        responses.push(response.clone());
        responses.extend_from_slice(additional);
        Self::kind(forge_provider_api::forge::TurnKind::QuestionBatch { responses })
    }

    /// Carry files selected at user-input admission without discovering files in prompt text.
    pub fn with_attachments(mut self, attachments: Vec<super::InputAttachment>) -> Self {
        Arc::make_mut(&mut self.0).attachments = attachments;
        self
    }

    /// Return only the files already admitted alongside this input.
    pub fn attachments(&self) -> &[super::InputAttachment] {
        &self.0.attachments
    }

    /// Parse a skill selector only when `$` starts the first non-whitespace token.
    pub fn parse(text: &str) -> Self {
        Self::new(forge_provider_api::forge::TurnInput::user(
            parse_user_input(text),
        ))
    }

    /// Get the typed turn content.
    pub fn turn(&self) -> &forge_provider_api::forge::TurnInput {
        &self.0.turn
    }

    /// Attach current question context to the input selected for delivery.
    pub fn with_open_questions(
        mut self,
        questions: forge_provider_api::forge::PendingQuestions,
    ) -> Self {
        if self.turn().open_questions() != (!questions.questions.is_empty()).then_some(&questions) {
            Arc::make_mut(&mut self.0)
                .turn
                .set_open_questions(questions);
        }
        self
    }

    /// Reclassify user input as plan discussion and keep the admitted files and pending review.
    pub fn plan_discussion(
        self,
        review: Option<forge_provider_api::forge::PendingPlanReview>,
    ) -> Self {
        let ProviderInputContent {
            turn,
            attachments,
            authored_prompt_id,
        } = Arc::unwrap_or_clone(self.0);
        Self(Arc::new(ProviderInputContent {
            turn: turn
                .retype_user_message(
                    |input| forge_provider_api::forge::TurnKind::PlanDiscussion { input },
                )
                .with_pending_review(review),
            attachments,
            authored_prompt_id,
        }))
    }

    /// Add a side condition, such as an approval timeout, to this input.
    pub fn push_notice(&mut self, notice: forge_provider_api::forge::Notice) {
        Arc::make_mut(&mut self.0).turn.push_notice(notice);
    }

    /// Carry outstanding user steers with the replacement request, not as new timeline inputs.
    pub fn set_restarted_steering(&mut self, messages: Vec<(String, String)>) {
        Arc::make_mut(&mut self.0)
            .turn
            .set_restarted_steering(messages);
    }

    /// Describe this input for transcripts: the user's text, or a short label for Harness input.
    pub fn text(&self) -> String {
        self.0.turn.label()
    }

    /// Supply the typed input without encoding any provider-specific envelope.
    pub fn normalized(&self) -> forge_provider_api::forge::TurnInput {
        self.0.turn.clone()
    }
}

impl From<String> for ProviderInput {
    /// Build ordinary user text input.
    fn from(text: String) -> Self {
        Self::from_user_text(text)
    }
}

impl From<&str> for ProviderInput {
    /// Build ordinary user text input.
    fn from(text: &str) -> Self {
        Self::from_user_text(text)
    }
}

/// Parse a skill selector only when `$` starts the first non-whitespace token.
pub fn parse_user_input(text: &str) -> forge_provider_api::PromptInput {
    let trimmed = text.trim_start();
    let Some(selector) = trimmed.strip_prefix('$') else {
        return forge_provider_api::PromptInput::Text(text.to_owned());
    };
    let name_length = selector.find(char::is_whitespace).unwrap_or(selector.len());
    let name = &selector[..name_length];
    if name.is_empty()
        || !name
            .chars()
            .all(|character| character.is_ascii_alphanumeric() || "-_.:".contains(character))
    {
        return forge_provider_api::PromptInput::Text(text.to_owned());
    }
    forge_provider_api::PromptInput::Skill {
        name: name.to_owned(),
        arguments: selector[name_length..].trim_start().to_owned(),
    }
}

#[cfg(test)]
mod tests {
    use crate::input::{
        InputDraft, InputIntent, InputMessage, InputPurpose, PromptId, ProviderInput,
    };

    #[test]
    fn prompt_identity_stays_out_of_queue_and_provider_bytes() -> anyhow::Result<()> {
        let mut message = InputMessage::queued(InputDraft {
            id: "input".into(),
            text: "admitted text".into(),
            purpose: InputPurpose::User,
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        });
        let queue_bytes = serde_json::to_vec(&message)?;
        let provider_bytes = serde_json::to_vec(&ProviderInput::from_message(&message))?;
        let prompt = PromptId::new(42)?;
        message.bind_prompt(prompt);
        let input = ProviderInput::from_message(&message);
        assert_eq!(input.authored_prompt_id(), Some(prompt));
        assert_eq!(serde_json::to_vec(&message)?, queue_bytes);
        assert_eq!(serde_json::to_vec(&input)?, provider_bytes);
        assert_eq!(
            serde_json::from_slice::<InputMessage>(&queue_bytes)?.prompt_id(),
            None
        );
        assert_eq!(
            serde_json::from_slice::<ProviderInput>(&provider_bytes)?.authored_prompt_id(),
            None
        );
        Ok(())
    }
}
