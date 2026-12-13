use super::*;

/// Admit steering only while the exact response still accepts input.
pub(super) enum MockInputPhase {
    Receiving(Vec<MockSteering>),
    Responding,
}

pub(super) struct MockSteering {
    pub(super) text: String,
    pub(super) submission: Option<SubmissionId>,
    pub(super) covered: Option<CoveredInput>,
}

pub(super) fn render_input(input: &PromptInput) -> String {
    match input {
        PromptInput::Text(text) => text.clone(),
        PromptInput::Skill { name, arguments } => format!("/{name} {arguments}"),
    }
}

/// Echo one turn input: the user's words, or the input's own block for a Harness-started turn.
///
/// Standing sections are a provider contract rather than prompt text, so echoes leave them out.
pub(super) fn render_turn(input: &forge_provider_api::forge::TurnInput) -> String {
    match input.user_input() {
        Some(user) => render_input(user),
        None => forge_provider_api::forge::input_block(input),
    }
}
