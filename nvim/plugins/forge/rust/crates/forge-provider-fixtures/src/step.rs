//! Build scripted messages and synchronization points for a provider turn.

use forge_provider_api::testing::{TestHoldId, TestMessageContent, TestPromptStep};

/// Complete the provider response with the given text.
pub fn response(text: impl Into<String>) -> TestPromptStep {
    TestPromptStep::Message {
        content: TestMessageContent::Response,
        text: text.into(),
    }
}

/// Pause the scripted turn at a named synchronization point.
pub fn barrier(id: impl Into<String>) -> TestPromptStep {
    TestPromptStep::Barrier {
        id: TestHoldId::new(id).expect("a turn barrier needs a name"),
    }
}
