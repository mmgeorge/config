//! Actions the mock provider performs in order during one turn.
use forge_provider_api::testing::{TestHoldId, TestMessageContent, TestPromptStep};
use serde_json::{Value, json};
use std::path::Path;

pub fn response(text: impl Into<String>) -> TestPromptStep {
    TestPromptStep::Message {
        content: TestMessageContent::Response,
        text: text.into(),
    }
}

pub fn commentary(text: impl Into<String>) -> TestPromptStep {
    TestPromptStep::Message {
        content: TestMessageContent::Commentary,
        text: text.into(),
    }
}

pub fn barrier(id: impl Into<String>) -> TestPromptStep {
    TestPromptStep::Barrier {
        id: TestHoldId::new(id).expect("a turn barrier needs a name"),
    }
}

pub fn collection_barrier(id: impl Into<String>) -> TestPromptStep {
    TestPromptStep::CollectionBarrier {
        id: TestHoldId::new(id).expect("a collection barrier needs a name"),
    }
}

/// Send the tool request through the provider's real Harness callback.
pub fn tool(name: impl Into<String>, arguments: Value) -> TestPromptStep {
    TestPromptStep::ToolCall {
        name: name.into(),
        arguments,
    }
}

pub fn run_check(name: impl Into<String>) -> TestPromptStep {
    tool("check_run", check_request(name))
}

pub fn check_request(name: impl Into<String>) -> Value {
    let name = name.into();
    json!({"check":name,"operation":"run","select":{"type":"all"}})
}

pub fn write_file(path: impl AsRef<Path>, text: impl Into<String>) -> TestPromptStep {
    TestPromptStep::FileWrite {
        path: path.as_ref().to_str().expect("UTF-8 fixture path").into(),
        text: text.into(),
    }
}

pub fn read_file(path: impl AsRef<Path>) -> TestPromptStep {
    TestPromptStep::FileRead {
        path: path.as_ref().to_str().expect("UTF-8 fixture path").into(),
    }
}
