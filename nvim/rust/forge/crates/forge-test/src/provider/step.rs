//! Actions the mock provider performs in order during one turn.
use forge_harness::protocol::question::QuestionRecord;
use forge_protocol::checks::{Invocation, Operation, Selector};
use forge_provider_api::testing::{TestHoldId, TestMessageContent, TestPromptStep};
use forge_tools::{plan, questions};
use serde::Serialize;
use std::path::Path;

/// Build a question with the same input type the tool accepts.
pub fn question(header: &str, text: &str, options: &[(&str, &str)]) -> questions::Draft {
    questions::Draft {
        header: header.into(),
        question: text.into(),
        options: options
            .iter()
            .map(|&(label, description)| questions::QuestionOption {
                label: label.into(),
                description: description.into(),
                recommended: false,
            })
            .collect(),
        allow_freeform: None,
    }
}

pub fn ask(draft: questions::Draft, wait: bool) -> TestPromptStep {
    tool(
        questions::ASK,
        questions::Ask {
            wait,
            questions: vec![draft],
        },
    )
}

pub fn reply(question: &QuestionRecord, message_id: &str, text: &str) -> TestPromptStep {
    tool(
        questions::REPLY,
        questions::Reply {
            question_id: question.id.as_str().into(),
            revision: question.content.revision,
            message_id: message_id.into(),
            text: text.into(),
        },
    )
}

pub fn revise(question: &QuestionRecord, draft: questions::Draft) -> TestPromptStep {
    tool(
        questions::REVISE,
        questions::Revise {
            question_id: question.id.as_str().into(),
            revision: question.content.revision,
            draft,
        },
    )
}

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
pub fn tool(name: impl Into<String>, arguments: impl Serialize) -> TestPromptStep {
    TestPromptStep::ToolCall {
        name: name.into(),
        arguments: serde_json::to_value(arguments).expect("mock tool arguments must serialize"),
    }
}

/// Submit a draft or explain an amendment to a plan already in execution.
pub fn submit_plan(plan_id: &str, reason: Option<&str>) -> TestPromptStep {
    tool(
        plan::SUBMIT,
        plan::Submit {
            plan_id: plan_id.into(),
            reason: reason.map(str::to_owned),
        },
    )
}

pub fn capture_plan_file(path: &str) -> TestPromptStep {
    tool(plan::CAPTURE, plan::Capture { path: path.into() })
}

pub fn inspect_exchange(session_id: &str, exchange_id: &str) -> TestPromptStep {
    #[derive(Serialize)]
    struct Exchange<'a> {
        session_id: &'a str,
        exchange_id: &'a str,
    }
    tool(
        "harness_session_exchange",
        Exchange {
            session_id,
            exchange_id,
        },
    )
}

/// Steer the origin's active invocation or leave delivery to its default queue.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub enum OriginDelivery {
    Steer,
    Queue,
}

pub fn origin_message(message: &str, delivery: OriginDelivery) -> TestPromptStep {
    #[derive(Serialize)]
    struct Message<'a> {
        message: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        delivery: Option<OriginDelivery>,
    }
    let delivery = match delivery {
        OriginDelivery::Queue => None,
        OriginDelivery::Steer => Some(OriginDelivery::Steer),
    };
    tool("origin_message", Message { message, delivery })
}

pub fn run_check(name: impl Into<String>) -> TestPromptStep {
    tool("check_run", check_request(name))
}

pub fn check_request(name: impl Into<String>) -> Invocation {
    Invocation {
        check: name.into(),
        operation: Operation::Run,
        select: Selector::All,
    }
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
