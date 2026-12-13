//! Copilot's event vocabulary used by the decoder and repair fixtures.

use crate::test_peer::encode;
use serde::Serialize;
use serde_json::Value;

/// Emit one aborted turn's native reason.
pub(super) fn abort() -> Value {
    #[derive(Serialize)]
    struct Abort {
        reason: &'static str,
    }
    encode(Abort {
        reason: "user_initiated",
    })
}

/// Finish an interrupted input.
pub(super) fn aborted() -> Value {
    #[derive(Serialize)]
    struct Idle {
        aborted: bool,
    }
    encode(Idle { aborted: true })
}

/// Attach a native input to the task that submitted it.
pub(super) fn task_input(message_id: &str, turn_id: &str, parent_agent_task_id: &str) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Input<'a> {
        message_id: &'a str,
        turn_id: &'a str,
        content: &'a str,
        parent_agent_task_id: &'a str,
    }
    encode(Input {
        message_id,
        turn_id,
        content: turn_id,
        parent_agent_task_id,
    })
}

/// Describe a native pre-tool hook invocation.
pub(super) fn hook(session_id: &str, tool_name: &str, tool_args: Value) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Hook<'a> {
        session_id: &'a str,
        timestamp: f64,
        cwd: &'static str,
        tool_name: &'a str,
        tool_args: Value,
    }
    encode(Hook {
        session_id,
        timestamp: 0.,
        cwd: ".",
        tool_name,
        tool_args,
    })
}

/// Preserve the distinction between explicit feedback and a bare rejection.
pub(super) fn decision(kind: &str, feedback: Option<&str>) -> Value {
    #[derive(Serialize)]
    struct Decision<'a> {
        kind: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        feedback: Option<&'a str>,
    }
    encode(Decision { kind, feedback })
}

/// Encode a tool search argument.
pub(super) fn query(query: &str) -> Value {
    #[derive(Serialize)]
    struct Search<'a> {
        query: &'a str,
    }
    encode(Search { query })
}

/// Emit the content of a native user message.
pub(super) fn user(content: &str) -> Value {
    #[derive(Serialize)]
    struct User<'a> {
        content: &'a str,
    }
    encode(User { content })
}

/// Encode an assistant response and its outstanding tool calls.
pub(super) fn assistant(message_id: &str, content: &str, calls: &[(&str, &str)]) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Message<'a> {
        message_id: &'a str,
        content: &'a str,
        #[serde(skip_serializing_if = "Vec::is_empty")]
        tool_requests: Vec<ToolRequest<'a>>,
    }
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct ToolRequest<'a> {
        name: &'a str,
        tool_call_id: &'a str,
    }
    let tool_requests = calls
        .iter()
        .map(|&(name, tool_call_id)| ToolRequest { name, tool_call_id })
        .collect();
    encode(Message {
        message_id,
        content,
        tool_requests,
    })
}

/// Mark a declared call as settled, including a failed tool.
pub(super) fn completed(tool_call_id: &str, success: bool) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Completion<'a> {
        tool_call_id: &'a str,
        success: bool,
    }
    encode(Completion {
        tool_call_id,
        success,
    })
}

/// Retain the identity shared by an external request and its completion.
pub(super) fn external(request_id: &str) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct External<'a> {
        request_id: &'a str,
    }
    encode(External { request_id })
}

/// Encode a tool call before Copilot resolves its arguments.
pub(super) fn tool(tool_call_id: &str, name: &str, arguments: Option<Value>) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Tool<'a> {
        tool_call_id: &'a str,
        name: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        arguments: Option<Value>,
    }
    encode(Tool {
        tool_call_id,
        name,
        arguments,
    })
}

/// Point at a fixture file without opening it.
pub(super) fn path(path: &str) -> Value {
    #[derive(Serialize)]
    struct File<'a> {
        path: &'a str,
    }
    encode(File { path })
}

/// Announce a running native command.
pub(super) fn started(tool_call_id: &str, tool_name: &str, arguments: Option<Value>) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Start<'a> {
        tool_call_id: &'a str,
        tool_name: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        arguments: Option<Value>,
    }
    encode(Start {
        tool_call_id,
        tool_name,
        arguments,
    })
}

/// Pair an optional partial report with an independent failure diagnostic.
pub(super) fn failed(
    tool_call_id: &str,
    code: &str,
    message: Option<&str>,
    output: Option<Option<&str>>,
) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Failure<'a> {
        tool_call_id: &'a str,
        success: bool,
        error: Diagnostic<'a>,
        #[serde(skip_serializing_if = "Option::is_none")]
        result: Option<Output<'a>>,
    }
    #[derive(Serialize)]
    struct Diagnostic<'a> {
        code: &'a str,
        message: Option<&'a str>,
    }
    #[derive(Serialize)]
    struct Output<'a> {
        content: Option<&'a str>,
    }
    encode(Failure {
        tool_call_id,
        success: false,
        error: Diagnostic { code, message },
        result: output.map(|content| Output { content }),
    })
}

/// Start a search agent on the parent tool's call identity.
pub(super) fn agent_start(call: &str) -> Value {
    encode(github_copilot_sdk::session_events::SubagentStartedData {
        agent_description: "search".into(),
        agent_display_name: "Search".into(),
        agent_name: "search".into(),
        tool_call_id: call.into(),
        ..Default::default()
    })
}
