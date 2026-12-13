//! Copilot's event vocabulary used by the decoder and repair fixtures.

use serde::Serialize;

/// Emit one aborted turn's native reason.
pub(super) fn abort() -> impl Serialize {
    #[derive(Serialize)]
    struct Abort {
        reason: &'static str,
    }
    Abort {
        reason: "user_initiated",
    }
}

/// Finish an interrupted input.
pub(super) fn aborted() -> impl Serialize {
    #[derive(Serialize)]
    struct Idle {
        aborted: bool,
    }
    Idle { aborted: true }
}

/// Attach a native input to the task that submitted it.
pub(super) fn task_input<'input>(
    message_id: &'input str,
    turn_id: &'input str,
    parent_agent_task_id: &'input str,
) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Input<'a> {
        message_id: &'a str,
        turn_id: &'a str,
        content: &'a str,
        parent_agent_task_id: &'a str,
    }
    Input {
        message_id,
        turn_id,
        content: turn_id,
        parent_agent_task_id,
    }
}

/// Describe a native pre-tool hook invocation.
pub(super) fn hook(
    session_id: &str,
    tool_name: &str,
    tool_args: impl Serialize,
) -> github_copilot_sdk::hooks::PreToolUseInput {
    github_copilot_sdk::hooks::PreToolUseInput {
        session_id: session_id.into(),
        timestamp: 0.,
        working_directory: ".".into(),
        tool_name: tool_name.into(),
        tool_args: crate::test_peer::encode(tool_args),
    }
}

/// Preserve the distinction between explicit feedback and a bare rejection.
#[derive(Debug, PartialEq, serde::Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case", deny_unknown_fields)]
pub(super) enum Decision {
    ApproveOnce {},
    Reject { feedback: Option<String> },
}

impl Decision {
    pub(super) fn from_sdk(decision: impl Serialize) -> Self {
        serde_json::from_slice(&serde_json::to_vec(&decision).unwrap()).unwrap()
    }
}

/// Encode a tool search argument.
pub(super) fn query(query: &str) -> impl Serialize {
    #[derive(Serialize)]
    struct Search<'a> {
        query: &'a str,
    }
    Search { query }
}

/// Emit the content of a native user message.
pub(super) fn user(content: &str) -> impl Serialize {
    #[derive(Serialize)]
    struct User<'a> {
        content: &'a str,
    }
    User { content }
}

/// Encode an assistant response and its outstanding tool calls.
pub(super) fn assistant<'input>(
    message_id: &'input str,
    content: &'input str,
    calls: &[(&'input str, &'input str)],
) -> impl Serialize {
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
    Message {
        message_id,
        content,
        tool_requests,
    }
}

/// Mark a declared call as settled, including a failed tool.
pub(super) fn completed(tool_call_id: &str, success: bool) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Completion<'a> {
        tool_call_id: &'a str,
        success: bool,
    }
    Completion {
        tool_call_id,
        success,
    }
}

/// Retain the identity shared by an external request and its completion.
pub(super) fn external(request_id: &str) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct External<'a> {
        request_id: &'a str,
    }
    External { request_id }
}

/// Encode a tool call before Copilot resolves its arguments.
pub(super) fn tool(
    tool_call_id: &str,
    name: &str,
    arguments: Option<impl Serialize>,
) -> crate::transport::wire::ToolRequest {
    crate::transport::wire::ToolRequest {
        tool_call_id: Some(tool_call_id.into()),
        name: Some(name.into()),
        arguments: crate::test_peer::encode(arguments),
        ..Default::default()
    }
}

/// Point at a fixture file without opening it.
pub(super) fn path(path: &str) -> impl Serialize {
    #[derive(Serialize)]
    struct File<'a> {
        path: &'a str,
    }
    File { path }
}

/// Announce a running native command.
pub(super) fn started<'input>(
    tool_call_id: &'input str,
    tool_name: &'input str,
    arguments: Option<impl Serialize>,
) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Start<'a, T> {
        tool_call_id: &'a str,
        tool_name: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        arguments: Option<T>,
    }
    Start {
        tool_call_id,
        tool_name,
        arguments,
    }
}

/// Pair an optional partial report with an independent failure diagnostic.
pub(super) fn failed<'input>(
    tool_call_id: &'input str,
    code: &'input str,
    message: Option<&'input str>,
    output: Option<Option<&'input str>>,
) -> impl Serialize {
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
    Failure {
        tool_call_id,
        success: false,
        error: Diagnostic { code, message },
        result: output.map(|content| Output { content }),
    }
}

/// Start a search agent on the parent tool's call identity.
pub(super) fn agent_start(call: &str) -> impl Serialize {
    github_copilot_sdk::session_events::SubagentStartedData {
        agent_description: "search".into(),
        agent_display_name: "Search".into(),
        agent_name: "search".into(),
        tool_call_id: call.into(),
        ..Default::default()
    }
}
