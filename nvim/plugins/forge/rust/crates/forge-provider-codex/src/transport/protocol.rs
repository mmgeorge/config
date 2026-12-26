use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::{BTreeMap, HashMap};

/// Find the running MCP tool call that a native approval request belongs to.
#[derive(Default)]
pub(crate) struct McpCalls {
    running: HashMap<String, ActiveCall>,
}

struct ActiveCall {
    thread: Option<String>,
    turn: Option<String>,
    server: Option<String>,
    tool: Option<String>,
}

/// An unsolicited frame. Parameters remain native until dispatch selects their schema.
#[derive(Deserialize, Serialize, Debug, Clone)]
pub(crate) struct NativeMessage {
    #[serde(default)]
    pub(crate) method: String,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) id: Option<CallbackId>,
    #[serde(default)]
    pub(crate) params: Value,
    #[serde(flatten)]
    extensions: BTreeMap<String, Value>,
}

#[derive(Deserialize, Serialize, Debug, Clone)]
#[serde(untagged)]
pub(crate) enum CallbackId {
    Text(String),
    Number(serde_json::Number),
    Null,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct McpParameters<'a> {
    thread_id: Option<&'a str>,
    turn_id: Option<&'a str>,
    server_name: Option<&'a str>,
    #[serde(borrow)]
    item: Option<McpItem<'a>>,
}

#[derive(Deserialize)]
struct McpItem<'a> {
    r#type: &'a str,
    id: Option<&'a str>,
    server: Option<&'a str>,
    tool: Option<&'a str>,
}

/// Preserve explicit nulls while omitting fields the sender never supplied.
fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Deserialize)]
struct ApprovalMetadata<'a> {
    codex_approval_kind: &'a str,
    #[serde(
        rename = "toolName",
        alias = "tool_name",
        default,
        deserialize_with = "explicit_tool"
    )]
    has_tool: bool,
}

fn explicit_tool<'de, D: serde::Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
    serde::de::IgnoredAny::deserialize(input).map(|_| true)
}

impl McpCalls {
    /// Forget the calls of an earlier turn or connection.
    pub(crate) fn clear(&mut self) {
        self.running.clear();
    }

    /// Record a call's start or end, or name the uniquely matching tool in its approval request.
    pub(crate) fn observe(&mut self, message: &mut NativeMessage) {
        let method = message.method.as_str();
        let Ok(params) = McpParameters::deserialize(&message.params) else {
            return;
        };
        if let Some(item) = params.item.filter(|item| item.r#type == "mcpToolCall") {
            if let Some(id) = item.id {
                if method == "item/started" {
                    self.running.insert(
                        id.to_owned(),
                        ActiveCall {
                            thread: params.thread_id.map(str::to_owned),
                            turn: params.turn_id.map(str::to_owned),
                            server: item.server.map(str::to_owned),
                            tool: item.tool.map(str::to_owned),
                        },
                    );
                } else if method == "item/completed" {
                    self.running.remove(id);
                }
            }
            return;
        }
        if method != "mcpServer/elicitation/request" {
            return;
        }
        let mut matching = self.running.values().filter(|call| {
            call.thread.as_deref() == params.thread_id
                && call.turn.as_deref() == params.turn_id
                && call.server.as_deref() == params.server_name
        });
        let unique = matching.next().filter(|_| matching.next().is_none());
        let tool = unique.and_then(|call| call.tool.as_deref());
        if let Some(tool) = tool
            && let Some(metadata) = message.params.get_mut("_meta")
            && ApprovalMetadata::deserialize(&*metadata)
                .is_ok_and(|meta| meta.codex_approval_kind == "mcp_tool_call" && !meta.has_tool)
            && let Some(metadata) = metadata.as_object_mut()
        {
            metadata.insert("toolName".into(), tool.into());
        }
    }
}

#[cfg(test)]
pub(crate) fn fixture(frame: impl Serialize) -> NativeMessage {
    serde_json::from_slice(&serde_json::to_vec(&frame).unwrap()).unwrap()
}

#[cfg(test)]
mod tests {
    use super::*;
    #[derive(serde::Serialize)]
    #[serde(tag = "method", content = "params", rename_all_fields = "camelCase")]
    enum Frame {
        #[serde(rename = "item/started")]
        Started {
            thread_id: &'static str,
            turn_id: &'static str,
            item: Call,
        },
        #[serde(rename = "mcpServer/elicitation/request")]
        Approval {
            thread_id: &'static str,
            turn_id: &'static str,
            server_name: &'static str,
            #[serde(rename = "_meta")]
            meta: Metadata,
            description: Option<&'static str>,
            extension: [u8; 2],
        },
    }

    #[derive(serde::Serialize)]
    #[serde(tag = "type", rename = "mcpToolCall")]
    struct Call {
        id: &'static str,
        server: &'static str,
        tool: &'static str,
    }

    #[derive(serde::Serialize)]
    struct Metadata {
        codex_approval_kind: &'static str,
        source: Option<&'static str>,
    }

    fn approval_frame() -> Frame {
        Frame::Approval {
            thread_id: "thread",
            turn_id: "turn",
            server_name: "workspace tools",
            meta: Metadata {
                codex_approval_kind: "mcp_tool_call",
                source: None,
            },
            description: None,
            extension: [4, 7],
        }
    }

    /// Name the tool of the one matching active call.
    #[test]
    fn mcp_approval_names_the_tool_of_its_running_call() {
        let mut calls = McpCalls::default();
        let mut started = fixture(Frame::Started {
            thread_id: "thread",
            turn_id: "turn",
            item: Call {
                id: "call",
                server: "workspace tools",
                tool: "query",
            },
        });
        calls.observe(&mut started);
        let mut approval = fixture(approval_frame());
        calls.observe(&mut approval);
        #[derive(Deserialize)]
        struct ApprovalParameters {
            #[serde(rename = "_meta")]
            meta: ResolvedTarget,
        }
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct ResolvedTarget {
            tool_name: Option<String>,
        }
        let resolved = ApprovalParameters::deserialize(&approval.params).unwrap();
        assert_eq!(resolved.meta.tool_name.as_deref(), Some("query"));
        // Only the tool name changes. Explicit nulls and unknown fields stay as Codex sent them.
        let mut expected = fixture(approval_frame()).params;
        expected["_meta"]["toolName"] = "query".into();
        assert_eq!(approval.params, expected);
        calls.clear();
        approval = fixture(approval_frame());
        calls.observe(&mut approval);
        assert!(
            ApprovalParameters::deserialize(&approval.params)
                .unwrap()
                .meta
                .tool_name
                .is_none()
        );
    }
}
