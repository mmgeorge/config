use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::{BTreeMap, HashMap};

/// Correlate native MCP calls with the host's stable resource names.
#[derive(Default)]
pub struct McpContext {
    binding: HashMap<String, String>,
    call: HashMap<String, ActiveCall>,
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
    pub method: String,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    pub id: Option<CallbackId>,
    #[serde(default)]
    pub params: Value,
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

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
struct CorrelatedParameters<P> {
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    thread_id: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    turn_id: Option<Option<String>>,
    #[serde(flatten)]
    body: P,
}

#[derive(Deserialize, Serialize)]
struct CallParameters {
    item: AliasedCall,
    #[serde(flatten)]
    extensions: BTreeMap<String, Value>,
}

#[derive(Deserialize, Serialize)]
struct AliasedCall {
    r#type: String,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    id: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    tool: Option<Option<String>>,
    server: String,
    #[serde(flatten)]
    extensions: BTreeMap<String, Value>,
}

#[derive(Deserialize, Serialize)]
struct Elicitation {
    #[serde(
        rename = "serverName",
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    server_name: Option<Option<String>>,
    #[serde(
        rename = "_meta",
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    native_meta: Option<Value>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    meta: Option<Value>,
    #[serde(flatten)]
    extensions: BTreeMap<String, Value>,
}

/// Preserve explicit nulls while omitting fields the sender never supplied.
fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Serialize)]
struct ResolvedApproval<'a> {
    #[serde(flatten)]
    metadata: &'a Value,
    #[serde(rename = "toolName")]
    tool_name: Option<&'a str>,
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

impl McpContext {
    /// Replace resource-name bindings for the next native request.
    pub fn set_bindings(&mut self, binding: HashMap<String, String>) {
        self.binding = binding;
    }

    /// Forget turn-local calls without changing resource-name bindings.
    pub fn clear_calls(&mut self) {
        self.call.clear();
    }

    /// Normalize MCP names and attach the uniquely matching approval target.
    pub fn normalize(&mut self, message: &mut NativeMessage) {
        let method = message.method.as_str();
        let Ok(params) = McpParameters::deserialize(&message.params) else {
            return;
        };
        if let Some(item) = params.item.filter(|item| item.r#type == "mcpToolCall") {
            let alias = item.server.and_then(|server| self.binding.get(server));
            if let Some(id) = item.id {
                if method == "item/started" {
                    self.call.insert(
                        id.to_owned(),
                        ActiveCall {
                            thread: params.thread_id.map(str::to_owned),
                            turn: params.turn_id.map(str::to_owned),
                            server: alias.cloned().or_else(|| item.server.map(str::to_owned)),
                            tool: item.tool.map(str::to_owned),
                        },
                    );
                } else if method == "item/completed" {
                    self.call.remove(id);
                }
            }
            if let Some(name) = alias
                && let Ok(mut frame) =
                    CorrelatedParameters::<CallParameters>::deserialize(&message.params)
            {
                frame.body.item.server.clone_from(name);
                message.params =
                    serde_json::to_value(frame).expect("MCP call contains only native JSON fields");
            }
            return;
        }
        if method != "mcpServer/elicitation/request" {
            return;
        }
        let alias = params
            .server_name
            .and_then(|server| self.binding.get(server));
        let server = alias.map(String::as_str).or(params.server_name);
        let mut matching = self.call.values().filter(|call| {
            call.thread.as_deref() == params.thread_id
                && call.turn.as_deref() == params.turn_id
                && call.server.as_deref() == server
        });
        let unique = matching.next().filter(|_| matching.next().is_none());
        let Ok(mut frame) = CorrelatedParameters::<Elicitation>::deserialize(&message.params)
        else {
            return;
        };
        let params = &mut frame.body;
        if let Some(name) = alias {
            params.server_name = Some(Some(name.clone()));
        }
        if let Some(native) = params
            .native_meta
            .as_ref()
            .filter(|metadata| !metadata.is_null())
        {
            params.meta = Some(native.clone());
        }
        if let Some(call) = unique
            && let Some(metadata) = &params.meta
            && ApprovalMetadata::deserialize(metadata)
                .is_ok_and(|meta| meta.codex_approval_kind == "mcp_tool_call" && !meta.has_tool)
            && let Ok(resolved) = serde_json::to_value(ResolvedApproval {
                metadata,
                tool_name: call.tool.as_deref(),
            })
        {
            params.meta = Some(resolved);
        }
        message.params =
            serde_json::to_value(frame).expect("MCP elicitation contains only native JSON fields");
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
    }

    fn approval_frame() -> Frame {
        Frame::Approval {
            thread_id: "thread",
            turn_id: "turn",
            server_name: "private-alias",
            meta: Metadata {
                codex_approval_kind: "mcp_tool_call",
            },
        }
    }

    /// Publish canonical resource names and correlate only one matching active call.
    #[test]
    fn mcp_aliases_and_approval_targets_are_normalized_inside_the_adapter() {
        let mut context = McpContext::default();
        context.set_bindings(HashMap::from([(
            "private-alias".into(),
            "workspace tools".into(),
        )]));
        let mut started = fixture(Frame::Started {
            thread_id: "thread",
            turn_id: "turn",
            item: Call {
                id: "call",
                server: "private-alias",
                tool: "query",
            },
        });
        context.normalize(&mut started);
        assert_eq!(
            McpParameters::deserialize(&started.params)
                .unwrap()
                .item
                .unwrap()
                .server,
            Some("workspace tools")
        );
        let mut approval = fixture(approval_frame());
        context.normalize(&mut approval);
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct ApprovalParameters {
            server_name: String,
            meta: ResolvedTarget,
        }
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct ResolvedTarget {
            tool_name: Option<String>,
        }
        let resolved = ApprovalParameters::deserialize(&approval.params).unwrap();
        assert_eq!(resolved.server_name, "workspace tools");
        assert_eq!(resolved.meta.tool_name.as_deref(), Some("query"));
        context.clear_calls();
        approval = fixture(approval_frame());
        context.normalize(&mut approval);
        assert!(
            ApprovalParameters::deserialize(&approval.params)
                .unwrap()
                .meta
                .tool_name
                .is_none()
        );
    }
}
