//! Decode the native get_context_usage response.

use forge_provider_api::context::{
    ContextBreakdown, ContextCategory, ContextCategoryKind, ContextEntry, ContextPresence,
    ContextSection, ContextSource, ContextUsage,
};
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::failure;
use std::collections::BTreeMap;
use std::path::Path;

/// Decode context accounting while allowing the CLI to omit individual categories.
#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ContextAccounting {
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    total_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    max_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    skills: Option<SkillUsage>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    message_breakdown: Option<MessageUsage>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    categories: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    system_prompt_sections: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    memory_files: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    deferred_builtin_tools: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    system_tools: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    mcp_tools: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    mcp_instructions: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    agents: Vec<ContextRow>,
}

impl ContextAccounting {
    /// Get the paths of instruction files the CLI loaded.
    pub(super) fn instruction_paths(self) -> Vec<String> {
        self.memory_files
            .into_iter()
            .filter_map(|file| file.path)
            .collect()
    }
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct SkillUsage {
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    skill_frontmatter: Vec<ContextRow>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct MessageUsage {
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    user_message_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    assistant_message_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    tool_call_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    tool_result_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    attachment_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    redirected_context_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    unattributed_tokens: Option<u64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct ContextRow {
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    name: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    id: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    kind: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    path: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    server_name: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    agent_type: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    is_deferred: Option<bool>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    is_loaded: Option<bool>,
}

enum ContextLabel {
    Name,
    Path,
    Server,
    Agent,
}

/// Get context window usage when the CLI reported both counts.
pub(super) fn context_window(reply: &ContextAccounting) -> Option<ContextUsage> {
    ContextUsage::reported(reply.total_tokens?, reply.max_tokens?)
}

/// Convert the native categories and entries into Forge context sections.
pub(super) fn decode_context_breakdown(
    reply: ContextAccounting,
    workspace: &str,
) -> Result<ContextBreakdown, ProviderError> {
    let usage = context_window(&reply)
        .ok_or_else(|| failure(ProviderOperation::Inspect, ProviderErrorKind::Protocol))?;
    let categories = reply
        .categories
        .iter()
        .filter_map(|row| {
            let label = row.name.as_deref()?;
            let key = row.id.as_deref().unwrap_or(label);
            let section = match key {
                "messages" | "Messages" => ContextSection::ThreadMessages,
                "system_prompt" | "System prompt" => ContextSection::SystemPrompt,
                "memory_files" | "Memory files" => ContextSection::CustomInstructions,
                "system_tools"
                | "system_tools_deferred"
                | "System tools"
                | "Deferred system tools"
                | "System tools (deferred)" => ContextSection::SystemTools,
                "mcp_tools"
                | "mcp_tools_deferred"
                | "MCP tools"
                | "Deferred MCP tools"
                | "MCP tools (deferred)" => ContextSection::McpTools,
                "mcp_instructions" | "MCP instructions" => ContextSection::System,
                "skills" | "Skills" => ContextSection::Skills,
                _ => ContextSection::Other,
            };
            let kind = match row.kind.as_deref() {
                Some("deferred") => ContextCategoryKind::Deferred,
                Some("buffer") => ContextCategoryKind::Reserved,
                Some("free") => ContextCategoryKind::Free,
                Some("used") => ContextCategoryKind::Used,
                _ if row.is_deferred == Some(true)
                    || key.ends_with("_deferred")
                    || key.ends_with(" (deferred)")
                    || key.starts_with("Deferred ") =>
                {
                    ContextCategoryKind::Deferred
                }
                _ => match key {
                    "autocompact_buffer" | "compact_buffer" | "Autocompact buffer"
                    | "Compact buffer" => ContextCategoryKind::Reserved,
                    "free_space" | "Free space" => ContextCategoryKind::Free,
                    "custom_agents" | "Custom agents" => ContextCategoryKind::Used,
                    _ if section != ContextSection::Other => ContextCategoryKind::Used,
                    _ => ContextCategoryKind::Unknown,
                },
            };
            Some(ContextCategory {
                section,
                label: label.to_owned(),
                kind,
                tokens: row.tokens?,
                entries: claude_category_entries(key, kind, &reply, workspace),
            })
        })
        .collect();
    Ok(ContextBreakdown { usage, categories })
}

fn claude_category_entries(
    key: &str,
    kind: ContextCategoryKind,
    reply: &ContextAccounting,
    workspace: &str,
) -> Vec<ContextEntry> {
    use ContextPresence::{Attributed, Deferred, ListingIncluded, Loaded};
    use ContextSource::{Instruction, Other, Skill};

    let (rows, label_key, source, presence) = match key {
        "system_prompt" | "System prompt" => (
            &reply.system_prompt_sections,
            ContextLabel::Name,
            Other,
            Attributed,
        ),
        "memory_files" | "Memory files" => {
            (&reply.memory_files, ContextLabel::Path, Instruction, Loaded)
        }
        "system_tools_deferred" | "Deferred system tools" | "System tools (deferred)" => (
            &reply.deferred_builtin_tools,
            ContextLabel::Name,
            Other,
            Deferred,
        ),
        "system_tools" | "System tools" => (&reply.system_tools, ContextLabel::Name, Other, Loaded),
        "mcp_tools"
        | "mcp_tools_deferred"
        | "MCP tools"
        | "Deferred MCP tools"
        | "MCP tools (deferred)" => {
            return claude_mcp_tool_entries(
                &reply.mcp_tools,
                kind == ContextCategoryKind::Deferred,
            );
        }
        "mcp_instructions" | "MCP instructions" => (
            &reply.mcp_instructions,
            ContextLabel::Server,
            Other,
            Attributed,
        ),
        "custom_agents" | "Custom agents" => {
            (&reply.agents, ContextLabel::Agent, Other, Attributed)
        }
        "skills" | "Skills" => (
            match &reply.skills {
                Some(skills) => &skills.skill_frontmatter,
                None => return Vec::new(),
            },
            ContextLabel::Name,
            Skill,
            ListingIncluded,
        ),
        "messages" | "Messages" => {
            return reply
                .message_breakdown
                .as_ref()
                .map(claude_message_entries)
                .unwrap_or_default();
        }
        _ => return Vec::new(),
    };
    rows.iter()
        .filter_map(|row| {
            let name = match label_key {
                ContextLabel::Name => row.name.as_deref(),
                ContextLabel::Path => row.path.as_deref(),
                ContextLabel::Server => row.server_name.as_deref(),
                ContextLabel::Agent => row.agent_type.as_deref(),
            }?;
            let path = row.path.as_deref().map(|path| {
                Path::new(workspace)
                    .join(path)
                    .to_string_lossy()
                    .into_owned()
            });
            let label = if source == Instruction {
                Path::new(name)
                    .file_name()
                    .and_then(|name| name.to_str())
                    .unwrap_or(name)
            } else {
                name
            };
            let presence = if presence == Deferred && row.is_loaded == Some(true) {
                Loaded
            } else {
                presence
            };
            let source = if matches!(label_key, ContextLabel::Server) {
                ContextSource::McpServer {
                    name: name.to_owned(),
                }
            } else {
                source.clone()
            };
            Some(ContextEntry {
                source,
                label: label.to_owned(),
                path,
                tokens: row.tokens,
                presence,
                entries: Vec::new(),
            })
        })
        .collect()
}

fn claude_mcp_tool_entries(tools: &[ContextRow], deferred: bool) -> Vec<ContextEntry> {
    let mut servers: BTreeMap<&str, Vec<ContextEntry>> = BTreeMap::new();
    for tool in tools {
        let (Some(server), Some(name)) = (tool.server_name.as_deref(), tool.name.as_deref()) else {
            continue;
        };
        let presence = match tool.is_loaded {
            Some(true) => ContextPresence::Loaded,
            Some(false) => ContextPresence::Deferred,
            None => ContextPresence::Unknown,
        };
        if deferred != (presence == ContextPresence::Deferred) {
            continue;
        }
        let name = name
            .strip_prefix("mcp__")
            .and_then(|name| name.strip_prefix(server))
            .and_then(|name| name.strip_prefix("__"))
            .unwrap_or(name);
        servers.entry(server).or_default().push(ContextEntry {
            source: ContextSource::McpTool {
                server: server.to_owned(),
                name: name.to_owned(),
            },
            label: name.to_owned(),
            path: None,
            tokens: tool.tokens,
            presence,
            entries: Vec::new(),
        });
    }
    servers
        .into_iter()
        .map(|(server, entries)| {
            let tokens = entries.iter().try_fold(0u64, |total, entry| {
                if entry.presence == ContextPresence::Unknown {
                    return None;
                }
                total.checked_add(entry.tokens?)
            });
            ContextEntry {
                source: ContextSource::McpServer {
                    name: server.to_owned(),
                },
                label: server.to_owned(),
                path: None,
                tokens,
                presence: if deferred {
                    ContextPresence::Deferred
                } else if tokens.is_some() {
                    ContextPresence::Attributed
                } else {
                    ContextPresence::Unknown
                },
                entries,
            }
        })
        .collect()
}

fn claude_message_entries(breakdown: &MessageUsage) -> Vec<ContextEntry> {
    [
        (breakdown.user_message_tokens, "User messages"),
        (breakdown.assistant_message_tokens, "Assistant messages"),
        (breakdown.tool_call_tokens, "Tool calls"),
        (breakdown.tool_result_tokens, "Tool results"),
        (breakdown.attachment_tokens, "Attachments"),
        (breakdown.redirected_context_tokens, "Redirected context"),
        (breakdown.unattributed_tokens, "Unattributed"),
    ]
    .into_iter()
    .filter_map(|(key, label)| {
        Some(ContextEntry {
            source: ContextSource::Other,
            label: label.to_owned(),
            path: None,
            tokens: Some(key?),
            presence: ContextPresence::Attributed,
            entries: Vec::new(),
        })
    })
    .collect()
}
