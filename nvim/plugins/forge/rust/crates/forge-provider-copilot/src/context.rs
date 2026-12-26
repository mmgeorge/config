//! Read native prompt accounting and translate source attribution.

use crate::error::{native_failure, transport_failure};
use copilot_sdk::rpc::{
    MetadataContextAttributionResultContextAttribution,
    MetadataContextAttributionResultContextAttributionEntriesItem, MetadataContextInfoRequest,
    MetadataContextInfoResultContextInfo,
};
use forge_provider_api::context::{
    ContextBreakdown, ContextCategory, ContextCategoryKind, ContextEntry, ContextPresence,
    ContextSection, ContextSource, ContextUsage,
};
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderErrorKind, ProviderOperation, ProviderPhase,
};
use std::collections::{HashMap, HashSet};

/// Read one native context snapshot, falling back to aggregate accounting on older runtimes.
pub(super) async fn inspect(
    session: &copilot_sdk::session::Session,
    context: &forge_provider_api::OperationContext,
) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::Inspect;
    let rpc = session.rpc();
    let metadata = rpc.metadata();
    tokio::select! {
        biased;
        interruption = context.interrupted() => Err(interruption.failure(
            OPERATION,
            ProviderPhase::ReadingResult,
            FailureDisposition::Unchanged,
        )),
        result = async {
            match crate::transport::request::typed(
                "session.metadata.getContextAttribution",
                metadata.get_context_attribution(),
            )
            .await
            {
                Ok(reply) => {
                    if let Some(report) = reply.context_attribution {
                        return decode_context_attribution(report);
                    }
                }
                Err(error) if error.rpc_code() == Some(-32601) => {}
                Err(error) => return Err(transport_failure(OPERATION, error)),
            }
            inspect_aggregate_context(session, context).await
        } => result,
    }
}

/// Read aggregate accounting with the remaining budget of the original inspection.
async fn inspect_aggregate_context(
    session: &copilot_sdk::session::Session,
    context: &forge_provider_api::OperationContext,
) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::Inspect;
    context.check_admission(OPERATION)?;
    let reply = crate::transport::request::typed(
        "session.metadata.contextInfo",
        session
            .rpc()
            .metadata()
            .context_info(MetadataContextInfoRequest {
                resolve_output_token_limit: None,
                output_token_limit: 0,
                prompt_token_limit: 0,
                provider_id: None,
                selected_model: None,
            }),
    )
    .await;
    match reply {
        Ok(reply) => reply
            .context_info
            .map(normalize_aggregate_context)
            .transpose(),
        Err(error) if error.rpc_code() == Some(-32601) => Ok(None),
        Err(error) => Err(transport_failure(OPERATION, error)),
    }
}

/// Map one detailed native report to shared categories and source attribution.
fn decode_context_attribution(
    report: MetadataContextAttributionResultContextAttribution,
) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
    use ContextCategoryKind::{Free, Reserved, Used};
    use ContextSection::{
        CustomInstructions, McpTools, Other, SystemPrompt, SystemTools, ThreadMessages,
    };

    let usage = copilot_context_window(report.total_tokens, report.limit)?;
    let report_categories = report.categories;
    let mut categories = copilot_context_categories([
        (
            ThreadMessages,
            "Conversation",
            Used,
            report_categories.messages,
        ),
        (
            SystemPrompt,
            "System prompt",
            Used,
            report_categories.system_prompt,
        ),
        (
            CustomInstructions,
            "Custom instructions",
            Used,
            report_categories.custom_instructions,
        ),
        (
            SystemTools,
            "System tools",
            Used,
            report_categories.system_tools,
        ),
        (McpTools, "MCP tools", Used, report_categories.mcp_tools),
        (Other, "Buffer", Reserved, report_categories.buffer),
        (Other, "Free space", Free, report_categories.free_space),
    ])?;
    attach_copilot_context_entries(&mut categories, &report.entries)?;
    Ok(Some(ContextBreakdown { usage, categories }))
}

fn normalize_aggregate_context(
    report: MetadataContextInfoResultContextInfo,
) -> Result<ContextBreakdown, ProviderError> {
    use ContextCategoryKind::{Reserved, Used};
    use ContextSection::{McpTools, Other, System, SystemTools, ThreadMessages};

    let usage = copilot_context_window(report.total_tokens, report.limit)?;
    let system_tools = report
        .tool_definitions_tokens
        .checked_sub(report.mcp_tools_tokens)
        .ok_or_else(copilot_context_error)?;
    let categories = copilot_context_categories([
        (
            ThreadMessages,
            "Conversation",
            Used,
            report.conversation_tokens,
        ),
        (System, "System", Used, report.system_tokens),
        (SystemTools, "System tools", Used, system_tools),
        (McpTools, "MCP tools", Used, report.mcp_tools_tokens),
        (Other, "Buffer", Reserved, report.buffer_tokens),
    ])?;
    Ok(ContextBreakdown { usage, categories })
}

fn copilot_context_window(total: i64, limit: i64) -> Result<ContextUsage, ProviderError> {
    let total = u64::try_from(total).map_err(|_| copilot_context_error())?;
    let limit = u64::try_from(limit).map_err(|_| copilot_context_error())?;
    ContextUsage::reported(total, limit).ok_or_else(copilot_context_error)
}

fn copilot_context_error() -> ProviderError {
    native_failure(ProviderOperation::Inspect, ProviderErrorKind::Protocol)
}

fn copilot_context_categories(
    categories: impl IntoIterator<Item = (ContextSection, &'static str, ContextCategoryKind, i64)>,
) -> Result<Vec<ContextCategory>, ProviderError> {
    categories
        .into_iter()
        .map(|(section, label, kind, tokens)| {
            Ok(ContextCategory {
                section,
                label: label.to_owned(),
                kind,
                tokens: u64::try_from(tokens).map_err(|_| copilot_context_error())?,
                entries: Vec::new(),
            })
        })
        .collect()
}

type NativeContextEntry = MetadataContextAttributionResultContextAttributionEntriesItem;

fn attach_copilot_context_entries(
    categories: &mut Vec<ContextCategory>,
    entries: &[NativeContextEntry],
) -> Result<(), ProviderError> {
    let ids: HashSet<_> = entries.iter().map(|entry| entry.id.as_str()).collect();
    if ids.len() != entries.len() {
        return Err(copilot_context_error());
    }
    let mut children: HashMap<&str, Vec<&NativeContextEntry>> = HashMap::new();
    let mut roots = Vec::new();
    for entry in entries {
        match entry
            .parent_id
            .as_deref()
            .filter(|parent| ids.contains(parent))
        {
            Some(parent) => children.entry(parent).or_default().push(entry),
            None => roots.push(entry),
        }
    }
    let mut skills = Vec::new();
    let mut other = Vec::new();
    for root in roots {
        let section = match root.kind.as_str() {
            "tool" | "subagent" => ContextSection::ThreadMessages,
            "system" => ContextSection::SystemPrompt,
            "toolDefinition" => ContextSection::SystemTools,
            "mcpServer" => ContextSection::McpTools,
            "skill" => ContextSection::Skills,
            _ => ContextSection::Other,
        };
        let entry = copilot_context_entry(root, &mut children);
        match section {
            ContextSection::Skills => skills.push(entry),
            ContextSection::Other => other.push(entry),
            _ => categories
                .iter_mut()
                .find(|category| category.section == section)
                .expect("Copilot rich report always contains the measured section")
                .entries
                .push(entry),
        }
    }
    if !children.is_empty() {
        return Err(copilot_context_error());
    }
    for (section, label, entries) in [
        (ContextSection::Skills, "Skills", skills),
        (ContextSection::Other, "Native attribution", other),
    ] {
        if !entries.is_empty() {
            // Source attribution can overlap the measured buckets, so it cannot form a subtotal.
            categories.push(ContextCategory {
                section,
                label: label.to_owned(),
                kind: ContextCategoryKind::Unknown,
                tokens: 0,
                entries,
            });
        }
    }
    Ok(())
}

fn copilot_context_entry<'a>(
    entry: &'a NativeContextEntry,
    children: &mut HashMap<&'a str, Vec<&'a NativeContextEntry>>,
) -> ContextEntry {
    let tokens = u64::try_from(entry.tokens).ok();
    let source = match entry.kind.as_str() {
        "skill" => ContextSource::Skill,
        "mcpServer" => ContextSource::McpServer {
            name: entry
                .id
                .strip_prefix("mcpServer:")
                .unwrap_or(&entry.label)
                .to_owned(),
        },
        _ => ContextSource::Other,
    };
    ContextEntry {
        source,
        label: if entry.kind == "skill" {
            entry
                .id
                .strip_prefix("skill:")
                .unwrap_or(&entry.label)
                .to_owned()
        } else {
            entry.label.clone()
        },
        path: entry
            .attributes
            .as_ref()
            .and_then(|attributes| attributes.get("path"))
            .cloned(),
        tokens,
        presence: if tokens.is_some_and(|tokens| tokens > 0) {
            ContextPresence::Attributed
        } else {
            ContextPresence::Unknown
        },
        entries: children
            .remove(entry.id.as_str())
            .into_iter()
            .flatten()
            .map(|child| copilot_context_entry(child, children))
            .collect(),
    }
}
