//! Native SDK replies for model discovery, usage and history tests.

use crate::test_peer::{Empty, event};
use github_copilot_sdk::rpc;

/// Contrast complete and incomplete limits for models with multiple billing tiers.
pub(super) fn limits() -> rpc::ModelsListResult {
    let pricing = |max_prompt_tokens| rpc::ModelBillingTokenPrices {
        max_prompt_tokens: Some(max_prompt_tokens),
        long_context: Some(rpc::ModelBillingTokenPricesLongContext {
            max_prompt_tokens: Some(1_068_000),
            ..Default::default()
        }),
        ..Default::default()
    };
    #[expect(
        deprecated,
        reason = "verify older peers that only advertise context_max"
    )]
    let partial = rpc::ModelBillingTokenPrices {
        context_max: Some(168_000),
        long_context: Some(rpc::ModelBillingTokenPricesLongContext {
            input_price: Some(1.),
            ..Default::default()
        }),
        ..Default::default()
    };
    let models = vec![
        model(
            "tiered",
            "Tiered",
            1_100_000,
            Some(128_000),
            Some(pricing(272_000)),
        ),
        model("single", "Single", 272_000, None, None),
        model(
            "partially-sized",
            "Partially Sized",
            1_100_000,
            Some(32_000),
            Some(partial),
        ),
        model(
            "missing-output",
            "Missing Output",
            1_100_000,
            None,
            Some(pricing(168_000)),
        ),
    ];
    rpc::ModelsListResult {
        models,
        ..Default::default()
    }
}

fn model(
    id: &str,
    name: &str,
    context: i64,
    output: Option<i64>,
    prices: Option<rpc::ModelBillingTokenPrices>,
) -> rpc::Model {
    rpc::Model {
        id: id.into(),
        name: name.into(),
        capabilities: rpc::ModelCapabilities {
            limits: Some(rpc::ModelCapabilitiesLimits {
                max_context_window_tokens: Some(context),
                max_output_tokens: output,
                ..Default::default()
            }),
            supports: None,
        },
        billing: prices.map(|prices| rpc::ModelBilling {
            token_prices: Some(prices),
            ..Default::default()
        }),
        ..Default::default()
    }
}

/// Preserve non-root and ephemeral records on both sides of a fork page boundary.
pub(super) fn history(cursor: Option<&str>) -> rpc::EventsReadResult {
    let record = |id, kind, agent, second| {
        event(
            id,
            None,
            agent,
            kind,
            &format!("2026-11-04T00:00:0{second}Z"),
            Empty {},
        )
    };
    let (events, cursor, has_more) = if let Some(cursor) = cursor {
        assert_eq!(cursor, "next-page");
        let mut idle = record("ephemeral-event", "session.idle", None, 2);
        idle.ephemeral = Some(true);
        (
            vec![
                idle,
                record(
                    "first-excluded-event",
                    "assistant.turn_end",
                    Some("foreign-agent"),
                    3,
                ),
                record("later-prompt", "user.message", None, 4),
            ],
            "at-tip",
            false,
        )
    } else {
        (
            vec![
                record(
                    "foreign-agent-checkpoint",
                    "assistant.turn_end",
                    Some("foreign-agent"),
                    0,
                ),
                record("inherited-checkpoint", "assistant.turn_end", None, 1),
            ],
            "next-page",
            true,
        )
    };
    rpc::EventsReadResult {
        events,
        cursor: cursor.into(),
        has_more,
        cursor_status: rpc::EventsCursorStatus::Ok,
    }
}

/// Provide nested tools so attribution distinguishes own and inherited costs.
pub(super) fn attribution() -> rpc::MetadataContextAttributionResult {
    let entry = |id: &str, kind: &str, label: &str, tokens, parent: Option<&str>| {
        rpc::MetadataContextAttributionResultContextAttributionEntriesItem {
            attributes: None,
            id: id.into(),
            kind: kind.into(),
            label: label.into(),
            tokens,
            parent_id: parent.map(str::to_owned),
        }
    };
    let entries = vec![
        entry("skill:review", "skill", "Review", 8, None),
        entry("mcpServer:files", "mcpServer", "Files", 4, None),
        entry("plugin:tools", "plugin", "Tools plugin", 6, None),
        entry(
            "mcpServer:search",
            "mcpServer",
            "Search",
            6,
            Some("plugin:tools"),
        ),
        entry(
            "mcpTool:search:find",
            "mcpTool",
            "Find",
            3,
            Some("mcpServer:search"),
        ),
    ];
    let context = rpc::MetadataContextAttributionResultContextAttribution {
        total_tokens: 174,
        limit: 1000,
        prompt_token_limit: 950,
        buffer_tokens: 50,
        compaction_threshold: 850,
        model_id: "auto".into(),
        model_source: "selected".into(),
        compactions: Default::default(),
        categories: rpc::MetadataContextAttributionResultContextAttributionCategories {
            messages: 120,
            system_prompt: 21,
            custom_instructions: 14,
            system_tools: 9,
            mcp_tools: 10,
            free_space: 776,
            buffer: 50,
        },
        entries,
    };
    rpc::MetadataContextAttributionResult {
        context_attribution: Some(context),
    }
}

/// Report aggregate counts when itemized attribution is unavailable.
pub(super) fn context_info() -> rpc::MetadataContextInfoResult {
    let context = rpc::MetadataContextInfoResultContextInfo {
        total_tokens: 92,
        limit: 800,
        prompt_token_limit: 750,
        buffer_tokens: 50,
        compaction_threshold: 700,
        model_name: "auto".into(),
        conversation_tokens: 42,
        system_tokens: 25,
        tool_definitions_tokens: 25,
        mcp_tools_tokens: 6,
        display_model_name: None,
        provider: None,
    };
    rpc::MetadataContextInfoResult {
        context_info: Some(context),
    }
}

/// Confirm the same final context size as the compaction notification.
pub(super) fn compaction() -> rpc::HistoryCompactResult {
    rpc::HistoryCompactResult {
        success: true,
        tokens_removed: 25,
        messages_removed: 5,
        summary_content: Some("Compacted summary".into()),
        context_window: Some(rpc::HistoryCompactContextWindow {
            current_tokens: 52024,
            token_limit: 128000,
            messages_length: 1,
            ..Default::default()
        }),
    }
}
