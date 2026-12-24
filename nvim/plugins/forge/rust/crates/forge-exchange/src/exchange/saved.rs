//! Decode historical exchange records and rebuild their indexes.

use crate::{
    Exchange, ExchangeClock, ExchangeCollection, ExchangeComment, ExchangeEntry, ExchangeMetrics,
    ExchangeOpening, ExchangePhase, ExchangeQuestion, SourceSequence, ToolCounter,
    content::{ContentIndex, EntryList},
};
use serde::Deserialize;

// Deserialize retained fields before rebuilding indexes and validating references.
#[derive(Deserialize)]
#[serde(remote = "Exchange")]
struct ExchangeRecord {
    #[serde(default)]
    pub opening: ExchangeOpening,
    #[serde(default)]
    pub input_message_id: Option<String>,
    #[serde(default)]
    pub provider_retry: Option<crate::ProviderRetry>,
    #[serde(default)]
    #[serde(rename = "check_owner")]
    pub check_scope_id: Option<String>,
    #[serde(default)]
    pub finalization_error: Option<String>,
    #[serde(default)]
    pub collection: Option<ExchangeCollection>,
    #[serde(default)]
    pub cancellation_requested: bool,
    #[serde(default)]
    pub stop_unrecorded_provider_work: bool,
    pub agent_id: String,
    pub id: String,
    pub session_id: String,
    pub ordinal: u64,
    pub prompt: String,
    #[serde(default)]
    pub opening_access_label: Option<String>,
    #[serde(default)]
    pub approval_mode: Option<forge_provider_api::approval::ApprovalMode>,
    #[serde(flatten)]
    pub phase: ExchangePhase,
    pub checkpoint_before: Option<String>,
    pub checkpoint_after: Option<String>,
    pub checkpoint_diff_text: Option<String>,
    #[serde(default)]
    pub provider_checkpoint_id: Option<String>,
    #[serde(default)]
    pub approval_resolution: Vec<crate::approval::PermissionApprovalEvent>,
    #[serde(default)]
    pub tool_timeout: Vec<crate::ToolTimeoutRecord>,
    #[serde(default)]
    pub host_file_changes: Vec<crate::HostFileChange>,
    pub check_setup: Option<crate::checks::CheckSetupState>,
    pub created_at_ms: i64,
    pub node_list: SourceSequence,
    #[serde(default)]
    pub entry: EntryList,
    #[serde(skip)]
    pub tool_counter: ToolCounter,
    #[serde(skip)]
    pub content_index: ContentIndex,
    #[serde(default)]
    pub turn: Vec<crate::turn::Turn>,
    #[serde(skip)]
    pub turn_by_invocation: std::collections::HashMap<forge_provider_api::InvocationScope, usize>,
    #[serde(flatten)]
    pub question: ExchangeQuestion,
    #[serde(flatten)]
    pub clock: ExchangeClock,
    #[serde(default)]
    pub metrics: ExchangeMetrics,
    #[serde(default)]
    pub comment: Vec<ExchangeComment>,
    #[serde(default)]
    pub closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
}

impl<'de> Deserialize<'de> for Exchange {
    fn deserialize<Deserializer: serde::Deserializer<'de>>(
        deserializer: Deserializer,
    ) -> Result<Self, Deserializer::Error> {
        // A buffered Serde map can enter the flattened record visitor before the outer codec
        // sees any nested values. Reserve space for the visitor and record validation together.
        stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            Self::deserialize_record(deserializer)
        })
    }
}

impl Exchange {
    fn deserialize_record<'de, Deserializer: serde::Deserializer<'de>>(
        deserializer: Deserializer,
    ) -> Result<Self, Deserializer::Error> {
        let mut exchange = ExchangeRecord::deserialize(deserializer)?;
        exchange.index_turns();
        if exchange.turn_by_invocation.len() != exchange.turn.len() {
            return Err(serde::de::Error::custom(
                "duplicate provider invocation in exchange history",
            ));
        }
        let mut retained_tools = std::collections::HashSet::new();
        for entry in exchange.entry.iter() {
            if let ExchangeEntry::Commentary { commentary } = entry {
                for tools in &commentary.tool {
                    let turn = exchange
                        .turn
                        .iter()
                        .find(|turn| turn.id() == tools.turn_id)
                        .ok_or_else(|| {
                            serde::de::Error::custom("tool store has no original turn")
                        })?;
                    if !tools.store.belongs_to(turn.provider()) {
                        return Err(serde::de::Error::custom(
                            "tool store disagrees with its original turn",
                        ));
                    }
                    for tool in tools.store.iter() {
                        if !retained_tools.insert((turn.id().to_owned(), tool.id.clone())) || !turn.items().iter().any(|item| matches!(item, crate::turn::TurnItem::Tool { id } if id == &tool.id)) {
                            return Err(serde::de::Error::custom("tool has duplicate or unadmitted transcript ownership"));
                        }
                    }
                }
            }
        }
        for turn in &exchange.turn {
            for item in turn.items() {
                if let crate::turn::TurnItem::Tool { id } = item
                    && !retained_tools.contains(&(turn.id().to_owned(), id.clone()))
                {
                    return Err(serde::de::Error::custom(
                        "admitted tool has no retained original store",
                    ));
                }
            }
        }
        exchange
            .reconcile_entries()
            .map_err(serde::de::Error::custom)?;
        exchange.rebuild_tool_counter();
        let changes = std::mem::take(&mut exchange.host_file_changes);
        for change in changes {
            if !exchange
                .record_host_file_change(&change)
                .map_err(serde::de::Error::custom)?
            {
                return Err(serde::de::Error::custom(
                    "duplicate committed host file operation",
                ));
            }
        }
        Ok(exchange)
    }
}
