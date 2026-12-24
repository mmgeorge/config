use serde::{Deserialize, Serialize};

/// Report the native context window: tokens in use, total capacity, and the fixed native
/// overhead inside that capacity that a thread can never reclaim.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ContextUsage {
    pub used: u64,
    pub size: u64,
    pub reserved: u64,
    /// Whether the provider estimated `used` instead of measuring a model request.
    ///
    /// Codex reports such an estimate right after compacting. It counts differently from a
    /// measured request, so context growth skips it while the context meter still shows it.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub estimated: bool,
}

impl ContextUsage {
    /// Report usage for a window with no reserved native overhead.
    pub fn reported(used: u64, size: u64) -> Option<Self> {
        Self::with_reserved(used, size, 0)
    }

    /// Report usage whose window keeps `reserved` tokens for native instructions and tools.
    /// Rejects a window with no capacity beyond that reservation.
    pub fn with_reserved(used: u64, size: u64, reserved: u64) -> Option<Self> {
        (size > reserved).then_some(Self {
            used,
            size,
            reserved,
            estimated: false,
        })
    }

    /// Mark this report as the provider's estimate rather than a measured request.
    pub fn estimate(mut self) -> Self {
        self.estimated = true;
        self
    }
}

/// Context measurements produced together by one provider inspection.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ContextBreakdown {
    /// Window usage and capacity that apply to all the categories in this report.
    pub usage: ContextUsage,
    /// Provider-measured categories assigned to the shared context panel sections.
    pub categories: Vec<ContextCategory>,
}

/// A category of context accounting and any provider-measured members.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ContextCategory {
    /// Fixed section that owns the category in the shared report.
    pub section: ContextSection,
    /// Display label for this category or named subcategory.
    pub label: String,
    /// Whether the measured tokens occupy the window.
    pub kind: ContextCategoryKind,
    /// Provider-reported token count for this category.
    pub tokens: u64,
    /// Itemized measurements underneath this category.
    pub entries: Vec<ContextEntry>,
}

/// Assign a provider measurement to a shared section without relying on its display text.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum ContextSection {
    /// Authored messages, model responses, and tool activity in thread history.
    #[serde(rename = "conversation")]
    ThreadMessages,
    /// System prompt, custom instructions, and other known system contributions.
    System,
    /// Base system prompt inside the System section.
    SystemPrompt,
    /// Project and user instructions inside the System section.
    CustomInstructions,
    /// Built-in and MCP tool definitions.
    ToolDefinitions,
    /// Non-MCP tool definitions inside the Tool definitions section.
    SystemTools,
    /// MCP tool definition counts and reported tools inside Tool definitions.
    McpTools,
    /// Skill listings and source-level skill attribution.
    Skills,
    /// Additional provider categories outside the common sections.
    Other,
}

/// How the provider classifies a context category's tokens.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum ContextCategoryKind {
    /// The provider counts these tokens as used.
    Used,
    /// The provider defers these tokens until needed.
    Deferred,
    /// The provider reserves these tokens for compaction or other overhead.
    Reserved,
    /// The provider reports this capacity as free.
    Free,
    /// The runtime did not identify whether the count occupies the window.
    Unknown,
}

/// A provider-reported contribution to a context category.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ContextEntry {
    /// Source identity used to join catalog and trace evidence.
    pub source: ContextSource,
    /// File, skill, agent, server, or tool name for display.
    pub label: String,
    /// Source path when the provider supplies one.
    pub path: Option<String>,
    /// Provider-reported token count, when available.
    pub tokens: Option<u64>,
    /// How the provider describes the entry's presence in context.
    pub presence: ContextPresence,
    /// Native attribution members in their parent-child relationship.
    pub entries: Vec<ContextEntry>,
}

/// Identify the source of a measurement independently of its display label.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ContextSource {
    /// A loaded instruction file, matched by its full source path.
    Instruction,
    /// A skill listing or attributed skill, matched by path or unique identity.
    Skill,
    /// The MCP server that owns an attribution or catalog row.
    McpServer {
        /// Name in the binding's MCP catalog.
        name: String,
    },
    /// A particular MCP tool definition.
    McpTool {
        /// Name of the owning MCP server.
        server: String,
        /// Name of the tool within that server.
        name: String,
    },
    /// A provider detail whose identity has no cross-provider mapping.
    Other,
}

/// Evidence the provider supplies about an entry's presence.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum ContextPresence {
    /// The provider attributes an occupied-window count to this source.
    Attributed,
    /// The provider reports this file or tool definition as loaded.
    Loaded,
    /// The provider reports a tool definition as deferred.
    Deferred,
    /// The provider reports a skill's listing entry as included.
    ListingIncluded,
    /// The report contains a measurement without establishing inclusion.
    Unknown,
}
