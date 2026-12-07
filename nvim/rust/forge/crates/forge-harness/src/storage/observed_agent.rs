//! Projection values for native-child presentation.
use super::SqliteStore;
use crate::agent::{ObservedAgent, ObservedPendingFileEdit};
use crate::exchange::MessageUpdate;
use crate::provider::TurnAddress;
use crate::turn::Message;
use anyhow::Result;

/// The single observed child exchange or native item changed by a commit.
pub(crate) enum ObservedAgentContent {
    Heading,
    Thread(crate::agent::ObservedThreadEvent),
    Boundary {
        exchange_id: String,
    },
    Message {
        exchange_id: String,
        elapsed_ms: u64,
        update: crate::exchange::MessageUpdate,
        message: Box<crate::turn::Message>,
    },
    MessageAdmission {
        exchange_id: String,
        elapsed_ms: u64,
        source_predecessor: Option<String>,
        source_count: usize,
        item_count: usize,
        update: crate::exchange::MessageUpdate,
        message: Box<crate::turn::Message>,
    },
    UserMessage(Box<ObservedUserMessage>),
    ToolAdmission {
        exchange_id: String,
        elapsed_ms: u64,
        source_predecessor: Option<String>,
        source_count: usize,
        item_count: usize,
        turn_id: String,
        call: crate::turn::ToolAddress,
        commentary_anchor: Option<String>,
        tool: crate::turn::ToolStore,
    },
    ToolChange {
        exchange_id: String,
        record: Box<crate::exchange::CommittedObservedTool>,
        visible: bool,
        unrelated_diff: bool,
    },
    ToolOutput {
        exchange_id: String,
        elapsed_ms: u64,
        output: crate::exchange::ToolOutputAppend,
    },
    ToolReplacement {
        exchange_id: String,
        elapsed_ms: u64,
        call: crate::turn::ToolAddress,
        previous_bytes: usize,
        previous_digest: String,
        output: crate::turn::ToolOutputText,
    },
    Terminal {
        exchange_id: String,
        terminal: Box<crate::exchange::TerminalTurn>,
        item_count: usize,
        prior_elapsed_ms: u64,
    },
    Read {
        address: crate::provider::TurnAddress,
        edit: super::CommittedReadRows,
    },
    TurnMetadata {
        exchange_id: String,
        edit: Box<crate::turn::TurnMetadataEdit>,
    },
    Usage {
        exchange_id: String,
        elapsed_ms: u64,
        mutation: Box<crate::exchange::UsageMutation>,
    },
    Host {
        history: ObservedHostHistoryEdit,
        effect: Box<ObservedAgentContent>,
    },
    Approval {
        exchange_id: String,
        edit: Box<crate::exchange::CommittedObservedApproval>,
    },
    Retry {
        exchange_id: String,
        address: TurnAddress,
        previous: Option<crate::provider::retry::ProviderRetry>,
        retry: Option<crate::provider::retry::ProviderRetry>,
        elapsed_ms: u64,
    },
    FileChanges {
        exchange_id: String,
        prior_count: usize,
        changes: Vec<crate::tools::lsp::HostFileChange>,
    },
    Elapsed {
        exchange_id: String,
        elapsed_ms: u64,
    },
    Exchange(Box<crate::exchange::Exchange>),
}

pub(crate) enum ObservedHostHistoryEdit {
    Pending(Vec<ObservedPendingFileEdit>),
    Policy {
        ordinal: usize,
        event: Box<crate::agent::ObservedHostEvent>,
    },
}

impl ObservedHostHistoryEdit {
    /// Report a pending change that alters the child's visible file records.
    pub(crate) fn pending_files_changed(&self) -> bool {
        matches!(self, Self::Pending(edits) if edits.iter().any(|edit|
            matches!(edit, ObservedPendingFileEdit::Append(_) | ObservedPendingFileEdit::Commit(_))))
    }

    /// Check the predecessors of the addressed changes against the retained child.
    pub(crate) fn can_project(&self, agent: &ObservedAgent) -> bool {
        match self {
            Self::Pending(edits) => edits.iter().all(|edit| edit.can_project(agent)),
            Self::Policy { ordinal, .. } => agent.host_event_count() == *ordinal,
        }
    }

    /// Apply the accepted history change after its exchange edit projects.
    pub(crate) fn project(self, agent: &mut ObservedAgent) {
        match self {
            Self::Pending(edits) => {
                for edit in edits {
                    edit.project(agent);
                }
            }
            Self::Policy { event, .. } => agent.project_host_event(*event),
        }
    }
}

/// One user item and its original source position or newly admitted tail slot.
pub(crate) struct ObservedUserMessage {
    pub(crate) exchange_id: String,
    pub(crate) elapsed_ms: u64,
    pub(crate) source_count: usize,
    pub(crate) source_predecessor: Option<String>,
    pub(crate) item_count: usize,
    pub(crate) source: ObservedUserSource,
    pub(crate) update: MessageUpdate,
    pub(crate) message: Message,
}

#[derive(Clone, Copy)]
pub(crate) enum ObservedUserSource {
    Absent,
    Retained,
    Append { follow_up_at_ms: Option<i64> },
}

impl SqliteStore {
    /// Provide the empty native-child list used by session snapshots.
    pub(crate) fn list_observed_agents(&self, _session_id: &str) -> Result<Vec<ObservedAgent>> {
        Ok(Vec::new())
    }
}
