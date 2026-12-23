mod auto_compaction;
use crate::error::Result;
pub use auto_compaction::AutoCompaction;
use serde::{Deserialize, Serialize};

mod shell;
mod timeout;
pub use forge_provider_api::access::{AccessPolicy, DirectoryScope, WriteScope};
pub use shell::CheckShell;
pub(crate) use shell::ShellCommand;
pub(crate) use timeout::InputSchedule;
pub use timeout::{InputDeadline, InputTimeout, InputTimeoutError, ResolutionSource, TimeoutUnit};
pub mod continuation;
pub mod state_machine;
use std::collections::BTreeMap;

use std::fmt;

/// Refuse work addressed to a missing or closing local session owner.
#[derive(Debug, thiserror::Error)]
pub enum SessionOwnerUnavailable {
    /// The local registry has no owner for the session.
    #[error("Harness session is not owned by this host. Resume it before using it.")]
    Absent,
    /// The local owner is collecting its existing work.
    #[error("Harness session is closing")]
    Closing,
}

/// Represents an active session lease held by another editor client.
#[derive(Clone, Debug, Serialize)]
pub struct SessionLeaseConflict {
    /// Identity of the session held by the other owner.
    pub session_id: String,
}

impl fmt::Display for SessionLeaseConflict {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("session is controlled by another editor instance")
    }
}

impl std::error::Error for SessionLeaseConflict {}

/// Distinguishes resumable user conversations from internal answer forks.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SessionPurpose {
    #[default]
    Conversation,
    /// A read-only discussion attached to an editor source comparison.
    InlineDiscussion,
}

/// Distinguish the creation intent of a history-inheriting session.
#[allow(
    clippy::large_enum_variant,
    reason = "Fork creation passes one reservation directly into the transaction without a separate allocation."
)]
#[derive(Clone)]
pub(crate) enum ForkCreation {
    /// Fork at the source's last completed turn. `stops_at_compaction` refuses a turn the
    /// provider's later compaction made unreachable.
    Fork { stops_at_compaction: bool },
    /// An aside forks at the same boundary as `Fork`.
    Aside { stops_at_compaction: bool },
    /// Reserve the source link and opening input on the same transaction as the fork.
    InlineDiscussion {
        reservation: crate::history::thread::Reservation,
        native_fork: bool,
        stops_at_compaction: bool,
    },
    /// Continue an idle root chat on another provider. The child gets a fresh native
    /// conversation, records the source as its fork parent with no selected turn, and receives
    /// the source's conversation as a one-time `<handoff>`.
    Continuation,
}

/// Names the session an aside was forked from.
///
/// An aside is a full session the user opens with `/btw` to ask about a session that keeps
/// running. The marker selects its standing instructions, keeps the session-history tools on, and
/// addresses the messages it sends back.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AsideOrigin {
    pub session_id: String,
    /// The origin's current display name.
    #[serde(default)]
    pub session_name: String,
}

/// Represents one durable conversation and its provider identity.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct HarnessSession {
    /// Marks an aside and names its origin. A fork of an aside stays an aside of that origin.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub aside: Option<AsideOrigin>,
    /// Controls automatic resumption while retaining explicit access to every session.
    #[serde(default)]
    pub purpose: SessionPurpose,
    /// Distinguishes tool-free Background conversations from interactive sessions.
    #[serde(default)]
    pub background: bool,
    /// Skip future Git workspace checkpoint captures for this conversation.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub git_checkpoints_disabled: bool,
    /// Controls explicit compaction using reported context usage.
    #[serde(default)]
    pub auto_compaction: AutoCompaction,
    /// Prevents retry loops when compaction fails or leaves usage above the threshold.
    #[serde(default)]
    pub last_compaction_turn: Option<String>,
    pub id: String,
    /// Stable owner of the session's primary timeline and exchanges.
    pub primary_agent_id: String,
    pub name: String,
    pub workspace: String,
    #[serde(alias = "backend")]
    pub provider: String,
    #[serde(alias = "backend_session_id")]
    pub provider_session_id: Option<String>,
    pub provider_checkpoint_id: Option<String>,
    pub model: String,
    /// Names `model` by the provider catalog's display label known when it was selected, so the
    /// editor can show it before the catalog loads. Only `model` selects what the provider runs.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model_label: Option<String>,
    #[serde(default)]
    pub provider_label: String,
    #[serde(default)]
    pub resolved_model: Option<String>,
    pub effort: String,
    #[serde(default)]
    pub plan_executor: PlanExecutor,
    #[serde(default)]
    pub plan_compact: bool,
    #[serde(default)]
    /// Limits each pending approval independently.
    pub approval_timeout: InputTimeout,
    /// Limits each tool invocation and shell command independently.
    #[serde(default)]
    pub tool_timeout: InputTimeout,
    #[serde(default)]
    pub context_window: Option<String>,
    #[serde(default)]
    pub service_tier: crate::session::provider::ServiceTier,
    #[serde(default)]
    pub access: crate::session::AccessPolicy,
    #[serde(default)]
    pub shell: CheckShell,
    pub approval_mode: ApprovalMode,
    #[serde(default)]
    pub active_task: Option<crate::session::tasks::Task>,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
    pub lease_owner: Option<String>,
    #[serde(default)]
    pub native_fork: bool,
    #[serde(default)]
    pub native_compact: bool,
    #[serde(default)]
    pub context_usage: Option<ContextUsage>,
}

/// Stores the last model controls selected for one provider and workspace.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct HarnessPreference {
    #[serde(default)]
    pub access: crate::session::AccessPolicy,
    #[serde(default)]
    pub shell: CheckShell,
    pub model: String,
    pub effort: String,
    #[serde(default)]
    pub model_setting: BTreeMap<String, ModelSetting>,
    #[serde(default)]
    pub service_tier: crate::session::provider::ServiceTier,
    #[serde(default)]
    pub plan_executor: PlanExecutor,
    #[serde(default)]
    pub plan_compact: bool,
    #[serde(default)]
    /// Limits each pending approval independently.
    pub approval_timeout: InputTimeout,
    /// Limits each tool invocation and shell command independently.
    #[serde(default)]
    pub tool_timeout: InputTimeout,
}

/// Selects the model used after a plan is accepted.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanExecutor {
    pub enabled: bool,
    pub model: Option<String>,
    pub effort: Option<String>,
}

/// Stores durable controls selected for one provider model.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub struct ModelSetting {
    pub reasoning: Option<String>,
    pub context_window: Option<String>,
    /// Retains the catalog display label last seen for this model identifier.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
}

/// Find the catalog display label for an exact model identifier.
///
/// `default` matches only a catalog entry whose identifier is `default`, never the entry the
/// provider marks as its default, because that alias can select a different model later.
pub fn catalog_model_label(
    catalog: &[crate::session::provider::ProviderModel],
    model: &str,
) -> Option<String> {
    catalog
        .iter()
        .find(|candidate| candidate.id == model)
        .and_then(|candidate| candidate.label.clone())
}

impl HarnessSession {
    /// Keep origin inspection available in an aside.
    pub(crate) fn session_tools_enabled(&self, selection: Option<bool>) -> bool {
        self.aside.is_some() || selection.unwrap_or(true)
    }

    /// Check whether this session can capture Git workspace checkpoints.
    pub(crate) fn git_checkpoints_enabled(&self) -> bool {
        !self.background
            && self.purpose == SessionPurpose::Conversation
            && !self.git_checkpoints_disabled
    }

    /// Select a model with its display label and discard evidence about the previous model.
    pub fn select_model(&mut self, model: String, model_label: Option<String>) {
        self.model = model;
        self.model_label = model_label;
        self.resolved_model = None;
    }

    /// Adopt a newer catalog label for the selected model without changing the selection.
    pub fn refresh_model_label(&mut self, catalog: &[crate::session::provider::ProviderModel]) {
        if let Some(label) = catalog_model_label(catalog, &self.model) {
            self.model_label = Some(label);
        }
    }

    /// Claims an unowned session or confirms its existing owner without clock-based expiry.
    pub fn acquire_lease(&mut self, client_id: &str) -> Result<()> {
        let owned_elsewhere = self
            .lease_owner
            .as_deref()
            .is_some_and(|owner| owner != client_id);
        if owned_elsewhere {
            return Err(SessionLeaseConflict {
                session_id: self.id.clone(),
            }
            .into());
        }
        self.lease_owner = Some(client_id.into());
        Ok(())
    }
}

pub use forge_provider_api::approval::ApprovalMode;

pub(crate) use forge_history::exchange::read::ContextRead;

/// Retain the session's latest context window with Harness's derived remaining capacity.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ContextUsage {
    pub used: u64,
    pub size: u64,
    /// Percent of the window beyond the provider's reserved overhead that remains unused.
    pub remaining_percent: u8,
}

impl ContextUsage {
    /// Derive the remaining capacity from one provider context report.
    pub fn from_report(report: &forge_provider_api::context::ContextUsage) -> Option<Self> {
        let effective_size = report.size.checked_sub(report.reserved)?;
        if effective_size == 0 {
            return None;
        }
        let effective_used = report.used.saturating_sub(report.reserved);
        let remaining = effective_size.saturating_sub(effective_used);
        let remaining_percent = ((remaining as f64 / effective_size as f64) * 100.0)
            .clamp(0.0, 100.0)
            .round() as u8;
        Some(Self {
            used: report.used,
            size: report.size,
            remaining_percent,
        })
    }

    /// Derive usage for a window that reserves no native overhead.
    pub fn reported(used: u64, size: u64) -> Option<Self> {
        Self::from_report(&forge_provider_api::context::ContextUsage::reported(
            used, size,
        )?)
    }
}
/// Operations and data owned for the lifetime of one session.
pub mod agents;

/// Evaluate requests against active session permissions.
pub mod approvals;

/// Describe available provider and host operations.
pub mod capabilities;

/// Coordinate the session’s running checks.
pub mod checks;

/// Coordinate workspace checkpoints.
pub mod checkpoints;

/// Apply recurring goal decisions.
pub mod goals;

/// Own queued input and steering.
pub(crate) mod input;

/// Release transport order on owner admission.
pub mod ordering;

/// Coordinate plan capture and execution.
pub mod planning;

/// Bind timeline actions and live state to open views.
pub mod presentation;

/// Own the current provider binding and replacement.
pub mod provider;

/// Retain pending questions and route answers.
pub(crate) mod questions;

/// Track command identity and execution ownership.
pub mod receipts;

/// Own active conversation state and apply session transitions.
pub mod state;

/// Apply session task changes.
pub mod tasks;

/// Bind tool dispatch to this session.
pub mod tools;

/// Order live changes before publication.
pub mod updates;

/// Construct recorded turns for session tests.
#[cfg(test)]
pub(crate) mod turn_fixtures;

mod active_command;

mod activity;

pub use activity::{ActivityPhase, ActivitySnapshot};

pub(crate) mod command;

mod compaction;

mod configuration;

mod deliverable;

mod failure;

#[cfg(test)]
pub(crate) mod fixture;

mod notification;

pub(crate) use failure::storage_failure;

mod foreground_publication;

mod input_command;

pub(crate) use input_command::prepare_provisional_input;

mod input_delivery;

pub(crate) mod input_target;

mod observation_recovery;

pub(crate) mod recovery;

pub(crate) use forge_exchange::MessageAddress;
pub(crate) use forge_exchange::{ExchangeChange, ExchangeEdit, MessageChange, ToolEdit};

pub(crate) mod provider_lifecycle;

#[cfg(test)]
pub(crate) use input_delivery::SteeringOffer;

mod input_receipts;

/// Resources retained by a running session.
mod services;

mod task_command;

mod task_input;

mod transition;

pub(crate) use services::ExecutionServices;

/// Drive the owner inbox and collect asynchronous work across exchanges.
pub(crate) mod runner;

pub(crate) mod journal;

mod live_effect_queue;

mod native_command;

use forge_exchange::node;

mod owner;

mod plan_question;

pub(crate) mod publication;

pub(crate) use publication::SessionPublications;

mod question_input;

#[cfg(test)]
pub(crate) use question_input::{QuestionInputError, QuestionInputProgress};

mod question_event;

mod question_tool;

mod question_wait;

pub(crate) use owner::{QuestionEvents, QuestionUpdatePermit};
#[cfg(test)]
pub(crate) use question_event::QuestionOperationId;
pub(crate) use question_event::{
    QuestionChange, QuestionCreation, QuestionCreationOrigin, QuestionEventError, QuestionToolCall,
};
pub(crate) use question_wait::QuestionWaitRetirement;

mod queue;

mod reconnect;

pub(crate) mod rollback;

mod rollback_run;

pub(crate) use reconnect::{ReconnectConfirmation, ReconnectError, ReconnectSnapshot};

mod settings;

mod shutdown;

pub(crate) use forge_exchange::ConversationSection;
pub(crate) use owner::SessionSender;

mod record;

#[cfg(test)]
pub(crate) use forge_exchange::CompactionPredecessor;
pub(crate) use forge_exchange::RunningTurn;
pub use forge_exchange::change::ProviderChangeIndex;
pub(crate) use forge_exchange::change::ProviderDiffBuilder;
pub(crate) use forge_exchange::lifecycle::{
    ExchangeClock, ExchangePhase, ExchangeQuestion, ToolClock,
};
pub use forge_exchange::metrics::ExchangeMetrics;
pub(crate) use forge_exchange::metrics::{ThreadUsageBaseline, ToolTiming, UsageMutation};
use forge_exchange::source_sequence;
pub use forge_exchange::task::{ExchangeOpening, TaskStart};
pub(crate) use forge_exchange::tool_event;
pub use forge_exchange::turn::ToolCall;
pub(crate) use forge_exchange::{
    AcceptedInputSourceEdit, ApprovalObservationEdit, CommittedInputPlacement, MessageAppend,
    MessageUpdate, NativeInputHistoryEdit, NativeInputSourceEdit, NativeTurnStart, PreparedInput,
    ProjectedInput, TerminalCompactionPolicy, TerminalTurn, ToolLifecycleUpdate,
    ToolMetadataUpdate, ToolOutputAppend, ToolOutputReplacement,
};
pub(crate) use forge_exchange::{CheckpointComparison, ExchangeChangeResult};
pub(crate) use forge_exchange::{CheckpointSettlement, HostFileChangeEdit, StopSettlement};
pub use forge_exchange::{
    Commentary, CommentarySource, CommentaryTools, ExchangeEntry, ToolCounter,
};
pub(crate) use forge_exchange::{
    CommentaryView, EntryPart, ExchangeContentView, ThoughtCall, ThoughtGroup,
};
pub use forge_exchange::{
    Exchange, ExchangeCollection, ExchangeComment, ExchangeOutcome, ExchangeState,
    HistoryDisposition,
};
pub(crate) use forge_exchange::{ExchangeActivity, ExchangeResumePredecessor};
pub(crate) use node::PlanSubmissionNodes;
pub use node::{
    ActiveWait, ArtifactChange, DeclarationRevision, ExchangeInput, ExchangeNode, InputConsumption,
    InputIntent, PlanCommentResolution, QuestionInput, VerificationResult,
};
pub(crate) use record::ExchangeObservation;
pub use source_sequence::SourceSequence;
