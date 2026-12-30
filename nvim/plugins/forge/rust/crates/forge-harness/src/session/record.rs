//! Session records read from history or sent to the editor.
pub(crate) use crate::error::SessionLeaseConflictError;
use {
  crate::error::Result,
  forge_checks::CheckShell,
  forge_protocol::timeout::InputTimeout,
  forge_provider_api::{ProviderModel, ServiceTier, access::AccessPolicy, approval::ApprovalMode},
  serde::{Deserialize, Serialize},
  std::collections::BTreeMap,
};

/// Distinguish resumable user sessions from internal answer forks.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SessionPurpose {
  #[default]
  #[serde(rename = "conversation")]
  Chat,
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
  /// Fork at the source's last completed turn. `stops_at_compaction` refuses a
  /// turn the provider's later compaction made unreachable.
  Fork { stops_at_compaction: bool },
  /// An aside forks at the same boundary as `Fork`.
  Aside { stops_at_compaction: bool },
  /// Reserve the source link and opening input on the same transaction as the
  /// fork.
  InlineDiscussion {
    reservation: crate::history::thread::Reservation,
    native_fork: bool,
    stops_at_compaction: bool,
  },
  /// Fork an idle root chat to another provider. The child gets a fresh native
  /// conversation, records the source as its fork parent with no selected turn,
  /// and receives the source's conversation as a one-time `<handoff>`.
  CrossProvider,
}

/// Names the session an aside was forked from.
///
/// An aside is a full session the user opens with `/btw` to ask about a session
/// that keeps running. The marker selects its standing instructions, keeps the
/// session-history tools on, and addresses the messages it sends back.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AsideOrigin {
  pub session_id: String,
  /// The origin's current display name.
  #[serde(default)]
  pub session_name: String,
}

/// Saved session settings, task, and provider identity.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct SessionRecord {
  #[serde(flatten)]
  pub details: SessionDetails,
  #[serde(default)]
  pub active_task: Option<crate::task::Task>,
}

/// Session identity, effective settings, and latest observed state.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct SessionDetails {
  /// Marks an aside and names its origin. A fork of an aside stays an aside of
  /// that origin.
  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub aside: Option<AsideOrigin>,
  /// Controls automatic resumption while retaining explicit access to every
  /// session.
  #[serde(default)]
  pub purpose: SessionPurpose,
  pub id: String,
  /// Stable owner of the session's primary timeline and exchanges.
  pub primary_agent_id: String,
  pub name: String,
  pub workspace: String,
  pub provider: String,
  pub provider_session_id: Option<String>,
  pub provider_checkpoint_id: Option<String>,
  #[serde(flatten)]
  pub settings: EffectiveSettings,
  pub created_at_ms: i64,
  pub updated_at_ms: i64,
  pub lease_owner: Option<String>,
  #[serde(default)]
  pub context_usage: Option<ContextUsage>,
}

/// Resolved model and policy shared by live execution and saved session rows.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct EffectiveSettings {
  /// Skip future Git workspace checkpoint captures for this conversation.
  #[serde(default, skip_serializing_if = "std::ops::Not::not")]
  pub git_checkpoints_disabled: bool,
  pub model: String,
  /// Names `model` by the provider catalog's display label known when it was
  /// selected, so the editor can show it before the catalog loads. Only `model`
  /// selects what the provider runs.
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
  /// Limits each pending approval independently.
  pub approval_timeout: InputTimeout,
  /// Limits each tool invocation and shell command independently.
  #[serde(default)]
  pub tool_timeout: InputTimeout,
  #[serde(default)]
  pub context_window: Option<String>,
  #[serde(default)]
  pub service_tier: ServiceTier,
  #[serde(default)]
  pub access: AccessPolicy,
  #[serde(default)]
  pub shell: CheckShell,
  pub approval_mode: ApprovalMode,
  #[serde(default)]
  pub native_fork: bool,
  #[serde(default)]
  pub native_compact: bool,
}

/// Stores the last model controls selected for one provider and workspace.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct HarnessPreference {
  #[serde(default)]
  pub access: AccessPolicy,
  #[serde(default)]
  pub shell: CheckShell,
  pub model: String,
  pub effort: String,
  #[serde(default)]
  pub model_setting: BTreeMap<String, ModelSetting>,
  #[serde(default)]
  pub service_tier: ServiceTier,
  #[serde(default)]
  pub plan_executor: PlanExecutor,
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
  pub(crate) enabled: bool,
  pub(crate) model: Option<String>,
  pub(crate) effort: Option<String>,
}

/// Stores durable controls selected for one provider model.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub struct ModelSetting {
  pub(crate) reasoning: Option<String>,
  pub(crate) context_window: Option<String>,
  /// Retains the catalog display label last seen for this model identifier.
  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub(crate) label: Option<String>,
}

/// Find the catalog display label for an exact model identifier.
///
/// `default` matches only a catalog entry whose identifier is `default`, never
/// the entry the provider marks as its default, because that alias can select a
/// different model later.
pub(crate) fn catalog_model_label(catalog: &[ProviderModel], model: &str) -> Option<String> {
  catalog
    .iter()
    .find(|candidate| candidate.id == model)
    .and_then(|candidate| candidate.label.clone())
}

impl SessionDetails {
  /// Combine the session metadata with the task selected for this snapshot.
  pub(crate) fn with_task(self, active_task: Option<crate::task::Task>) -> SessionRecord {
    SessionRecord { details: self, active_task }
  }

  /// Keep origin inspection available in an aside.
  pub(crate) fn session_tools_enabled(&self, selection: Option<bool>) -> bool {
    self.aside.is_some() || selection.unwrap_or(true)
  }

  /// Check whether this session can capture Git workspace checkpoints.
  pub(crate) fn git_checkpoints_enabled(&self) -> bool {
    self.purpose == SessionPurpose::Chat && !self.settings.git_checkpoints_disabled
  }

  /// Grant a lease to the client or confirm that it already holds the lease.
  pub(crate) fn acquire_lease(&mut self, client_id: &str) -> Result<()> {
    let leased_to_another_client = self
      .lease_owner
      .as_deref()
      .is_some_and(|lease_client| lease_client != client_id);
    if leased_to_another_client {
      return Err(
        SessionLeaseConflictError {
          session_id: self.id.clone(),
        }
        .into(),
      );
    }
    self.lease_owner = Some(client_id.into());
    Ok(())
  }
}

impl EffectiveSettings {
  /// Select a model with its display label and discard evidence about the
  /// previous model.
  pub(crate) fn select_model(&mut self, model: String, model_label: Option<String>) {
    self.model = model;
    self.model_label = model_label;
    self.resolved_model = None;
  }

  /// Adopt a newer catalog label for the selected model without changing the
  /// selection.
  pub(crate) fn refresh_model_label(&mut self, catalog: &[ProviderModel]) {
    if let Some(label) = catalog_model_label(catalog, &self.model) {
      self.model_label = Some(label);
    }
  }
}

/// Retain the session's latest context window with Harness's derived remaining
/// capacity.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ContextUsage {
  pub used: u64,
  pub size: u64,
  /// Percent of the window beyond the provider's reserved overhead that remains
  /// unused.
  pub(crate) remaining_percent: u8,
}

impl ContextUsage {
  /// Derive the remaining capacity from one provider context report.
  pub(crate) fn from_report(report: &forge_provider_api::context::ContextUsage) -> Option<Self> {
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
  pub(crate) fn reported(used: u64, size: u64) -> Option<Self> {
    Self::from_report(&forge_provider_api::context::ContextUsage::reported(used, size)?)
  }
}
