//! Validate settings patches before they cross the durable command boundary.

use super::SelectionChange;
use serde::{Deserialize, Serialize};

/// Apply a partial update using the same field types as the durable owner command.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ConfigureSession {
    /// Identify retries without persisting transport metadata in the patch.
    #[serde(
        default,
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub operation_id: Option<String>,
    #[serde(flatten)]
    fields: SettingsFields,
}

impl ConfigureSession {
    /// Select a model by its provider catalog identity.
    pub fn model(mut self, model: &str) -> crate::error::Result<Self> {
        self.fields.model = Some(ModelSelection::try_from(model.to_owned())?);
        Ok(self)
    }

    /// Select a reasoning level by its provider catalog identity.
    pub fn effort(mut self, effort: &str) -> crate::error::Result<Self> {
        self.fields.effort = Some(EffortSelection::try_from(effort.to_owned())?);
        Ok(self)
    }

    /// Apply the update to the active session's policy.
    pub fn session_policy(mut self) -> Self {
        self.fields.session_policy = true;
        self
    }

    /// Replace the requested filesystem access policy.
    pub fn access(mut self, access: crate::session::AccessPolicy) -> Self {
        self.fields.access = Some(access);
        self
    }

    /// Choose how to handle actions that have no matching permission rule.
    pub fn approval_mode(mut self, mode: crate::session::ApprovalMode) -> Self {
        self.fields.approval_mode = Some(mode);
        self
    }

    /// Set deadlines for new tool calls and approval requests.
    pub fn timeouts(
        mut self,
        tool: crate::session::InputTimeout,
        approval: crate::session::InputTimeout,
    ) -> Self {
        self.fields.tool_timeout = Some(tool);
        self.fields.approval_timeout = Some(approval);
        self
    }

    /// Choose when the session should compact its context.
    pub fn auto_compaction(mut self, policy: crate::session::AutoCompaction) -> Self {
        self.fields.auto_compaction = Some(policy);
        self
    }

    /// Control the availability of child delegation tools.
    pub fn subagent_tools(mut self, enabled: bool) -> Self {
        self.fields.subagent_tools = Some(enabled);
        self
    }

    /// Select a positive limit on concurrent managed children.
    pub fn subagent_limit(mut self, limit: usize) -> crate::error::Result<Self> {
        self.fields.subagent_limit = Some(std::num::NonZeroUsize::try_from(limit)?.into());
        Ok(self)
    }

    /// Control the availability of language server tools.
    pub fn lsp_tools(mut self, enabled: bool) -> Self {
        self.fields.lsp_tools = Some(enabled);
        self
    }

    /// Control guide visibility in the transcript.
    pub fn show_transcript_guides(mut self, enabled: bool) -> Self {
        self.fields.show_transcript_guides = Some(enabled);
        self
    }

    /// Control exchange timestamp visibility.
    pub fn show_exchange_timestamps(mut self, enabled: bool) -> Self {
        self.fields.show_exchange_timestamps = Some(enabled);
        self
    }

    /// Control whether the opening prompt stays visible while scrolling.
    pub fn show_sticky_prompt(mut self, enabled: bool) -> Self {
        self.fields.show_sticky_prompt = Some(enabled);
        self
    }

    /// Validate the complete patch before allowing it to enter the owner's queue.
    pub(crate) fn into_patch(
        self,
    ) -> crate::error::Result<(Option<String>, SessionConfigurationPatch)> {
        Ok((self.operation_id, self.fields.try_into()?))
    }
}

impl forge_protocol::RpcRequest for ConfigureSession {
    const METHOD: &'static str = "session.active.configure";
    type Response = crate::protocol::configuration::ConfigurationReceipt;
}

/// Retain an explicit, nonempty settings patch without caller-selected restart authority.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(try_from = "SettingsFields", into = "SettingsFields")]
pub(crate) struct SessionConfigurationPatch(SettingsFields);

impl SessionConfigurationPatch {
    /// A later approval-only command already committed while this selection waited.
    pub(crate) fn preserve_current_approval(&mut self) {
        self.0.approval_mode = None;
    }

    /// Normalize the restricted queued model selection without caller application/restart authority.
    pub(crate) fn queued_model(
        settings: super::QueuedModelSettings,
    ) -> Result<Self, SettingsPatchError> {
        let super::QueuedModelSettings {
            model,
            effort,
            service_tier,
            context_window,
        } = settings;
        SettingsFields {
            model: model.map(ModelSelection::try_from).transpose()?,
            effort: effort.map(EffortSelection::try_from).transpose()?,
            service_tier,
            context_window: match context_window {
                SelectionChange::Keep => SelectionChange::Keep,
                SelectionChange::Clear => SelectionChange::Clear,
                SelectionChange::Set(value) => {
                    SelectionChange::Set(ContextWindowSelection::try_from(value)?)
                }
            },
            ..SettingsFields::default()
        }
        .try_into()
    }
    /// Require native authority only for invocation changes or provider-backed validation.
    pub(crate) fn requires_native_authority(&self) -> bool {
        let SettingsFields {
            model,
            effort,
            context_window,
            service_tier,
            access,
            approval_mode,
            shell,
            auto_compaction: _,
            check_timing: _,
            automatic_checks: _,
            approval_timeout: _,
            tool_timeout: _,
            subagent_tools,
            subagent_limit: _,
            lsp_tools,
            session_tools,
            status_thoughts: _,
            show_token_usage: _,
            show_context_growth: _,
            show_transcript_guides: _,
            show_exchange_timestamps: _,
            show_sticky_prompt: _,
            plan_executor_enabled,
            plan_executor_model,
            plan_executor_effort,
            plan_compact: _,
            settings_revision,
            ask_model,
            setting_fields: _,
            session_policy: _,
        } = &self.0;
        model.is_some()
            || effort.is_some()
            || !matches!(context_window, SelectionChange::Keep)
            || service_tier.is_some()
            || access.is_some()
            || approval_mode.is_some()
            || shell.is_some()
            || subagent_tools.is_some()
            || lsp_tools.is_some()
            || session_tools.is_some()
            || *plan_executor_enabled == Some(true)
            || plan_executor_model.is_some()
            || plan_executor_effort.is_some()
            || settings_revision.is_some()
            || matches!(ask_model, SelectionChange::Set(selection) if selection.model.is_some())
    }

    /// Create the owner's resolved session policy without persisting an admission-time toggle result.
    pub(crate) fn execution_policy(
        access: Option<crate::session::AccessPolicy>,
        approval_mode: crate::session::ApprovalMode,
    ) -> Self {
        Self(SettingsFields {
            access,
            approval_mode: Some(approval_mode),
            session_policy: true,
            ..Default::default()
        })
    }

    /// Get the externally committed settings revision this command must apply exactly.
    pub(crate) fn application_revision(&self) -> Option<u64> {
        self.0.settings_revision
    }

    /// Get an explicit question-model override, including restoration of model inheritance.
    pub(crate) fn question_model(&self) -> Option<crate::settings::AskModel> {
        match &self.0.ask_model {
            SelectionChange::Keep => None,
            SelectionChange::Clear => Some(crate::settings::AskModel::default()),
            SelectionChange::Set(selection) => Some(selection.to_legacy()),
        }
    }

    /// Hand the reducer an independent copy, leaving the recorded request unchanged.
    pub(crate) fn fields(&self) -> SettingsFields {
        self.0.clone()
    }

    /// Retry only the latest authoritative settings revision.
    pub(crate) fn application(revision: u64) -> Self {
        Self(SettingsFields {
            settings_revision: Some(revision),
            ..Default::default()
        })
    }
}

impl TryFrom<SettingsFields> for SessionConfigurationPatch {
    type Error = SettingsPatchError;

    /// Reject invalid values in live requests and recovered command records alike.
    fn try_from(mut fields: SettingsFields) -> Result<Self, Self::Error> {
        let SettingsFields {
            model,
            effort,
            context_window,
            service_tier,
            access,
            approval_mode,
            shell,
            auto_compaction,
            check_timing,
            automatic_checks,
            approval_timeout,
            tool_timeout,
            subagent_tools,
            subagent_limit,
            lsp_tools,
            session_tools,
            status_thoughts,
            show_token_usage,
            show_context_growth,
            show_transcript_guides,
            show_exchange_timestamps,
            show_sticky_prompt,
            plan_executor_enabled,
            plan_executor_model,
            plan_executor_effort,
            plan_compact,
            settings_revision,
            ask_model,
            setting_fields: _,
            session_policy: _,
        } = &fields;
        if model.is_none()
            && effort.is_none()
            && matches!(context_window, SelectionChange::Keep)
            && service_tier.is_none()
            && access.is_none()
            && approval_mode.is_none()
            && shell.is_none()
            && auto_compaction.is_none()
            && check_timing.is_none()
            && automatic_checks.is_none()
            && approval_timeout.is_none()
            && tool_timeout.is_none()
            && subagent_tools.is_none()
            && subagent_limit.is_none()
            && lsp_tools.is_none()
            && session_tools.is_none()
            && status_thoughts.is_none()
            && show_token_usage.is_none()
            && show_context_growth.is_none()
            && show_transcript_guides.is_none()
            && show_exchange_timestamps.is_none()
            && show_sticky_prompt.is_none()
            && plan_executor_enabled.is_none()
            && plan_executor_model.is_none()
            && plan_executor_effort.is_none()
            && plan_compact.is_none()
            && settings_revision.is_none()
            && matches!(ask_model, SelectionChange::Keep)
        {
            return Err(SettingsPatchError::Empty);
        }
        if let Some(timeout) = fields.approval_timeout {
            fields.approval_timeout = Some(
                timeout
                    .validate()
                    .map_err(SettingsPatchError::ApprovalTimeout)?,
            );
        }
        if let Some(timeout) = fields.tool_timeout {
            fields.tool_timeout = Some(
                timeout
                    .require_expiry()
                    .map_err(SettingsPatchError::ToolTimeout)?,
            );
        }
        if fields
            .auto_compaction
            .as_ref()
            .is_some_and(|policy| policy.threshold_tokens == 0)
        {
            return Err(SettingsPatchError::CompactionThreshold);
        }
        Ok(Self(fields))
    }
}

impl From<SessionConfigurationPatch> for SettingsFields {
    /// Encode a validated patch without changing absent-versus-cleared selections.
    fn from(patch: SessionConfigurationPatch) -> Self {
        patch.0
    }
}

/// Distinguish malformed settings before admission or journal recovery.
#[derive(Debug, thiserror::Error)]
pub(crate) enum SettingsPatchError {
    /// Tuning an inherited question model requires an explicit model selection.
    #[error("question-model effort or service tier requires an explicit model")]
    QuestionModelRequired,
    /// Metadata alone does not request a configuration change.
    #[error("session configuration requires at least one setting")]
    Empty,
    /// Catalog identities have an open vocabulary, but cannot be empty.
    #[error("a model, effort, or context-window selection cannot be empty")]
    EmptySelection,
    /// Compaction must use a positive retained-token threshold.
    #[error("compaction threshold must be greater than zero")]
    CompactionThreshold,
    /// Approval timers must fit the platform timer range.
    #[error("invalid approval timeout: {0}")]
    ApprovalTimeout(#[source] crate::session::InputTimeoutError),
    /// Tool execution must have a nonzero deadline.
    #[error("invalid tool timeout: {0}")]
    ToolTimeout(#[source] crate::session::InputTimeoutError),
}

macro_rules! catalog_selection {
    ($name:ident, $description:literal) => {
        #[doc = $description]
        #[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
        #[serde(try_from = "String", into = "String")]
        pub(crate) struct $name(pub(crate) String);

        impl TryFrom<String> for $name {
            type Error = SettingsPatchError;

            /// Validate an open catalog identity without inventing provider vocabulary.
            fn try_from(value: String) -> Result<Self, Self::Error> {
                if value.trim().is_empty() {
                    return Err(SettingsPatchError::EmptySelection);
                }
                Ok(Self(value))
            }
        }

        impl From<$name> for String {
            /// Encode the selected identity at the persistence/reducer boundary.
            fn from(value: $name) -> Self {
                value.0
            }
        }
    };
}

catalog_selection!(
    ModelSelection,
    "Identify a model from the normalized provider catalog."
);
catalog_selection!(
    EffortSelection,
    "Identify a reasoning choice from the normalized model catalog."
);
catalog_selection!(
    ContextWindowSelection,
    "Identify a context-window choice from the normalized model catalog."
);

/// Retain a validated override for future review-question interactions, independent of root execution.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(try_from = "QuestionModelFields")]
pub(crate) struct QuestionModelSelection {
    #[serde(skip_serializing_if = "Option::is_none")]
    model: Option<ModelSelection>,
    #[serde(skip_serializing_if = "Option::is_none")]
    effort: Option<EffortSelection>,
    #[serde(skip_serializing_if = "Option::is_none")]
    service_tier: Option<crate::provider::ServiceTier>,
}

impl QuestionModelSelection {
    /// Encode already-validated open catalog identities for the existing question-model store.
    pub(crate) fn to_legacy(&self) -> crate::settings::AskModel {
        crate::settings::AskModel {
            model: self.model.clone().map(String::from),
            effort: self.effort.clone().map(String::from),
            service_tier: self.service_tier,
        }
    }
}

impl TryFrom<QuestionModelFields> for QuestionModelSelection {
    type Error = SettingsPatchError;

    /// Reject incomplete overrides when admitting or recovering an owner command.
    fn try_from(fields: QuestionModelFields) -> Result<Self, Self::Error> {
        let QuestionModelFields {
            model,
            effort,
            service_tier,
        } = fields;
        if model.is_none() && (effort.is_some() || service_tier.is_some()) {
            return Err(SettingsPatchError::QuestionModelRequired);
        }
        Ok(Self {
            model,
            effort,
            service_tier,
        })
    }
}

/// Decode omitted question-model fields as inherited policy, while rejecting explicit null tuning.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct QuestionModelFields {
    #[serde(default, deserialize_with = "present_value")]
    model: Option<ModelSelection>,
    #[serde(default, deserialize_with = "present_value")]
    effort: Option<EffortSelection>,
    #[serde(default, deserialize_with = "present_value")]
    service_tier: Option<crate::provider::ServiceTier>,
}

/// Decode only supported settings; restart/resume and native payloads are never accepted.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub(crate) struct SettingsFields {
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) model: Option<ModelSelection>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) effort: Option<EffortSelection>,
    #[serde(
        deserialize_with = "decode_selection",
        serialize_with = "encode_selection",
        skip_serializing_if = "keep_selection"
    )]
    pub(crate) context_window: SelectionChange<ContextWindowSelection>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) service_tier: Option<crate::provider::ServiceTier>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) access: Option<crate::session::AccessPolicy>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) approval_mode: Option<crate::session::ApprovalMode>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) shell: Option<crate::session::CheckShell>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) auto_compaction: Option<crate::session::AutoCompaction>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) check_timing: Option<crate::checks::CheckTiming>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) automatic_checks: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) approval_timeout: Option<crate::session::InputTimeout>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) tool_timeout: Option<crate::session::InputTimeout>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) subagent_tools: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) subagent_limit: Option<crate::agent::SubagentLimit>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) lsp_tools: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) session_tools: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) status_thoughts: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) show_token_usage: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) show_context_growth: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) show_transcript_guides: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) show_exchange_timestamps: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) show_sticky_prompt: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) plan_executor_enabled: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) plan_executor_model: Option<ModelSelection>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) plan_executor_effort: Option<EffortSelection>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) plan_compact: Option<bool>,
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) settings_revision: Option<u64>,
    #[serde(
        deserialize_with = "decode_selection",
        serialize_with = "encode_selection",
        skip_serializing_if = "keep_selection"
    )]
    pub(crate) ask_model: SelectionChange<QuestionModelSelection>,
    /// Audit labels are presentation metadata, never authority for replacement decisions.
    #[serde(
        deserialize_with = "present_value",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) setting_fields: Option<Vec<String>>,
    pub(crate) session_policy: bool,
}

impl SettingsFields {
    /// Overlay a saved workspace configuration on an explicit update, preserving unselected fields.
    pub(crate) fn apply_defaults(
        &mut self,
        desired: &crate::settings::PortableSettings,
        native_compact: bool,
    ) {
        self.shell = Some(desired.shell.unwrap_or_default());
        self.plan_compact = Some(desired.plan_compact.unwrap_or(false) && native_compact);
        self.approval_timeout = Some(desired.approval_timeout.unwrap_or_default());
        self.tool_timeout = Some(desired.tool_timeout.unwrap_or_default());
        self.subagent_limit = Some(desired.subagent_limit.unwrap_or_default());
        self.approval_mode = desired.approval_mode.or(self.approval_mode);
        if let Some(policy) = &desired.auto_compaction {
            self.auto_compaction = Some(policy.clone());
        }
        self.check_timing = desired.check_timing.or(self.check_timing);
        self.automatic_checks = desired.automatic_checks.or(self.automatic_checks);
        self.subagent_tools = desired.subagent_tools.or(self.subagent_tools);
        self.lsp_tools = desired.lsp_tools.or(self.lsp_tools);
        self.session_tools = desired.session_tools.or(self.session_tools);
        self.status_thoughts = desired.status_thoughts.or(self.status_thoughts);
        self.show_token_usage = desired.show_token_usage.or(self.show_token_usage);
        self.show_context_growth = desired.show_context_growth.or(self.show_context_growth);
        self.show_transcript_guides = desired
            .show_transcript_guides
            .or(self.show_transcript_guides);
        self.show_exchange_timestamps = desired
            .show_exchange_timestamps
            .or(self.show_exchange_timestamps);
        self.show_sticky_prompt = desired.show_sticky_prompt.or(self.show_sticky_prompt);
    }
}

/// Reject explicit null for settings that have no clear/inherit operation.
fn present_value<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de>,
{
    T::deserialize(deserializer).map(Some)
}

/// Decode explicit null as clearing, preserving omission as the default Keep selection.
fn decode_selection<'de, D, T>(deserializer: D) -> Result<SelectionChange<T>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de>,
{
    Ok(match Option::<T>::deserialize(deserializer)? {
        Some(value) => SelectionChange::Set(value),
        None => SelectionChange::Clear,
    })
}

/// Encode nullable settings without inventing sentinel catalog identities.
fn encode_selection<S, T>(selection: &SelectionChange<T>, serializer: S) -> Result<S::Ok, S::Error>
where
    S: serde::Serializer,
    T: Serialize,
{
    match selection {
        SelectionChange::Set(value) => value.serialize(serializer),
        SelectionChange::Clear | SelectionChange::Keep => serializer.serialize_none(),
    }
}

/// Omit Keep so decoding it cannot accidentally become Clear.
fn keep_selection<T>(selection: &SelectionChange<T>) -> bool {
    matches!(selection, SelectionChange::Keep)
}
