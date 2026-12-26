//! Provider-neutral requests and identities for retained threads.

use serde::{Deserialize, Serialize};
use std::sync::Arc;

use crate::{InvocationScope, ProviderSessionId, SubmissionId};

/// Identify one adapter-issued live binding generation independently of durable history.
/// Each open, including resume, allocates a fresh ID. Retired IDs never authorize work on
/// replacements and cannot be used as a durable session ID or a resume credential.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq)]
#[serde(try_from = "String")]
pub struct BindingId(String);

impl Serialize for BindingId {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.0)
    }
}

impl BindingId {
    /// Create a validated nonempty opaque token without granting authority to any binding.
    pub fn new(value: impl Into<String>) -> Result<Self, BindingIdError> {
        let value = value.into();
        if value.trim().is_empty() {
            return Err(BindingIdError);
        }
        Ok(Self(value))
    }

    /// Get the opaque token for exact routing and diagnostics, never for durable resume.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for BindingId {
    type Error = BindingIdError;

    /// Validate deserialized binding identities using the constructor invariant.
    fn try_from(value: String) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl From<BindingId> for String {
    /// Encode the opaque token without assigning it provider-specific meaning.
    fn from(value: BindingId) -> Self {
        value.0
    }
}

/// Report an invalid empty binding identity.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct BindingIdError;

impl std::fmt::Display for BindingIdError {
    /// Describe the validation failure at a diagnostic boundary.
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("provider binding identity is empty")
    }
}

impl std::error::Error for BindingIdError {}

/// Identify a provider-issued immutable history position within its owning durable session.
/// The issuing adapter resolves the token; hosts must not interpret it or substitute the latest
/// history item. It remains usable only while the adapter can prove that position's identity.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub struct CheckpointId(String);

impl CheckpointId {
    /// Create a checkpoint identity after rejecting an empty token.
    pub fn new(value: impl Into<String>) -> Result<Self, CheckpointIdError> {
        let value = value.into();
        if value.trim().is_empty() {
            return Err(CheckpointIdError);
        }
        Ok(Self(value))
    }

    /// Borrow the opaque token when returning it to the issuing provider.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for CheckpointId {
    type Error = CheckpointIdError;
    /// Validate deserialized history positions through the nonempty-token constructor.
    fn try_from(value: String) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl From<CheckpointId> for String {
    /// Encode the opaque position for persistence or its issuing adapter.
    fn from(value: CheckpointId) -> Self {
        value.0
    }
}

/// Reject an empty history position before native dispatch.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct CheckpointIdError;

impl std::fmt::Display for CheckpointIdError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("provider checkpoint identity is empty")
    }
}

impl std::error::Error for CheckpointIdError {}

/// Fork stable provider history with a host-issued retry identity.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SessionForkRequest {
    /// Select a settled binding or immutable provider checkpoint.
    pub source: ForkSource,
    /// Configure the separately retained target history.
    pub target: ForkTarget,
}

/// Select the latest native history or a verified historical boundary.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ForkSource {
    /// Copy the latest native history of this binding, including available in-progress history.
    Binding(BindingId),
    /// Read an immutable history position independently of a live binding.
    Checkpoint {
        /// Durable provider-issued history which owns the immutable position.
        provider_session_id: ProviderSessionId,
        /// Provider-issued position whose contents must remain stable during fork.
        checkpoint: CheckpointId,
    },
}

/// Prepare durable target history without creating a live host callback binding.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ForkTarget {
    /// Independent host thread reserved for the staged target history.
    pub thread_id: crate::ThreadId,
    /// Workspace resolving the target's admitted resources.
    pub workspace: String,
    /// Complete resolved defaults for the target; never a patch to the source.
    pub configuration: SessionConfiguration,
    /// Explicit host-prepared base instructions for the target history.
    pub system_instructions: String,
}

/// Own complete open inputs and binding-lifetime host resource authority.
/// The open operation owns this request, so its records never prolong live leases.
/// Temporary history excludes resume by construction and keeps generated work separate.
#[derive(Clone)]
pub struct SessionRequest {
    /// Identify the host thread before any native history is opened.
    pub thread_id: crate::ThreadId,
    /// Distinguish persistent interactive, Background, and delegated threads.
    pub mode: SessionMode,
    /// Select the workspace used to resolve admitted resources.
    pub workspace: String,
    /// Choose durable history or a fresh temporary thread.
    pub history: SessionHistory,
    /// Apply one complete initial configuration.
    pub configuration: SessionConfiguration,
    /// Keep ephemeral host-owned resources alive for the binding lifetime.
    pub resource_lease: Option<std::sync::Arc<dyn ResourceLease>>,
    /// Advertise host-owned tools using normalized definitions.
    pub tools: Vec<crate::host_tools::ToolDefinition>,
    /// Connect to the host's retained canonical tool service when the transport requires MCP.
    pub tool_endpoint: Option<HostToolEndpoint>,
    /// Supply host-prepared base instructions for this session.
    pub system_instructions: String,
}

impl SessionRequest {
    /// Reject a thread identity the host could not have issued.
    pub fn validate_thread_owner(&self) -> Result<(), crate::ProviderError> {
        if self.thread_id.host_parts().is_err() {
            return Err(crate::ProviderOperationError::new(
                crate::ProviderOperation::ThreadOpen,
                crate::ProviderErrorKind::WrongInvocation,
            )
            .into());
        }
        Ok(())
    }
}

impl PartialEq for SessionRequest {
    /// Compare the complete open request including immutable resource and diagnostic authority identities.
    fn eq(&self, other: &Self) -> bool {
        self.thread_id == other.thread_id
            && self.mode == other.mode
            && self.workspace == other.workspace
            && self.history == other.history
            && self.configuration == other.configuration
            && same_lease(&self.resource_lease, &other.resource_lease)
            && self.tools == other.tools
            && self.tool_endpoint == other.tool_endpoint
            && self.system_instructions == other.system_instructions
    }
}
impl Eq for SessionRequest {}

/// Describe the normalized endpoint of a retained host-owned tool service.
#[derive(Clone, Eq, PartialEq)]
pub struct HostToolEndpoint {
    /// Address of the host service; native server names remain provider-owned.
    pub url: String,
    /// Ephemeral transport headers required to authenticate to the host service.
    pub headers: std::collections::BTreeMap<String, String>,
}

impl std::fmt::Debug for HostToolEndpoint {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("HostToolEndpoint")
            .field("url", &"[redacted]")
            .field("header_names", &self.headers.keys().collect::<Vec<_>>())
            .finish()
    }
}

/// Identify the persistent thread role independently of provider naming.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SessionMode {
    /// The user's retained chat thread.
    Interactive,
    /// A retained background thread with its own host owner; not temporary text work.
    Background,
}

/// Select model behavior using normalized catalog identifiers and typed service policy.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ModelSelection {
    /// None explicitly selects the provider's default model.
    pub model: Option<String>,
    /// Explicit provider-default or selected normalized reasoning policy.
    pub reasoning: crate::ReasoningSelection,
    /// None explicitly selects the model's default context-window tier.
    pub context_window: Option<String>,
    /// Explicit normalized service policy, including standard service.
    pub service_tier: crate::ServiceTier,
}

/// Snapshot the model and permission configuration for one admitted invocation.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct InvocationConfiguration {
    /// Explicit choices sampled at admission. Adapters that configure roles at
    /// startup continue using the binding's resource selection instead.
    pub agent_overrides: std::collections::BTreeMap<String, AgentOverride>,
    /// Complete effective model controls for this invocation only.
    pub model: ModelSelection,
    /// Filesystem and sandbox authority captured for this invocation.
    pub access: crate::access::AccessPolicy,
    /// Approval policy captured for this invocation's callbacks.
    pub approval: crate::approval::ApprovalMode,
}

/// Retain one definitely-undelivered input without flattening its selected skill or question action.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RecoveredInput {
    /// Earlier prepared input carried ahead of the current instruction.
    pub input: crate::forge::TurnInput,
    /// Files admitted with that exact earlier input.
    pub attachments: Arc<[crate::input::FileAttachment]>,
}

impl RecoveredInput {
    /// Render the block that precedes this input, numbered from 1 in delivery order.
    pub fn block(&self, index: usize) -> String {
        crate::forge::earlier_input_block(index, &self.input)
    }
}

/// Own complete resolved session defaults independently of per-invocation overrides.
/// Resolve persisted preferences in Harness before calling configure. Every field replaces
/// its previous value; provider defaults are explicit typed choices rather than missing patches.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SessionConfiguration {
    /// Resolve model selection, including provider-default choices.
    pub model: ModelSelection,
    /// Enforce normalized filesystem and sandbox authority.
    pub access: crate::access::AccessPolicy,
    /// Enforce normalized permission approval policy.
    pub approval: crate::approval::ApprovalMode,
    /// Apply explicit preferences over the provider's native resources.
    pub resources: ResourceOverrides,
}

/// Select history lifetime independently of interactive, child, or background role.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SessionHistory {
    /// Retain durable history; resuming always allocates a fresh binding generation.
    Durable {
        /// Durable provider-issued history to resume, or None for new retained history.
        resume: Option<ProviderSessionId>,
    },
    /// Create a fresh thread separate from durable history.
    /// Adapters use native ephemeral history when supported. Native instructions and
    /// tools may remain available; access and approval policies still apply.
    Temporary,
}

impl SessionHistory {
    /// Get the durable resume identity without confusing temporary history with a saved session.
    pub fn resume_id(&self) -> Option<&ProviderSessionId> {
        match self {
            Self::Durable { resume } => resume.as_ref(),
            Self::Temporary => None,
        }
    }
}

/// Native resources inherit provider defaults until the user overrides a specific entry.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ResourceOverrides {
    /// Request native delegation only on an eligible interactive binding.
    /// Unsupported modes keep delegation disabled.
    pub native_agents: bool,
    /// Explicit per-definition preferences keyed by native agent name.
    pub agent_overrides: std::collections::BTreeMap<String, AgentOverride>,
    /// Explicit choices keyed by native skill name.
    pub skill_overrides: std::collections::BTreeMap<String, bool>,
    /// Explicit choices keyed by native MCP server name.
    pub mcp_overrides: std::collections::BTreeMap<String, bool>,
    /// Canonical source paths excluded by the user's Copilot workspace preferences.
    pub copilot_instruction_exclusions: std::collections::BTreeSet<String>,
}

/// Values supplied by the user for an unambiguous provider definition.
#[derive(Clone, Debug, Default, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct AgentOverride {
    pub source: Option<std::path::PathBuf>,
    pub enabled: Option<bool>,
    pub model: Option<String>,
    pub effort: Option<String>,
}

/// Keep host-owned temporary resources alive for the binding or invocation which received the lease.
/// Native owners release strong lease copies after that scope is collected. Replay keys retain
/// weak identity only; cached operation metadata must not keep temporary resources alive.
pub trait ResourceLease: Send + Sync {
    /// Get the host's launch authority, retained through native process collection.
    fn process_owner(&self) -> Option<std::sync::Arc<dyn forge_process::process::ProcessOwner>> {
        None
    }
}

/// Own one tracked delivery attempt and its immutable invocation authority.
/// The host issues scope, submission, and attempt IDs. The adapter validates them together
/// with the dispatch reporter and receipt before sending. Each callback uses the authority of
/// the invocation that admits it. Release strong
/// callback/resource copies when their native scope is collected.
#[derive(Clone)]
pub struct PromptRequest {
    /// Address the registered host thread before native dispatch.
    pub thread_id: crate::ThreadId,
    /// Address this host response cycle before a native turn exists.
    pub turn_id: crate::TurnId,
    /// Identify the admitted execution scope.
    pub scope: InvocationScope,
    /// Select the provider-neutral execution posture for this invocation.
    pub execution: crate::input::ExecutionMode,
    /// Apply the current choices even when a live native binding is reused.
    pub configuration: InvocationConfiguration,
    /// Authorize exactly these tools for this invocation, independently of cached native schemas.
    /// Providers with mutable catalogs advertise this subset; immutable catalogs may retain the
    /// session's registration superset but must reject every call absent from this list.
    pub tools: Vec<crate::host_tools::ToolDefinition>,
    /// Optional host endpoint for invocation-specific transport. Adapters with a binding-owned
    /// endpoint receive it in `SessionRequest` and route calls through the active authority.
    pub tool_endpoint: Option<HostToolEndpoint>,
    /// Keep invocation-specific transport resources alive until callbacks are collected.
    pub resource_lease: Option<std::sync::Arc<dyn ResourceLease>>,
    /// Identify the logical input for native correlation.
    pub submission_id: SubmissionId,
    /// Identify this immutable delivery attempt independently of logical input.
    pub attempt_id: crate::SendAttemptId,
    /// Carry this input's typed Harness content and the user's own words.
    pub input: crate::forge::TurnInput,
    /// Confirm tracked transport handoff independently of eventual native acceptance.
    /// Validate binding, scope, submission, and attempt before admission; confirm only after
    /// immutable configuration and cancellation/collection ownership are installed.
    pub send: crate::submission::SendReporter,
    /// Carry previously saved input proven not to have reached the provider.
    pub recovered_inputs: Vec<RecoveredInput>,
    /// Carry the standing sections that changed since this thread last received them.
    /// [`Self::blocks`] renders them with the input's elements for the provider's channel.
    pub context: crate::forge::PromptSections,
    /// Carry files admitted and resolved by the host input owner.
    pub attachments: Arc<[crate::input::FileAttachment]>,
    /// Report native delivery transitions to the live input owner.
    pub receipt: std::sync::Arc<dyn crate::submission::InputReceipt>,
    /// Authorize callbacks against this invocation's immutable scope.
    pub permissions: std::sync::Arc<dyn crate::permissions::ProviderPermissions>,
    /// Execute host-owned tools against this invocation's immutable scope.
    pub provider_tools: std::sync::Arc<dyn crate::host_tools::ProviderTools>,
    /// Coordinate turn guards for this invocation only.
    pub turn_guard: std::sync::Arc<dyn crate::turn_guard::TurnGuard>,
}

impl PromptRequest {
    /// Get the original attempt covered by the native prompt.
    pub fn input_coverage(&self) -> Vec<crate::CoveredInput> {
        vec![crate::CoveredInput::new(
            self.submission_id.clone(),
            self.attempt_id.clone(),
        )]
    }

    /// Reject normalized turn identities that do not belong to the admitted host scope.
    pub fn validate_turn_identity(&self) -> Result<(), crate::ProviderError> {
        if !self.scope.matches_turn(&self.thread_id, &self.turn_id) {
            return Err(crate::ProviderOperationError::new(
                crate::ProviderOperation::TurnStart,
                crate::ProviderErrorKind::WrongInvocation,
            )
            .into());
        }
        Ok(())
    }

    /// Render this turn's standing sections and input elements for `channel`.
    pub fn blocks(&self, channel: crate::forge::ContextChannel) -> crate::forge::Blocks {
        crate::forge::render(&self.context, &self.input, channel)
    }

    /// Render everything for a provider that places all Harness content in the user message.
    pub fn user_message_block(&self) -> String {
        self.blocks(crate::forge::ContextChannel::UserMessage).lead
    }
}

impl PartialEq for PromptRequest {
    /// Compare every immutable input value, attempt, dispatch channel, and callback authority.
    fn eq(&self, other: &Self) -> bool {
        self.thread_id == other.thread_id
            && self.turn_id == other.turn_id
            && self.scope == other.scope
            && self.execution == other.execution
            && self.configuration == other.configuration
            && self.tools == other.tools
            && self.tool_endpoint == other.tool_endpoint
            && same_lease(&self.resource_lease, &other.resource_lease)
            && self.submission_id == other.submission_id
            && self.attempt_id == other.attempt_id
            && self.input == other.input
            && self.send == other.send
            && self.recovered_inputs == other.recovered_inputs
            && self.context == other.context
            && self.attachments == other.attachments
            && std::sync::Arc::ptr_eq(&self.receipt, &other.receipt)
            && std::sync::Arc::ptr_eq(&self.permissions, &other.permissions)
            && std::sync::Arc::ptr_eq(&self.provider_tools, &other.provider_tools)
            && std::sync::Arc::ptr_eq(&self.turn_guard, &other.turn_guard)
    }
}
impl Eq for PromptRequest {}

/// Own the adapter-issued live generation and its separately provider-issued durable history ID.
/// A resumed history receives a new live ID. If durable identity resolves later, publish a
/// binding-scoped SessionIdentity observation before host persistence relies on that identity.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SessionBinding {
    /// Retain the host thread identity independently of native history resolution.
    pub thread_id: crate::ThreadId,
    /// Identify this exact live reader and callback generation.
    pub id: BindingId,
    /// Identify persisted thread history, when available.
    pub provider_session_id: Option<ProviderSessionId>,
}

/// Own steering input targeted at one exact active host invocation.
/// The receipt binds one send attempt to the target invocation. The host decides whether to admit a new prompt after a rejected steer.
#[derive(Clone)]
pub struct SteeringRequest {
    /// Identify the original execution owner and invocation.
    pub scope: InvocationScope,
    /// Host callback bound to one immutable submission and send attempt.
    pub receipt: Arc<dyn crate::submission::InputReceipt>,
    /// Report local transport handoff.
    pub send: Option<crate::submission::SendReporter>,
    /// Carry the steered input: the user's words, or a typed Harness input such as a question
    /// response, rendered with [`crate::forge::input_block`] and no standing context.
    pub input: crate::forge::TurnInput,
    /// Preserve files admitted with this input.
    pub attachments: Arc<[crate::input::FileAttachment]>,
}

impl SteeringRequest {
    /// Get the input attempt this steer covers after checking its send reporter names that attempt.
    pub fn covered_input(
        &self,
        binding: &BindingId,
    ) -> Result<crate::CoveredInput, crate::ProviderError> {
        let covered =
            crate::CoveredInput::new(self.receipt.id().clone(), self.receipt.attempt_id()?);
        let matches = self.send.as_ref().is_none_or(|send| {
            send.matches(
                binding,
                &self.scope,
                covered.submission_id(),
                covered.attempt_id(),
            )
        });
        if !matches {
            return Err(crate::ProviderError::failure(
                crate::ProviderOperation::TurnSteer,
                crate::ProviderErrorKind::WrongInvocation,
            ));
        }
        Ok(covered)
    }
}

impl PartialEq for SteeringRequest {
    /// Compare the exact invocation, attempt authority, and independently delivered input.
    fn eq(&self, other: &Self) -> bool {
        self.scope == other.scope
            && Arc::ptr_eq(&self.receipt, &other.receipt)
            && self.send == other.send
            && self.input == other.input
            && self.attachments == other.attachments
    }
}
impl Eq for SteeringRequest {}

/// Describe a failure while publishing required host effects.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CallbackError {
    /// The host could not establish whether the effect was applied.
    Uncertain,
    /// The callback owner was already closed or retired.
    Retired,
}

impl std::fmt::Display for CallbackError {
    /// Describe the host publication failure without exposing host internals.
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            Self::Uncertain => "host effect publication is uncertain",
            Self::Retired => "host effect owner has been retired",
        })
    }
}

impl std::error::Error for CallbackError {}

/// Compare optional immutable resource ownership without interpreting an external lease.
fn same_lease(
    left: &Option<std::sync::Arc<dyn ResourceLease>>,
    right: &Option<std::sync::Arc<dyn ResourceLease>>,
) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => std::sync::Arc::ptr_eq(left, right),
        (None, None) => true,
        (Some(_), None) | (None, Some(_)) => false,
    }
}
