//! Host policy notifications kept outside native provider observations.
pub use forge_exchange::approval::{
    ApprovalCancellationReason, ApprovalChoiceError, ApprovalChoiceId, ApprovalDecisionSource,
    ApprovalExecutionKind, ApprovalRequestId, ApprovalRuleCategory, ApprovalRulePattern,
    ApprovalScope, ApprovalTargetId, DirectoryAccessGrant, PermissionApprovalCancellation,
    PermissionApprovalChoice, PermissionApprovalEvent, PermissionApprovalRequest,
    PermissionApprovalResolution, PermissionApprovalTarget, PermissionDecision,
    PermissionRuleScope, ResolvedPermissionTarget,
};
use forge_provider_api::{ItemId, ProviderFailure, SanitizedMessage, ThreadId, TurnId};
use serde::{Deserialize, Serialize};

/// Publish committed host state under the transport's original invocation scope.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub enum HostEvent {
    /// Present a host-owned permission lifecycle transition.
    PermissionApproval {
        execution_kind: ApprovalExecutionKind,
        event: PermissionApprovalEvent,
    },
    /// Announce a persisted directory grant and its origin.
    DirectoryAccessGranted(DirectoryAccessGrant),
    /// Change retry presentation for the originally failed turn.
    RetryUpdated {
        thread_id: ThreadId,
        turn_id: TurnId,
        event: RetryEvent,
    },
    /// Change a parent turn's wait for independent children.
    ChildWait {
        thread_id: ThreadId,
        turn_id: TurnId,
        event: ChildWaitEvent,
    },
    /// Attribute verified skill reads to their original item.
    SkillRead {
        thread_id: ThreadId,
        turn_id: TurnId,
        item_id: ItemId,
        read: Vec<crate::skill::SkillRead>,
    },
    /// Publish the manifest negotiated by a successful binding open or configuration.
    ///
    /// Adapters report these manifests in operation results rather than as native stream
    /// events, so the bridge republishes each accepted result in binding order for the
    /// broker's monotonic capability adoption. The binding identity lets the broker refuse a
    /// queued manifest from a generation that retired before the broker observed it.
    ///
    /// `history` carries the native history identity that a binding open reported in its
    /// result. Adapters do not restate that identity as `Thread.IdentityResolved`, so this
    /// publication is the only ordered point at which the broker can retain it. Configuration
    /// results leave it empty because a replacement history arrives as `IdentityResolved`.
    CapabilitiesNegotiated {
        binding_id: forge_provider_api::BindingId,
        manifest: forge_provider_api::CapabilityManifest,
        history: Option<forge_provider_api::ProviderSessionId>,
        /// Carry warnings from the selection this binding actually accepted.
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        skill_overrides: Vec<String>,
    },
    /// Report a host failure independently of native turn completion.
    Failure {
        failure: ProviderFailure,
        message: SanitizedMessage,
    },
}

/// Present a pending request with its original host owner for editor control routing.
#[derive(Clone, Debug, Serialize)]
pub struct ApprovalRequestPresentation {
    #[serde(flatten)]
    pub request: PermissionApprovalRequest,
    pub execution_owner: crate::provider::ThreadOwner,
    pub execution_kind: ApprovalExecutionKind,
    pub exchange_id: Option<String>,
}

/// Replace optional retry state with explicit transitions.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub enum RetryEvent {
    Scheduled(crate::provider::retry::ProviderRetry),
    Cleared,
}
/// Track the parent wait independently of child turn outcomes.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub enum ChildWaitEvent {
    Started { agent_count: usize },
    Updated { agent_count: usize },
    Finished,
}
