//! Host policy events from Harness.
pub use forge_exchange::approval::ApprovalCancellationReason;
pub use forge_exchange::approval::ApprovalDecisionSource;
pub(crate) use forge_exchange::approval::ApprovalRequestId;
pub use forge_exchange::approval::ApprovalScope;
pub(crate) use forge_exchange::approval::ApprovalSource;
pub(crate) use forge_exchange::approval::ApprovalTargetId;
pub(crate) use forge_exchange::approval::DirectoryAccessGrant;
pub(crate) use forge_exchange::approval::PermissionApprovalCancellation;
pub(crate) use forge_exchange::approval::PermissionApprovalChoice;
pub use forge_exchange::approval::PermissionApprovalEvent;
pub use forge_exchange::approval::PermissionApprovalRequest;
pub use forge_exchange::approval::PermissionApprovalResolution;
pub(crate) use forge_exchange::approval::PermissionApprovalTarget;
pub use forge_exchange::approval::PermissionDecision;
pub(crate) use forge_exchange::approval::PermissionRuleScope;
pub(crate) use forge_exchange::approval::ResolvedPermissionTarget;
use forge_provider_api::{ProviderOperationError, SanitizedMessage, ThreadId, TurnId};
use serde::{Deserialize, Serialize};

/// Publish committed host state under the transport's original invocation scope.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) enum HostEvent {
    /// Present a host-owned permission lifecycle transition.
    PermissionApproval {
        #[serde(rename = "execution_kind")]
        approval_source: ApprovalSource,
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
    /// Publish the manifest negotiated by a successful binding open or configuration.
    ///
    /// Adapters report these manifests in operation results rather than as native stream
    /// events, so the bridge republishes each accepted result in binding order for the
    /// conversation's monotonic capability adoption. The binding identity lets the session state refuse a
    /// queued manifest from a generation that retired before the session state observed it.
    ///
    /// `history` carries the native history identity that a binding open reported in its
    /// result. Adapters do not restate that identity as `Thread.IdentityResolved`. Carry it with
    /// this event so the session applies it in order. Configuration leaves it empty because
    /// replacement history arrives as `IdentityResolved`.
    CapabilitiesNegotiated {
        binding_id: forge_provider_api::BindingId,
        manifest: forge_provider_api::CapabilityManifest,
        history: Option<forge_provider_api::ProviderSessionId>,
    },
    /// Report a host failure independently of native turn completion.
    Failure {
        failure: ProviderOperationError,
        message: SanitizedMessage,
    },
}

/// Present a pending request with its original host owner for editor control routing.
#[derive(Clone, Debug, Serialize)]
pub(crate) struct ApprovalRequestPresentation {
    #[serde(flatten)]
    pub request: PermissionApprovalRequest,
    #[serde(rename = "execution_owner")]
    pub thread: crate::session::provider::ThreadIdentity,
    #[serde(rename = "execution_kind")]
    pub(crate) approval_source: ApprovalSource,
    pub(crate) exchange_id: Option<String>,
}

/// Replace optional retry state with explicit transitions.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) enum RetryEvent {
    Scheduled(crate::session::provider::retry::ProviderRetry),
    Cleared,
}
