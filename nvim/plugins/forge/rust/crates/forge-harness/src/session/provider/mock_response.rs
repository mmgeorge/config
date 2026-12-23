//! Harness RPC adapter for provider-neutral deterministic response controls.
use crate::session::provider::ScopeOwner;

use std::sync::Arc;

use crate::error::Result;
use crate::session::provider::ThreadOwner;
use forge_provider_api::testing::{
    ProviderTestControl, TestControlCommand, TestControlResult, TestHoldId, TestPromptScript,
};
use serde::{Deserialize, Serialize};

use super::PromptMode;

/// Test-only operations accepted by `provider.mock_response` for the selected mock session.
#[derive(Debug, Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum MockResponseCommand {
    /// Hold the next matching prompt. An omitted mode matches any prompt mode.
    Hold {
        mode: Option<PromptMode>,
        #[serde(default)]
        any_session: bool,
    },
    /// Wait for the provider to reach a previously armed hold without polling.
    Wait { id: String },
    /// Release an arrived response. An unclaimed, cancelled, or unknown hold is an error.
    Release { id: String },
    /// Discard an armed hold or cancel a prompt already waiting on it.
    Cancel { id: String },
    /// Queue normalized prompt steps and terminal evidence for the next request.
    Script { script: TestPromptScript },
    /// Reject workspace model discovery, as ACP agents list models only from an open binding.
    RequireBindingModelCatalog,
    /// Read the turn checkpoints the session's native history retains, oldest first.
    History,
    /// Fail every later close of the session's binding until it is terminated.
    FailClose,
    /// Never settle a later interrupt of the session's turn.
    HoldInterrupt,
    /// Never answer a later steer of the session's turn.
    HoldSteer,
    /// Hold the session's next native conversation rewind until `Release` names the hold.
    HoldRewind,
    /// Fire the session's pending timed approvals through their deadline path immediately.
    /// The session service owns the permission coordinator, so it handles this operation.
    ExpireApproval,
    /// Decline the session's next native compaction in the given words.
    DeclineCompaction { explanation: String },
}

impl forge_protocol::RpcRequest for MockResponseCommand {
    const METHOD: &'static str = "session.active.provider.mock_response";
    type Response = MockReply;
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(untagged)]
pub enum MockReply {
    Pending {
        id: String,
        session_id: String,
        mode: forge_provider_api::ExecutionMode,
        prompt: String,
    },
    Released {
        id: String,
        released: bool,
        cancelled: bool,
    },
    Held {
        id: String,
    },
    OwnerCancelled {
        cancelled: bool,
    },
    Scripted {
        scripted: bool,
    },
    Configured {
        configured: bool,
    },
    History {
        checkpoints: Vec<String>,
    },
}

/// Preserve the existing Harness RPC surface while routing holds through a normalized provider API.
pub(crate) struct MockResponseControl {
    control: Arc<dyn ProviderTestControl>,
}

impl MockResponseControl {
    /// Adapt one provider's optional normalized testing capability for Harness callers.
    pub(crate) fn new(control: Arc<dyn ProviderTestControl>) -> Self {
        Self { control }
    }

    /// Read the typed inputs that reached this mock provider session.
    #[cfg(test)]
    pub(crate) fn submitted_inputs(
        &self,
        session_id: &str,
    ) -> Vec<forge_provider_api::testing::TestSubmittedInput> {
        self.control
            .submitted_inputs(&ThreadOwner::root(session_id).thread_id())
    }

    /// Apply an explicit test operation for one visible Harness session.
    /// Cancel every hold a session armed, because a session that never prompted has no native
    /// binding whose close would release them before service shutdown waits for quiescence.
    pub(crate) async fn cancel_session(&self, session_id: &str) -> Result<()> {
        self.control
            .dispatch(
                &ThreadOwner::root(session_id).thread_id(),
                TestControlCommand::CancelOwner,
            )
            .await
            .map_err(|error| crate::error::HarnessError::Rejected(error.to_string()))?;
        Ok(())
    }

    pub(crate) async fn dispatch(
        &self,
        session_id: &str,
        command: MockResponseCommand,
    ) -> Result<MockReply> {
        let owner = ThreadOwner::root(session_id);
        let command = match command {
            MockResponseCommand::Hold { mode, any_session } => TestControlCommand::Hold {
                mode: mode.map(super::PromptMode::execution),
                any_owner: any_session,
            },
            MockResponseCommand::Wait { id } => TestControlCommand::Wait {
                id: TestHoldId::new(id)?,
            },
            MockResponseCommand::Release { id } => TestControlCommand::Release {
                id: TestHoldId::new(id)?,
            },
            MockResponseCommand::Cancel { id } => TestControlCommand::Cancel {
                id: TestHoldId::new(id)?,
            },
            MockResponseCommand::Script { script } => TestControlCommand::Script { script },
            MockResponseCommand::History => TestControlCommand::History,
            MockResponseCommand::FailClose => TestControlCommand::FailClose,
            MockResponseCommand::HoldInterrupt => TestControlCommand::HoldInterrupt,
            MockResponseCommand::HoldSteer => TestControlCommand::HoldSteer,
            MockResponseCommand::HoldRewind => TestControlCommand::HoldRewind,
            MockResponseCommand::DeclineCompaction { explanation } => {
                TestControlCommand::DeclineCompaction { explanation }
            }
            MockResponseCommand::RequireBindingModelCatalog => {
                TestControlCommand::RequireBindingModelCatalog
            }
            MockResponseCommand::ExpireApproval => {
                crate::error::bail!("expire_approval requires the session permission coordinator")
            }
        };
        let result = self
            .control
            .dispatch(&owner.thread_id(), command)
            .await
            .map_err(|error| crate::error::HarnessError::Rejected(error.to_string()))?;
        let reply = match result {
            TestControlResult::Held { id } => MockReply::Held {
                id: id.as_str().into(),
            },
            TestControlResult::Pending { response } => MockReply::Pending {
                id: response.id.as_str().into(),
                session_id: response.owner().runtime_key().to_owned(),
                mode: response.mode,
                prompt: response.prompt,
            },
            TestControlResult::Released { id } => MockReply::Released {
                id: id.as_str().into(),
                released: true,
                cancelled: false,
            },
            TestControlResult::Cancelled { id } => MockReply::Released {
                id: id.as_str().into(),
                released: false,
                cancelled: true,
            },
            TestControlResult::OwnerCancelled => MockReply::OwnerCancelled { cancelled: true },
            TestControlResult::Scripted => MockReply::Scripted { scripted: true },
            TestControlResult::Configured => MockReply::Configured { configured: true },
            TestControlResult::History { checkpoints } => MockReply::History { checkpoints },
        };
        Ok(reply)
    }
}
