pub mod agent;
pub mod approval;
pub mod configuration;
pub mod history;
pub mod input;
pub mod lsp;
mod method;
pub mod plan;
pub mod question;
pub mod review_thread;
pub mod rollback;
pub mod session;
pub mod settings;
pub mod thread;

pub use crate::task::command::{CommandCompletionState, SessionCommand, TaskReceipt};
pub use method::RuntimeMethod;

/// The presence of any non-null target disqualifies a root-only control.
#[derive(Debug, Clone, Copy, serde::Serialize)]
pub struct RootTarget {}

impl<'de> serde::Deserialize<'de> for RootTarget {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        <serde::de::IgnoredAny as serde::Deserialize>::deserialize(deserializer)?;
        Ok(Self {})
    }
}

pub(crate) fn validate_root_control(value: Option<&RootTarget>) -> crate::error::Result<()> {
    crate::error::ensure!(
        value.is_none(),
        "Root turn controls cannot address provider child threads. Use agent.message or agent.interrupt with a Harness child identity"
    );
    Ok(())
}
