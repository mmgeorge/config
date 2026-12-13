pub mod agent;
pub mod approval;
pub mod configuration;
pub mod history;
pub mod input;
pub mod lsp;
mod method;
pub mod plan;
pub mod question;
pub mod rollback;
pub mod session;
pub mod settings;
pub mod thread;

pub use crate::task::command::{CommandCompletionState, SessionCommand, TaskReceipt};
pub use method::RuntimeMethod;

pub(crate) fn validate_root_control(value: Option<&serde_json::Value>) -> anyhow::Result<()> {
    anyhow::ensure!(
        value.is_none_or(serde_json::Value::is_null),
        "Root turn controls cannot address provider child threads. Use agent.message or agent.interrupt with a Harness child identity"
    );
    Ok(())
}
