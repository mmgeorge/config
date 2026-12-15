use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};

use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};
use tokio::sync::watch;

use super::{AgentCoordinator, AgentOperation, AgentRequest, AgentSource};
use crate::provider::ThreadOwner;

/// Deliver a note or a new assignment from the parent model.
#[derive(Deserialize, Serialize)]
pub struct AgentInstruction {
    /// Select a child by task path or identity.
    pub target: String,
    /// Text supplied by the parent.
    pub message: String,
}

/// Read an output window without copying unrelated child history.
#[derive(Deserialize, Serialize)]
pub struct ToolOutputRequest {
    /// Identify the call from a previous agent_activity result.
    pub call_ref: String,
    /// Skip this many Unicode scalar values in the output.
    #[serde(default)]
    pub offset: usize,
    /// Limit the output to this many Unicode scalar values.
    #[serde(default = "output_limit")]
    pub limit: usize,
}

/// Select the standard tool output page size.
fn output_limit() -> usize {
    8000
}

/// List children under a task path, or every child when omitted.
#[derive(Default, Deserialize, Serialize)]
pub struct ListAgents {
    /// Restrict children by their task path.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path_prefix: Option<String>,
}

#[derive(Deserialize)]
struct InterruptChild {
    target: String,
}

/// Binds model tool authority to one authenticated root turn and parent exchange.
pub struct AgentToolScope {
    owner: ThreadOwner,
    parent_exchange_id: String,
    coordinator: Arc<AgentCoordinator>,
    expired: watch::Sender<bool>,
    invocation: AtomicU64,
    identity: String,
    task: std::sync::RwLock<Option<crate::tools::TaskAuthority>>,
}

/// Revokes a provider turn's authority even when its prompt future is cancelled.
pub struct AgentToolLease(Arc<AgentToolScope>);

impl Drop for AgentToolLease {
    fn drop(&mut self) {
        self.0.expired.send_replace(true);
    }
}

impl AgentToolScope {
    pub fn new(
        owner: ThreadOwner,
        parent_exchange_id: String,
        coordinator: Arc<AgentCoordinator>,
    ) -> Result<(Arc<Self>, AgentToolLease)> {
        ensure!(
            owner.is_root(),
            "children cannot acquire agent tool authority"
        );
        ensure!(
            coordinator.owns(&owner),
            "agent tool authority crosses root session ownership"
        );
        let (expired, _) = watch::channel(false);
        let scope = Arc::new(Self {
            owner,
            parent_exchange_id,
            coordinator,
            expired,
            invocation: AtomicU64::new(0),
            identity: uuid::Uuid::new_v4().to_string(),
            task: std::sync::RwLock::new(None),
        });
        Ok((scope.clone(), AgentToolLease(scope)))
    }

    pub fn available(&self) -> bool {
        self.owner.is_root() && !*self.expired.borrow() && self.coordinator.enabled()
    }

    pub(crate) fn bind_task_authority(
        &self,
        authority: Option<crate::tools::TaskAuthority>,
    ) -> Result<()> {
        *self.task.write().map_err(|_| {
            crate::error::HarnessError::Rejected("agent authority lock poisoned".into())
        })? = authority;
        Ok(())
    }

    pub fn profile_schema(&self) -> Option<forge_tools::agents::ProfileSchema> {
        self.coordinator.profile_schema()
    }

    pub async fn invoke<'de, D>(&self, name: &str, arguments: D) -> Result<String>
    where
        D: serde::Deserializer<'de> + Send,
        D::Error: Send + Sync + 'static,
    {
        if let Some(authority) = self
            .task
            .read()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("agent authority lock poisoned".into())
            })?
            .as_ref()
        {
            authority.validate_scope()?;
            if !crate::tools::is_read_only(name) {
                authority.admit_mutation()?;
            }
        }
        ensure!(
            self.available(),
            "agent tools require an enabled authenticated active root turn"
        );
        let text = |field: &str, value: String| -> Result<String> {
            ensure!(!value.trim().is_empty(), "{name} requires nonempty {field}");
            Ok(value)
        };
        let operation = match name {
            "agent_spawn" => AgentOperation::Spawn(
                Deserialize::deserialize(arguments)
                    .map_err(|error| crate::HarnessError::External(Box::new(error)))?,
            ),
            "agent_send" | "agent_followup" => {
                let instruction = AgentInstruction::deserialize(arguments)
                    .map_err(|error| crate::HarnessError::External(Box::new(error)))?;
                let target = text("target", instruction.target)?;
                let message = text("message", instruction.message)?;
                if name == "agent_send" {
                    AgentOperation::Message {
                        target,
                        message: message.into(),
                    }
                } else {
                    AgentOperation::Followup { target, message }
                }
            }
            "agent_interrupt" => AgentOperation::Interrupt {
                target: text(
                    "target",
                    InterruptChild::deserialize(arguments)
                        .map_err(|error| crate::HarnessError::External(Box::new(error)))?
                        .target,
                )?,
            },
            "agent_list" => AgentOperation::List {
                prefix: ListAgents::deserialize(arguments)
                    .unwrap_or_default()
                    .path_prefix,
            },
            "agent_activity" => {
                let super::ActivityRequest { target, limit } =
                    super::ActivityRequest::deserialize(arguments)
                        .map_err(|error| crate::HarnessError::External(Box::new(error)))?;
                if let Some(limit) = limit {
                    super::activity::validate_limit(limit)?;
                }
                AgentOperation::Activity {
                    target: text("target", target)?,
                    limit,
                }
            }
            "agent_tool_output" => {
                let ToolOutputRequest {
                    call_ref,
                    offset,
                    limit,
                } = ToolOutputRequest::deserialize(arguments)
                    .map_err(|error| crate::HarnessError::External(Box::new(error)))?;
                ensure!(
                    (1..=32000).contains(&limit),
                    "output limit must be from 1 to 32000 characters"
                );
                AgentOperation::ToolOutput {
                    call_ref: text("call_ref", call_ref)?,
                    offset,
                    limit,
                }
            }
            _ => crate::error::bail!("unknown agent tool: {name}"),
        };
        let response = self.request(operation).await?;
        Ok(crate::codec::to_string(&response)?)
    }

    async fn request(&self, operation: AgentOperation) -> Result<crate::agent::AgentReply> {
        let task = self
            .task
            .read()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("agent authority lock poisoned".into())
            })?
            .clone();
        if let Some(authority) = &task {
            authority.validate_scope()?;
        }
        let operation_id = format!(
            "{}:{}",
            self.identity,
            self.invocation.fetch_add(1, Ordering::Relaxed)
        );
        let mut expired = self.expired.subscribe();
        let sender = self.coordinator.sender();
        tokio::select! {
            biased;
            _ = expired.changed() => crate::error::bail!("agent tool context expired"),
            response = sender.request_authenticated(AgentRequest {operation_id,source:AgentSource::Model,operation,selection:None},
                super::coordinator::AgentRequestAuthority {owner:self.owner.clone(),parent_exchange_id:self.parent_exchange_id.clone(),expired:self.expired.subscribe(),task}) => response,
        }
    }
}
