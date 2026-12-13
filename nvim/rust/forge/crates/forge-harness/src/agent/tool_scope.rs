use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};

use anyhow::{Context, Result, ensure};
use serde_json::Value;
use tokio::sync::watch;

use super::{AgentCoordinator, AgentOperation, AgentRequest, AgentSource};
use crate::provider::ThreadOwner;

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
        *self
            .task
            .write()
            .map_err(|_| anyhow::anyhow!("agent authority lock poisoned"))? = authority;
        Ok(())
    }

    pub fn profile_schema(&self) -> Option<Value> {
        self.coordinator.profile_schema()
    }

    pub async fn invoke(
        &self,
        name: &str,
        arguments: impl std::borrow::Borrow<Value>,
    ) -> Result<String> {
        let arguments = arguments.borrow();
        if let Some(authority) = self
            .task
            .read()
            .map_err(|_| anyhow::anyhow!("agent authority lock poisoned"))?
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
        let text = |field: &str| {
            arguments[field]
                .as_str()
                .filter(|text| !text.trim().is_empty())
                .map(str::to_owned)
                .with_context(|| format!("{name} requires nonempty {field}"))
        };
        let operation = match name {
            "agent_spawn" => AgentOperation::Spawn(serde::Deserialize::deserialize(arguments)?),
            "agent_send" => AgentOperation::Message {
                target: text("target")?,
                message: text("message")?.into(),
            },
            "agent_followup" => AgentOperation::Followup {
                target: text("target")?,
                message: text("message")?,
            },
            "agent_interrupt" => AgentOperation::Interrupt {
                target: text("target")?,
            },
            "agent_list" => AgentOperation::List {
                prefix: arguments["path_prefix"].as_str().map(str::to_owned),
            },
            "agent_activity" => {
                let limit = arguments
                    .get("limit")
                    .map(|value| serde_json::from_value::<usize>(value.clone()))
                    .transpose()?;
                if let Some(limit) = limit {
                    super::activity::validate_limit(limit)?;
                }
                AgentOperation::Activity {
                    target: text("target")?,
                    limit,
                }
            }
            "agent_tool_output" => {
                let offset = arguments
                    .get("offset")
                    .map(|value| serde_json::from_value::<usize>(value.clone()))
                    .transpose()?
                    .unwrap_or(0);
                let limit = arguments
                    .get("limit")
                    .map(|value| serde_json::from_value::<usize>(value.clone()))
                    .transpose()?
                    .unwrap_or(8000);
                ensure!(
                    (1..=32000).contains(&limit),
                    "output limit must be from 1 to 32000 characters"
                );
                AgentOperation::ToolOutput {
                    call_ref: text("call_ref")?,
                    offset,
                    limit,
                }
            }
            _ => anyhow::bail!("unknown agent tool: {name}"),
        };
        let response = self.request(operation).await?;
        Ok(serde_json::to_string(&response)?)
    }

    async fn request(&self, operation: AgentOperation) -> Result<Value> {
        let task = self
            .task
            .read()
            .map_err(|_| anyhow::anyhow!("agent authority lock poisoned"))?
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
            _ = expired.changed() => anyhow::bail!("agent tool context expired"),
            response = sender.request_authenticated(AgentRequest {operation_id,source:AgentSource::Model,operation,selection:None},
                super::coordinator::AgentRequestAuthority {owner:self.owner.clone(),parent_exchange_id:self.parent_exchange_id.clone(),expired:self.expired.subscribe(),task}) => response,
        }
    }
}
