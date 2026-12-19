//! Decode historical child profiles and their access ceilings.
use crate::Result;
use crate::state_code::StateCode;
use forge_exchange::agent::{AgentSelection, AgentSource};
use forge_provider_api::{ProviderId, ServiceTier, access::AccessPolicy};
use rusqlite::Row;
use serde::{Deserialize, de::value::StrDeserializer};

/// Capture the child's identity and invocation defaults at spawn.
#[derive(Clone, Debug)]
pub struct SubagentSelection {
    /// Optional label for the resolved child profile.
    pub nickname: Option<String>,
    /// Origin of the managed conversation.
    pub source: AgentSource,
    /// Provider controls and access ceiling captured before the first assignment.
    pub selection: AgentSelection,
}

/// Decode a captured profile with its child provider identity.
///
/// Only the stored write ceiling constrains the current root access policy.
pub fn decode_subagent(row: &Row<'_>) -> Result<SubagentSelection> {
    let StateCode(service_tier) = row.get::<_, StateCode<ServiceTier>>("service_tier")?;
    let builtin: Option<String> = row.get("builtin_agent_id")?;
    Ok(SubagentSelection {
        nickname: row.get("nickname")?,
        source: scalar_decode(row.get_ref("source")?.as_str()?)?,
        selection: AgentSelection {
            profile: row.get("profile")?,
            instructions: row.get("instructions")?,
            builtin: builtin.as_deref().map(scalar_decode).transpose()?,
            provider: ProviderId::new(row.get::<_, String>("provider")?)?,
            forked: row.get("forked")?,
            model: row.get("model_id")?,
            reasoning_effort: row.get("reasoning_effort")?,
            context_window: row.get("context_window")?,
            service_tier,
            access: AccessPolicy {
                write_access: scalar_decode(row.get_ref("write_access")?.as_str()?)?,
                ..AccessPolicy::default()
            },
            approval_mode: scalar_decode(row.get_ref("approval_mode")?.as_str()?)?,
        },
    })
}

fn scalar_decode<'value, Value: Deserialize<'value>>(value: &'value str) -> Result<Value> {
    Ok(Value::deserialize(StrDeserializer::<
        serde::de::value::Error,
    >::new(value))?)
}
