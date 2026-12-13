//! Capture a child’s profile and access ceiling with the session that owns them.
use super::{SessionParent, row::SessionRow};
use crate::state_code::StateCode;
use crate::{Result};
use crate::ensure;
use forge_exchange::agent::{AgentSelection, AgentSource, BuiltinAgentId};
use forge_provider_api::{
    ProviderId, ServiceTier,
    access::{AccessPolicy, WriteScope},
};
use rusqlite::{Connection, Row, params};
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

/// Persist the captured profile in the transaction that creates its subagent session.
pub fn create_subagent<Task, Settings>(
    transaction: &Connection,
    session: &SessionRow<Task, Settings>,
    captured: &SubagentSelection,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "subagent creation requires a transaction"
    );
    ensure!(
        matches!(session.parent, SessionParent::Subagent(_)),
        "session {} is not a subagent",
        session.id
    );
    let selection = &captured.selection;
    ensure!(
        session.provider == selection.provider.as_str(),
        "session {} has a different provider from its captured profile",
        session.id
    );
    transaction.execute(
        "INSERT INTO subagent (session_id, profile, model_id, service_tier, nickname, source,
                               instructions, builtin_agent_id, forked, reasoning_effort,
                               context_window, approval_mode, write_access)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13)",
        params![
            session.id,
            selection.profile,
            selection.model,
            StateCode(selection.service_tier),
            captured.nickname,
            match captured.source {
                AgentSource::Root => "root",
                AgentSource::Model => "model",
                AgentSource::User => "user",
            },
            selection.instructions,
            selection
                .builtin
                .map(|BuiltinAgentId::PlanImplementor| "plan-implementor"),
            selection.forked,
            selection.reasoning_effort,
            selection.context_window,
            selection.approval_mode.label(),
            match selection.access.write_access {
                WriteScope::Off => "off",
                WriteScope::Workspace => "workspace",
                WriteScope::Full => "full",
            },
        ],
    )?;
    Ok(())
}

/// Get the captured profile from the subagent row and its owning session.
pub fn subagent(connection: &Connection, session: &str) -> Result<Option<SubagentSelection>> {
    let mut statement = connection.prepare_cached(
        "SELECT subagent.*, child.provider FROM subagent
         JOIN session AS child ON child.id = subagent.session_id WHERE child.id = ?1",
    )?;
    let mut rows = statement.query([session])?;
    rows.next()?.map(decode_subagent).transpose()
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
