use anyhow::{Context, Result, ensure};
use forge_provider_api::ItemId;
use rusqlite::{Connection, Row, params};

use crate::agent::{
    ObservedAgentError, ObservedAgentHead, ObservedAgentKey, ObservedPendingFileEdit,
};
use crate::provider::InvocationScope;
use crate::tools::lsp::HostFileChange;

use super::super::{decode, encode};

/// Advance the child's projection cursor in the transaction changing its pending files.
pub(super) fn advance(connection: &Connection, head: &mut ObservedAgentHead) -> Result<()> {
    let previous = i64::try_from(head.pending_file_revision())?;
    let next = previous
        .checked_add(1)
        .context("pending observed callback revision exhausted")?;
    let changed = connection.execute(
        "UPDATE observed_agent_record SET pending_file_revision=?4
           WHERE binding_id=?1 AND agent_id=?2 AND pending_file_revision=?3",
        params![
            head.key().binding_id().as_str(),
            head.key().agent_id().as_str(),
            previous,
            next
        ],
    )?;
    ensure!(
        changed == 1,
        "pending observed callback revision lost its predecessor"
    );
    head.set_pending_file_revision(u64::try_from(next)?);
    Ok(())
}

/// Read pending effects for a reducer's invocation or for a complete child snapshot.
pub(super) fn load(
    connection: &Connection,
    key: &ObservedAgentKey,
    scope: Option<&InvocationScope>,
) -> Result<Vec<HostFileChange>> {
    let mut statement = connection.prepare(if scope.is_some() {
        "SELECT invocation,call_id,native_item,payload FROM observed_pending_file
         WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 ORDER BY ordinal"
    } else {
        "SELECT invocation,call_id,native_item,payload FROM observed_pending_file
         WHERE binding_id=?1 AND agent_id=?2 ORDER BY ordinal"
    })?;
    let binding = key.binding_id().as_str();
    let agent = key.agent_id().as_str();
    let mut rows = if let Some(scope) = scope {
        statement.query(params![binding, agent, encode(scope)?])?
    } else {
        statement.query(params![binding, agent])?
    };
    let mut pending = Vec::new();
    while let Some(row) = rows.next()? {
        pending.push(decode_record(row)?);
    }
    Ok(pending)
}

/// Check whether admitting this tool can release pending file evidence.
pub(super) fn awaits_tool(
    connection: &Connection,
    key: &ObservedAgentKey,
    scope: &InvocationScope,
    item: &ItemId,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM observed_pending_file
         WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 AND native_item IS ?4)
         OR EXISTS(SELECT 1 FROM observed_pending_file
         WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 AND native_item IS NULL)",
        params![
            key.binding_id().as_str(),
            key.agent_id().as_str(),
            encode(scope)?,
            item.as_str()
        ],
        |row| row.get(0),
    )?)
}

/// Read the previous pending callback and reject contradictory evidence for its identity.
pub(super) fn predecessor(
    connection: &Connection,
    key: &ObservedAgentKey,
    effect: &HostFileChange,
) -> Result<Option<HostFileChange>> {
    let mut statement = connection.prepare(
        "SELECT invocation,call_id,native_item,payload FROM observed_pending_file
         WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 AND call_id=?4",
    )?;
    let mut rows = statement.query(params![
        key.binding_id().as_str(),
        key.agent_id().as_str(),
        encode(&effect.scope)?,
        effect.call_id.as_str(),
    ])?;
    let previous = rows.next()?.map(decode_record).transpose()?;
    if let Some(previous) = &previous
        && (previous.changes != effect.changes
            || previous
                .native_item_id
                .as_ref()
                .zip(effect.native_item_id.as_ref())
                .is_some_and(|(old, new)| old != new))
    {
        return Err(ObservedAgentError::Ownership.into());
    }
    Ok(previous)
}

/// Keep a callback pending at its original admission position until its tool is admitted.
pub(super) fn retain(
    connection: &Connection,
    key: &ObservedAgentKey,
    previous: Option<HostFileChange>,
    effect: &HostFileChange,
) -> Result<Option<ObservedPendingFileEdit>> {
    let native_item = effect.native_item_id.as_ref().map(ItemId::as_str);
    if let Some(previous) = previous {
        if previous.native_item_id.is_some() || native_item.is_none() {
            return Ok(None);
        }
        let changed = connection.execute(
            "UPDATE observed_pending_file SET native_item=?5,payload=?6
             WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 AND call_id=?4 AND native_item IS NULL",
            params![key.binding_id().as_str(), key.agent_id().as_str(), encode(&effect.scope)?,
                effect.call_id.as_str(), native_item, encode(effect)?],
        )?;
        ensure!(
            changed == 1,
            "pending observed callback lost its predecessor"
        );
        return Ok(Some(ObservedPendingFileEdit::Correlate {
            previous,
            item: effect
                .native_item_id
                .clone()
                .context("pending correlation has no native item")?,
        }));
    }
    connection.execute(
        "INSERT INTO observed_pending_file(binding_id,agent_id,invocation,call_id,native_item,payload)
         VALUES(?1,?2,?3,?4,?5,?6)",
        params![key.binding_id().as_str(), key.agent_id().as_str(), encode(&effect.scope)?,
            effect.call_id.as_str(), native_item, encode(effect)?],
    )?;
    Ok(Some(ObservedPendingFileEdit::Append(retained(effect))))
}

/// Retire a pending callback in the transaction committing its admitted evidence.
pub(super) fn remove(
    connection: &Connection,
    key: &ObservedAgentKey,
    effect: HostFileChange,
) -> Result<ObservedPendingFileEdit> {
    let changed = connection.execute(
        "DELETE FROM observed_pending_file
         WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 AND call_id=?4 AND native_item IS ?5",
        params![key.binding_id().as_str(), key.agent_id().as_str(), encode(&effect.scope)?,
            effect.call_id.as_str(), effect.native_item_id.as_ref().map(ItemId::as_str)],
    )?;
    ensure!(
        changed == 1,
        "pending observed callback disappeared before commit"
    );
    Ok(ObservedPendingFileEdit::Commit(effect))
}

/// Copy the committed facts without extending the live writer exclusion lease.
pub(super) fn retained(effect: &HostFileChange) -> HostFileChange {
    HostFileChange {
        reservation: None,
        scope: effect.scope.clone(),
        call_id: effect.call_id.clone(),
        native_item_id: effect.native_item_id.clone(),
        changes: effect.changes.clone(),
    }
}

fn decode_record(row: &Row<'_>) -> Result<HostFileChange> {
    let scope: InvocationScope = decode(&row.get::<_, String>(0)?)?;
    let call: String = row.get(1)?;
    let item: Option<String> = row.get(2)?;
    let effect: HostFileChange = decode(&row.get::<_, String>(3)?)?;
    ensure!(
        scope == effect.scope
            && call == effect.call_id.as_str()
            && item.as_deref() == effect.native_item_id.as_ref().map(ItemId::as_str),
        "pending observed effect disagrees with its original callback identity"
    );
    Ok(effect)
}
