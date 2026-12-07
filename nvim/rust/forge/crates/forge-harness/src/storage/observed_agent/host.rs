use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};
use serde_json::{Value, json};

use crate::agent::{ObservedAgentKey, ObservedHostEvent, apply_observed_host};
use crate::exchange::{
    ApprovalObservationEdit, CommittedObservedApproval, Exchange, ExchangeMetrics, ExchangeNode,
};
use crate::provider::{EventScope, HostEvent, InvocationScope, RetryEvent, TurnAddress};
use crate::tools::lsp::HostFileChange;

use super::super::{CommittedReadRows, decode, encode};
use super::activity::Activity;
use super::exchange::{self, TurnOwner};
use super::{ObservedAgentContent, ledger, pending, read_count, source};

pub(super) fn append_event(
    connection: &Connection,
    key: &ObservedAgentKey,
    event: &ObservedHostEvent,
) -> Result<usize> {
    let last: Option<i64> = connection.query_row(
        "SELECT max(ordinal) FROM observed_host_event WHERE binding_id=?1 AND agent_id=?2",
        params![key.binding_id().as_str(), key.agent_id().as_str()],
        |row| row.get(0),
    )?;
    let ordinal = last
        .map_or(Some(0), |last| last.checked_add(1))
        .context("observed host ordinal exhausted")?;
    connection.execute(
        "INSERT INTO observed_host_event(binding_id,agent_id,ordinal,invocation,payload) VALUES(?1,?2,?3,?4,?5)",
        params![key.binding_id().as_str(), key.agent_id().as_str(), ordinal,
            event.scope.invocation().map(encode).transpose()?, encode(event)?],
    )?;
    Ok(usize::try_from(ordinal)?)
}

/// Read either one invocation's replay or the full ordered snapshot.
pub(super) fn load_events(
    connection: &Connection,
    key: &ObservedAgentKey,
    invocation: Option<&InvocationScope>,
) -> Result<Vec<ObservedHostEvent>> {
    let mut statement = connection.prepare(if invocation.is_some() {
        "SELECT ordinal,invocation,payload FROM observed_host_event
         WHERE binding_id=?1 AND agent_id=?2 AND invocation=?3 ORDER BY ordinal"
    } else {
        "SELECT ordinal,invocation,payload FROM observed_host_event
         WHERE binding_id=?1 AND agent_id=?2 ORDER BY ordinal"
    })?;
    let binding = key.binding_id().as_str();
    let agent = key.agent_id().as_str();
    let mut rows = if let Some(invocation) = invocation {
        statement.query(params![binding, agent, encode(invocation)?])?
    } else {
        statement.query(params![binding, agent])?
    };
    let mut events = Vec::new();
    while let Some(row) = rows.next()? {
        if invocation.is_none() {
            ensure!(
                read_count::<usize>(row, 0)? == events.len(),
                "observed host order is discontinuous"
            );
        }
        let event: ObservedHostEvent = decode(&row.get::<_, String>(2)?)?;
        let retained: Option<InvocationScope> = row
            .get::<_, Option<String>>(1)?
            .as_deref()
            .map(decode)
            .transpose()?;
        ensure!(
            event.scope.invocation() == retained.as_ref(),
            "observed host event changed its original invocation"
        );
        events.push(event);
    }
    Ok(events)
}

pub(super) fn policy(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    scope: &EventScope,
    event: &HostEvent,
    now_ms: i64,
) -> Result<ObservedAgentContent> {
    match event {
        HostEvent::PermissionApproval {
            event: approval, ..
        } => apply_approval(connection, owner, address, scope, event, approval, now_ms),
        HostEvent::RetryUpdated {
            thread_id,
            turn_id,
            event,
        } if owner.clock.running
            && *thread_id == address.thread_id
            && *turn_id == address.turn_id =>
        {
            let raw: String = connection.query_row(
                "SELECT coalesce(payload -> '$.provider_retry','null') FROM observed_exchange_record WHERE id=?1",
                [&owner.id], |row| row.get(0),
            )?;
            let previous = decode(&raw)?;
            let retry = match event {
                RetryEvent::Scheduled(retry) => Some(retry.clone()),
                RetryEvent::Cleared => None,
            };
            let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
            let changed = connection.execute(
                "UPDATE observed_exchange_record SET payload=json_set(payload,'$.provider_retry',json(?3)),elapsed_ms=?5
                 WHERE id=?1 AND coalesce(payload -> '$.provider_retry','null')=?2 AND elapsed_ms=?4",
                params![owner.id, raw, encode(&retry)?, i64::try_from(owner.elapsed_ms)?, i64::try_from(elapsed_ms)?],
            )?;
            ensure!(changed == 1, "observed retry lost its durable predecessor");
            Ok(ObservedAgentContent::Retry {
                exchange_id: owner.id.clone(),
                address: address.clone(),
                previous,
                retry,
                elapsed_ms,
            })
        }
        HostEvent::SkillRead {
            thread_id,
            turn_id,
            read,
            ..
        } if *thread_id == address.thread_id && *turn_id == address.turn_id => {
            let predecessor = source::predecessor(connection, &owner.id, owner.source_count)?;
            let mut rows = Vec::new();
            for read in read {
                let node = ExchangeNode::skill_read(&owner.turn_id, read.clone());
                let exists: bool = connection.query_row(
                    "SELECT EXISTS(SELECT 1 FROM observed_source_node WHERE exchange_id=?1 AND node_id=?2)",
                    params![owner.id, node.id()], |row| row.get(0),
                )?;
                if !exists {
                    let ordinal = owner
                        .source_count
                        .checked_add(rows.len())
                        .context("observed skill read ordinal exhausted")?;
                    source::write_node(
                        connection,
                        &owner.id,
                        ordinal,
                        node.id(),
                        None,
                        Some(&encode(&node)?),
                        None,
                    )?;
                    rows.push(node);
                }
            }
            let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
            if rows.is_empty() {
                exchange::advance_elapsed(connection, owner, elapsed_ms)?;
                return Ok(ObservedAgentContent::Elapsed {
                    exchange_id: owner.id.clone(),
                    elapsed_ms,
                });
            }
            let changed = connection.execute(
                "UPDATE observed_exchange_record SET source_count=source_count+?4,elapsed_ms=?5
                 WHERE id=?1 AND source_count=?2 AND elapsed_ms=?3",
                params![
                    owner.id,
                    i64::try_from(owner.source_count)?,
                    i64::try_from(owner.elapsed_ms)?,
                    i64::try_from(rows.len())?,
                    i64::try_from(elapsed_ms)?
                ],
            )?;
            ensure!(
                changed == 1,
                "observed skill read lost its durable source predecessor"
            );
            Ok(ObservedAgentContent::Read {
                address: address.clone(),
                edit: CommittedReadRows {
                    exchange_id: owner.id.clone(),
                    turn_id: owner.turn_id.clone(),
                    turn_settled: !owner.running,
                    clock: owner.clock,
                    predecessor,
                    rows,
                    elapsed_ms,
                },
            })
        }
        _ => Ok(ObservedAgentContent::Heading),
    }
}

/// Check the addressed native tool before consuming its callback evidence.
pub(super) fn admits_file(
    connection: &Connection,
    owner: &TurnOwner,
    effect: &HostFileChange,
) -> Result<bool> {
    let Some(item) = &effect.native_item_id else {
        return Ok(true);
    };
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM observed_item_record WHERE exchange_id=?1 AND kind='tool' AND item_id=?2)",
        params![owner.id, item.as_str()], |row| row.get(0),
    )?)
}

/// Commit one callback after proving its exchange and optional native tool ownership.
pub(super) fn file(
    connection: &Connection,
    owner: &TurnOwner,
    effect: &HostFileChange,
) -> Result<ObservedAgentContent> {
    let (prior_count, position, previous): (usize, Option<usize>, Option<String>) = connection
        .query_row(
        "SELECT json_array_length(exchange.payload,'$.host_file_changes'),record.key,record.value
         FROM observed_exchange_record AS exchange
         LEFT JOIN json_each(exchange.payload,'$.host_file_changes') AS record
           ON record.value ->> '$.call_id'=?2
           AND record.value ->> '$.scope.thread_id'=?3
           AND record.value ->> '$.scope.exchange_id'=?4
           AND record.value ->> '$.scope.turn_id'=?5
         WHERE exchange.id=?1 AND json_type(exchange.payload,'$.host_file_changes')='array'",
        params![
            owner.id,
            effect.call_id.as_str(),
            effect.scope.thread_id.as_str(),
            effect.scope.exchange_id.as_str(),
            effect.scope.turn_id.as_str()
        ],
        |row| {
            Ok((
                read_count(row, 0)?,
                row.get::<_, Option<i64>>(1)?
                    .map(|position| {
                        usize::try_from(position)
                            .map_err(|_| rusqlite::Error::IntegralValueOutOfRange(1, position))
                    })
                    .transpose()?,
                row.get(2)?,
            ))
        },
    )?;
    let path = if let Some(position) = position {
        let retained: HostFileChange =
            decode(previous.as_deref().context("missing observed callback")?)?;
        let mut record = vec![retained];
        if Exchange::stage_host_file_record(&mut record, effect)?.is_none() {
            return Ok(ObservedAgentContent::Heading);
        }
        format!("$.host_file_changes[{position}]")
    } else {
        "$.host_file_changes[#]".to_owned()
    };
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET payload=json_set(payload,?3,json(?4))
         WHERE id=?1 AND json_array_length(payload,'$.host_file_changes')=?2
           AND json_extract(payload,?3) IS ?5",
        params![
            owner.id,
            i64::try_from(prior_count)?,
            path,
            encode(effect)?,
            previous
        ],
    )?;
    ensure!(
        changed == 1,
        "observed host file change lost its durable predecessor"
    );
    Ok(ObservedAgentContent::FileChanges {
        exchange_id: owner.id.clone(),
        prior_count,
        changes: vec![pending::retained(effect)],
    })
}

fn apply_approval(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    scope: &EventScope,
    event: &HostEvent,
    approval: &crate::provider::PermissionApprovalEvent,
    now_ms: i64,
) -> Result<ObservedAgentContent> {
    let (raw, prior_activity, prior_clock): (String, String, String) = connection.query_row(
        "SELECT payload,activity,clock FROM observed_exchange_record WHERE id=?1",
        [&owner.id],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    )?;
    let mut header: Value = decode(&raw)?;
    let mut sparse = header.clone();
    let object = sparse
        .as_object_mut()
        .context("observed approval has no exchange header")?;
    object.insert("node_list".into(), json!([]));
    object.insert("entry".into(), json!([]));
    object.insert("host_file_changes".into(), json!([]));
    object.extend(
        crate::codec::to_value(owner.clock.clock)?
            .as_object()
            .context("observed approval clock is not an object")?
            .clone(),
    );
    let turn = sparse
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .filter(|turns| turns.len() == 1)
        .and_then(|turns| turns[0].as_object_mut())
        .context("observed approval has no original turn")?;
    turn.insert("message".into(), json!([]));
    turn.insert("item".into(), json!([]));
    turn.insert("completed".into(), Value::Null);
    let mut statement = connection.prepare(
        "SELECT item_id FROM observed_item_record WHERE exchange_id=?1 AND kind='tool'
          AND (timing_active=1 OR json_extract(projection,'$.state')='running') AND timing_active=1",
    )?;
    let tools = statement
        .query_map([&owner.id], |row| row.get::<_, String>(0))?
        .map(|item| item.map(|id| ExchangeMetrics::tool_blocker_id(&owner.turn_id, &id).into()))
        .collect::<rusqlite::Result<_>>()?;
    decode::<Activity>(&prior_activity)?.hydrate(
        sparse
            .get_mut("metrics")
            .and_then(Value::as_object_mut)
            .context("observed approval has no occupancy ledger")?,
        owner.elapsed_ms,
        tools,
    )?;
    let mut exchange: Exchange = crate::codec::from_value(sparse)?;
    ensure!(
        exchange.has_turn(address),
        "observed approval changed its original turn owner"
    );
    let blocker = format!("approval:observed:{}", approval.request_id().as_str());
    let previous = ApprovalObservationEdit {
        clock: exchange.clock,
        wait: exchange.metrics.wait_blocker_state(&blocker),
        terminal_count: exchange.approval_resolution.len(),
    };
    apply_observed_host(&mut exchange, scope, event, now_ms)?;
    // The observed approval clock is stored between callbacks, so transient resume intent does not cross this boundary.
    exchange.metrics.user_wait_resume = false;
    let terminal = (exchange.approval_resolution.len() != previous.terminal_count).then(|| {
        exchange
            .approval_resolution
            .last()
            .expect("new observed approval resolution")
            .clone()
    });
    let clock = exchange.tool_clock();
    let activity = encode(&Activity::from_metrics(&exchange.metrics))?;
    let elapsed_ms = exchange.metrics.observed_elapsed_ms;
    if terminal.is_none()
        && activity == prior_activity
        && encode(&clock)? == prior_clock
        && elapsed_ms == owner.elapsed_ms
    {
        return Ok(ObservedAgentContent::Heading);
    }
    let mut metrics = crate::codec::to_value(&exchange.metrics)?;
    Activity::split_from_header(
        metrics
            .as_object_mut()
            .context("invalid observed approval metrics")?,
    )?;
    ledger::strip_metrics(
        metrics
            .as_object_mut()
            .context("invalid observed approval accounting header")?,
    );
    header["metrics"] = metrics;
    header["approval_resolution"] = crate::codec::to_value(&exchange.approval_resolution)?;
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET payload=?5,activity=?6,clock=?7,elapsed_ms=?8
         WHERE id=?1 AND payload=?2 AND activity=?3 AND clock=?4 AND elapsed_ms=?9",
        params![
            owner.id,
            raw,
            prior_activity,
            prior_clock,
            encode(&header)?,
            activity,
            encode(&clock)?,
            i64::try_from(elapsed_ms)?,
            i64::try_from(owner.elapsed_ms)?
        ],
    )?;
    ensure!(
        changed == 1,
        "observed approval lost its durable predecessor"
    );
    let wait = exchange.metrics.wait_blocker_state(&blocker);
    Ok(ObservedAgentContent::Approval {
        exchange_id: owner.id.clone(),
        edit: Box::new(CommittedObservedApproval {
            address: address.clone(),
            blocker,
            previous,
            clock: clock.clock,
            wait,
            terminal,
        }),
    })
}
