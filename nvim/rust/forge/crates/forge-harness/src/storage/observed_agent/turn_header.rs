use anyhow::{Context, Result, ensure};
use forge_provider_api::{
    ProviderEvent, ProviderFailure, ResolvedModel, TurnEvent, TurnUsageReport,
};
use rusqlite::{Connection, params};
use serde_json::{Value, json};

use crate::exchange::{ExchangeMetrics, RetainedUsage, UsageMutation};
use crate::provider::TurnAddress;
use crate::turn::{Turn, TurnMetadataChange, TurnMetadataEdit, TurnState};

use super::super::{decode, encode};
use super::exchange::TurnOwner;
use super::ledger::PreparedUsage;
use super::{ObservedAgentContent, ledger};

/// Commit one report or turn metadata edit without opening any native item or source row.
pub(super) fn apply(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
    prepared_usage: Option<RetainedUsage>,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Turn { event, .. } = event else {
        return Ok(None);
    };
    let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
    let boundary = || {
        Some(ObservedAgentContent::Boundary {
            exchange_id: owner.id.clone(),
        })
    };
    match event {
        TurnEvent::Started(start) => {
            let (turn_id, started_at_ms): (String, i64) = connection.query_row(
                "SELECT json_extract(payload,'$.turn[0].id'),
                        json_extract(payload,'$.turn[0].started_at_ms')
                 FROM observed_exchange_record WHERE id=?1",
                [&owner.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            ensure!(
                turn_id == owner.turn_id,
                "observed start changed its original turn owner"
            );
            ensure!(
                started_at_ms == start.started_at_ms,
                "native start timestamp cannot change"
            );
            Ok(boundary())
        }
        TurnEvent::ChecklistUpdated(_) => {
            let completed: bool = connection.query_row(
                "SELECT coalesce(json_type(payload,'$.turn[0].completed')<>'null',0)
                 FROM observed_exchange_record WHERE id=?1",
                [&owner.id],
                |row| row.get(0),
            )?;
            ensure!(!completed, "completed turn rejects checklist updates");
            if elapsed_ms == owner.elapsed_ms {
                return Ok(boundary());
            }
            super::exchange::advance_elapsed(connection, owner, elapsed_ms)?;
            Ok(Some(ObservedAgentContent::Elapsed { exchange_id: owner.id.clone(), elapsed_ms }))
        }
        TurnEvent::Usage(report) => {
            let mutation =
                match ledger::prepare(connection, owner, address, report, prepared_usage)? {
                    PreparedUsage::Mutation(mutation) => Some(mutation),
                    PreparedUsage::Duplicate => None,
                    PreparedUsage::Reload => reload_usage(connection, owner, address, report)?,
                };
            let Some(mutation) = mutation else {
                return Ok(boundary());
            };
            let (position, previous, report) = mutation.record();
            ledger::write_report(connection, &owner.id, position, previous, report)?;
            ledger::advance(connection, owner, elapsed_ms, mutation.fingerprints())?;
            Ok(Some(ObservedAgentContent::Usage {
                exchange_id: owner.id.clone(),
                elapsed_ms,
                mutation: Box::new(mutation),
            }))
        }
        TurnEvent::ModelResolved(_) | TurnEvent::Error { .. } => {
            let (id, scope, state, model, errors): (String, String, String, String, String) = connection.query_row(
                "SELECT json_extract(payload,'$.turn[0].id'),payload -> '$.turn[0].provider',payload -> '$.turn[0].state',
                        coalesce(payload -> '$.turn[0].resolved_model','null'),coalesce(payload -> '$.turn[0].errors','[]')
                 FROM observed_exchange_record WHERE id=?1",
                [&owner.id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?)),
            )?;
            let state: TurnState = decode(&state)?;
            ensure!(
                id == owner.turn_id
                    && decode::<TurnAddress>(&scope)? == *address
                    && (state == TurnState::Running) == owner.running,
                "observed metadata changed its original turn owner"
            );
            let retained_model: Option<ResolvedModel> = decode(&model)?;
            let retained_errors: Vec<ProviderFailure> = decode(&errors)?;
            let Some(change) = TurnMetadataChange::prepare(
                state,
                retained_model.as_ref(),
                &retained_errors,
                event,
            )?
            else {
                return Ok(boundary());
            };
            let changed = match &change {
                TurnMetadataChange::Model { model: current, .. } => connection.execute(
                    "UPDATE observed_exchange_record SET payload=json_set(payload,'$.turn[0].resolved_model',json(?3)),elapsed_ms=?4
                     WHERE id=?1 AND coalesce(payload -> '$.turn[0].resolved_model','null')=?2 AND elapsed_ms=?5",
                    params![owner.id, model, encode(current)?, i64::try_from(elapsed_ms)?, i64::try_from(owner.elapsed_ms)?],
                )?,
                TurnMetadataChange::Diagnostic { position, error } => connection.execute(
                    "UPDATE observed_exchange_record SET payload=json_insert(payload,'$.turn[0].errors[#]',json(?3)),elapsed_ms=?4
                     WHERE id=?1 AND json_array_length(payload,'$.turn[0].errors')=?2 AND elapsed_ms=?5",
                    params![owner.id, i64::try_from(*position)?, encode(error)?, i64::try_from(elapsed_ms)?, i64::try_from(owner.elapsed_ms)?],
                )?,
            };
            ensure!(
                changed == 1,
                "observed turn metadata changed its durable predecessor"
            );
            let edit = TurnMetadataEdit {
                address: address.clone(),
                state,
                elapsed_ms,
                change,
            };
            Ok(Some(ObservedAgentContent::TurnMetadata {
                exchange_id: owner.id.clone(),
                edit: Box::new(edit),
            }))
        }
        _ => Ok(None),
    }
}

fn reload_usage(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    report: &TurnUsageReport,
) -> Result<Option<UsageMutation>> {
    let (raw_turn, raw_metrics): (String, String) = connection.query_row(
        "SELECT payload -> '$.turn[0]', payload -> '$.metrics' FROM observed_exchange_record WHERE id=?1",
        [&owner.id], |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    let mut turn_value: Value = decode(&raw_turn)?;
    let mut metrics_value: Value = decode(&raw_metrics)?;
    ledger::hydrate(connection, &owner.id, &mut turn_value, &mut metrics_value)?;
    let mut turn = decode_turn_header(turn_value, owner, address)?;
    let metrics: ExchangeMetrics = crate::codec::from_value(metrics_value)?;
    ensure!(
        metrics.accounting_fingerprint() == ledger::fingerprint(connection, &owner.id)?,
        "observed report changed its retained accounting fingerprint"
    );
    let mut accepted = None;
    let changed = turn.record_usage_report(report, || {
        accepted = metrics.prepare_usage_report(address, report)?;
        ensure!(
            accepted.is_some(),
            "observed turn and accounting ledger disagree about report admission"
        );
        Ok(())
    })?;
    Ok(if changed { accepted } else { None })
}

pub(super) fn decode_turn_header(
    mut value: Value,
    owner: &TurnOwner,
    address: &TurnAddress,
) -> Result<Turn> {
    let object = value
        .as_object_mut()
        .context("invalid observed turn metadata")?;
    object.insert("item".into(), json!([]));
    object.insert("message".into(), json!([]));
    let turn: Turn = crate::codec::from_value(value)?;
    ensure!(
        turn.provider() == address
            && turn.id() == owner.turn_id
            && (turn.state() == TurnState::Running) == owner.running,
        "observed turn header changed its original owner"
    );
    Ok(turn)
}

pub(super) fn encode_turn_header(turn: &Turn) -> Result<Value> {
    let mut value = crate::codec::to_value(turn)?;
    let object = value
        .as_object_mut()
        .context("invalid observed turn header")?;
    object.remove("item");
    object.remove("message");
    ledger::strip_turn(object);
    Ok(value)
}
