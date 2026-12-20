use crate::error::{Result, ensure};
use forge_provider_api::{CompletedTurn, TurnAddress, TurnEvent, TurnUsageReport};

use super::{
    Exchange, ExchangeChange, ExchangeNode, PreparedInput, TerminalCompactionPolicy, TerminalTurn,
};
use crate::ReadEvidence;
use crate::turn::{TurnMetadataChange, TurnMetadataEdit};

/// Commit only newly admitted read rows and unwind their indexes on rejection.
pub(super) fn apply_read<E: From<crate::error::ExchangeError>>(
    record: &mut Exchange,
    address: &TurnAddress,
    evidence: ReadEvidence<'_>,
    now_ms: i64,
    save: impl FnOnce(&Exchange, usize) -> Result<bool, E>,
) -> Result<ExchangeChange, E> {
    let Some(turn) = record.turn_by_address(address) else {
        return Ok(ExchangeChange::Unchanged);
    };
    let source_start = record.source_node_count();
    let previous_elapsed = record.metrics.observed_elapsed_ms;
    let entry = record.message_entry_settlement();
    match evidence {
        ReadEvidence::Instruction(read) => {
            ensure!(
                turn.completed().is_none(),
                "completed turn rejects instruction reads"
            );
            let node = ExchangeNode::instruction_read(turn.id(), read.clone());
            if !record.has_content_node(node.id()) {
                record.append_content_node(node);
            }
        }
        ReadEvidence::Skills(reads) => {
            let id = turn.id().to_owned();
            for read in reads {
                let node = ExchangeNode::skill_read(&id, read.clone());
                if !record.has_content_node(node.id()) {
                    record.append_content_node(node);
                }
            }
        }
    }
    if record.source_node_count() == source_start {
        return Ok(ExchangeChange::Unchanged);
    }
    record.metrics.observe_elapsed(record.elapsed(now_ms));
    match save(record, source_start) {
        Ok(true) => Ok(ExchangeChange::Read {
            turn: address.clone(),
            source_start,
        }),
        rejected => {
            record.restore_read_rows(source_start);
            record.restore_message_entry_settlement(entry);
            record.metrics.observed_elapsed_ms = previous_elapsed;
            rejected?;
            crate::error::bail!("read rows lost their addressed owner")
        }
    }
}

/// Commit an addressed metadata change before its owner updates runtime state.
pub(super) fn apply_metadata<E: From<crate::error::ExchangeError>>(
    record: &mut Exchange,
    address: &TurnAddress,
    event: &TurnEvent,
    now_ms: i64,
    save: impl FnOnce(&Exchange, &TurnMetadataEdit) -> Result<(), E>,
) -> Result<ExchangeChange, E> {
    let Some(turn) = record.turn_by_address(address) else {
        return Ok(ExchangeChange::Unchanged);
    };
    let Some(change) =
        TurnMetadataChange::prepare(turn.state(), turn.resolved_model(), turn.errors(), event)?
    else {
        return Ok(ExchangeChange::Unchanged);
    };
    let edit = TurnMetadataEdit {
        address: address.clone(),
        state: turn.state(),
        elapsed_ms: record.elapsed(now_ms),
        change,
    };
    let previous_elapsed = record.metrics.observed_elapsed_ms;
    ensure!(
        record.project_turn_metadata(&edit),
        "turn metadata predecessor changed"
    );
    if let Err(error) = save(record, &edit) {
        record.restore_turn_metadata(&edit, previous_elapsed);
        return Err(error);
    }
    Ok(ExchangeChange::Metadata(edit))
}

/// Apply a usage revision once to its original turn and the exchange ledger.
pub(super) fn apply_usage(
    record: &mut Exchange,
    address: &TurnAddress,
    report: &TurnUsageReport,
    now_ms: i64,
) -> Result<ExchangeChange> {
    if !record.has_turn(address) {
        return Ok(ExchangeChange::Unchanged);
    }
    let Some(usage) = record.metrics.prepare_usage_report(address, report)? else {
        return Ok(ExchangeChange::Unchanged);
    };
    ensure!(
        record.project_usage(usage.clone(), record.elapsed(now_ms)),
        "usage update lost its resident predecessor"
    );
    Ok(ExchangeChange::Usage(usage))
}

/// Apply terminal evidence and prepared steering only after its original owner commits.
pub(super) fn apply_terminal<E: From<crate::error::ExchangeError>>(
    record: &mut Exchange,
    address: &TurnAddress,
    completed: &CompletedTurn,
    now_ms: i64,
    policy: TerminalCompactionPolicy,
    save: impl FnOnce(&Exchange, &TerminalTurn) -> Result<Option<Vec<PreparedInput>>, E>,
) -> Result<ExchangeChange, E> {
    let Some(terminal) =
        record.prepare_terminal_turn_with_compactions(address, completed, now_ms, policy)?
    else {
        return Ok(ExchangeChange::Unchanged);
    };
    ensure!(
        record.can_apply_terminal_turn(&terminal),
        "terminal predecessor changed"
    );
    let Some(steering) = save(record, &terminal)? else {
        return Ok(ExchangeChange::Unchanged);
    };
    record.apply_terminal_turn(&terminal);
    for input in steering {
        record.apply_prepared_input(input);
    }
    Ok(ExchangeChange::Terminal(Box::new(terminal)))
}
