//! Retain terminal turn evidence and settle the remaining foreground items.

use super::messages::finish_message;
use super::tools::finish_tool;
use super::{
    CodexNormalization, NativeItemKind, NativeItemLifetime, Result, observation_warning,
    protocol_error, terminal_outcome,
};
use crate::events::decode::{NativeAddress, NativeField, Observation};
use forge_provider_api::{AdapterActivity, MessageOutcome, ToolOutcome, TurnAddress};
use forge_provider_runtime::error::now_ms;
use std::collections::hash_map::Entry;

/// Retain the first turn outcome and close its foreground items.
pub(super) fn turn_end(
    state: &mut CodexNormalization,
    params: &NativeAddress<'_>,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let turn = params
        .nested
        .as_ref()
        .ok_or_else(|| protocol_error("turn completion omitted its terminal payload"))?;
    let failure = match &turn.error {
        Some(Observation::Known(failure)) => Some(failure),
        _ => None,
    };
    if failure.is_some_and(|failure| matches!(failure.message, NativeField::Invalid(_))) {
        events.push(observation_warning(
            address,
            "Codex reported a malformed failure message. Omitted the message.",
        ));
    }
    let outcome = terminal_outcome(turn, failure);
    match state.terminal.entry(address.turn_id.clone()) {
        Entry::Vacant(entry) => {
            entry.insert((outcome, now_ms()));
        }
        Entry::Occupied(mut entry) if entry.get().0 != outcome => {
            entry.get_mut().0 = forge_provider_api::turn::TurnOutcome::Unknown;
            tracing::warn!("Codex reported conflicting terminal turn outcomes");
            return Ok(());
        }
        Entry::Occupied(_) => return Ok(()),
    }
    // Codex 0.164 keeps unified_exec_manager in Session after normal TurnComplete;
    // only its exit watcher emits command completion. A known started process with
    // no command-end at this ordered boundary therefore retains an independent lifetime.
    if matches!(
        outcome,
        forge_provider_api::turn::TurnOutcome::Completed { .. }
            | forge_provider_api::turn::TurnOutcome::Unknown
    ) {
        for ((turn, _, _), item) in &mut state.items {
            if turn == &address.turn_id
                && item.completed.is_none()
                && matches!(item.lifetime, NativeItemLifetime::UnifiedExec { .. })
            {
                events.push(item.background(address));
            }
        }
    }
    for ((turn, _, _), item) in &mut state.items {
        if turn != &address.turn_id
            || item.completed.is_some()
            || item.lifetime == NativeItemLifetime::Background
        {
            continue;
        }
        // Native interruption closes the foreground interaction. Codex owns any
        // command process that outlives it.
        if !matches!(outcome, forge_provider_api::turn::TurnOutcome::Interrupted)
            && matches!(
                item.lifetime,
                NativeItemLifetime::UnifiedExec { .. }
                    | NativeItemLifetime::UnobservableProcess
            )
        {
            state.unresolved_commands.insert(address.turn_id.clone());
            continue;
        }
        match item.kind {
            NativeItemKind::UserMessage
            | NativeItemKind::AgentMessage(_)
            | NativeItemKind::Reasoning => {
                events.push(finish_message(address, item, MessageOutcome::Interrupted));
            }
            NativeItemKind::Tool(_) => {
                events.push(finish_tool(
                    address,
                    item,
                    if matches!(outcome, forge_provider_api::turn::TurnOutcome::Interrupted) {
                        ToolOutcome::Interrupted
                    } else {
                        ToolOutcome::Unknown
                    },
                    None,
                    None,
                ));
            }
        }
    }
    Ok(())
}
