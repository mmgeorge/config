//! Read a continued chat's source lineage into a `<handoff>`.
//!
//! A continued chat is a fork whose provider differs from its parent's, saved as a `Ready` fork
//! whose source turn bounds the history it inherits, like every other fork. The handoff stays
//! owed until the chat's own history holds a visible turn that started, which means the new
//! provider accepted a prompt that carried it. A rewind that removes every such turn makes it
//! owed again, matching the provider's rolled-back conversation.
//!
//! Every read here uses entity tables and never `session_event`, so building a handoff keeps the
//! saved-history hydration rule.
use super::{check::CheckOwner, fork_lineage};
use forge_harness_storage::continuation::{
    ChildHistory, ContinuationSource, child_history, continuation_source, has_started_turn,
    read_exchange,
};
pub(super) use forge_harness_storage::continuation::{
    source_has_active_check, source_has_open_exchange,
};
#[cfg(test)]
use forge_provider_api::forge::HandoffOpening;
use rusqlite::Connection;
use std::collections::BTreeMap;

use crate::{
    agent::ManagedSpawnHistory,
    checks::{CheckRun, CheckState, completion},
    storage::{SqliteStore, objects::ObjectStore},
};
use anyhow::{Context, Result};
use forge_provider_api::forge::{
    HANDOFF_BYTE_BUDGET, Handoff, HandoffCheck, HandoffCheckState, HandoffEntry, HandoffExchange,
    HandoffRecipient,
};

/// Maximum diagnostics kept for one failed check.
const DIAGNOSTIC_LIMIT: usize = 5;

impl SqliteStore {
    /// Build the handoff a continued chat still owes its new conversation.
    ///
    /// `None` means the session is not a continued chat, or its conversation already received
    /// the handoff.
    pub(crate) fn event_continuation_handoff(&self, session_id: &str) -> Result<Option<Handoff>> {
        self.read_snapshot(|| build_handoff(&self.connection, &self.objects, session_id))
    }

    /// Freeze the visible parent conversation before the child provider starts.
    pub(crate) fn managed_spawn_history(
        &self,
        session_id: &str,
        assigning_exchange: &str,
    ) -> Result<Option<ManagedSpawnHistory>> {
        self.read_snapshot(|| {
            capture_history(
                &self.connection,
                &self.objects,
                session_id,
                assigning_exchange,
            )
        })
    }

    /// Report whether the interactive chat continues on a different provider.
    pub(crate) fn event_is_continuation(&self, session_id: &str) -> Result<bool> {
        Ok(continuation_source(&self.connection, session_id)?.is_some())
    }
}

/// Append only the immediate parent's closed exchanges to its pinned lineage.
fn capture_history(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    assigning_exchange: &str,
) -> Result<Option<ManagedSpawnHistory>> {
    let Some(ChildHistory {
        source,
        history,
        through_session_id,
        through_exchange_id,
    }) = child_history(connection, session_id, assigning_exchange)?
    else {
        return Ok(None);
    };
    Ok(Some(ManagedSpawnHistory {
        through_session_id,
        through_exchange_id,
        handoff: assemble(
            connection,
            objects,
            source,
            history,
            HandoffRecipient::Child,
        )?,
    }))
}

/// Build the handoff on one read snapshot.
fn build_handoff(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
) -> Result<Option<Handoff>> {
    let Some(source) = continuation_source(connection, session_id)? else {
        return Ok(None);
    };
    if has_started_turn(connection, session_id)? {
        return Ok(None);
    }
    let history = fork_lineage::inherited_exchanges(connection, session_id)?;
    assemble(connection, objects, source, history, HandoffRecipient::Chat).map(Some)
}

/// Read the selected entity records and fit them using the recipient's framing.
fn assemble(
    connection: &Connection,
    objects: &ObjectStore,
    source: ContinuationSource,
    history: Vec<(String, i64)>,
    recipient: HandoffRecipient,
) -> Result<Handoff> {
    let mut exchanges = history
        .into_iter()
        .map(|(owner, exchange_id)| read_exchange(connection, objects, &owner, exchange_id))
        .collect::<Result<Vec<_>>>()?;
    for (index, exchange) in exchanges.iter_mut().enumerate() {
        exchange.number = u32::try_from(index + 1).context("handoff has too many exchanges")?;
    }
    let checks = latest_checks(connection, objects, &source.source_session_id, &exchanges)?;
    let mut handoff = Handoff {
        source_session_id: source.source_session_id,
        source_name: source.source_name,
        from_provider: source.from_provider,
        from_model: source.from_model,
        exchanges,
        omitted: Vec::new(),
        checks,
    };
    handoff.fit_for(HANDOFF_BYTE_BUDGET, recipient);
    Ok(handoff)
}

/// Summarize the latest run of each check named in the handoff's exchanges.
///
/// A run is stale when a later exchange in the handoff changed files. Diagnostics come from the
/// run's saved result through `crate::checks::completion::result` and render only for a failed
/// latest run, at most [`DIAGNOSTIC_LIMIT`] of them.
fn latest_checks(
    connection: &Connection,
    objects: &ObjectStore,
    source_session_id: &str,
    exchanges: &[HandoffExchange],
) -> Result<Vec<HandoffCheck>> {
    Ok(summarize_checks(exchanges, |run_id| {
        // A saved run that cannot be read keeps its exchange line but gets no summary, so one
        // damaged result never blocks the handoff.
        match CheckOwner::saved_by_id(connection, objects, run_id, None) {
            Ok(Some(run)) => Some((handoff_state(run.state), diagnostic_lines(&run))),
            Ok(None) => None,
            Err(error) => {
                tracing::warn!(target: "forge::harness", event_name = "handoff.check_unreadable",
                    source_session_id, run_id, error = %format!("{error:#}"),
                    "a handed-off check result could not be read");
                None
            }
        }
    }))
}

/// Keep the latest run of each check name, mark it stale after later file changes, and keep
/// at most [`DIAGNOSTIC_LIMIT`] diagnostics, only for a failed run.
fn summarize_checks(
    exchanges: &[HandoffExchange],
    mut load: impl FnMut(&str) -> Option<(HandoffCheckState, Vec<String>)>,
) -> Vec<HandoffCheck> {
    let mut latest: BTreeMap<&str, (usize, &str)> = BTreeMap::new();
    for (index, exchange) in exchanges.iter().enumerate() {
        for entry in &exchange.entries {
            if let HandoffEntry::CheckResult { name, run_id, .. } = entry {
                latest.insert(name.as_str(), (index, run_id.as_str()));
            }
        }
    }
    let mut checks = Vec::new();
    for (name, (index, run_id)) in latest {
        let Some((state, diagnostics)) = load(run_id) else {
            continue;
        };
        let stale = exchanges[index + 1..]
            .iter()
            .any(|later| !later.changed_files.is_empty());
        let diagnostics = if state == HandoffCheckState::Failed {
            diagnostics.into_iter().take(DIAGNOSTIC_LIMIT).collect()
        } else {
            Vec::new()
        };
        checks.push(HandoffCheck {
            name: name.to_owned(),
            run_id: run_id.to_owned(),
            state,
            stale,
            diagnostics,
        });
    }
    checks
}

fn handoff_state(state: CheckState) -> HandoffCheckState {
    match state {
        CheckState::Passed => HandoffCheckState::Passed,
        CheckState::Failed => HandoffCheckState::Failed,
        CheckState::Interrupted | CheckState::Stopped => HandoffCheckState::Interrupted,
        _ => HandoffCheckState::Blocked,
    }
}

/// Render the first diagnostics of a saved run as `path:line: message` lines.
fn diagnostic_lines(run: &CheckRun) -> Vec<String> {
    let exchange_id = run.owner.exchange_id().unwrap_or_default();
    completion::result(run, exchange_id)
        .checks
        .iter()
        .flat_map(|outcome| outcome.diagnostics.iter())
        .map(|diagnostic| match (&diagnostic.path, diagnostic.line) {
            (Some(path), Some(line)) => format!("{path}:{line}: {}", diagnostic.message),
            (Some(path), None) => format!("{path}: {}", diagnostic.message),
            (None, _) => diagnostic.message.clone(),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Keep only the newest run per check, mark it stale after later file changes, and keep
    /// diagnostics only for a failure, at most five.
    #[test]
    fn handoff_summarizes_latest_checks() -> Result<()> {
        let exchange = |number: u32, run_id: &str, changed: &[&str]| HandoffExchange {
            number,
            opening: HandoffOpening::User,
            entries: vec![HandoffEntry::CheckResult {
                name: "rust-test".into(),
                outcome: "failed".into(),
                run_id: run_id.into(),
            }],
            changed_files: changed.iter().map(|path| (*path).to_owned()).collect(),
        };
        let mut lint = exchange(3, "lint-run", &[]);
        lint.entries = vec![HandoffEntry::CheckResult {
            name: "lint".into(),
            outcome: "passed".into(),
            run_id: "lint-run".into(),
        }];
        let exchanges = [
            exchange(1, "old-run", &[]),
            exchange(2, "new-run", &[]),
            lint,
            HandoffExchange {
                number: 4,
                opening: HandoffOpening::User,
                entries: Vec::new(),
                changed_files: vec!["src/lib.rs".into()],
            },
        ];
        let diagnostics: Vec<String> = (0..7)
            .map(|index| format!("src/lib.rs:{index}: e"))
            .collect();
        let checks = summarize_checks(&exchanges, |run_id| match run_id {
            "new-run" => Some((HandoffCheckState::Failed, diagnostics.clone())),
            "lint-run" => Some((HandoffCheckState::Passed, diagnostics.clone())),
            _ => panic!("loaded a superseded run: {run_id}"),
        });
        assert_eq!(checks.len(), 2);
        let test = checks
            .iter()
            .find(|check| check.name == "rust-test")
            .context("rust-test summary missing")?;
        assert_eq!(test.run_id, "new-run");
        assert!(test.stale);
        assert_eq!(test.diagnostics.len(), DIAGNOSTIC_LIMIT);
        let lint = checks
            .iter()
            .find(|check| check.name == "lint")
            .context("lint summary missing")?;
        assert!(lint.stale);
        assert!(lint.diagnostics.is_empty());
        Ok(())
    }
}
