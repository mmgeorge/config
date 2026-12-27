use crate::error::Result;
use crate::history::HistoryStore;
use forge_exchange::ThreadUsageBaseline;
pub(in crate::history) use forge_history::usage::{
    SessionTokenSpend, UsageTurn, commit_turn_usage, retain_baseline,
};

/// Sum committed token expenditure for the root and its managed descendants.
pub(crate) fn session_spend(store: &HistoryStore, root: &str) -> Result<SessionTokenSpend> {
    let mut spend = SessionTokenSpend::default();
    turns(store, root, false, |turn| {
        spend.add(
            turn.profile.is_some(),
            [turn.breakdown[0], turn.breakdown[1]],
        );
        Ok(())
    })?;
    Ok(spend)
}

/// Read usage-bearing turns and their original session identities from one snapshot.
pub(crate) fn turns(
    store: &HistoryStore,
    root: &str,
    include_model: bool,
    mut add: impl FnMut(UsageTurn<'_>) -> Result<()>,
) -> Result<()> {
    store.read_snapshot(|| {
        forge_history::usage::usage_turns(&store.connection, root, include_model, |turn| {
            add(turn).map_err(forge_history::StorageError::from)
        })
        .map_err(crate::HarnessError::from)
    })
}
/// Load the latest visible cumulative baseline once when an owner attaches or rewinds.
pub(crate) fn following_session_metrics(
    store: &HistoryStore,
    session_id: &str,
) -> Result<Option<(String, Vec<ThreadUsageBaseline>)>> {
    store.read_snapshot(|| {
        forge_history::usage::following_session_metrics(&store.connection, session_id)
            .map_err(crate::HarnessError::from)
    })
}

#[cfg(test)]
mod tests;
