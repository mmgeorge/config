//! Supply live ownership when reading discussions from saved thread rows.
use super::HistoryStore;
use crate::error::Result;
use forge_exchange::ExchangeState;
use forge_history::thread;
pub use forge_history::thread::Reservation;
pub(crate) use forge_history::thread::ThreadExchange;
pub(crate) use forge_history::thread::reserve;

fn live_view_inputs(store: &HistoryStore) -> Vec<(String, String)> {
    super::writer::HistoryWriter::started(&store.data_root)
        .map(|writer| writer.pending_view_inputs())
        .unwrap_or_default()
}

/// Check whether the fork has a confirmed opening queued or in visible history.
pub(crate) fn has_opening(store: &HistoryStore, fork_session_id: &str) -> Result<bool> {
    thread::thread_has_opening(&store.connection, fork_session_id, &live_view_inputs(store))
        .map_err(crate::HarnessError::from)
}
/// Check that a retried opening addresses the original fork reservation.
pub(crate) fn matches_reservation(
    store: &HistoryStore,
    fork_session_id: &str,
    origin_session_id: Option<&str>,
    reservation: &Reservation,
) -> Result<bool> {
    thread::thread_matches_reservation(
        &store.connection,
        fork_session_id,
        origin_session_id,
        reservation,
    )
    .map_err(crate::HarnessError::from)
}
/// Read opening prompts and selected responses in one statement snapshot.
pub(crate) fn exchange_list(
    store: &HistoryStore,
    session_id: &str,
    active: Option<(&str, ExchangeState)>,
    request: crate::protocol::thread::ListThreadExchanges,
) -> Result<Vec<ThreadExchange>> {
    crate::error::ensure!(
        request.exchange_id.is_none() || request.input_id.is_some(),
        "an exchange selector requires its review input"
    );
    let selection = if let Some(input_id) = request.input_id.as_deref() {
        thread::ExchangeSelection::Review {
            input_id,
            exchange_id: request.exchange_id.as_deref(),
        }
    } else {
        thread::ExchangeSelection::Discussion
    };
    let detached = active.is_none() && !super::session_lease::session_locked(store, session_id)?;
    thread::thread_exchange_select(
        &store.connection,
        session_id,
        active,
        request.include_handoff,
        detached,
        selection,
    )
    .map_err(crate::HarnessError::from)
}
