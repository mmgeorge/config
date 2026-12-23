//! Serve the check completion RPC with the current session snapshot.

use super::*;

/// Read a settled snapshot using the existing execution gate.
pub(super) async fn drive(
    controller: &SessionControl,
    id: u64,
) -> crate::session::state::DispatchResult {
    let result = async {
        let _execution = controller.execution.clone().acquire_owned().await.map_err(|_| {
            crate::session::checks::owner::CheckOwnerFailure::Unavailable
        })?;
        let (session_state, _) =
            lock_session_state(controller, RuntimeMethod::SessionCheckComplete).await?;
        let snapshot = session_state.check_completion_snapshot()?;
        Ok::<_, crate::error::HarnessError>(Response::success(id, snapshot)?)
    }
    .await;
    crate::session::state::DispatchResult {
        response: result.unwrap_or_else(|error| {
            Response::failure(id, "request_failed", error.display_message())
        }),
        event: Vec::new(),
    }
}
