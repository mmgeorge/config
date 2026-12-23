//! Forward automatic completion-check intent to the session's exchange owner.

use super::*;

/// Wait for owner-controlled completion checks without retaining the session state or transition authority.
pub(super) async fn drive(
    controller: &SessionControl,
    id: u64,
) -> crate::session::state::DispatchResult {
    let result = async {
        let outcome = controller.observer.check_owner_sender()?.complete().await?;
        Ok::<_, crate::error::HarnessError>(crate::session::state::DispatchResult {
            response: Response::success(id, outcome.value)?,
            event: outcome.events,
        })
    }
    .await;
    result.unwrap_or_else(|error| crate::session::state::DispatchResult {
        response: Response::failure(id, "request_failed", error.display_message()),
        event: Vec::new(),
    })
}
