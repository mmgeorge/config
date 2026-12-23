//! Forward automatic completion-check intent to the session's exchange owner.

use super::*;

/// Wait for owner-controlled completion checks without retaining the broker or transition authority.
pub(super) async fn drive(
    controller: &SessionControl,
    broker: MutexGuard<'_, HarnessBroker>,
    request: Request,
    sink: crate::session::state::publication::SessionUpdateSink,
) -> crate::session::state::DispatchResult {
    let sender = controller.observer.check_owner_sender();
    drop(broker);
    let result = async {
        let outcome = sender?.complete().await?;
        sink.flush().await?;
        Ok::<_, crate::error::HarnessError>(crate::session::state::DispatchResult {
            response: Response::success(request.id, outcome.value)?,
            event: outcome.events,
        })
    }
    .await;
    result.unwrap_or_else(|error| crate::session::state::DispatchResult {
        response: Response::failure(
            request.id,
            "request_failed",
            crate::history::error_message(&error),
        ),
        event: Vec::new(),
    })
}
