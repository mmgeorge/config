//! Forward committed foreground publication without owning transitions.

use crate::error::Result;
use crate::session::state::ForegroundSignal;
use forge_protocol::outbound::MessageSender;

use super::publication::SessionPublications;

/// Commit complete notifications and report retention evidence to the exchange owner.
pub(super) async fn forward_signal(
    signal: ForegroundSignal,
    publications: &SessionPublications,
    _message_sink: Option<&MessageSender>,
) -> ForegroundSignal {
    match signal {
        crate::session::state::ForegroundSignal::ObservationPublicationNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::ObservationPublicationDelivered(result)
        }
        crate::session::state::ForegroundSignal::CommandEventsNeedForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(())
            }
            .await;
            crate::session::state::ForegroundSignal::CommandEventsForwarded(result)
        }
        crate::session::state::ForegroundSignal::CommandNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::CommandPublished(result)
        }
        crate::session::state::ForegroundSignal::PermissionNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::PermissionPublished(result)
        }
        crate::session::state::ForegroundSignal::AdmissionEventsNeedForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(())
            }
            .await;
            crate::session::state::ForegroundSignal::AdmissionEventsForwarded(result)
        }
        crate::session::state::ForegroundSignal::FailureAdmissionEventsNeedForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(())
            }
            .await;
            crate::session::state::ForegroundSignal::FailureAdmissionEventsForwarded(result)
        }
        crate::session::state::ForegroundSignal::FailurePublicationNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::FailurePublicationCompleted(result)
        }
        crate::session::state::ForegroundSignal::AutoCompactionNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::AutoCompactionPublished(result)
        }
        crate::session::state::ForegroundSignal::CheckRepairNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::CheckRepairPublished(result)
        }
        crate::session::state::ForegroundSignal::ClarificationNeedsForward { events } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::ClarificationPublished(result)
        }
        crate::session::state::ForegroundSignal::FinalResponseNeedsForward {
            events,
            pinned_diff,
        } => {
            let result = async {
                publications.publish_batch(events)?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::FinalResponsePublished(result, pinned_diff)
        }
        crate::session::state::ForegroundSignal::PlanTerminalNeedsForward { events, receipts } => {
            let result = async {
                publications.publish_batch(events)?;
                receipts.acknowledge()?;
                Ok(Vec::new())
            }
            .await;
            crate::session::state::ForegroundSignal::PlanTerminalPublished(result)
        }
        signal => signal,
    }
}

/// Retain a publication result even when an owned effect panics.
pub(super) async fn run_foreground_job(
    job: crate::session::state::ForegroundJob,
) -> Result<crate::session::state::ForegroundSignal> {
    use futures_util::FutureExt;
    let result = std::panic::AssertUnwindSafe(job.run()).catch_unwind().await;
    result.unwrap_or_else(|_| {
        Err(crate::error::HarnessError::Rejected(
            "foreground effect task panicked".to_owned(),
        ))
    })
}
