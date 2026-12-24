//! Apply a send result to its native receipt and publish its final updates.

use std::sync::Arc;

use forge_protocol::{contract::SessionEventName, message::SessionEvent};

use crate::session::{
    Session,
    failure::OperationError,
    notification::{Notification, ProviderDiagnostic},
    provider::{
        ProviderError,
        submission::{Submission, SubmissionStatus},
    },
    services::SessionServices,
};

use super::{
    InputDestination,
    progress::InputSendProgress,
    super::submissions::{InputOutcome, InputSubmissions, InputSendResult},
};

/// Hold send results until the session can apply the receipt and publish the outcome.
pub(super) struct SendSettlement {
    pub(super) submission: Arc<Submission>,
    pub(super) result: InputSendResult,
    pub(super) events: Vec<SessionEvent>,
    pub(super) steering_failure: Option<ProviderError>,
}

impl SendSettlement {
    /// Apply the original receipt before publishing task acceptance.
    pub(super) fn apply(
        mut self,
        destination: &InputDestination,
        task_input: bool,
        session: &Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
    ) -> Result<InputSendProgress, OperationError> {
        let record = self.submission.record().map_err(OperationError::Domain)?;
        let unsent_steer = matches!(record.send_state, SubmissionStatus::Prepared)
            && matches!(destination, InputDestination::Steering { target, .. } if !target.is_open());
        // A stopped or unsent steer can settle without a failure notice.
        if let Some(error) = self.steering_failure
            && !record.retired_for_stop()
            && !unsent_steer
        {
            self.events.push(steering_failed(services, &error));
        }
        let input = submissions
            .apply(
                self.submission.receipt_id(),
                InputOutcome::Settled {
                    result: self.result,
                    unsent_steer,
                },
                services,
            )
            .map_err(|error| OperationError::Domain(error.into()))?;
        if matches!(record.send_state, SubmissionStatus::Accepted { .. })
            && task_input
            && let Some(event) = task_accepted(session, services)
        {
            self.events.push(event);
        }
        Ok(InputSendProgress::Finished {
            events: self.events,
            input,
            reply: None,
        })
    }
}

fn steering_failed(services: &SessionServices, error: &ProviderError) -> SessionEvent {
    SessionEvent::new(
        services.observer.session_id().into(),
        SessionEventName::ProviderEvent,
        ProviderDiagnostic {
            code: Some("input_steering_failed"),
            text: &error.to_string(),
            data: None,
        },
    )
    .expect("provider diagnostic is serializable")
}

fn task_accepted(session: &Session, services: &SessionServices) -> Option<SessionEvent> {
    let snapshot = match services.observer.publish_live(session) {
        Ok(snapshot) => snapshot,
        Err(error) => {
            tracing::warn!(%error, "failed to publish accepted task input");
            return None;
        }
    };
    Some(
        SessionEvent::new(
            services.observer.session_id().into(),
            SessionEventName::SessionChanged,
            Notification::Session { snapshot: &snapshot },
        )
        .expect("session notification is serializable"),
    )
}
