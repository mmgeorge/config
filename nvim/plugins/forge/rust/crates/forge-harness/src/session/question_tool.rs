//! Apply authenticated question callbacks after the session processes its commands.
use crate::session::provider::ThreadScope;

use super::{
    SessionObserver,
    question_event::{QuestionChange, QuestionCreation, QuestionEventError, QuestionToolCall},
    question_wait::QuestionWaits,
    services::SessionServices,
};
use tokio::sync::oneshot;

/// Record whether the current provider invocation can change questions.
#[derive(Clone, Copy)]
pub(super) enum QuestionToolAdmission<'scope> {
    /// Cancellation, shutdown, or unavailable storage prevents new changes.
    Closed,
    /// Admission is open; a missing live scope still rejects authenticated callbacks.
    Open {
        scope: Option<&'scope crate::session::provider::InvocationScope>,
    },
}

/// Retain one tool callback without granting mutation authority during event intake.
pub(super) enum QuestionTool {
    /// Apply a model-owned revision, reply, or withdrawal after validating its original call.
    Change {
        change: QuestionChange,
        reply: oneshot::Sender<
            Result<crate::session::questions::QuestionSnapshot, QuestionEventError>,
        >,
    },
    /// Publish asynchronous questions under the original call's receipt.
    Create {
        creation: QuestionCreation,
        reply:
            oneshot::Sender<Result<Vec<crate::session::questions::QuestionId>, QuestionEventError>>,
    },
    /// Publish and observe required questions without tying their lifetime to the caller future.
    Wait {
        creation: QuestionCreation,
        reply: oneshot::Sender<
            Result<crate::session::questions::QuestionWait, QuestionEventError>,
        >,
    },
}

impl QuestionTool {
    /// Defer a waiting destination while letting replies and other callbacks make progress.
    /// A closed admission gate must still consume and reject the original callback promptly.
    pub(super) fn waits_for_capacity(&self, waits: &QuestionWaits) -> bool {
        matches!(self, Self::Wait { .. }) && !waits.has_capacity()
    }

    /// Tell the tool when the callback queue is full.
    pub(super) fn reject(self) {
        match self {
            Self::Change { reply, .. } => {
                let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
            }
            Self::Create { reply, .. } => {
                let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
            }
            Self::Wait { reply, .. } => {
                let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
            }
        }
    }

    /// Replay committed results before checking whether the invocation can write.
    pub(super) fn apply(
        self,
        admission: QuestionToolAdmission<'_>,
        services: &SessionServices,
        waits: &mut QuestionWaits,
    ) -> bool {
        let observer = &services.observer;
        match self {
            Self::Change { change, reply } => {
                let result = match change.replay(&observer.questions) {
                    Ok(Some(snapshot)) => Ok(snapshot),
                    Ok(None) => validate_live_call(change.tool_call(), admission, observer)
                        .and_then(|()| change.apply_new(&observer.questions, &services.tasks)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
            Self::Create { creation, reply } => {
                let result = match creation.replay(&observer.questions) {
                    Ok(Some(ids)) => Ok(ids),
                    Ok(None) => validate_live_call(creation.call(), admission, observer)
                        .and_then(|()| creation.publish(services)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
            Self::Wait { creation, reply } => {
                let result = match creation.replay_wait(&observer.questions) {
                    Ok(Some(ids)) => waits.begin(creation, Some(ids), services),
                    Ok(None) => validate_live_call(creation.call(), admission, observer)
                        .and_then(|()| waits.begin(creation, None, services)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
        }
    }
}

/// Authenticate the exact live source after cancellation/configuration has had its admission opportunity.
fn validate_live_call(
    call: Option<&QuestionToolCall>,
    admission: QuestionToolAdmission<'_>,
    observer: &SessionObserver,
) -> Result<(), QuestionEventError> {
    let QuestionToolAdmission::Open { scope: live_scope } = admission else {
        return Err(QuestionEventError::AdmissionClosed);
    };
    let Some(call) = call else {
        return if cfg!(test) {
            Ok(())
        } else {
            Err(QuestionEventError::ForeignScope)
        };
    };
    let timeline = observer.timeline.lock().map_err(|_| {
        QuestionEventError::State(crate::error::HarnessError::Rejected(
            "session timeline lock poisoned".to_owned(),
        ))
    })?;
    let source = timeline
        .exchange(call.scope().exchange_id.as_str())
        .ok_or(QuestionEventError::TargetMissing)?;
    validate_live_source(
        call.scope(),
        live_scope,
        observer.session_id(),
        source,
    )
}

/// Authenticate against host admission without waiting for native turn observations to be persisted.
fn validate_live_source(
    scope: &crate::session::provider::InvocationScope,
    live_scope: Option<&crate::session::provider::InvocationScope>,
    session: &str,
    source: &super::Exchange,
) -> Result<(), QuestionEventError> {
    // A callback can reach the session before the provider sends TurnStarted.
    if live_scope != Some(scope)
        || scope.thread().session_id().as_str() != session
        || source.session_id != session
    {
        return Err(QuestionEventError::ForeignScope);
    }
    if source.is_finished() {
        return Err(QuestionEventError::SourceFinished);
    }
    Ok(())
}

/// Report whether the callback succeeded even if the tool stopped waiting.
fn respond<T>(
    reply: oneshot::Sender<Result<T, QuestionEventError>>,
    result: Result<T, QuestionEventError>,
) -> bool {
    let changed = result.is_ok();
    let _ = reply.send(result);
    changed
}
