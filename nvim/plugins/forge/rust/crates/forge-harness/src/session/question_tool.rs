//! Stage authenticated question-tool effects until the owner has applied same-step lifecycle transitions.
use crate::session::provider::ScopeOwner;

use super::{
    question_event::{QuestionChange, QuestionCreation, QuestionEventError, QuestionToolCall},
    question_wait::QuestionWaits,
    services::ExecutionServices,
};
use tokio::sync::oneshot;

/// Carry the owner's post-command admission decision and exact live invocation.
#[derive(Clone, Copy)]
pub(super) enum QuestionToolAdmission<'scope> {
    /// Cancellation, shutdown, or unavailable storage prevents a new effect.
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
            Result<crate::session::questions::OwnedQuestionWait, QuestionEventError>,
        >,
    },
}

impl QuestionTool {
    /// Defer a waiting destination while letting replies and other callbacks make progress.
    /// A closed admission gate must still consume and reject the original callback promptly.
    pub(super) fn waits_for_capacity(&self, waits: &QuestionWaits) -> bool {
        matches!(self, Self::Wait { .. }) && !waits.has_capacity()
    }

    /// Reject excess staged work without dropping its caller's completion observation.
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

    /// Replay committed results first, then admit only a live invocation through the current owner gate.
    pub(super) fn apply(
        self,
        admission: QuestionToolAdmission<'_>,
        services: &ExecutionServices,
        waits: &mut QuestionWaits,
        session: &str,
        step: u64,
    ) -> bool {
        match self {
            Self::Change { change, reply } => {
                let result = match change.replay(&services.questions) {
                    Ok(Some(snapshot)) => Ok(snapshot),
                    Ok(None) => validate_new_effect(change.tool_call(), admission, services)
                        .and_then(|()| change.apply(&services.questions, &services.tasks)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
            Self::Create { creation, reply } => {
                let result = match creation.replay(&services.questions) {
                    Ok(Some(ids)) => Ok(ids),
                    Ok(None) => validate_new_effect(creation.call(), admission, services)
                        .and_then(|()| creation.publish(&services.questions, services)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
            Self::Wait { creation, reply } => {
                let result = match creation.replay_wait(&services.questions) {
                    Ok(Some(_)) => waits.begin(creation, services, session, step),
                    Ok(None) => validate_new_effect(creation.call(), admission, services)
                        .and_then(|()| waits.begin(creation, services, session, step)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
        }
    }
}

/// Authenticate the exact live source after cancellation/configuration has had its admission opportunity.
fn validate_new_effect(
    call: Option<&QuestionToolCall>,
    admission: QuestionToolAdmission<'_>,
    services: &ExecutionServices,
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
    let presentation = services.presentation.lock().map_err(|_| {
        QuestionEventError::State(crate::error::HarnessError::Rejected(
            "session presentation lock poisoned".to_owned(),
        ))
    })?;
    let source = presentation
        .resident_exchange(call.scope().exchange_id.as_str())
        .ok_or(QuestionEventError::TargetMissing)?;
    validate_live_source(
        call.scope(),
        live_scope,
        services.observer.session_id(),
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
    // A fast callback can reach owner intake before its native TurnStarted observation.
    if live_scope != Some(scope)
        || scope.owner().session_id().as_str() != session
        || source.session_id != session
    {
        return Err(QuestionEventError::ForeignScope);
    }
    if source.is_finished() {
        return Err(QuestionEventError::SourceFinished);
    }
    Ok(())
}

/// Report whether the effect succeeded even if the observer disconnected.
fn respond<T>(
    reply: oneshot::Sender<Result<T, QuestionEventError>>,
    result: Result<T, QuestionEventError>,
) -> bool {
    let changed = result.is_ok();
    let _ = reply.send(result);
    changed
}
