//! Apply authenticated question callbacks after the session processes its commands.
use crate::session::provider::ThreadScope;

use super::{
    SessionView,
    question_event::{QuestionCreation, QuestionEventError, QuestionTool, QuestionToolCall},
    questions::QuestionWaits,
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

impl QuestionTool {
    /// Defer a waiting destination while letting replies and other callbacks make progress.
    /// A closed admission gate must still consume and reject the original callback promptly.
    pub(super) fn waits_for_capacity(&self, waits: &QuestionWaits) -> bool {
        matches!(self, Self::Wait { .. }) && !waits.has_capacity()
    }

    /// Reject a callback before executing it.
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
        let view = &services.view;
        match self {
            Self::Change { change, reply } => {
                let result = match change.replay(&view.questions) {
                    Ok(Some(snapshot)) => Ok(snapshot),
                    Ok(None) => validate_live_call(change.tool_call(), admission, view)
                        .and_then(|()| change.apply_new(&view.questions, &services.tasks)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
            Self::Create {
                mut creation,
                reply,
            } => {
                let result = match creation.replay(&view.questions) {
                    Ok(Some(ids)) => Ok(ids),
                    Ok(None) => validate_live_call(creation.call(), admission, view)
                        .and_then(|()| validate_creation(&mut creation, services))
                        .and_then(|()| creation.publish(&view.questions)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
            Self::Wait { creation, reply } => {
                let result = match creation.replay_wait(&view.questions) {
                    Ok(Some(ids)) => register_wait(waits, creation, Some(ids), services),
                    Ok(None) => validate_live_call(creation.call(), admission, view)
                        .and_then(|()| register_wait(waits, creation, None, services)),
                    Err(error) => Err(error),
                };
                respond(reply, result)
            }
        }
    }
}

fn register_wait(
    waits: &mut QuestionWaits,
    mut creation: QuestionCreation,
    existing: Option<Vec<super::questions::QuestionId>>,
    services: &SessionServices,
) -> Result<super::questions::QuestionWait, QuestionEventError> {
    waits.check_registration()?;
    let questions = &services.view.questions;
    let local = match existing {
        Some(ids) => questions
            .register_tool_wait(ids)
            .map_err(QuestionEventError::State)?,
        None => {
            validate_creation(&mut creation, services)?;
            creation.prepare_wait(questions)?
        }
    };
    Ok(waits.register(local))
}

fn validate_creation(
    creation: &mut QuestionCreation,
    services: &SessionServices,
) -> Result<(), QuestionEventError> {
    creation.validate_task(&services.tasks)?;
    let view = &services.view;
    let timeline = view.timeline.lock().map_err(|_| {
        QuestionEventError::State(crate::error::HarnessError::Rejected(
            "session timeline lock poisoned".to_owned(),
        ))
    })?;
    let source = timeline
        .exchange(creation.exchange_id().as_str())
        .ok_or(QuestionEventError::TargetMissing)?;
    creation.validate_source(source, view.session_id())
}

/// Authenticate the exact live source after cancellation/configuration has had its admission opportunity.
fn validate_live_call(
    call: Option<&QuestionToolCall>,
    admission: QuestionToolAdmission<'_>,
    view: &SessionView,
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
    let timeline = view.timeline.lock().map_err(|_| {
        QuestionEventError::State(crate::error::HarnessError::Rejected(
            "session timeline lock poisoned".to_owned(),
        ))
    })?;
    let source = timeline
        .exchange(call.scope().exchange_id.as_str())
        .ok_or(QuestionEventError::TargetMissing)?;
    validate_live_source(call.scope(), live_scope, view.session_id(), source)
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
