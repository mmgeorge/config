//! Apply queued settings or pause an existing exchange before dispatch.

use tokio::sync::OwnedSemaphorePermit;

use crate::session::{
    EditorUpdate, InputRequest, Session,
    command::SessionConfigurationPatch,
    error::OperationError,
    input::{InputKind, submissions::InputAbandonment},
    provider::ProviderReadGuard,
    services::SessionServices,
    settings::settings_error,
    turn_change::{Change, Changed, TurnChange},
    turn_stop::{PAUSE, StopEvent, TurnStatus, TurnStop},
    updates::{self, SessionUpdateStream},
};

use super::queued_input::QueuedInput;

/// Hold the command and provider leases until the session can dispatch this revision.
pub(in crate::session) struct InputClaim {
    pub(super) provider: ProviderReadGuard,
    pub(super) permit: OwnedSemaphorePermit,
    pub(super) settings: Option<SessionConfigurationPatch>,
}

/// What follows the last editor updates from a settings change or compaction.
pub(super) enum PreparedInput {
    Send,
    Applied,
    Resume(Box<InputRequest>, SessionUpdateStream),
    Abandon(InputAbandonment),
}

pub(super) struct Preparation {
    pub(super) change: TurnChange,
    prepared: Option<PreparedInput>,
}

impl Preparation {
    pub(super) fn start(input: &QueuedInput, claim: InputClaim) -> Self {
        let action = match claim.settings {
            Some(settings) => Change::Settings(Box::new(settings)),
            None if input.message.kind == InputKind::Compact => Change::Compact,
            None => Change::Pause(PAUSE),
        };
        let mut change = TurnChange::new(TurnStop::for_input(input.input.clone()));
        change.then(action);
        change.provider = Some(claim.provider);
        change.permit = Some(claim.permit);
        Self { change, prepared: None }
    }

    pub(super) async fn next(&mut self, status: TurnStatus) -> StopEvent {
        if self.prepared.is_some() {
            return StopEvent::Ready;
        }
        self.change.next(status).await
    }

    pub(super) fn update(
        &mut self,
        input: &QueuedInput,
        event: StopEvent,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
        events: &mut Vec<EditorUpdate>,
        closing: bool,
    ) -> Result<Option<PreparedInput>, OperationError> {
        if let Some(prepared) = self.prepared.take() {
            return Ok(Some(prepared));
        }
        match self.change.update(event, status, live, services, events, closing)? {
            None => {}
            Some(Changed::Closing) => return Ok(Some(PreparedInput::Abandon(InputAbandonment::ReturnToQueue))),
            Some(Changed::Paused) => return Ok(Some(PreparedInput::Send)),
            Some(Changed::Settings) => self.after_settings(input, live).map_err(settings_error)?,
            Some(Changed::Compacted(result)) => {
                result?;
                self.prepared = Some(self.continue_exchange(live, closing)?);
            }
        }
        Ok(None)
    }

    fn after_settings(&mut self, input: &QueuedInput, live: &mut Session) -> Result<(), OperationError> {
        self.change.stop.remove_limit();
        let mut updates = Vec::new();
        crate::session::provider_settings::finish_configuration(live, None, None, None, &mut updates).map_err(OperationError::Domain)?;
        self.change.stop.send_updates(updates);
        if input.message.kind == InputKind::Compact {
            self.change.then(Change::Compact);
        } else if !input.has_content() {
            self.prepared = Some(PreparedInput::Applied);
        } else if input.steering || self.change.stop.began() {
            self.prepared = Some(PreparedInput::Send);
        } else {
            self.change.then(Change::Pause(PAUSE));
        }
        Ok(())
    }

    fn continue_exchange(&mut self, live: &mut Session, closing: bool) -> Result<PreparedInput, OperationError> {
        let exchange = self.change.exchange.as_ref();
        let mut updates = Vec::new();
        let prompt = crate::session::provider_settings::finish_configuration(live, None, exchange, None, &mut updates).map_err(OperationError::Domain)?;
        self.change.stop.send_updates(updates);
        let (false, Some(prompt), Some(exchange)) = (closing, prompt, exchange) else {
            return Ok(PreparedInput::Applied);
        };
        let (sink, stream) = updates::channel();
        let request = crate::session::exchange::start::resume::resume_prompt(live, exchange, prompt, None, sink).map_err(OperationError::Domain)?;
        Ok(match request {
            Some(request) => PreparedInput::Resume(Box::new(request), stream),
            None => PreparedInput::Applied,
        })
    }
}
