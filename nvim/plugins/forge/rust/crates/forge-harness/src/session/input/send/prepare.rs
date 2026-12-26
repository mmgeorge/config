//! Get queued input ready to send: apply its settings, pause the turn and read its attachments.

use std::sync::Arc;
use std::time::Duration;

use tokio::sync::OwnedSemaphorePermit;

use crate::attachment::InputAttachment;
use crate::session::command::{CommandError, SessionConfigurationPatch};
use crate::session::compaction::{check_compaction, compact_context};
use crate::session::failure::{OperationError, StopError};
use crate::session::input::submissions::InputAbandonment;
use crate::session::provider::{ExchangeId, ProviderReadGuard};
use crate::session::settings::{
    check_settings, required_stop, save_settings, send_settings, settings_error,
};
use crate::session::turn_stop::{
    CommandPermit, PAUSE, SessionLocks, StopOutcome, StopPurpose, StopSteps, stop_turn,
};
use crate::session::updates::{self, SessionUpdateStream};
use crate::session::{InputRequest, input::InputKind};

use super::queued_input::QueuedInput;

/// What the session loop does with an input once its settings are applied.
pub(in crate::session) enum PreparedInput {
    Send {
        attachments: Vec<InputAttachment>,
        provider: ProviderReadGuard,
        /// Keeps other commands out until the send is recorded. A paused turn holds it instead.
        _permit: Option<OwnedSemaphorePermit>,
    },
    /// The input only changed settings or compacted the context.
    Applied,
    /// The exchange that compaction paused continues with this turn.
    Resume(Box<InputRequest>, SessionUpdateStream),
    Abandon(InputAbandonment),
}

/// Prepare one input. Return it to the queue if the session starts closing first.
pub(super) async fn prepare_input(
    steps: StopSteps,
    locks: SessionLocks,
    input: Arc<QueuedInput>,
    settings: Option<SessionConfigurationPatch>,
    permit: OwnedSemaphorePermit,
) -> Result<PreparedInput, OperationError> {
    let provider = locks.read_provider().await;
    let queued = input.clone();
    let interruption = steps
        .apply(move |scope| queued.interruption(scope.services, scope.session_closing))
        .await?;
    if let Some(reason) = interruption {
        return Ok(PreparedInput::Abandon(reason));
    }
    let preparation = Preparation {
        steps,
        provider,
        permit: Some(permit),
        paused: None,
    };
    match preparation.run(&input, settings).await {
        Err(Interrupted::Closing) => Ok(PreparedInput::Abandon(InputAbandonment::ReturnToQueue)),
        Err(Interrupted::Failed(error)) => Err(error),
        Ok(prepared) => Ok(prepared),
    }
}

struct Preparation {
    steps: StopSteps,
    provider: ProviderReadGuard,
    permit: Option<OwnedSemaphorePermit>,
    /// Set once the turn has stopped, with the exchange that can continue.
    paused: Option<Option<ExchangeId>>,
}

enum Interrupted {
    /// The session is closing, so the input waits for the next one.
    Closing,
    Failed(OperationError),
}

impl From<OperationError> for Interrupted {
    fn from(error: OperationError) -> Self {
        Self::Failed(error)
    }
}

impl From<StopError> for Interrupted {
    fn from(error: StopError) -> Self {
        Self::Failed(error.into())
    }
}

impl Preparation {
    async fn run(
        mut self,
        input: &QueuedInput,
        settings: Option<SessionConfigurationPatch>,
    ) -> Result<PreparedInput, Interrupted> {
        if let Some(patch) = settings {
            self.change_settings(&patch).await?;
        }
        if matches!(input.message.kind, InputKind::Compact) {
            return self.compact().await;
        }
        if !input.has_content() {
            return Ok(PreparedInput::Applied);
        }
        self.require_open_session().await?;
        if !input.steering {
            self.pause(PAUSE).await?;
        }
        let workspace = self
            .steps
            .apply(|scope| Ok(scope.services.view.input.workspace().to_owned()))
            .await?;
        let attachments = input.message.attachments.clone();
        let attachments = crate::attachment::resolve_selections(&workspace, attachments)
            .map_err(|error| error.context(CommandError::AttachmentUnavailable))
            .map_err(OperationError::Validation)?;
        self.require_open_session().await?;
        Ok(PreparedInput::Send {
            attachments,
            provider: self.provider,
            _permit: self.permit,
        })
    }

    async fn change_settings(
        &mut self,
        patch: &SessionConfigurationPatch,
    ) -> Result<(), Interrupted> {
        self.require_open_session().await?;
        self.steps
            .apply(|scope| {
                scope.limit_work(Duration::from_secs(30), || OperationError::JobDeadline);
                Ok(())
            })
            .await?;
        let mut settings = check_settings(&self.steps, patch)
            .await
            .map_err(settings_error)?;
        if let Some(purpose) = required_stop(&settings) {
            self.pause(purpose).await?;
            // The turn can have changed the session before it stopped.
            settings = check_settings(&self.steps, patch)
                .await
                .map_err(settings_error)?;
        }
        self.require_open_session().await?;
        let sent = send_settings(&self.steps, settings)
            .await
            .map_err(settings_error)?;
        let saved = self.steps.apply(move |scope| {
            save_settings(scope, sent)?;
            scope.remove_limit();
            let mut updates = Vec::new();
            scope
                .live
                .finish_configuration(None, None, None, &mut updates)
                .map_err(OperationError::Domain)?;
            scope.send_updates(updates);
            Ok(())
        });
        saved.await.map_err(settings_error)?;
        Ok(())
    }

    async fn compact(mut self) -> Result<PreparedInput, Interrupted> {
        self.require_open_session().await?;
        self.steps.apply(check_compaction).await?;
        self.pause(PAUSE).await?;
        let exchange = self.paused.flatten();
        let compacted = compact_context(&self.steps, exchange.clone()).await?;
        compacted.map_err(OperationError::from)?;
        let resume = self.steps.apply(move |scope| {
            scope.remove_limit();
            let mut updates = Vec::new();
            let prompt = scope
                .live
                .finish_configuration(None, exchange.as_ref(), None, &mut updates)
                .map_err(OperationError::Domain)?;
            scope.send_updates(updates);
            let (false, Some(prompt), Some(exchange)) = (scope.session_closing, prompt, exchange)
            else {
                return Ok(None);
            };
            let (sink, stream) = updates::channel();
            let request = scope
                .live
                .resume_prompt(&exchange, prompt, None, sink)
                .map_err(OperationError::Domain)?;
            Ok(request.map(|request| (request, stream)))
        });
        Ok(match resume.await? {
            Some((request, updates)) => PreparedInput::Resume(Box::new(request), updates),
            None => PreparedInput::Applied,
        })
    }

    /// Stop the turn unless this input already did.
    async fn pause(&mut self, purpose: StopPurpose) -> Result<(), Interrupted> {
        if self.paused.is_none() {
            let permit = CommandPermit::Held(self.permit.take());
            let provider = Some(self.provider.clone());
            let stopped = stop_turn(&self.steps, purpose, permit, provider).await?;
            let StopOutcome::Paused { exchange } = stopped else {
                unreachable!("queued input only pauses a turn")
            };
            self.paused = Some(exchange);
        }
        self.require_open_session().await
    }

    async fn require_open_session(&self) -> Result<(), Interrupted> {
        let closing = self.steps.apply(|scope| Ok(scope.session_closing)).await?;
        if closing {
            return Err(Interrupted::Closing);
        }
        Ok(())
    }
}
