//! Retain automatic check stages inside the exchange owner between detached job completions.

use super::*;
use crate::session::checks::owner::{
    AutomaticCheckRequest, CheckCompletionOutcome, CheckOwnerFailure,
};

/// Identify a detached automatic-check result without allowing workers to mutate session state.
pub(crate) enum OwnedCheckResult {
    Refresh(Result<Box<check_admission::AutomaticCheckRefreshResult>>),
    Run(Result<Box<check_admission::AutomaticCheckResult>>),
    Published(Result<(CommandReply, Vec<SessionEvent>)>),
}

/// Request the next owner-controlled transition or wait without occupying a caller-command slot.
pub(crate) enum OwnedCheckProgress {
    Pending,
    Revalidate,
    Repair {
        prompt: forge_provider_api::forge::CheckRepair,
        change_owner: String,
    },
    Ready(CheckCompletionOutcome),
    Finished,
}

/// Keep transaction, publication and worker collection ownership together until completion.
pub(crate) struct OwnedCheckCompletion {
    transaction: Option<check_admission::AutomaticCheckTransaction>,
    action: Option<AutomaticCheckAction>,
    worker: Option<tokio::task::JoinHandle<OwnedCheckResult>>,
    reply: Option<
        tokio::sync::oneshot::Sender<
            std::result::Result<CheckCompletionOutcome, CheckOwnerFailure>,
        >,
    >,
    sink: publication::SessionUpdateSink,
    cancellation: Option<check_admission::AutomaticCheckCancellation>,
    stopping: bool,
    failure: Option<crate::error::HarnessError>,
}

impl OwnedCheckCompletion {
    /// Begin automatic completion only after the owner validates execution and resource availability.
    pub(crate) fn start(
        session_state: &mut SessionState,
        request: AutomaticCheckRequest,
        sink: publication::SessionUpdateSink,
    ) -> Result<Self> {
        let (transaction, action) = session_state.begin_check_completion(sink.clone())?;
        Ok(Self {
            transaction,
            action: Some(action),
            worker: None,
            reply: Some(request.reply),
            sink,
            cancellation: None,
            stopping: false,
            failure: None,
        })
    }

    /// Start one detached stage or yield the exact transition that requires foreground ownership.
    pub(crate) fn advance(&mut self, session_id: &str) -> Result<OwnedCheckProgress> {
        if self.worker.is_some() {
            return Ok(OwnedCheckProgress::Pending);
        }
        if self.stopping {
            if let Some(error) = self.failure.take() {
                return Ok(OwnedCheckProgress::Ready(CheckCompletionOutcome {
                    value: CommandReply::Empty,
                    events: vec![
                        SessionEvent::new(
                            session_id.to_owned(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            ProviderErrorEvent {
                                kind: "error",
                                text: format!(
                                    "Automatic checks failed: {}",
                                    crate::session::state::display_error_chain(&error)
                                ),
                            },
                        )
                        .expect("provider error contains only text"),
                    ],
                }));
            }
            self.fail(TurnCancelled.into());
            return Ok(OwnedCheckProgress::Finished);
        }
        let Some(action) = self.action.take() else {
            return Ok(OwnedCheckProgress::Pending);
        };
        match action {
            AutomaticCheckAction::Finish((value, events)) => {
                Ok(OwnedCheckProgress::Ready(CheckCompletionOutcome {
                    value,
                    events,
                }))
            }
            AutomaticCheckAction::Refresh(mut job) => {
                job.publish_to(self.sink.clone());
                self.worker = Some(tokio::spawn(async move {
                    OwnedCheckResult::Refresh(job.run().await.map(Box::new))
                }));
                Ok(OwnedCheckProgress::Pending)
            }
            AutomaticCheckAction::Run(job) => {
                self.cancellation = Some(job.cancellation());
                self.worker = Some(tokio::spawn(async move {
                    OwnedCheckResult::Run(job.run().await.map(Box::new))
                }));
                Ok(OwnedCheckProgress::Pending)
            }
            AutomaticCheckAction::Publish { update, result } => {
                let sink = self.sink.clone();
                self.worker = Some(tokio::spawn(async move {
                    OwnedCheckResult::Published(
                        async {
                            sink.send_wait(*update).await?;
                            Ok(result)
                        }
                        .await,
                    )
                }));
                Ok(OwnedCheckProgress::Pending)
            }
            AutomaticCheckAction::Revalidate => Ok(OwnedCheckProgress::Revalidate),
            AutomaticCheckAction::Repair {
                prompt,
                change_owner,
            } => Ok(OwnedCheckProgress::Repair {
                prompt,
                change_owner,
            }),
        }
    }

    /// Await only the owned worker; the caller must continue servicing provider and command inputs.
    pub(crate) async fn next(&mut self) -> Option<Result<OwnedCheckResult>> {
        let worker = self.worker.as_mut()?;
        let result = worker.await.map_err(crate::error::HarnessError::from);
        self.worker = None;
        Some(result)
    }

    /// Apply a completed worker result synchronously in the owner's update phase.
    pub(crate) fn apply(
        &mut self,
        session_state: &mut SessionState,
        result: OwnedCheckResult,
    ) -> Result<()> {
        if self.stopping {
            return Ok(());
        }
        let transaction = self
            .transaction
            .as_mut()
            .context("automatic check transaction is missing")?;
        self.action = Some(match result {
            OwnedCheckResult::Refresh(result) => {
                let result = *result?;
                match session_state.saved_automatic_check_exchange(transaction)? {
                    Some(exchange) => session_state.apply_automatic_check_refresh(
                        transaction,
                        &exchange,
                        result,
                    )?,
                    None => AutomaticCheckAction::Revalidate,
                }
            }
            OwnedCheckResult::Run(result) => {
                session_state.with_publication_sink(&self.sink, |session_state| {
                    let result = *result?;
                    match session_state.saved_automatic_check_exchange(transaction)? {
                        Some(exchange) => session_state.apply_automatic_check_result(
                            transaction,
                            &exchange,
                            result,
                        ),
                        None => Ok(AutomaticCheckAction::Revalidate),
                    }
                })?
            }
            OwnedCheckResult::Published(result) => AutomaticCheckAction::Finish(result?),
        });
        Ok(())
    }

    /// Revalidate only after the owner has collected reopened execution and committed its settlement.
    pub(crate) fn revalidate(&mut self, session_state: &mut SessionState) -> Result<()> {
        self.action = Some(
            session_state.revalidate_automatic_checks(
                self.transaction
                    .as_mut()
                    .context("automatic check transaction is missing")?,
            )?,
        );
        Ok(())
    }

    /// Apply the owner's completed repair foreground result without spawning a nested caller command.
    pub(crate) fn repaired(
        &mut self,
        session_state: &mut SessionState,
        result: (CommandReply, Vec<SessionEvent>),
    ) -> Result<()> {
        let repair_id = result
            .0
            .exchange_id()
            .context("automatic repair response is missing its exchange")?;
        let exchange = session_state
            .store
            .load_exchange(repair_id)?
            .context("repair exchange disappeared")?;
        self.action = Some(
            session_state.apply_automatic_check_repair(
                self.transaction
                    .as_mut()
                    .context("automatic check transaction is missing")?,
                &exchange,
                result,
            )?,
        );
        Ok(())
    }

    /// Request interruption while retaining any running worker until actual collection.
    pub(crate) fn cancel(&mut self) -> Result<()> {
        self.stopping = true;
        if let Some(cancellation) = &self.cancellation {
            cancellation.cancel()?;
        }
        Ok(())
    }

    /// Resolve completion only after the owner retains the ordered terminal publication batch.
    pub(crate) fn complete(&mut self, outcome: CheckCompletionOutcome) {
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(Ok(outcome));
        }
    }

    /// Fail the response after collection; dropping a waiter never cancels the retained operation.
    pub(crate) fn fail(&mut self, error: crate::error::HarnessError) {
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(Err(CheckOwnerFailure::Worker(error)));
        } else if !matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_)) {
            self.failure = Some(error);
        }
    }

    /// Report whether dropping this state would lose an uncollected worker.
    pub(crate) fn has_worker(&self) -> bool {
        self.worker.is_some()
    }
}
