//! Admit notification frames to outbound transport in session order.

use std::time::Duration;

use forge_protocol::outbound::MessageSender;
use tokio::{task::JoinHandle, time::Instant};

use super::{PublicationError, PublicationSequence, SessionPublications};

const RETRY_DELAY: Duration = Duration::from_millis(250);

/// Report progress for a sequenced notification. Admission means the frame entered transport.
pub(in crate::session) enum PublicationProgress {
    /// Sending started.
    Offering(PublicationSequence),
    /// Transport admitted the complete event.
    Admitted(PublicationSequence),
    /// The send ended without complete admission evidence.
    Uncertain(PublicationSequence),
}

/// Report whether outbound transport admitted the complete notification.
#[derive(Clone, Copy)]
pub(super) enum SendOutcome {
    Admitted,
    Uncertain,
}

/// Keep one send in flight without blocking the session loop on transport capacity.
#[derive(Default)]
pub(in crate::session) struct PublicationSender {
    active: Option<ActiveSend>,
    retry_at: Option<Instant>,
}

impl PublicationSender {
    /// Record one completed send or start the next notification in order.
    pub(in crate::session) fn update(
        &mut self,
        publications: &SessionPublications,
        transport: Option<&MessageSender>,
    ) -> Result<Option<PublicationProgress>, PublicationError> {
        if self.retry_at.is_some_and(|deadline| Instant::now() < deadline) {
            return Ok(None);
        }
        self.retry_at = None;
        let progress = self.advance(publications, transport);
        if progress.is_err() {
            self.retry_at = Some(Instant::now() + RETRY_DELAY);
        }
        progress
    }

    /// Wait for the worker or retry deadline, preserving progress when the wait is cancelled.
    pub(in crate::session) async fn next(&mut self) {
        if let Some(deadline) = self.retry_at {
            tokio::time::sleep_until(deadline).await;
            return;
        }
        match self.active.as_mut() {
            Some(ActiveSend::Ordered { sequence, worker }) => {
                let sequence = *sequence;
                let outcome = worker.await.unwrap_or(SendOutcome::Uncertain);
                self.active = Some(ActiveSend::Finished { sequence, outcome });
            }
            Some(ActiveSend::Finished { .. }) => {}
            Some(ActiveSend::Document(worker)) => {
                let _ = worker.await;
                self.active = None;
            }
            None => std::future::pending().await,
        }
    }

    fn advance(
        &mut self,
        publications: &SessionPublications,
        transport: Option<&MessageSender>,
    ) -> Result<Option<PublicationProgress>, PublicationError> {
        match self.active {
            Some(ActiveSend::Ordered { .. } | ActiveSend::Document(_)) => return Ok(None),
            Some(ActiveSend::Finished { sequence, outcome }) => {
                // Preserve the completed result if recording it fails. A retry cannot resend it.
                publications.complete_offer(sequence, outcome)?;
                self.active = None;
                return Ok(Some(match outcome {
                    SendOutcome::Admitted => PublicationProgress::Admitted(sequence),
                    SendOutcome::Uncertain => PublicationProgress::Uncertain(sequence),
                }));
            }
            None => {}
        }
        let Some(transport) = transport.filter(|transport| !transport.is_closed()) else {
            return Ok(None);
        };
        self.start_send(publications, transport)
    }

    fn start_send(
        &mut self,
        publications: &SessionPublications,
        transport: &MessageSender,
    ) -> Result<Option<PublicationProgress>, PublicationError> {
        let Some((sequence, event)) = publications.begin_offer()? else {
            self.send_document(publications, transport)?;
            return Ok(None);
        };
        let transport = transport.clone();
        self.active = Some(ActiveSend::Ordered {
            sequence,
            worker: tokio::spawn(async move {
                match transport.send_event(event).await {
                    Ok(()) => SendOutcome::Admitted,
                    Err(_) => SendOutcome::Uncertain,
                }
            }),
        });
        Ok(Some(PublicationProgress::Offering(sequence)))
    }

    fn send_document(
        &mut self,
        publications: &SessionPublications,
        transport: &MessageSender,
    ) -> Result<(), PublicationError> {
        if let Some(wake) = publications.take_wake()?
            && transport.try_send_event(&wake).is_err()
        {
            let transport = transport.clone();
            self.active = Some(ActiveSend::Document(tokio::spawn(async move {
                // If the transport closes, the next reconnect snapshot supplies the revision.
                let _ = transport.send_event(wake).await;
            })));
        }
        Ok(())
    }
}

impl Drop for PublicationSender {
    fn drop(&mut self) {
        match &self.active {
            Some(ActiveSend::Ordered { worker, .. }) => worker.abort(),
            Some(ActiveSend::Document(worker)) => worker.abort(),
            Some(ActiveSend::Finished { .. }) | None => {}
        }
    }
}

enum ActiveSend {
    Ordered {
        sequence: PublicationSequence,
        worker: JoinHandle<SendOutcome>,
    },
    Finished {
        sequence: PublicationSequence,
        outcome: SendOutcome,
    },
    Document(JoinHandle<()>),
}
