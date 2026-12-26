//! Keep provider events and turn replies in order while the thread accepts commands.

use std::collections::VecDeque;
use std::sync::Arc;

use forge_provider_api::lifecycle::ExecutionError;
use tokio::sync::{mpsc, oneshot};

use crate::session::provider::threads::EventQueue;
use crate::session::provider::{HarnessEventSink, ProviderError, events::QueueItem};

use super::{PromptReply, TurnReply};

/// Output ordered alongside events from the same native thread.
pub(super) enum ThreadOutput {
    Event {
        sink: Option<Arc<HarnessEventSink>>,
        event: QueueItem,
    },
    Reply {
        reply: TurnReply,
        result: Box<Result<PromptReply, ProviderError>>,
    },
    ReleaseExchange(oneshot::Sender<Result<(), ProviderError>>),
}

/// Keep retained output ordered until the bounded presentation channel has space.
pub(super) struct OutputQueue {
    events: Arc<EventQueue>,
    sender: Option<mpsc::Sender<ThreadOutput>>,
    pending: VecDeque<ThreadOutput>,
}

impl OutputQueue {
    /// Create the driver's queue and the presentation worker's receiver.
    pub(super) fn new(events: Arc<EventQueue>) -> (Self, mpsc::Receiver<ThreadOutput>) {
        let (sender, receiver) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
        (
            Self {
                events,
                sender: Some(sender),
                pending: VecDeque::new(),
            },
            receiver,
        )
    }

    /// Retain ordered output while the receiver waits for room.
    pub(super) fn push(&mut self, output: ThreadOutput) -> bool {
        if matches!(&output, ThreadOutput::Reply { reply, .. } if reply.is_closed())
            || matches!(&output, ThreadOutput::ReleaseExchange(reply) if reply.is_closed())
        {
            return true;
        }
        let Some(sender) = self.sender.as_ref() else {
            output.fail(&self.events, ExecutionError::EventStreamClosed);
            return false;
        };
        let output = if self.pending.is_empty() {
            match sender.try_send(output) {
                Ok(()) => return true,
                Err(mpsc::error::TrySendError::Full(output)) => output,
                Err(mpsc::error::TrySendError::Closed(output)) => {
                    output.fail(&self.events, ExecutionError::EventStreamClosed);
                    return false;
                }
            }
        } else {
            output
        };
        if self.pending.len() < forge_protocol::MAX_PENDING_FRAMES {
            self.pending.push_back(output);
            return true;
        }
        output.fail(&self.events, ExecutionError::EventStreamOverflow);
        false
    }

    /// Indicate when native intake must wait for presentation capacity.
    pub(super) fn has_pending(&self) -> bool {
        !self.pending.is_empty()
    }

    /// Get a sender for selecting capacity independently of native intake and commands.
    pub(super) fn reserve_sender(&self) -> mpsc::Sender<ThreadOutput> {
        self.sender
            .clone()
            .expect("intake retains its output sender")
    }

    /// Deliver the oldest retained frame or fail all retained output after worker loss.
    pub(super) fn deliver_pending(
        &mut self,
        capacity: Result<mpsc::OwnedPermit<ThreadOutput>, mpsc::error::SendError<()>>,
    ) -> Result<(), ExecutionError> {
        let Ok(permit) = capacity else {
            for output in self.pending.drain(..) {
                output.fail(&self.events, ExecutionError::EventStreamClosed);
            }
            return Err(ExecutionError::EventStreamClosed);
        };
        let output = self
            .pending
            .pop_front()
            .expect("capacity is requested only for retained output");
        permit.send(output);
        Ok(())
    }

    /// Take the sender for a final ordered flush before worker shutdown.
    pub(super) fn take_sender(&mut self) -> Option<mpsc::Sender<ThreadOutput>> {
        self.sender.take()
    }

    /// Take the oldest retained frame during the final flush.
    pub(super) fn take_pending(&mut self) -> Option<ThreadOutput> {
        self.pending.pop_front()
    }
}

impl ThreadOutput {
    /// Report a closed output stream to the waiter or event queue.
    pub(super) fn fail(self, events: &EventQueue, failure: ExecutionError) {
        match self {
            Self::Event { sink: None, .. } => events.fail(failure),
            Self::Event {
                sink: Some(sink), ..
            } => sink.fail(crate::session::provider::events::EventSendError::Execution(
                failure,
            )),
            Self::Reply { reply, .. } => {
                let _ = reply.send(Err(ProviderError::Execution(failure)));
            }
            Self::ReleaseExchange(reply) => {
                let _ = reply.send(Err(ProviderError::Execution(failure)));
            }
        }
    }
}

/// Preserve provider event order across request and idle presentation sinks.
pub(super) async fn forward_output(
    mut pending: mpsc::Receiver<ThreadOutput>,
    events: Arc<EventQueue>,
) -> Result<(), ProviderError> {
    while let Some(output) = pending.recv().await {
        let result = match output {
            ThreadOutput::Event { sink: None, event } => {
                let result = events.push_item(event);
                if let Err(ProviderError::Execution(failure)) = &result {
                    events.fail(failure.clone());
                }
                result
            }
            ThreadOutput::Event {
                sink: Some(sink),
                event,
            } => events.send_to_turn(&sink, event),
            ThreadOutput::Reply { reply, result } => {
                let _ = reply.send(*result);
                Ok(())
            }
            ThreadOutput::ReleaseExchange(reply) => {
                let _ = reply.send(Ok(()));
                Ok(())
            }
        };
        if let Err(error) = result {
            let failure = match &error {
                ProviderError::Execution(failure) => failure.clone(),
                _ => ExecutionError::EventStreamClosed,
            };
            pending.close();
            while let Some(output) = pending.recv().await {
                output.fail(&events, failure.clone());
            }
            return Err(error);
        }
    }
    Ok(())
}
