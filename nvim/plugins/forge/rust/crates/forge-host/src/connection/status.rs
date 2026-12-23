use std::sync::Arc;

use crate::error::{Context, Result};
use forge_protocol::contract::DocumentEventName;
use forge_protocol::message::{DocumentEvent, Message};
use forge_protocol::outbound::MessageSender;

pub(super) enum StatusSubscription {
    Idle {
        delivery_timing: bool,
    },
    Active {
        stop: tokio::sync::oneshot::Sender<()>,
        task: tokio::task::JoinHandle<Result<()>>,
    },
    Closed,
}

impl StatusSubscription {
    pub(super) fn start(
        &mut self,
        status: &forge_status::StatusService,
        sink: &MessageSender,
    ) -> Result<()> {
        match *self {
            Self::Idle { delivery_timing } => {
                let updates = status.subscribe_updates();
                let (stop, stopped) = tokio::sync::oneshot::channel();
                let task = tokio::spawn(forward_status_updates(
                    sink.clone(),
                    updates,
                    stopped,
                    delivery_timing,
                ));
                *self = Self::Active { stop, task };
            }
            Self::Active { .. } => {}
            Self::Closed => crate::error::bail!("Forge status subscription is closed"),
        }
        Ok(())
    }

    pub(super) fn finish(&mut self) -> Option<tokio::task::JoinHandle<Result<()>>> {
        let Self::Active { stop, task } = std::mem::replace(self, Self::Closed) else {
            return None;
        };
        let _ = stop.send(());
        Some(task)
    }
}

async fn forward_status_updates(
    sink: MessageSender,
    mut updates: tokio::sync::broadcast::Receiver<Arc<forge_status::StatusUpdate>>,
    mut stopped: tokio::sync::oneshot::Receiver<()>,
    delivery_timing: bool,
) -> Result<()> {
    use tokio::sync::broadcast::error::{RecvError, TryRecvError};

    let mut draining = false;
    loop {
        let update = if draining {
            match updates.try_recv() {
                Ok(update) => Ok(update),
                Err(TryRecvError::Closed | TryRecvError::Empty) => break,
                Err(TryRecvError::Lagged(count)) => Err(RecvError::Lagged(count)),
            }
        } else {
            tokio::select! {
                biased;
                result = &mut stopped => {
                    result.context("Forge status subscription stop owner disappeared")?;
                    draining = true;
                    continue;
                }
                update = updates.recv() => update,
            }
        };
        match update {
            Ok(update) => {
                if let Err(error) = send_status_update(&sink, &update, delivery_timing).await {
                    sink.send_wait(Message::DocumentEvent(DocumentEvent::new(
                        update.document.0.clone(),
                        DocumentEventName::StatusResync,
                        crate::router::reply::Resync {
                            diagnostic: vec![format!(
                                "Status update delivery requires recovery: {error:#}"
                            )],
                        },
                    )?))
                    .await
                    .with_context(|| format!("report status update delivery failure: {error:#}"))?;
                }
            }
            Err(RecvError::Closed) => break,
            Err(RecvError::Lagged(_)) => {
                sink.send_wait(Message::DocumentEvent(DocumentEvent::new(
                    String::new(),
                    DocumentEventName::StatusResync,
                    crate::router::reply::Resync {
                        diagnostic: Vec::new(),
                    },
                )?))
                .await
                .context("report lagged status subscription")?;
            }
        }
    }
    Ok(())
}

async fn send_status_update(
    sink: &MessageSender,
    update: &forge_status::StatusUpdate,
    delivery_timing: bool,
) -> Result<()> {
    use forge_protocol::outbound::InlineDelivery;
    use std::time::Instant;
    let mut framing = (delivery_timing && matches!(update.phase, "accepted" | "settled"))
        .then(forge_protocol::outbound::SendTiming::default);
    let started = Instant::now();
    let subscription_wait_us = started.duration_since(update.published_at).as_micros();
    let message = Message::DocumentEvent(DocumentEvent::new(
        update.document.0.clone(),
        DocumentEventName::StatusUpdate,
        update,
    )?);
    let value_us = started.elapsed().as_micros();
    let mut size_probe_us = 0;
    let mut transfer_wait_us = 0;
    let mut transfer_encode_us = 0;
    let message_bytes = match sink.send_inline(&message, framing.as_mut()).await? {
        InlineDelivery::Sent { bytes } => bytes,
        InlineDelivery::NeedsTransfer { probe_us } => {
            size_probe_us = probe_us;
            let waiting = Instant::now();
            let _permit = sink.begin_transfer().await?;
            transfer_wait_us = waiting.elapsed().as_micros();
            let encoding = Instant::now();
            let transfer = forge_protocol::transfer::JsonTransfer::new(&message)?;
            transfer_encode_us = encoding.elapsed().as_micros();
            let size = transfer.total_bytes();
            let complete = DocumentEvent::new(
                update.document.0.clone(),
                DocumentEventName::DocumentComplete,
                crate::router::reply::Complete {
                    part_count: transfer.part_count(),
                    total_bytes: size,
                },
            )?;
            for part in transfer {
                sink.send_wait_with_timing(
                    Message::DocumentEvent(DocumentEvent::new(
                        update.document.0.clone(),
                        DocumentEventName::DocumentPart,
                        part,
                    )?),
                    framing.as_mut(),
                )
                .await?;
                tokio::task::yield_now().await;
            }
            sink.send_wait_with_timing(Message::DocumentEvent(complete), framing.as_mut())
                .await?;
            size
        }
    };
    if let Some(framing) = framing {
        sink.send_progress(Message::DocumentEvent(DocumentEvent::new(
            update.document.0.clone(),
            DocumentEventName::StatusDeliveryTiming,
            crate::router::reply::DeliveryTiming {
                operation_id: update.operation_id,
                phase: update.phase,
                revision: update.delta.next,
                message_bytes,
                file_count: update.delta.file.len(),
                removed_count: update.delta.removed.len(),
                moved_count: update.delta.moved.len(),
                splice_count: update.delta.section_edit.len(),
                subscription_wait_us,
                value_us,
                size_probe_us,
                transfer_wait_us,
                transfer_encode_us,
                framing,
                enqueue_total_us: started.elapsed().as_micros(),
            },
        )?))?;
    }
    Ok(())
}
