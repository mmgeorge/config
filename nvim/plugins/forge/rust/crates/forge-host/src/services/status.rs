use {
  crate::{HostError, error::{Context, Result}},
  forge_git::writer::{WriteOutcome, WriteTargetState},
  forge_protocol::{
    contract::DocumentEventName,
    message::DocumentEvent,
    outbound::MessageSender,
    transfer::DocumentSend,
  },
  std::{io::Write, path::Path, sync::Arc, time::Instant},
  tokio_util::task::AbortOnDropHandle,
};

/// Forward Git Status document updates for one editor.
pub(super) fn start(
  status: &forge_status::StatusService,
  sink: &MessageSender,
  send_timing: bool,
) -> AbortOnDropHandle<Result<()>> {
  let updates = status.subscribe_updates();
  AbortOnDropHandle::new(tokio::spawn(forward_status_updates(sink.clone(), updates, send_timing)))
}

#[tracing::instrument(target = "forge::record", skip_all, err)]
async fn forward_status_updates(
  sink: MessageSender,
  mut updates: tokio::sync::broadcast::Receiver<Arc<forge_status::StatusUpdate>>,
  send_timing: bool,
) -> Result<()> {
  use tokio::sync::broadcast::error::RecvError;

  loop {
    match updates.recv().await {
      Ok(update) => {
        if let Err(error) = send_status_update(&sink, &update, send_timing).await {
          sink
            .send(DocumentEvent::new(
              update.document.0.clone(),
              DocumentEventName::StatusResync,
              crate::rpc::status::Resync {
                diagnostic: vec![format!("Status update requires recovery: {error:#}")],
              },
            )?)
            .await
            .with_context(|| format!("report status update send failure: {error:#}"))?;
        }
      },
      Err(RecvError::Closed) => break,
      Err(RecvError::Lagged(_)) => {
        sink
          .send(DocumentEvent::new(
            String::new(),
            DocumentEventName::StatusResync,
            crate::rpc::status::Resync {
              diagnostic: Vec::new(),
            },
          )?)
          .await
          .context("report lagged status subscription")?;
      },
    }
  }
  Ok(())
}

async fn send_status_update(
  sink: &MessageSender,
  update: &forge_status::StatusUpdate,
  send_timing: bool,
) -> Result<()> {
  let mut framing = (send_timing && matches!(update.phase, "accepted" | "settled"))
    .then(forge_protocol::outbound::SendTiming::default);
  let started = Instant::now();
  let subscription_wait_us = started.duration_since(update.published_at).as_micros();
  let message = DocumentEvent::new(
    update.document.0.clone(),
    DocumentEventName::StatusUpdate,
    update,
  )?;
  let value_us = started.elapsed().as_micros();
  let DocumentSend { bytes: message_bytes, size_probe_us, transfer_wait_us, transfer_encode_us } =
    sink.send_document(message, framing.as_mut()).await?;
  if let Some(framing) = framing {
    sink.send_progress(DocumentEvent::new(
      update.document.0.clone(),
      DocumentEventName::StatusSendTiming,
      crate::rpc::status::StatusSendTiming {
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
    )?)?;
  }
  Ok(())
}

/// Persist the outcome of a Status write after the client has disconnected.
#[derive(serde::Serialize)]
pub(super) struct WriteReceipt {
  event: &'static str,
  host_pid: u32,
  operation: u64,
  success: bool,
  exit_code: Option<i32>,
}

impl WriteReceipt {
  pub(super) fn record(
    path: Option<&Path>,
    operation: u64,
    settled: Result<Arc<WriteOutcome>, forge_status::StatusError>,
  ) -> Result<()> {
    let receipt = Self::new(operation, settled.as_deref().ok());
    // A failed operation needs a receipt even when settlement itself failed.
    let written = path.map_or(Ok(()), |path| receipt.append(path))
      .with_context(|| format!("record detached Status result for operation {operation}"));
    let failure = match settled {
      Err(error) => HostError::from(error),
      Ok(_) if receipt.success => return written,
      Ok(_) => HostError::Rejected(format!(
        "detached Status operation {operation} did not complete successfully"
      )),
    };
    match written {
      Ok(()) => Err(failure),
      Err(error) => Err(HostError::combine(failure, error)),
    }
  }

  fn new(operation: u64, outcome: Option<&WriteOutcome>) -> Self {
    let success = outcome.is_some_and(|write| {
      write.settlement_diagnostic.is_none()
        && (write.settled.is_some() || write.affected.is_empty())
        && write.target.iter().all(|target| target.state == WriteTargetState::Completed)
    });
    let exit_code = outcome.and_then(|write| {
      write.target.iter().find_map(|target| target.exit_code.filter(|code| *code != 0))
    });
    Self {
      event: "status.detached.settled",
      host_pid: std::process::id(),
      operation,
      success,
      exit_code,
    }
  }

  fn append(&self, path: &Path) -> Result<()> {
    let mut bytes = serde_json::to_vec(self)?;
    bytes.push(b'\n');
    std::fs::OpenOptions::new().append(true).open(path)?.write_all(&bytes)?;
    Ok(())
  }
}
