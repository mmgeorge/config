use {
  super::{Connection, Reply},
  crate::{error::Result, services::{SHUTDOWN_DEADLINE, Services}},
  std::time::Duration,
  tokio::time::{Instant, timeout},
};

/// Bounds the wait for cancelled requests and the terminal response after the
/// connection deadline, so the host releases stdio before the editor's
/// three-second kill instead of relying on it.
const REQUEST_ABORT_DEADLINE: Duration = Duration::from_millis(500);

/// Drain outstanding requests and release owned services.
pub(super) async fn drain(
  connection: &mut Connection,
  services: &Services,
  ending: Result<Option<Reply>>,
) -> Result<()> {
  let mut failure = Vec::new();
  let request = match ending {
    Ok(request) => request,
    Err(error) => {
      failure.push(error);
      None
    },
  };
  let mut reader_open = request.is_some();
  let deadline = Instant::now() + SHUTDOWN_DEADLINE;
  // A native reader can outlive request cancellation. The connection must still
  // return a terminal shutdown response and release stdio within its global
  // deadline.
  let shutdown = timeout(SHUTDOWN_DEADLINE, services.shutdown());
  tokio::pin!(shutdown);
  let mut feature_done = false;
  let mut events_done = false;
  let mut events = None;
  // Set when the connection deadline cancels unfinished requests; expiry then
  // ends shutdown even when cancelled work or the terminal response never
  // settles.
  let mut request_abort_deadline = None;
  loop {
    let tasks_empty = connection.tasks.is_empty();
    if feature_done && tasks_empty && !events_done && events.is_none() {
      events = services.finish_events();
      events_done = events.is_none();
    }
    if feature_done && tasks_empty && events_done {
      connection.finish(request.as_ref(), &mut failure);
      if connection.channel.finished() {
        break;
      }
    }
    tokio::select! {
        result = &mut shutdown, if !feature_done => {
            feature_done = true;
            match result {
                Ok(Ok(())) => {}
                Ok(Err(error)) => failure.push(error),
                Err(error) => failure.push(crate::HostError::from(error)
                    .context("Forge runtime shutdown deadline expired")),
            }
        }
        Some(outcome) = connection.tasks.join_next_with_id(), if !tasks_empty => {
            if let Err(error) = settle_request(connection, outcome) {
                failure.push(error);
            }
        }
        result = pending_task(&mut events) => {
            events.take();
            events_done = true;
            match result {
                Ok(Ok(())) => {}
                Ok(Err(error)) => failure.push(error.context("Forge event forwarding failed")),
                Err(error) => failure.push(crate::HostError::from(error).context("Forge event forwarding task failed")),
            }
        }
        result = connection.channel.drain(&mut reader_open) => {
            if let Err(error) = result {
                failure.push(error);
            }
        }
        _ = tokio::time::sleep_until(request_abort_deadline.unwrap_or(deadline)) => {
            if request_abort_deadline.is_some() {
                let pending = connection.pending_ids();
                failure.push(crate::HostError::Rejected(format!("Forge connection did not settle within its cancellation deadline, unfinished request IDs: {pending:?}, terminal response sent: {}", connection.channel.closing())));
                break;
            }
            if request.is_none() {
                failure.push(crate::HostError::Deadline {
                    operation: "Forge connection shutdown before output drained after input EOF",
                });
                break;
            }
            request_abort_deadline = Some(Instant::now() + REQUEST_ABORT_DEADLINE);
            if !tasks_empty {
                let pending = connection.pending_ids();
                failure.push(crate::HostError::Deadline {
                    operation: "Forge connection shutdown",
                }.context(format!("cancelling unfinished request IDs: {pending:?}, feature shutdown complete: {feature_done}")));
                connection.tasks.abort_all();
            }
        }
    }
  }
  if let Some(task) = events.or_else(|| services.finish_events())
    && let Err(error) = Services::abort_events(task).await
  {
    failure.push(error.context("Forge event forwarding failed"));
  }
  if let Err(error) = connection.channel.abort().await {
    failure.push(error);
  }
  if let Some(error) = crate::HostError::combine_all(failure) {
    return Err(error);
  }
  Ok(())
}

fn settle_request(connection: &mut Connection, outcome: super::TaskOutcome) -> Result<()> {
  let id = connection.untrack(&outcome)?.id;
  match outcome {
    Ok((_, result)) => result.map_err(|error| {
      error.context(format!("Forge request {id} failed to deliver its response"))
    }),
    Err(error) => Err(crate::HostError::from(error).context(format!("Forge request {id} task failed"))),
  }
}

async fn pending_task<Task: Future + Unpin>(task: &mut Option<Task>) -> Task::Output {
  match task {
    Some(task) => task.await,
    None => std::future::pending().await,
  }
}
