use {
  super::Server,
  crate::{error::Result, rpc::ShutdownResult, services::SHUTDOWN_DEADLINE},
  forge_protocol::{message::Response, outbound::RequestTrace},
  std::{sync::Arc, time::Duration},
  tokio::{task::JoinHandle, time::{Instant, timeout}},
};

/// Bounds the wait for cancelled requests and the terminal response after the
/// connection deadline, so the host releases stdio before the editor's
/// three-second kill instead of relying on it.
const REQUEST_ABORT_DEADLINE: Duration = Duration::from_millis(500);

impl Server {
  pub(super) async fn shutdown(&mut self, ending: Result<Option<Arc<RequestTrace>>>) -> Result<()> {
    if self.services.has_exit_log() && !matches!(ending, Ok(Some(_))) {
      return self.editor_disconnected(ending.err()).await;
    }
    drain(self, ending).await
  }

  // A disconnected editor cannot grant credit. Settle Git writes without waiting on either pipe.
  async fn editor_disconnected(&mut self, error: Option<crate::HostError>) -> Result<()> {
    let mut failures = self.stop_output().await;
    let settled = self.services.editor_disconnected().await;
    self.tasks.abort_all();
    if let Err(error) = settled {
      failures.push(error);
    }
    if let Some(error) = error
      && !matches!(error.kind(), crate::HostError::Io(e) if e.kind() == std::io::ErrorKind::BrokenPipe)
    {
      failures.push(error);
    }
    crate::HostError::combine_all(failures).map_or(Ok(()), Err)
  }

  async fn stop_output(&mut self) -> Vec<crate::HostError> {
    let mut failures = Vec::new();
    let events = self.services.finish_events();
    if let Err(error) = self.writer.abort().await {
      failures.push(error);
    }
    if let Some(task) = events
      && let Err(error) = Self::abort_task(task).await
    {
      failures.push(error.context("Forge event forwarding failed after editor exit"));
    }
    failures
  }

  async fn abort_task(task: JoinHandle<Result<()>>) -> Result<()> {
    task.abort();
    match task.await {
      Ok(result) => result,
      Err(error) if error.is_cancelled() => Ok(()),
      Err(error) => Err(error.into()),
    }
  }
}

/// Drain outstanding requests and release owned services.
async fn drain(
  server: &mut Server,
  ending: Result<Option<Arc<RequestTrace>>>,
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
  let shutdown = timeout(SHUTDOWN_DEADLINE, server.services.shutdown());
  tokio::pin!(shutdown);
  let mut feature_done = false;
  let mut events_done = false;
  let mut events = None;
  // Set when the connection deadline cancels unfinished requests; expiry then
  // ends shutdown even when cancelled work or the terminal response never
  // settles.
  let mut request_abort_deadline = None;
  loop {
    let tasks_empty = server.tasks.is_empty();
    if feature_done && tasks_empty && !events_done && events.is_none() {
      events = server.services.finish_events();
      events_done = events.is_none();
    }
    if feature_done
      && tasks_empty
      && events_done
      && let Some(sink) = server.writer.finish()
      && let Some(request) = &request
      && !server.writer.finished()
    {
      let request_id = request.request_id;
      let response = if failure.is_empty() {
        match Response::success(request_id, ShutdownResult { shutdown: true }) {
          Ok(response) => response,
          Err(error) => {
            failure.push(error.into());
            Response::failure(request_id, "shutdown_incomplete", render_failures(&failure))
          },
        }
      }
      else {
        Response::failure(request_id, "shutdown_incomplete", render_failures(&failure))
      };
      if let Err(error) = sink
        .for_request(request.clone())
        .send_terminal_response(response)
      {
        failure.push(error.into());
      }
    }
    if feature_done && tasks_empty && events_done && server.writer.finished() {
      break;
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
        joined = server.tasks.join_next(), if !tasks_empty => {
            match joined {
                Ok(Some(request_failure)) => failure.push(request_failure.into_error()),
                Err(error) => failure.push(error),
                Ok(None) => {}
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
        result = server.writer.progress() => {
            if let Err(error) = result {
                failure.push(error);
            }
        }
        line = server.reader.next_request(), if reader_open => {
            match line {
                Ok(Some(request)) => {
                    let result = request.validate_context()
                        .and_then(|()| request.consumed_frames())
                        .and_then(|frames| server.writer.acknowledge(frames));
                    if let Err(error) = result {
                        failure.push(error);
                        reader_open = false;
                    }
                }
                Ok(None) => reader_open = false,
                Err(error) => {
                    failure.push(error.into());
                    reader_open = false;
                }
            }
        }
        _ = tokio::time::sleep_until(request_abort_deadline.unwrap_or(deadline)) => {
            if request_abort_deadline.is_some() {
                let pending = server.tasks.pending_ids();
                failure.push(crate::HostError::Rejected(format!("Forge connection did not settle within its cancellation deadline, unfinished request IDs: {pending:?}, terminal response sent: {}", server.writer.closing())));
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
                let pending = server.tasks.pending_ids();
                failure.push(crate::HostError::Deadline {
                    operation: "Forge connection shutdown",
                }.context(format!("cancelling unfinished request IDs: {pending:?}, feature shutdown complete: {feature_done}")));
                server.tasks.abort_all();
            }
        }
    }
  }
  if let Some(task) = events.or_else(|| server.services.finish_events())
    && let Err(error) = Server::abort_task(task).await
  {
    failure.push(error.context("Forge event forwarding failed"));
  }
  if let Err(error) = server.writer.abort().await {
    failure.push(error);
  }
  if let Some(error) = crate::HostError::combine_all(failure) {
    return Err(error);
  }
  Ok(())
}

async fn pending_task<Task: Future + Unpin>(task: &mut Option<Task>) -> Task::Output {
  match task {
    Some(task) => task.await,
    None => std::future::pending().await,
  }
}

fn render_failures(failures: &[crate::HostError]) -> String {
  failures
    .iter()
    .map(crate::HostError::diagnostic_message)
    .collect::<Vec<_>>()
    .join("\n")
}
