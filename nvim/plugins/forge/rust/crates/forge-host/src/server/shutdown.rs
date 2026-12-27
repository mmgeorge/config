use {
  super::Server,
  crate::{error::{Context, Result}, rpc::ShutdownResult, services::SHUTDOWN_DEADLINE},
  forge_protocol::{message::Response, outbound::RequestTrace},
  std::{sync::Arc, time::Duration},
  tokio::{task::JoinHandle, time::{Instant, timeout}},
};

const WRITER_STOP_DEADLINE: Duration = Duration::from_millis(100);
/// Bounds the wait for cancelled requests and the terminal response after the
/// connection deadline, so the host releases stdio before the editor's
/// three-second kill instead of relying on it.
const REQUEST_ABORT_DEADLINE: Duration = Duration::from_millis(500);

impl Server {
  pub(super) async fn abort_startup(&mut self, error: Option<crate::HostError>) -> Result<()> {
    let cleanup = timeout(SHUTDOWN_DEADLINE, self.services.shutdown())
      .await
      .context("Forge runtime shutdown deadline expired")
      .flatten();
    let failures = error.into_iter().chain(cleanup.err());
    crate::HostError::combine_all(failures).map_or(Ok(()), Err)
  }

  pub(super) async fn shutdown(
    &mut self,
    exit_log: Option<std::path::PathBuf>,
    ending: Result<Option<Arc<RequestTrace>>>,
  ) -> Result<()> {
    match (exit_log, ending) {
      (Some(log), Ok(None)) => self.editor_disconnected(&log, None).await,
      (Some(log), Err(error)) => self.editor_disconnected(&log, Some(error)).await,
      (_, ending) => drain(self, ending).await,
    }
  }

  // A disconnected editor cannot grant credit. Settle Git writes without waiting on either pipe.
  async fn editor_disconnected(
    &mut self,
    log: &std::path::Path,
    error: Option<crate::HostError>,
  ) -> Result<()> {
    let mut failures = self.stop_output().await;
    let settled = self.services.editor_disconnected(Some(log)).await;
    self.requests.abort_all();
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
    self.credit.close();
    if let Some(stop) = self.writer_stop.take() {
      let _ = stop.send(());
    }
    let mut failures = Vec::new();
    for (name, task) in [("writer", self.writer.take()), ("status subscription", self.status.finish())] {
      if let Some(task) = task
        && let Err(error) = Self::abort_task(task).await
      {
        failures.push(error.context(format!("Forge {name} failed after editor exit")));
      }
    }
    self.sink.take();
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
  let mut subscription_done = false;
  let mut subscription = None;
  // Set when the connection deadline cancels unfinished requests; expiry then
  // ends shutdown even when cancelled work or the terminal response never
  // settles.
  let mut request_abort_deadline = None;
  loop {
    let requests_empty = server.requests.is_empty();
    if feature_done && requests_empty && !subscription_done && subscription.is_none() {
      subscription = server.status.finish();
      subscription_done = subscription.is_none();
    }
    if feature_done
      && requests_empty
      && subscription_done
      && server.rejections.is_empty()
      && let Some(sink) = server.sink.take()
      && let Some(request) = &request
      && server.writer.is_some()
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
    if feature_done && requests_empty && subscription_done && server.writer.is_none() {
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
        joined = server.requests.join_next(), if !requests_empty => {
            match joined {
                Ok(Some(request_failure)) => failure.push(request_failure.into_error()),
                Err(error) => failure.push(error),
                Ok(None) => {}
            }
        }
        sent = server.rejections.send_next() => {
            if let Err(error) = sent {
                failure.push(crate::HostError::from(error).context("send Forge request rejection"));
                server.rejections.clear();
            }
        }
        result = pending_task(&mut subscription) => {
            subscription.take();
            subscription_done = true;
            match result {
                Ok(Ok(())) => {}
                Ok(Err(error)) => failure.push(error.context("Forge status subscription failed")),
                Err(error) => failure.push(crate::HostError::from(error).context("Forge status subscription task failed")),
            }
        }
        result = pending_task(&mut server.writer) => {
            server.writer.take();
            match result {
                Ok(Ok(())) => {},
                Ok(Err(error)) => failure.push(error),
                Err(error) => failure.push(crate::HostError::from(error).context("Forge writer task failed")),
            }
        }
        line = server.reader.next_request(), if reader_open => {
            match line {
                Ok(Some(request)) => {
                    let result = request.validate_context().and_then(|()| request.grant_credit(&server.credit));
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
                let pending = server.requests.pending_ids();
                failure.push(crate::HostError::Rejected(format!("Forge connection did not settle within its cancellation deadline, unfinished request IDs: {pending:?}, terminal response sent: {}", server.sink.is_none())));
                break;
            }
            if request.is_none() {
                failure.push(crate::HostError::Deadline {
                    operation: "Forge connection shutdown before output drained after input EOF",
                });
                break;
            }
            request_abort_deadline = Some(Instant::now() + REQUEST_ABORT_DEADLINE);
            if !requests_empty {
                let pending = server.requests.pending_ids();
                failure.push(crate::HostError::Deadline {
                    operation: "Forge connection shutdown",
                }.context(format!("cancelling unfinished request IDs: {pending:?}, feature shutdown complete: {feature_done}")));
                server.requests.abort_all();
            }
        }
    }
  }
  if let Some(task) = server.status.finish() {
    subscription = Some(task);
  }
  if let Some(task) = subscription {
    task.abort();
    match task.await {
      Ok(Ok(())) => {},
      Ok(Err(error)) => failure.push(error.context("Forge status subscription failed")),
      Err(error) if error.is_cancelled() => {},
      Err(error) => {
        failure.push(crate::HostError::from(error).context("Forge status subscription task failed"))
      },
    }
  }
  server.sink.take();
  server.credit.close();
  if let Some(stop) = server.writer_stop.take() {
    let _ = stop.send(());
  }
  if let Some(mut writer) = server.writer.take() {
    match timeout(WRITER_STOP_DEADLINE, &mut writer).await {
      Ok(Ok(Ok(()))) => {},
      Ok(Ok(Err(error))) => failure.push(error),
      Ok(Err(error)) => failure
        .push(crate::HostError::from(error).context("Forge writer task failed during shutdown")),
      Err(error) => {
        writer.abort();
        failure.push(
          crate::HostError::from(error)
            .context("Forge writer did not stop within its cancellation deadline"),
        );
      },
    }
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
