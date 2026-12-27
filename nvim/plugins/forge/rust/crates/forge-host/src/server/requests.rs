use {
  super::{Server, reader::RequestReader, status::StatusSubscription},
  crate::{
    error::{Context, Result, ensure},
    router::IncomingRequest,
    services::Services,
  },
  forge_harness::session::ordering::SessionOrder,
  forge_protocol::{
    credit::{Consumption, ReceiveCredit},
    message::Response,
    outbound::{MessageSender, RequestTrace},
  },
  std::{
    collections::{HashMap, VecDeque},
    future::Future,
    sync::Arc,
  },
  tokio::{
    sync::Semaphore,
    task::{Id, JoinError, JoinSet},
  },
};

const RESERVED_CONTROL_REQUESTS: usize = 4;

/// Admit requests in wire order while completed tasks and queued replies drain.
pub(super) struct RequestHandler<'a> {
  reader: &'a mut RequestReader,
  services: &'a Arc<Services>,
  credit: &'a ReceiveCredit,
  tasks: &'a mut RequestTasks,
  rejections: &'a mut RejectionQueue,
  status: &'a mut StatusSubscription,
  sink: &'a MessageSender,
  admission: RequestAdmission,
  session_order: SessionOrder,
}

impl<'a> RequestHandler<'a> {
  pub(super) fn new(server: &'a mut Server, sink: &'a MessageSender) -> Self {
    Self {
      reader: &mut server.reader,
      services: &server.services,
      credit: &server.credit,
      tasks: &mut server.requests,
      rejections: &mut server.rejections,
      status: &mut server.status,
      sink,
      admission: RequestAdmission::new(),
      session_order: SessionOrder::default(),
    }
  }

  pub(super) async fn process(mut self) -> Result<Option<Arc<RequestTrace>>> {
    loop {
      tokio::select! {
        error = self.sink.failed() => return Err(error.into()),
        sent = self.rejections.send_next() => sent?,
        joined = self.tasks.join_next(), if !self.tasks.is_empty() => {
          if let Some(failure) = joined? {
            failure.report(self.sink, self.rejections)?;
          }
        }
        request = self.reader.next_request() => {
          let envelope = match request {
            Ok(Some(envelope)) => envelope,
            Ok(None) => return Ok(None),
            Err(crate::HostError::Json(error)) => {
              let message = format!("decode Forge request: {error}");
              self.rejections.deliver(self.sink, Response::failure(0, "invalid_request", message), None)?;
              continue;
            }
            Err(error) => return Err(error),
          };
          if let Some(shutdown) = self.handle_request(envelope)? {
            return Ok(Some(shutdown));
          }
        }
      }
    }
  }

  fn handle_request(&mut self, envelope: IncomingRequest) -> Result<Option<Arc<RequestTrace>>> {
    if matches!(envelope.request.method.as_str(), "host.transport.consumed" | "host.shutdown")
      && let Err(error) = envelope.validate_context()
    {
      self.rejections.deliver(
        self.sink,
        Response::failure(envelope.request.id, "invalid_request", error.diagnostic_message()),
        Some(envelope.trace()),
      )?;
      return Ok(None);
    }
    if envelope.request.method == "host.transport.consumed" {
      envelope.grant_credit(self.credit)?;
      return Ok(None);
    }
    self.admit_request(envelope)
  }

  fn admit_request(&mut self, envelope: IncomingRequest) -> Result<Option<Arc<RequestTrace>>> {
    for failure in self.tasks.reap()? {
      failure.report(self.sink, self.rejections)?;
    }
    ensure!(
      !self.tasks.contains(envelope.request.id),
      "duplicate in-flight Forge request id: {}",
      envelope.request.id
    );
    let request = envelope.trace();
    let Ok(permit) = self.admission.acquire(&envelope.request.method)
    else {
      let busy = Response::failure(request.request_id, "busy", "Forge request admission is full");
      self.rejections.deliver(self.sink, busy, Some(request))?;
      return Ok(None);
    };
    if envelope.request.method == "host.shutdown" {
      return Ok(Some(request));
    }
    self.dispatch(envelope, request, permit)?;
    Ok(None)
  }

  fn dispatch(
    &mut self,
    envelope: IncomingRequest,
    request: Arc<RequestTrace>,
    permit: tokio::sync::OwnedSemaphorePermit,
  ) -> Result<()> {
    let operation = match crate::router::admit(self.services, envelope) {
      Ok(operation) => operation,
      Err(error) => {
        self.rejections.deliver(
          self.sink,
          error.failure_response(request.request_id),
          Some(request),
        )?;
        return Ok(());
      },
    };
    self.status.start(&self.services.status, self.sink)?;
    self.spawn_request(operation, request, permit);
    Ok(())
  }

  fn spawn_request(
    &mut self,
    operation: crate::router::Operation,
    request: Arc<RequestTrace>,
    permit: tokio::sync::OwnedSemaphorePermit,
  ) {
    let ticket = operation
      .ordered_session()
      .map(|id| self.session_order.ticket(id));
    let services = Arc::clone(self.services);
    let event_sink = self.sink.clone();
    let sink = self.sink.for_request(request.clone());
    self.tasks.spawn(request.clone(), async move {
      let _permit = permit;
      let route = crate::router::route(&services, operation, &sink, &event_sink);
      let outcome = match ticket {
        Some(ticket) => ticket.run(route).await,
        None => route.await,
      };
      if let Err(error) = outcome {
        let response = error.failure_response(request.request_id);
        RequestFailure::log_response(&request, &response, "ipc.request.failed");
        sink.send_response(response).await?;
      }
      Ok(())
    });
  }
}

impl IncomingRequest {
  pub(super) fn trace(&self) -> Arc<RequestTrace> {
    Arc::new(RequestTrace {
      request_id: self.request.id,
      session_id: self.session_id.clone(),
      method: self.request.method.clone(),
      received: std::time::Instant::now(),
    })
  }

  pub(super) fn log(&self, bytes: usize) {
    tracing::trace!(
        target: "forge::record",
        event_name = "ipc.request",
        direction = "incoming",
        request_id = self.request.id,
        session_id = self.session_id.as_deref().unwrap_or("global"),
        method = %self.request.method,
        bytes,
    );
  }

  pub(super) fn grant_credit(&self, credit: &ReceiveCredit) -> Result<()> {
    ensure!(self.request.method == "host.transport.consumed", "request arrived after shutdown");
    credit.grant(self.request.decode_params::<Consumption>()?)?;
    Ok(())
  }
}

struct RequestAdmission {
  ordinary: Arc<Semaphore>,
  control: Arc<Semaphore>,
}

impl RequestAdmission {
  fn new() -> Self {
    Self {
      ordinary: Arc::new(Semaphore::new(
        forge_protocol::MAX_ACTIVE_REQUESTS - RESERVED_CONTROL_REQUESTS,
      )),
      control: Arc::new(Semaphore::new(RESERVED_CONTROL_REQUESTS)),
    }
  }

  fn acquire(
    &self,
    method: &str,
  ) -> Result<tokio::sync::OwnedSemaphorePermit, tokio::sync::TryAcquireError> {
    let control = forge_protocol::contract::method_policy(method)
      .is_some_and(|policy| policy.admission == forge_protocol::method_policy::Admission::Control);
    if control && let Ok(permit) = self.control.clone().try_acquire_owned() {
      return Ok(permit);
    }
    self.ordinary.clone().try_acquire_owned()
  }
}

impl crate::HostError {
  fn failure_response(&self, request_id: u64) -> Response {
    let crate::HostError::Harness(error) = self.kind()
    else {
      return Response::failure(request_id, "request_failed", self.diagnostic_message());
    };
    forge_harness::harness::sessions::request_failure_response(request_id, error)
  }
}

impl RequestFailure {
  /// Report send errors and answer requests that failed before sending a reply.
  fn report(self, sink: &MessageSender, rejections: &mut RejectionQueue) -> Result<()> {
    match self {
      RequestFailure::SendFailed { request, .. } => {
        tracing::warn!(
            target: "forge::record",
            event_name = "ipc.response.delivery_failed",
            direction = "outgoing",
            request_id = request.request_id,
            method = %request.method,
            session_id = request.session_id.as_deref().unwrap_or("global"),
            elapsed_ms = request.received.elapsed().as_millis() as u64,
        );
        Ok(())
      },
      RequestFailure::Unanswered { request, error } => {
        let response = error.failure_response(request.request_id);
        Self::log_response(&request, &response, "ipc.request.unanswered");
        rejections.deliver(sink, response, Some(request))
      },
    }
  }

  fn log_response(request: &RequestTrace, response: &Response, event: &'static str) {
    let error_code = response
      .error()
      .map_or("unknown", |error| error.code.as_str());
    tracing::error!(
        target: "forge::record",
        event_name = event,
        direction = "outgoing",
        request_id = request.request_id,
        method = %request.method,
        session_id = request.session_id.as_deref().unwrap_or("global"),
        elapsed_ms = request.received.elapsed().as_millis() as u64,
        error_code,
    );
  }
}

/// Failure responses produced by the request reader itself, which must not wait
/// for output.
///
/// The reader also receives the editor's consumption acknowledgements, and the
/// writer cannot drain until it reads them, so waiting for capacity there would
/// deadlock a saturated connection. Rejections use the reserved control lane
/// and queue here in order while that lane is full.
#[derive(Default)]
pub(super) struct RejectionQueue {
  pending: VecDeque<(MessageSender, Response)>,
}

impl RejectionQueue {
  /// Admit the rejection now when nothing precedes it and control capacity
  /// remains.
  fn deliver(
    &mut self,
    sink: &MessageSender,
    response: Response,
    request: Option<Arc<RequestTrace>>,
  ) -> Result<()> {
    let sender = match request {
      Some(request) => sink.for_request(request),
      None => sink.clone(),
    };
    if self.pending.is_empty() {
      match sender.try_send_control_response(response.clone()) {
        Ok(()) => return Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {},
        Err(error) => return Err(error.into()),
      }
    }
    self.pending.push_back((sender, response));
    Ok(())
  }

  /// Keep the oldest response queued if another select branch wins before capacity returns.
  pub(super) async fn send_next(&mut self) -> std::io::Result<()> {
    let Some((sender, response)) = self.pending.front()
    else {
      return std::future::pending().await;
    };
    sender.send_control_response_wait(response.clone()).await?;
    self.pending.pop_front();
    Ok(())
  }

  pub(super) fn is_empty(&self) -> bool {
    self.pending.is_empty()
  }

  /// Discard rejections that a failed transport can no longer deliver.
  pub(super) fn clear(&mut self) {
    self.pending.clear();
  }
}

type TaskOutcome = std::result::Result<(Id, Result<()>), JoinError>;

/// Retains admitted tasks and their IDs until collection.
#[derive(Default)]
pub(super) struct RequestTasks {
  task: JoinSet<Result<()>>,
  request_by_task: HashMap<Id, Arc<RequestTrace>>,
}

impl RequestTasks {
  fn spawn(
    &mut self,
    request: Arc<RequestTrace>,
    work: impl Future<Output = Result<()>> + Send + 'static,
  ) {
    let task = self.task.spawn(work);
    self.request_by_task.insert(task.id(), request);
  }

  pub(super) fn abort_all(&mut self) {
    self.task.abort_all();
  }

  pub(super) fn pending_ids(&self) -> Vec<u64> {
    let mut ids: Vec<_> = self
      .request_by_task
      .values()
      .map(|request| request.request_id)
      .collect();
    ids.sort_unstable();
    ids
  }

  pub(super) fn is_empty(&self) -> bool {
    self.task.is_empty()
  }

  fn contains(&self, request_id: u64) -> bool {
    self
      .request_by_task
      .values()
      .any(|active| active.request_id == request_id)
  }

  /// Release finished tasks and return failures the connection must handle.
  fn reap(&mut self) -> Result<Vec<RequestFailure>> {
    let mut failures = Vec::new();
    while let Some(outcome) = self.task.try_join_next_with_id() {
      failures.extend(self.finish(outcome)?);
    }
    Ok(failures)
  }

  /// Wait for a request and report any reply failure.
  pub(super) async fn join_next(&mut self) -> Result<Option<RequestFailure>> {
    let Some(outcome) = self.task.join_next_with_id().await
    else {
      return Ok(None);
    };
    self.finish(outcome)
  }

  /// Unregister a joined task before reporting any per-request failure.
  fn finish(&mut self, outcome: TaskOutcome) -> Result<Option<RequestFailure>> {
    let task_id = match &outcome {
      Ok((task_id, _)) => *task_id,
      Err(error) => error.id(),
    };
    let request = self
      .request_by_task
      .remove(&task_id)
      .context("Forge completed an unregistered request task")?;
    let request_id = request.request_id;
    let failure = match outcome {
      Ok((_, Ok(()))) => return Ok(None),
      Ok((_, Err(error))) => RequestFailure::SendFailed {
        request,
        error: error.context(format!("Forge request {request_id} failed to deliver its response")),
      },
      Err(error) => RequestFailure::Unanswered {
        request,
        error: crate::HostError::from(error)
          .context(format!("Forge request {request_id} task failed")),
      },
    };
    Ok(Some(failure))
  }
}

/// Distinguish a failed send from a task that produced no reply.
pub(super) enum RequestFailure {
  /// Output rejected the task's response.
  SendFailed {
    request: Arc<RequestTrace>,
    error: crate::HostError,
  },
  /// The task panicked or was cancelled before it could answer the request.
  Unanswered {
    request: Arc<RequestTrace>,
    error: crate::HostError,
  },
}

impl RequestFailure {
  /// Extract the diagnostic when shutdown can no longer answer a request.
  pub(super) fn into_error(self) -> crate::HostError {
    match self {
      Self::SendFailed { error, .. } | Self::Unanswered { error, .. } => error,
    }
  }
}
