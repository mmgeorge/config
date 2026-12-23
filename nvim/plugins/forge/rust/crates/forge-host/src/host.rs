use std::collections::{HashMap, VecDeque};
use std::future::{Future, poll_fn};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use crate::error::{Context, Result, ensure};
use crate::router::HostRouter;
use crate::rpc::{CacheStatus, HostInitialize, Initialized, ShutdownResult, VersionMismatch};
use crate::runtime::{ForgeRuntime, SHUTDOWN_DEADLINE};
use forge_protocol::credit::{Consumption, ReceiveCredit};
use forge_protocol::frame::JsonLineReader;
use forge_protocol::message::{Message, Request, Response};
use forge_protocol::outbound::{self, FrameTrace, MessageReceiver, MessageSender, RequestTrace};
use serde::Deserialize;
use tokio::io::{AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::sync::{Semaphore, oneshot};
use tokio::task::{Id, JoinError, JoinHandle, JoinSet};
use tokio::time::{Instant, timeout};
const WRITER_STOP_DEADLINE: Duration = Duration::from_millis(100);
/// Bounds the wait for cancelled requests and the terminal response after the connection deadline,
/// so the host releases stdio before the editor's three-second kill instead of relying on it.
const REQUEST_ABORT_DEADLINE: Duration = Duration::from_millis(500);
const RESERVED_CONTROL_REQUESTS: usize = 4;

mod preparation;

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
        let control = forge_protocol::contract::method_policy(method).is_some_and(|policy| {
            policy.admission == forge_protocol::method_policy::Admission::Control
        });
        if control {
            Arc::clone(&self.control)
                .try_acquire_owned()
                .or_else(|_| Arc::clone(&self.ordinary).try_acquire_owned())
        } else {
            Arc::clone(&self.ordinary).try_acquire_owned()
        }
    }
}

type TaskOutcome = std::result::Result<(Id, Result<()>), JoinError>;

#[derive(Deserialize)]
pub(crate) struct RoutedRequestEnvelope {
    #[serde(skip)]
    pub(crate) generation: Option<forge_harness::service::commit_message::AdmittedGeneration>,
    #[serde(skip)]
    pub(crate) prepared: Option<forge_harness_service::PreparedRequest>,
    #[serde(default)]
    pub(crate) session_id: Option<String>,
    #[serde(flatten)]
    pub(crate) request: Request,
}

impl RoutedRequestEnvelope {
    pub(crate) fn validate_context(&self) -> Result<()> {
        forge_protocol::contract::method_policy(&self.request.method)
            .context("unknown Forge method")?
            .validate_session(self.session_id.as_deref())
            .map_err(crate::HostError::Rejected)
    }
}

/// Retains request tasks and their IDs until completion, including after a drain timeout.
#[derive(Default)]
pub(crate) struct RequestTaskStore {
    state: Mutex<RequestTaskState>,
}

#[derive(Default)]
struct RequestTaskState {
    closed: bool,
    task: JoinSet<Result<()>>,
    request_by_task: HashMap<Id, Arc<RequestTrace>>,
}

/// Owns one connection's admission, writer, consumption credit, and request drainage.
pub(crate) struct ConnectionHost {
    runtime: Arc<ForgeRuntime>,
    router: Arc<HostRouter>,
    requests: Arc<RequestTaskStore>,
}

struct ConnectionInput<Input> {
    input: JsonLineReader<BufReader<Input>>,
    input_open: bool,
    credit: Arc<ReceiveCredit>,
    /// Survives the request loop so shutdown still answers rejections queued under saturation.
    rejections: RejectionQueue,
}

struct ConnectionDrain<Input> {
    input: ConnectionInput<Input>,
    sink: Option<MessageSender>,
    writer: Option<JoinHandle<Result<()>>>,
    writer_stop: Option<oneshot::Sender<()>>,
}

impl RequestTaskStore {
    fn spawn(
        &self,
        request: Arc<RequestTrace>,
        work: impl Future<Output = Result<()>> + Send + 'static,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .expect("Forge request task store poisoned");
        let request_id = request.request_id;
        ensure!(!state.closed, "Forge request admission is closed");
        ensure!(
            state.request_by_task.len() < forge_protocol::MAX_ACTIVE_REQUESTS,
            "Forge request task capacity is full"
        );
        ensure!(
            !state
                .request_by_task
                .values()
                .any(|active| active.request_id == request_id),
            "duplicate in-flight Forge request id: {request_id}"
        );
        let task = state.task.spawn(work);
        state.request_by_task.insert(task.id(), request);
        Ok(())
    }

    fn close(&self) {
        self.state
            .lock()
            .expect("Forge request task store poisoned")
            .closed = true;
    }

    fn abort_all(&self) {
        self.state
            .lock()
            .expect("Forge request task store poisoned")
            .task
            .abort_all();
    }

    fn pending(&self) -> Vec<u64> {
        let mut request: Vec<_> = self
            .state
            .lock()
            .expect("Forge request task store poisoned")
            .request_by_task
            .values()
            .map(|request| request.request_id)
            .collect();
        request.sort_unstable();
        request
    }

    fn is_empty(&self) -> bool {
        self.state
            .lock()
            .expect("Forge request task store poisoned")
            .task
            .is_empty()
    }

    fn contains(&self, request_id: u64) -> bool {
        self.state
            .lock()
            .expect("Forge request task store poisoned")
            .request_by_task
            .values()
            .any(|active| active.request_id == request_id)
    }

    fn reap(&self) -> Result<Vec<RequestCompletion>> {
        let mut state = self
            .state
            .lock()
            .expect("Forge request task store poisoned");
        let mut completion = Vec::new();
        while let Some(outcome) = state.task.try_join_next_with_id() {
            completion.push(complete_request(&mut state, outcome)?);
        }
        Ok(completion)
    }

    async fn join_next(&self) -> Option<Result<RequestCompletion>> {
        poll_fn(|context| {
            let mut state = self
                .state
                .lock()
                .expect("Forge request task store poisoned");
            state
                .task
                .poll_join_next_with_id(context)
                .map(|outcome| outcome.map(|outcome| complete_request(&mut state, outcome)))
        })
        .await
    }
}

impl ConnectionHost {
    fn new(runtime: Arc<ForgeRuntime>) -> Self {
        Self {
            router: Arc::new(HostRouter::new(Arc::clone(&runtime))),
            requests: Arc::clone(&runtime.requests),
            runtime,
        }
    }

    #[tracing::instrument(
        target = "forge::result",
        level = "info",
        skip_all,
        fields(event_name = "ipc.connection.closed"),
        ret,
        err(level = "error")
    )]
    async fn run<Input, Output>(&self, input: Input, mut output: Output) -> Result<()>
    where
        Input: AsyncRead + Unpin,
        Output: AsyncWrite + Unpin + Send + 'static,
    {
        let mut input = JsonLineReader::new(BufReader::new(input));
        let Handshake { bytes: handshake, trace: initialize_trace, exit_log } =
            match self.initialize(&mut input, &mut output).await {
                Ok(Some(handshake)) => handshake,
                Ok(None) => return self.finish_startup(Ok(())).await,
                Err(error) => return self.finish_startup(Err(error)).await,
            };
        let credit = Arc::new(ReceiveCredit::default());
        let (sink, stream) = outbound::channel();
        let writer_credit = Arc::clone(&credit);
        let (writer_stop, stopped) = oneshot::channel();
        let mut writer = tokio::spawn(async move {
            tokio::select! {
                result = write_messages(output, stream, writer_credit, handshake, initialize_trace) => result,
                _ = stopped => crate::error::bail!("Forge writer stopped before output drained"),
            }
        });
        let mut input = ConnectionInput {
            input,
            input_open: true,
            credit,
            rejections: RejectionQueue::default(),
        };
        let (ending, writer) = tokio::select! {
            result = &mut writer => {
                let ending = result.context("Forge writer task failed")
                    .and_then(|result| result)
                    .and_then(|_| crate::error::bail!("Forge writer ended before connection shutdown"));
                (ending, None)
            }
            ending = self.read_requests(&mut input, &sink) => (ending, Some(writer)),
        };
        if let Some(log) = exit_log
            && !matches!(ending, Ok(Some(_)))
        {
            // The editor no longer consumes output or grants credit. Git settlement must
            // not wait on either pipe, or be cancelled by the transport drain deadline.
            self.requests.close();
            input.credit.close();
            let mut failures = Vec::new();
            let _ = writer_stop.send(());
            if let Some(writer) = writer {
                writer.abort();
                match writer.await {
                    Ok(Ok(())) => {}
                    Ok(Err(error)) => {
                        failures.push(error.context("Forge writer failed after editor exit"))
                    }
                    Err(error) if error.is_cancelled() => {}
                    Err(error) => failures.push(
                        crate::HostError::from(error)
                            .context("collect Forge writer after editor exit"),
                    ),
                }
            }
            if let Some(task) = match self.router.finish_status_subscription() {
                Ok(task) => task,
                Err(error) => {
                    failures.push(error);
                    None
                }
            } {
                task.abort();
                match task.await {
                    Ok(Ok(())) => {}
                    Ok(Err(error)) => failures
                        .push(error.context("Forge status subscription failed after editor exit")),
                    Err(error) if error.is_cancelled() => {}
                    Err(error) => failures.push(
                        crate::HostError::from(error)
                            .context("collect Forge status subscription after editor exit"),
                    ),
                }
            }
            drop(sink);
            let settled = self.runtime.editor_disconnected(Some(&log)).await;
            self.requests.abort_all();
            if let Err(error) = settled {
                failures.push(error);
            }
            if let Err(error) = ending
                && !matches!(error.kind(), crate::HostError::Io(e) if e.kind() == std::io::ErrorKind::BrokenPipe)
            {
                failures.push(error);
            }
            if let Some(error) = crate::HostError::combine_all(failures) {
                return Err(error);
            }
            return Ok(());
        }
        let mut connection = ConnectionDrain {
            input,
            sink: Some(sink),
            writer,
            writer_stop: Some(writer_stop),
        };
        self.shutdown(&mut connection, ending).await
    }

    async fn initialize<Input: AsyncRead + Unpin, Output: AsyncWrite + Unpin>(
        &self,
        input: &mut JsonLineReader<BufReader<Input>>,
        output: &mut Output,
    ) -> Result<Option<Handshake>> {
        let initialize_line = input
            .next_frame()
            .await?
            .context("Forge client closed before initialize")?;
        let initialize: RoutedRequestEnvelope = forge_protocol::codec::from_slice(&initialize_line)
            .context("decode Forge initialize request")?;
        ensure!(
            initialize.request.method == "host.initialize",
            "first Forge request must initialize the host"
        );
        let initialize_trace = request_trace(&initialize);
        let initialize_id = initialize_trace.request_id;
        log_request(&initialize, initialize_line.len());
        let mut exit_log = None;
        let response = match handshake_response(initialize, &self.router)? {
            Err(response) => response,
            Ok(options) => {
                exit_log = options.status_exit_log.clone();
                match self.configure_services(options).await {
                    Ok(cache) => Response::success(
                        initialize_id,
                        Initialized {
                            protocol_version: crate::WIRE_VERSION,
                            provider_registry: self.router.provider_registry(),
                            git_config_cache: cache,
                        },
                    )?,
                    Err(error) => Response::failure(
                        initialize_id, "invalid_request", error.diagnostic_message(),
                    ),
                }
            }
        };
        if response.error().is_some() {
            let error_code = response
                .error()
                .map_or_else(|| "unknown".to_owned(), |error| error.code.clone());
            tracing::error!(
                target: "forge::record",
                event_name = "ipc.request.failed",
                direction = "outgoing",
                request_id = initialize_id,
                method = %initialize_trace.method,
                session_id = initialize_trace.session_id.as_deref().unwrap_or("global"),
                error_code,
            );
            let bytes = outbound::encode(
                &Message::Response(response),
                forge_protocol::MAX_FRAME_BYTES,
            )?;
            let written = async {
                output.write_all(&bytes).await?;
                output.flush().await.context("flush Forge handshake rejection")
            }
            .await;
            log_response(
                initialize_id,
                Some(&initialize_trace),
                Some(&error_code),
                false,
                bytes.len(),
                written.is_ok(),
            );
            written?;
            return Ok(None);
        }
        let handshake = outbound::encode(
            &Message::Response(response),
            forge_protocol::MAX_FRAME_BYTES,
        )?;
        Ok(Some(Handshake { bytes: handshake, trace: initialize_trace, exit_log }))
    }

    async fn configure_services(&self, options: HostInitialize) -> Result<Option<CacheStatus>> {
        if let Some(directory) = options.recovery_directory {
            self.runtime.github.configure_recovery(directory)?;
        }
        if let Some(directory) = options.status_ignored_directory {
            self.runtime.status.configure_ignored_directory(directory)?;
        }
        let Some(path) = options.git_config_cache_path else {
            return Ok(None);
        };
        let configured: Result<&'static str> = async {
            self.runtime
                .repositories
                .reads
                .submit(path.as_os_str().len(), move |_| {
                    forge_git::config_location::configure(&path)
                })
                .map_err(forge_git::GitError::from)?
                .finish()
                .await
                .map_err(crate::HostError::from)
        }
        .await;
        let cache = match configured {
            Ok(state) => CacheStatus {
                state: state.into(),
                warning: None,
            },
            Err(error) => CacheStatus {
                state: "error".into(),
                warning: Some(format!("Git configuration location cache: {error:#}")),
            },
        };
        Ok(Some(cache))
    }

    async fn finish_startup(&self, result: Result<()>) -> Result<()> {
        let cleanup = timeout(SHUTDOWN_DEADLINE, self.runtime.shutdown())
            .await
            .context("Forge runtime shutdown deadline expired")
            .and_then(|result| result);
        match (result, cleanup) {
            (Err(error), Err(cleanup)) => Err(crate::HostError::combine(error, cleanup)),
            (Err(error), _) | (_, Err(error)) => Err(error),
            _ => Ok(()),
        }
    }

    async fn read_requests<Input: AsyncRead + Unpin>(
        &self,
        connection: &mut ConnectionInput<Input>,
        sink: &MessageSender,
    ) -> Result<Option<Arc<RequestTrace>>> {
        let admission = RequestAdmission::new();
        let preparation_order = Arc::new(preparation::PreparationOrder::default());
        loop {
            let line = tokio::select! {
                error = sink.failed() => return Err(error.into()),
                admitted = connection.rejections.next_admission(Some(sink)) => {
                    admitted?;
                    connection.rejections.admitted();
                    continue;
                }
                joined = self.requests.join_next(), if !self.requests.is_empty() => {
                    if let Some(completion) = joined { connection.rejections.settle(sink, completion?)?; }
                    continue;
                }
                line = connection.input.next_frame() => line?,
            };
            let Some(line) = line else {
                connection.input_open = false;
                return Ok(None);
            };
            let mut envelope =
                match forge_protocol::codec::from_slice::<RoutedRequestEnvelope>(&line) {
                    Ok(envelope) => envelope,
                    Err(error) => {
                        connection.rejections.deliver(
                            sink,
                            Response::failure(
                                0,
                                "invalid_request",
                                format!("decode Forge request: {error}"),
                            ),
                            None,
                        )?;
                        continue;
                    }
                };
            if envelope.request.method != "host.transport.consumed" {
                log_request(&envelope, line.len());
            }
            if matches!(
                envelope.request.method.as_str(),
                "host.transport.consumed" | "host.shutdown"
            ) && let Err(error) = envelope.validate_context()
            {
                connection.rejections.deliver(
                    sink,
                    Response::failure(
                        envelope.request.id,
                        "invalid_request",
                        error.diagnostic_message(),
                    ),
                    Some(request_trace(&envelope)),
                )?;
                continue;
            }
            if envelope.request.method == "host.transport.consumed" {
                connection
                    .credit
                    .grant(envelope.request.decode_params::<Consumption>()?)?;
                continue;
            }
            for completion in self.requests.reap()? {
                connection.rejections.settle(sink, completion)?;
            }
            ensure!(
                !self.requests.contains(envelope.request.id),
                "duplicate in-flight Forge request id: {}",
                envelope.request.id
            );
            let request = request_trace(&envelope);
            let permit = match admission.acquire(&envelope.request.method) {
                Ok(permit) => permit,
                Err(_) => {
                    connection.rejections.deliver(
                        sink,
                        Response::failure(
                            envelope.request.id,
                            "busy",
                            "Forge request admission is full",
                        ),
                        Some(request),
                    )?;
                    continue;
                }
            };
            if envelope.request.method == "host.shutdown" {
                return Ok(Some(request));
            }
            if envelope.request.method == "repository.generation" {
                match envelope.validate_context().and_then(|()| {
                    let request = envelope.request.take_params()?;
                    Ok(self.runtime.harness.sessions.admit_generation(envelope.request.id, request)?)
                }) {
                    Ok(admitted) => envelope.generation = Some(admitted),
                    Err(error) => {
                        connection
                            .rejections
                            .deliver(
                                sink,
                                request_failure_response(envelope.request.id, &error),
                                Some(request),
                            )?;
                        continue;
                    }
                }
            }
            let router = Arc::clone(&self.router);
            let sink = sink.for_request(request.clone());
            let preparation_turn = preparation_order.reserve(&envelope)?;
            self.requests.spawn(request.clone(), async move {
                let _permit = permit;
                let request_id = envelope.request.id;
                let outcome = async {
                    if let Some(turn) = &preparation_turn {
                        turn.wait().await;
                    }
                    let prepared = router.prepare(&mut envelope).await;
                    let method = prepared?;
                    let (admitted, admission) = oneshot::channel();
                    let routed = forge_harness::admission::observe(
                        Some(admitted),
                        router.route(envelope, method, &sink),
                    );
                    tokio::pin!(routed);
                    tokio::select! {
                        result = &mut routed => result,
                        _ = admission => {
                            drop(preparation_turn);
                            routed.await
                        }
                    }
                }
                .await;
                if let Err(error) = outcome {
                    let response = request_failure_response(request_id, &error);
                    let error_code = response
                        .error()
                        .map_or("unknown", |error| error.code.as_str());
                    tracing::error!(
                        target: "forge::record",
                        event_name = "ipc.request.failed",
                        direction = "outgoing",
                        request_id,
                        method = %request.method,
                        session_id = request.session_id.as_deref().unwrap_or("global"),
                        elapsed_ms = request.received.elapsed().as_millis() as u64,
                        error_code,
                    );
                    // Wait for capacity: a stalled editor must delay this answer, not lose it or
                    // close the connection. The task's error reports only a broken transport.
                    sink.send_response(response).await?;
                }
                Ok(())
            })?;
        }
    }

    async fn shutdown<Input: AsyncRead + Unpin>(
        &self,
        connection: &mut ConnectionDrain<Input>,
        ending: Result<Option<Arc<RequestTrace>>>,
    ) -> Result<()> {
        self.requests.close();
        let mut failure = Vec::new();
        let request = match ending {
            Ok(request) => request,
            Err(error) => {
                failure.push(error);
                connection.input.input_open = false;
                None
            }
        };
        let deadline = Instant::now() + SHUTDOWN_DEADLINE;
        // A native reader can outlive request cancellation. The connection must still return a
        // terminal shutdown response and release stdio within its global deadline.
        let shutdown = timeout(SHUTDOWN_DEADLINE, self.runtime.shutdown());
        tokio::pin!(shutdown);
        let mut feature_done = false;
        let mut subscription_done = false;
        let mut subscription = None;
        // Set when the connection deadline cancels unfinished requests; expiry then ends shutdown
        // even when cancelled work or the terminal response never settles.
        let mut request_abort_deadline = None;
        loop {
            let pending = self.requests.pending();
            if feature_done && pending.is_empty() && !subscription_done && subscription.is_none() {
                match self.router.finish_status_subscription() {
                    Ok(task) => {
                        subscription = task;
                        subscription_done = subscription.is_none();
                    }
                    Err(error) => {
                        failure.push(error);
                        subscription_done = true;
                    }
                }
            }
            if feature_done
                && pending.is_empty()
                && subscription_done
                && connection.input.rejections.is_empty()
                && let Some(sink) = connection.sink.take()
                && let Some(request) = &request
                && connection.writer.is_some()
            {
                let request_id = request.request_id;
                let response = if failure.is_empty() {
                    match Response::success(request_id, ShutdownResult { shutdown: true }) {
                        Ok(response) => response,
                        Err(error) => {
                            failure.push(error.into());
                            Response::failure(
                                request_id,
                                "shutdown_incomplete",
                                render_failures(&failure),
                            )
                        }
                    }
                } else {
                    Response::failure(request_id, "shutdown_incomplete", render_failures(&failure))
                };
                if let Err(error) = sink
                    .for_request(request.clone())
                    .send_terminal_response(response)
                {
                    failure.push(error.into());
                }
            }
            if feature_done
                && pending.is_empty()
                && subscription_done
                && connection.writer.is_none()
            {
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
                joined = self.requests.join_next(), if !pending.is_empty() => {
                    if let Some(Err(error)) = joined.map(|completion| completion.and_then(RequestCompletion::into_result)) {
                        failure.push(error);
                    }
                }
                admitted = connection.input.rejections.next_admission(connection.sink.as_ref()) => {
                    match admitted {
                        Ok(()) => connection.input.rejections.admitted(),
                        Err(error) => {
                            failure.push(crate::HostError::from(error).context("Forge request rejection was not delivered"));
                            connection.input.rejections.clear();
                        }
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
                result = pending_task(&mut connection.writer) => {
                    connection.writer.take();
                    match result {
                        Ok(Ok(())) => {},
                        Ok(Err(error)) => failure.push(error),
                        Err(error) => failure.push(crate::HostError::from(error).context("Forge writer task failed")),
                    }
                }
                line = connection.input.input.next_frame(), if connection.input.input_open => {
                    match line {
                        Ok(Some(line)) => {
                            let result = grant_credit(&connection.input.credit, &line);
                            if let Err(error) = result {
                                failure.push(error);
                                connection.input.input_open = false;
                            }
                        }
                        Ok(None) => connection.input.input_open = false,
                        Err(error) => {
                            failure.push(error.into());
                            connection.input.input_open = false;
                        }
                    }
                }
                _ = tokio::time::sleep_until(request_abort_deadline.unwrap_or(deadline)) => {
                    if request_abort_deadline.is_some() {
                        failure.push(crate::HostError::Rejected(format!("Forge connection did not settle within its cancellation deadline, unfinished request IDs: {pending:?}, terminal response sent: {}", connection.sink.is_none())));
                        break;
                    }
                    if request.is_none() {
                        failure.push(crate::HostError::Deadline {
                            operation: "Forge connection shutdown before output drained after input EOF",
                        });
                        break;
                    }
                    request_abort_deadline = Some(Instant::now() + REQUEST_ABORT_DEADLINE);
                    if !pending.is_empty() {
                        failure.push(crate::HostError::Deadline {
                            operation: "Forge connection shutdown",
                        }.context(format!("cancelling unfinished request IDs: {pending:?}, feature shutdown complete: {feature_done}")));
                        self.requests.abort_all();
                    }
                }
            }
        }
        match self.router.finish_status_subscription() {
            Ok(Some(task)) => subscription = Some(task),
            Ok(None) => {}
            Err(error) => failure.push(error),
        }
        if let Some(task) = subscription {
            task.abort();
            match task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => failure.push(error.context("Forge status subscription failed")),
                Err(error) if error.is_cancelled() => {}
                Err(error) => failure.push(
                    crate::HostError::from(error).context("Forge status subscription task failed"),
                ),
            }
        }
        connection.sink.take();
        connection.input.credit.close();
        if let Some(stop) = connection.writer_stop.take() {
            let _ = stop.send(());
        }
        if let Some(mut writer) = connection.writer.take() {
            match timeout(WRITER_STOP_DEADLINE, &mut writer).await {
                Ok(Ok(Ok(()))) => {}
                Ok(Ok(Err(error))) => failure.push(error),
                Ok(Err(error)) => failure.push(
                    crate::HostError::from(error)
                        .context("Forge writer task failed during shutdown"),
                ),
                Err(error) => {
                    writer.abort();
                    failure.push(
                        crate::HostError::from(error)
                            .context("Forge writer did not stop within its cancellation deadline"),
                    );
                }
            }
        }
        if let Some(error) = crate::HostError::combine_all(failure) {
            return Err(error);
        }
        Ok(())
    }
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

/// Serve one editor connection over standard input and output.
pub async fn serve(diagnostic_skip_line_stats: bool) -> Result<()> {
    let runtime = Arc::new(ForgeRuntime::new()?);
    runtime.repositories.diagnostic_skip_line_stats.store(
        diagnostic_skip_line_stats,
        std::sync::atomic::Ordering::Relaxed,
    );
    let host = ConnectionHost::new(runtime);
    let input = match forge_protocol::input::ThreadInput::new(std::io::stdin()) {
        Ok(input) => input,
        Err(error) => return host.finish_startup(Err(error.into())).await,
    };
    host.run(input, tokio::io::stdout()).await
}

struct Handshake {
    bytes: Vec<u8>,
    trace: Arc<RequestTrace>,
    exit_log: Option<std::path::PathBuf>,
}

fn handshake_response(
    envelope: RoutedRequestEnvelope,
    router: &HostRouter,
) -> Result<std::result::Result<HostInitialize, Response>> {
    let id = envelope.request.id;
    let invalid = |error: crate::HostError| {
        Err(Response::failure(id, "invalid_request", error.diagnostic_message()))
    };
    if let Err(error) = envelope.validate_context() {
        return Ok(invalid(error));
    }
    // Reject older clients before validating the current host's configuration fields.
    #[derive(Deserialize)]
    struct Version {
        protocol_version: u32,
    }
    if !envelope
        .request
        .decode_params::<Version>()
        .is_ok_and(|version| version.protocol_version == crate::WIRE_VERSION)
    {
        return Ok(Err(
            Response::failure_with_details(
                id,
                "protocol_mismatch",
                "Forge client and host wire versions differ. Rebuild Forge and restart the client.",
                VersionMismatch {
                    expected_version: crate::WIRE_VERSION,
                },
            )?,
        ));
    }
    let options = match envelope
        .request
        .decode_params()
        .context("decode Forge host handshake")
        .and_then(|initialize| router.configure(initialize))
    {
        Ok(options) => options,
        Err(error) => return Ok(invalid(error)),
    };
    Ok(Ok(options))
}

fn request_failure_response(request_id: u64, error: &crate::HostError) -> Response {
    let crate::HostError::Harness(error) = error.kind() else {
        return Response::failure(request_id, "request_failed", error.diagnostic_message());
    };
    forge_harness_service::request_failure_response(request_id, error)
}

fn request_trace(envelope: &RoutedRequestEnvelope) -> Arc<RequestTrace> {
    Arc::new(RequestTrace {
        request_id: envelope.request.id,
        session_id: envelope.session_id.clone(),
        method: envelope.request.method.clone(),
        received: std::time::Instant::now(),
    })
}

/// How one joined request task ended. Neither failure closes the connection: an undeliverable
/// response affects only its own request, and an unanswered request still receives a failure.
enum RequestCompletion {
    Delivered,
    /// The task ran to completion, but output rejected its response.
    DeliveryFailed {
        request: Arc<RequestTrace>,
        error: crate::HostError,
    },
    /// The task panicked or was cancelled before it could answer the request.
    Unanswered {
        request: Arc<RequestTrace>,
        error: crate::HostError,
    },
}

impl RequestCompletion {
    /// Report the completion as a shutdown failure, which no longer has a live request reader.
    fn into_result(self) -> Result<()> {
        match self {
            Self::Delivered => Ok(()),
            Self::DeliveryFailed { error, .. } | Self::Unanswered { error, .. } => Err(error),
        }
    }
}

/// Unregister a joined task. Only an unregistered task, which breaks store ownership, is an error.
fn complete_request(
    state: &mut RequestTaskState,
    outcome: TaskOutcome,
) -> Result<RequestCompletion> {
    let task_id = match &outcome {
        Ok((task_id, _)) => *task_id,
        Err(error) => error.id(),
    };
    let request = state
        .request_by_task
        .remove(&task_id)
        .context("Forge completed an unregistered request task")?;
    let request_id = request.request_id;
    Ok(match outcome {
        Ok((_, Ok(()))) => RequestCompletion::Delivered,
        Ok((_, Err(error))) => RequestCompletion::DeliveryFailed {
            request,
            error: error.context(format!(
                "Forge request {request_id} failed to deliver its response"
            )),
        },
        Err(error) => RequestCompletion::Unanswered {
            request,
            error: crate::HostError::from(error)
                .context(format!("Forge request {request_id} task failed")),
        },
    })
}

/// Failure responses produced by the request reader itself, which must not wait for output.
///
/// The reader also receives the editor's consumption acknowledgements, and the writer cannot drain
/// until it reads them, so waiting for capacity there would deadlock a saturated connection.
/// Rejections use the reserved control lane and queue here in order while that lane is full.
#[derive(Default)]
struct RejectionQueue {
    pending: VecDeque<(Response, Option<Arc<RequestTrace>>)>,
}

impl RejectionQueue {
    /// Admit the rejection now when nothing precedes it and control capacity remains.
    fn deliver(
        &mut self,
        sink: &MessageSender,
        response: Response,
        request: Option<Arc<RequestTrace>>,
    ) -> Result<()> {
        if self.pending.is_empty() {
            let sender = match &request {
                Some(request) => sink.for_request(request.clone()),
                None => sink.clone(),
            };
            match sender.try_send_control_response(response.clone()) {
                Ok(()) => return Ok(()),
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {}
                Err(error) => return Err(error.into()),
            }
        }
        self.pending.push_back((response, request));
        Ok(())
    }

    /// Wait for control capacity for the oldest queued rejection, or forever when none is queued.
    ///
    /// Admission is synchronous within one poll, so dropping this future never loses a frame. The
    /// future owns a copy of the rejection, leaving the queue free for the select handler.
    /// Without a sink, as after the terminal response, it also waits forever.
    fn next_admission<'sink>(
        &self,
        sink: Option<&'sink MessageSender>,
    ) -> impl Future<Output = std::io::Result<()>> + use<'sink> {
        let oldest = self.pending.front().cloned();
        async move {
            match (sink, oldest) {
                (Some(sink), Some((response, Some(request)))) => {
                    sink.for_request(request)
                        .send_control_response_wait(response)
                        .await
                }
                (Some(sink), Some((response, None))) => {
                    sink.send_control_response_wait(response).await
                }
                _ => std::future::pending().await,
            }
        }
    }

    /// Record that the oldest rejection was admitted by `next_admission`.
    fn admitted(&mut self) {
        self.pending.pop_front();
    }

    fn is_empty(&self) -> bool {
        self.pending.is_empty()
    }

    /// Discard rejections that a failed transport can no longer deliver.
    fn clear(&mut self) {
        self.pending.clear();
    }

    /// Settle a joined request without closing the connection for one request's failure.
    fn settle(&mut self, sink: &MessageSender, completion: RequestCompletion) -> Result<()> {
        match completion {
            RequestCompletion::Delivered => Ok(()),
            RequestCompletion::DeliveryFailed { request, .. } => {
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
            }
            RequestCompletion::Unanswered { request, error } => {
                let response = request_failure_response(request.request_id, &error);
                let error_code = response
                    .error()
                    .map_or("unknown", |error| error.code.as_str());
                tracing::error!(
                    target: "forge::record",
                    event_name = "ipc.request.unanswered",
                    direction = "outgoing",
                    request_id = request.request_id,
                    method = %request.method,
                    session_id = request.session_id.as_deref().unwrap_or("global"),
                    elapsed_ms = request.received.elapsed().as_millis() as u64,
                    error_code,
                );
                self.deliver(sink, response, Some(request))
            }
        }
    }
}

fn grant_credit(credit: &ReceiveCredit, line: &[u8]) -> Result<()> {
    let envelope: RoutedRequestEnvelope = forge_protocol::codec::from_slice(line)?;
    envelope.validate_context()?;
    ensure!(
        envelope.request.method == "host.transport.consumed",
        "request arrived after shutdown"
    );
    credit.grant(envelope.request.decode_params::<Consumption>()?)?;
    Ok(())
}

async fn write_messages<Output: AsyncWrite + Unpin>(
    mut output: Output,
    mut stream: MessageReceiver,
    credit: Arc<ReceiveCredit>,
    handshake: Vec<u8>,
    initialize: Arc<RequestTrace>,
) -> Result<()> {
    let written = write_frame(&mut output, &credit, &handshake).await;
    log_response(
        initialize.request_id,
        Some(&initialize),
        None,
        false,
        handshake.len(),
        written.is_ok(),
    );
    written?;
    tracing::info!(
        target: "forge::record",
        event_name = "ipc.connection.established",
        direction = "outgoing",
        method = "host.initialize",
    );
    while let Some(frame) = stream.recv().await? {
        let bytes = frame.bytes().len();
        let written = write_frame(&mut output, &credit, frame.bytes()).await;
        match frame.trace() {
            FrameTrace::Response {
                request_id,
                request,
                error_code,
                part,
            } => log_response(
                *request_id,
                request.as_deref(),
                error_code.as_deref(),
                *part,
                bytes,
                written.is_ok(),
            ),
            FrameTrace::Notification { session_id, event } if written.is_ok() => {
                tracing::trace!(
                    target: "forge::record",
                    event_name = "ipc.notification",
                    direction = "outgoing",
                    session_id,
                    event,
                    bytes,
                );
            }
            FrameTrace::Other if written.is_ok() => {
                tracing::trace!(
                    target: "forge::record",
                    event_name = "ipc.message",
                    direction = "outgoing",
                    bytes,
                );
            }
            FrameTrace::Notification { .. } | FrameTrace::Other => {}
        }
        written?;
        if frame.is_terminal() {
            break;
        }
    }
    Ok(())
}

fn log_response(
    request_id: u64,
    request: Option<&RequestTrace>,
    error_code: Option<&str>,
    part: bool,
    bytes: usize,
    written: bool,
) {
    let session_id = request
        .and_then(|request| request.session_id.as_deref())
        .unwrap_or("global");
    let method = request.map(|request| request.method.as_str());
    let elapsed_ms = request.map(|request| request.received.elapsed().as_millis() as u64);
    if written {
        tracing::trace!(
            target: "forge::record",
            event_name = if part { "ipc.response.part" } else { "ipc.response" },
            direction = "outgoing",
            request_id, session_id, method, bytes, elapsed_ms, error_code,
            succeeded = error_code.is_none(),
        );
    } else {
        tracing::warn!(
            target: "forge::record",
            event_name = "ipc.response.write_failed",
            direction = "outgoing",
            request_id, session_id, method, bytes, elapsed_ms, part, error_code,
        );
    }
}

fn log_request(envelope: &RoutedRequestEnvelope, bytes: usize) {
    tracing::trace!(
        target: "forge::record",
        event_name = "ipc.request",
        direction = "incoming",
        request_id = envelope.request.id,
        session_id = envelope.session_id.as_deref().unwrap_or("global"),
        method = %envelope.request.method,
        bytes,
    );
}

async fn write_frame<Output: AsyncWrite + Unpin>(
    output: &mut Output,
    credit: &ReceiveCredit,
    frame: &[u8],
) -> Result<()> {
    credit.reserve(frame.len()).await?;
    output.write_all(frame).await?;
    output.flush().await.context("flush Forge output")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rpc::Shutdown;
    use forge_protocol::RpcRequest;
    use tokio::io::AsyncBufReadExt;

    #[tokio::test]
    async fn malformed_handshake_closes_runtime_admission() -> Result<()> {
        let host = ConnectionHost::new(Arc::new(ForgeRuntime::new()?));
        let error = host.run(&b"malformed\n"[..], tokio::io::sink()).await.unwrap_err();
        assert!(error.to_string().contains("decode Forge initialize request"));
        let error = host.runtime.prepared.prepare(
            &host.runtime.writer,
            std::env::current_dir()?,
            forge_git::writer::GitWriteAction::Push,
        ).await.err().expect("admission closed");
        assert!(error.to_string().contains("closed"));
        Ok(())
    }

    /// Rejections produced while the editor stops reading output wait for capacity in order, and
    /// the connection survives to answer each one and shut down cleanly once reading resumes.
    #[tokio::test]
    async fn saturated_output_delays_rejections_without_closing_the_connection() -> Result<()> {
        // Enough malformed requests to fill the ordinary output lane while the writer is blocked.
        let rejected = forge_protocol::MAX_PENDING_FRAMES + 64;
        let host = ConnectionHost::new(Arc::new(ForgeRuntime::new()?));
        let (mut editor_requests, host_input) = tokio::io::duplex(1 << 20);
        // A small pipe blocks the writer at once, as an editor that stopped draining does.
        let (host_output, editor_frames) = tokio::io::duplex(1024);
        let connection = tokio::spawn(async move { host.run(host_input, host_output).await });
        let mut requests = format!(
            "{}\n",
            forge_protocol::codec::to_string(&HostInitialize::current().into_request(1)?)?
        );
        for _ in 0..rejected {
            requests.push_str("not a request\n");
        }
        editor_requests.write_all(requests.as_bytes()).await?;

        let scenario = async {
            let mut frames = tokio::io::BufReader::new(editor_frames);
            let (mut consumed_bytes, mut consumed_frames) = (0u64, 0u64);
            let mut rejection_count = 0;
            let mut shutdown_sent = false;
            loop {
                let mut frame = Vec::new();
                frames.read_until(b'\n', &mut frame).await?;
                ensure!(!frame.is_empty(), "host output ended before shutdown");
                consumed_bytes += frame.len() as u64;
                consumed_frames += 1;
                let message: Response = forge_protocol::codec::from_slice(&frame)?;
                if message.id == 0 {
                    assert_eq!(
                        message.error().unwrap().code,
                        "invalid_request",
                        "{message:?}"
                    );
                    rejection_count += 1;
                }
                if message.id == 2 {
                    assert!(
                        message.decode_result::<ShutdownResult>()?.unwrap().shutdown,
                        "{message:?}"
                    );
                    break;
                }
                // Acknowledge in batches, as the editor does, so the writer keeps credit.
                if consumed_frames % 512 == 0 || rejection_count == rejected {
                    let mut acknowledgement = format!(
                        "{}\n",
                        forge_protocol::codec::to_string(
                            &Consumption {
                                bytes: consumed_bytes,
                                frames: consumed_frames
                            }
                            .into_request(0)?
                        )?
                    );
                    if rejection_count == rejected && !shutdown_sent {
                        shutdown_sent = true;
                        acknowledgement.push_str(&format!(
                            "{}\n",
                            forge_protocol::codec::to_string(&Shutdown {}.into_request(2)?)?
                        ));
                    }
                    editor_requests
                        .write_all(acknowledgement.as_bytes())
                        .await?;
                }
            }
            assert_eq!(rejection_count, rejected);
            Ok::<_, crate::HostError>(())
        };
        // Outer guard against a hung connection; the scenario itself never waits on time.
        timeout(Duration::from_secs(4), scenario)
            .await
            .context("saturated connection stalled")??;
        connection.await??;
        Ok(())
    }

    /// An editor that never drains output cannot hold shutdown past the cancellation deadline
    /// that follows the connection deadline; the host reports the stall and releases stdio.
    #[tokio::test(start_paused = true)]
    async fn shutdown_ends_after_cancellation_deadline_when_output_never_drains() -> Result<()> {
        let host = ConnectionHost::new(Arc::new(ForgeRuntime::new()?));
        let (mut editor_requests, host_input) = tokio::io::duplex(1 << 16);
        // A one-byte pipe that is never read blocks the writer inside the handshake frame.
        let (host_output, _editor_frames) = tokio::io::duplex(1);
        editor_requests
            .write_all(
                format!(
                    "{}\n{}\n",
                    forge_protocol::codec::to_string(&HostInitialize::current().into_request(1)?)?,
                    forge_protocol::codec::to_string(&Shutdown {}.into_request(2)?)?,
                )
                .as_bytes(),
            )
            .await?;
        // Outer guard on the paused clock; it fires only if shutdown never ends.
        let ended = timeout(SHUTDOWN_DEADLINE * 10, host.run(host_input, host_output))
            .await
            .context("shutdown waited on undrained output forever")?;
        let error = ended.expect_err("an undrained terminal response is a shutdown failure");
        assert!(
            format!("{error:#}").contains("cancellation deadline"),
            "{error:#}"
        );
        Ok(())
    }
}
