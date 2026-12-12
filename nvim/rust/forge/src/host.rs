use std::collections::{HashMap, VecDeque};
use std::future::{Future, poll_fn};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use anyhow::{Context, Result, ensure};
use forge_protocol::credit::{Consumption, ReceiveCredit};
use forge_protocol::frame::JsonLineReader;
use forge_protocol::message::{Message, Request, Response};
use forge_protocol::outbound::{self, MessageReceiver, MessageSender};
use serde::Deserialize;
use serde_json::{Value, json};
use tokio::io::{AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::sync::{Semaphore, oneshot};
use tokio::task::{Id, JoinError, JoinHandle, JoinSet};
use tokio::time::{Instant, timeout};
use tracing::Instrument;

use crate::router::HostRouter;
use crate::runtime::{ForgeRuntime, SHUTDOWN_DEADLINE};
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
    pub(crate) generation_lease: Option<crate::runtime::commit_message::GenerationLease>,
    #[serde(skip)]
    pub(crate) harness_owner: Option<forge_harness::service::PreparedOwner>,
    #[serde(skip)]
    pub(crate) harness_question: Option<forge_harness::service::PreparedQuestionRequest>,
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
            .map_err(anyhow::Error::msg)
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
    request_by_task: HashMap<Id, u64>,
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
        request_id: u64,
        work: impl Future<Output = Result<()>> + Send + 'static,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .expect("Forge request task store poisoned");
        ensure!(!state.closed, "Forge request admission is closed");
        ensure!(
            state.request_by_task.len() < forge_protocol::MAX_ACTIVE_REQUESTS,
            "Forge request task capacity is full"
        );
        ensure!(
            !state
                .request_by_task
                .values()
                .any(|active| *active == request_id),
            "duplicate in-flight Forge request id: {request_id}"
        );
        let task = state.task.spawn(work);
        state.request_by_task.insert(task.id(), request_id);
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
            .copied()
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
            .any(|active| *active == request_id)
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

    async fn run<Input, Output>(&self, input: Input, mut output: Output) -> Result<()>
    where
        Input: AsyncRead + Unpin,
        Output: AsyncWrite + Unpin + Send + 'static,
    {
        let mut input = JsonLineReader::new(BufReader::new(input));
        let initialize_line = input
            .next_frame()
            .await?
            .context("Forge client closed before initialize")?;
        let initialize: RoutedRequestEnvelope =
            serde_json::from_slice(&initialize_line).context("decode Forge initialize request")?;
        ensure!(
            initialize.request.method == "host.initialize",
            "first Forge request must initialize the host"
        );
        let initialize_id = initialize.request.id;
        let git_config_cache_path = initialize
            .request
            .params
            .get("git_config_cache_path")
            .cloned();
        let recovery_directory = initialize.request.params.get("recovery_directory").cloned();
        let status_ignored_directory = initialize
            .request
            .params
            .get("status_ignored_directory")
            .cloned();
        let exit_log = initialize
            .request
            .params
            .get("status_exit_log")
            .and_then(|path| path.as_str())
            .map(std::path::PathBuf::from);
        let mut response = handshake_response(initialize, &self.router)?;
        if response.error().is_none()
            && let Some(directory) = recovery_directory.filter(|value| !value.is_null())
        {
            let configured = serde_json::from_value(directory)
                .map_err(anyhow::Error::from)
                .and_then(|directory| self.runtime.github.configure_recovery(directory));
            if let Err(error) = configured {
                response =
                    Response::failure(initialize_id, "invalid_request", format!("{error:#}"));
            }
        }
        if response.error().is_none()
            && let Some(directory) = status_ignored_directory.filter(|value| !value.is_null())
        {
            let configured = serde_json::from_value(directory)
                .map_err(anyhow::Error::from)
                .and_then(|directory| self.runtime.status.configure_ignored_directory(directory));
            if let Err(error) = configured {
                response =
                    Response::failure(initialize_id, "invalid_request", format!("{error:#}"));
            }
        }
        if response.error().is_none()
            && let Some(path) = git_config_cache_path.filter(|value| !value.is_null())
        {
            let configured: Result<&'static str> = async {
                let path: std::path::PathBuf = serde_json::from_value(path)?;
                self.runtime
                    .repositories
                    .reads
                    .submit(path.as_os_str().len(), move |_| {
                        forge_git::config_location::configure(&path)
                    })?
                    .finish()
                    .await
            }
            .await;
            let cache = match configured {
                Ok(state) => json!({ "state": state }),
                Err(error) => {
                    json!({ "state": "error", "warning": format!("Git configuration location cache: {error:#}") })
                }
            };
            response = Response::success(
                initialize_id,
                json!({
                    "protocol_version": forge_protocol::WIRE_VERSION,
                    "git_config_cache": cache,
                }),
            )?;
        }
        let accepted = response.error().is_none();
        if !accepted {
            output
                .write_all(&outbound::encode(
                    &Message::Response(response),
                    forge_protocol::MAX_FRAME_BYTES,
                )?)
                .await?;
            output
                .flush()
                .await
                .context("flush Forge handshake rejection")?;
            return Ok(());
        }

        let credit = Arc::new(ReceiveCredit::default());
        let handshake = outbound::encode(
            &Message::Response(response),
            forge_protocol::MAX_FRAME_BYTES,
        )?;
        let (sink, stream) = outbound::channel();
        let _scheduling_lag = crate::runtime_lag::spawn();
        let writer_credit = Arc::clone(&credit);
        let (writer_stop, stopped) = oneshot::channel();
        let mut writer = tokio::spawn(async move {
            tokio::select! {
                result = write_messages(output, stream, writer_credit, handshake) => result,
                _ = stopped => anyhow::bail!("Forge writer stopped before output drained"),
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
                    .and_then(|_| anyhow::bail!("Forge writer ended before connection shutdown"));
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
            let _ = writer_stop.send(());
            if let Some(writer) = writer {
                writer.abort();
            }
            if let Some(task) = self.router.finish_status_subscription()? {
                task.abort();
            }
            drop(sink);
            let maintenance_root = self.runtime.harness.initialized_data_root().await;
            let settled = self.runtime.editor_disconnected(Some(&log)).await;
            self.requests.abort_all();
            settled?;
            if let Err(error) = ending
                && !error
                    .downcast_ref::<std::io::Error>()
                    .is_some_and(|e| e.kind() == std::io::ErrorKind::BrokenPipe)
            {
                return Err(error);
            }
            if let Some(root) = maintenance_root {
                reclaim_after_editor_exit(root).await;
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

    async fn read_requests<Input: AsyncRead + Unpin>(
        &self,
        connection: &mut ConnectionInput<Input>,
        sink: &MessageSender,
    ) -> Result<Option<u64>> {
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
            let mut envelope = match serde_json::from_slice::<RoutedRequestEnvelope>(&line) {
                Ok(envelope) => envelope,
                Err(error) => {
                    connection.rejections.deliver(
                        sink,
                        Response::failure(
                            0,
                            "invalid_request",
                            format!("decode Forge request: {error}"),
                        ),
                    )?;
                    continue;
                }
            };
            if matches!(
                envelope.request.method.as_str(),
                "host.transport.consumed" | "host.shutdown"
            ) && let Err(error) = envelope.validate_context()
            {
                connection.rejections.deliver(
                    sink,
                    Response::failure(envelope.request.id, "invalid_request", format!("{error:#}")),
                )?;
                continue;
            }
            if envelope.request.method == "host.transport.consumed" {
                connection
                    .credit
                    .grant(serde_json::from_value::<Consumption>(
                        envelope.request.params,
                    )?)?;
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
                    )?;
                    continue;
                }
            };
            if envelope.request.method == "host.shutdown" {
                return Ok(Some(envelope.request.id));
            }
            if envelope.request.method == "repository.generation" {
                match envelope
                    .validate_context()
                    .and_then(|()| self.runtime.generation.admit(&envelope.request))
                {
                    Ok(lease) => envelope.generation_lease = lease,
                    Err(error) => {
                        connection
                            .rejections
                            .deliver(sink, request_failure_response(envelope.request.id, &error))?;
                        continue;
                    }
                }
            }
            let router = Arc::clone(&self.router);
            let sink = sink.clone();
            let preparation_turn = preparation_order.reserve(&envelope)?;
            let method_name = envelope.request.method.clone();
            let major = !matches!(
                method_name.as_str(),
                "host.transport.consumed"
                    | "host.trace.status"
                    | "session.active.document"
                    | "repository.status"
                    | "session.snapshot"
                    | "session.active.command.status.get"
            ) && !method_name.ends_with(".get")
                && !method_name.ends_with(".list");
            let span = tracing::info_span!(
                "ipc",
                session_id = envelope.session_id.as_deref().unwrap_or("global"),
                request_id = envelope.request.id,
                method = method_name.as_str()
            );
            self.requests.spawn(envelope.request.id, async move {
                let _permit = permit;
                let request_id = envelope.request.id;
                let started = Instant::now();
                if major {
                    tracing::info!(target: "forge::ipc", event_name = "ipc.started");
                } else {
                    tracing::trace!(target: "forge::ipc", event_name = "ipc.started");
                }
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
                    tracing::error!(target: "forge::ipc", event_name = "ipc.failed",
                        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0, error = %format_args!("{error:#}"));
                    // Wait for capacity: a stalled editor must delay this answer, not lose it or
                    // close the connection. The task's error reports only a broken transport.
                    sink.send_response(request_failure_response(request_id, &error))
                        .await?;
                } else if major {
                    tracing::info!(target: "forge::ipc", event_name = "ipc.completed",
                        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
                } else {
                    tracing::trace!(target: "forge::ipc", event_name = "ipc.completed",
                        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
                }
                Ok(())
            }.instrument(span))?;
        }
    }

    async fn shutdown<Input: AsyncRead + Unpin>(
        &self,
        connection: &mut ConnectionDrain<Input>,
        ending: Result<Option<u64>>,
    ) -> Result<()> {
        self.requests.close();
        let mut failure = Vec::new();
        let request_id = match ending {
            Ok(request_id) => request_id,
            Err(error) => {
                failure.push(format!("{error:#}"));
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
                        failure.push(format!("{error:#}"));
                        subscription_done = true;
                    }
                }
            }
            if feature_done
                && pending.is_empty()
                && subscription_done
                && connection.input.rejections.is_empty()
                && let Some(sink) = connection.sink.take()
                && let Some(request_id) = request_id
                && connection.writer.is_some()
            {
                let response = if failure.is_empty() {
                    Response::success(request_id, json!({"shutdown":true}))?
                } else {
                    Response::failure(request_id, "shutdown_incomplete", failure.join("\n"))
                };
                if let Err(error) = sink.send_terminal(Message::Response(response)) {
                    failure.push(error.to_string());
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
                        Ok(Err(error)) => failure.push(format!("{error:#}")),
                        Err(_) => failure.push("Forge runtime shutdown deadline expired".into()),
                    }
                }
                joined = self.requests.join_next(), if !pending.is_empty() => {
                    if let Some(Err(error)) = joined.map(|completion| completion.and_then(RequestCompletion::into_result)) {
                        failure.push(format!("{error:#}"));
                    }
                }
                admitted = connection.input.rejections.next_admission(connection.sink.as_ref()) => {
                    match admitted {
                        Ok(()) => connection.input.rejections.admitted(),
                        Err(error) => {
                            failure.push(format!("Forge request rejection was not delivered: {error}"));
                            connection.input.rejections.clear();
                        }
                    }
                }
                result = pending_task(&mut subscription) => {
                    subscription.take();
                    subscription_done = true;
                    match result {
                        Ok(Ok(())) => {}
                        Ok(Err(error)) => failure.push(format!("Forge status subscription failed: {error:#}")),
                        Err(error) => failure.push(format!("Forge status subscription task failed: {error}")),
                    }
                }
                result = pending_task(&mut connection.writer) => {
                    connection.writer.take();
                    match result {
                        Ok(Ok(())) => {},
                        Ok(Err(error)) => failure.push(format!("{error:#}")),
                        Err(error) => failure.push(format!("Forge writer task failed: {error}")),
                    }
                }
                line = connection.input.input.next_frame(), if connection.input.input_open => {
                    match line {
                        Ok(Some(line)) => {
                            let result = grant_credit(&connection.input.credit, &line);
                            if let Err(error) = result {
                                failure.push(format!("{error:#}"));
                                connection.input.input_open = false;
                            }
                        }
                        Ok(None) => connection.input.input_open = false,
                        Err(error) => {
                            failure.push(error.to_string());
                            connection.input.input_open = false;
                        }
                    }
                }
                _ = tokio::time::sleep_until(request_abort_deadline.unwrap_or(deadline)) => {
                    if request_abort_deadline.is_some() {
                        failure.push(format!("Forge connection did not settle within its cancellation deadline, unfinished request IDs: {pending:?}, terminal response sent: {}", connection.sink.is_none()));
                        break;
                    }
                    if request_id.is_none() {
                        failure.push("Forge connection shutdown deadline expired before output drained after input EOF".into());
                        break;
                    }
                    request_abort_deadline = Some(Instant::now() + REQUEST_ABORT_DEADLINE);
                    if !pending.is_empty() {
                        failure.push(format!("Forge connection shutdown deadline expired, cancelling unfinished request IDs: {pending:?}, feature shutdown complete: {feature_done}"));
                        self.requests.abort_all();
                    }
                }
            }
        }
        match self.router.finish_status_subscription() {
            Ok(Some(task)) => subscription = Some(task),
            Ok(None) => {}
            Err(error) => failure.push(format!("{error:#}")),
        }
        if let Some(task) = subscription {
            task.abort();
            match task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => {
                    failure.push(format!("Forge status subscription failed: {error:#}"))
                }
                Err(error) if error.is_cancelled() => {}
                Err(error) => {
                    failure.push(format!("Forge status subscription task failed: {error}"))
                }
            }
        }
        connection.sink.take();
        connection.input.credit.close();
        if let Some(stop) = connection.writer_stop.take() {
            let _ = stop.send(());
        }
        if let Some(mut writer) = connection.writer.take()
            && timeout(WRITER_STOP_DEADLINE, &mut writer).await.is_err()
        {
            writer.abort();
            failure.push("Forge writer did not stop within its cancellation deadline".into());
        }
        ensure!(failure.is_empty(), "{}", failure.join("\n"));
        Ok(())
    }
}

async fn pending_task<Task: Future + Unpin>(task: &mut Option<Task>) -> Task::Output {
    match task {
        Some(task) => task.await,
        None => std::future::pending().await,
    }
}

pub(crate) struct NvimRunOutcome {
    pub(crate) result: Result<()>,
    pub(crate) shutdown_owned: bool,
}

impl NvimRunOutcome {
    fn pre_connection(error: anyhow::Error) -> Self {
        Self {
            result: Err(error),
            shutdown_owned: false,
        }
    }

    fn connection(result: Result<()>) -> Self {
        Self {
            result,
            shutdown_owned: true,
        }
    }
}

pub(crate) async fn run_nvim(runtime: Arc<ForgeRuntime>) -> NvimRunOutcome {
    let input = match forge_protocol::input::ThreadInput::new(std::io::stdin()) {
        Ok(input) => input,
        Err(error) => return NvimRunOutcome::pre_connection(error.into()),
    };
    NvimRunOutcome::connection(
        ConnectionHost::new(runtime)
            .run(input, tokio::io::stdout())
            .await,
    )
}

async fn reclaim_after_editor_exit(root: std::path::PathBuf) {
    let reclamation =
        tokio::task::spawn_blocking(move || forge_harness::storage::reclaim_pending_objects(&root))
            .await;
    match reclamation {
        Ok(Ok(_)) => {}
        Ok(Err(error)) => tracing::warn!(
            error = %format!("{error:#}"),
            "pending Forge object reclamation failed"
        ),
        Err(error) => tracing::warn!(
            %error,
            "pending Forge object reclamation task did not finish"
        ),
    }
}

fn handshake_response(envelope: RoutedRequestEnvelope, router: &HostRouter) -> Result<Response> {
    if let Err(error) = envelope.validate_context() {
        return Ok(Response::failure(
            envelope.request.id,
            "invalid_request",
            format!("{error:#}"),
        ));
    }
    let request = envelope.request;
    if request
        .params
        .get("protocol_version")
        .and_then(Value::as_u64)
        != Some(u64::from(forge_protocol::WIRE_VERSION))
    {
        return Ok(Response::failure_with_data(
            request.id,
            "protocol_mismatch",
            "Forge client and host wire versions differ. Rebuild Forge and restart the client.",
            json!({"expected_version":forge_protocol::WIRE_VERSION}),
        ));
    }
    if let Err(error) = router.configure(&request.params) {
        return Ok(Response::failure(
            request.id,
            "invalid_request",
            format!("{error:#}"),
        ));
    }
    Ok(Response::success(
        request.id,
        json!({"protocol_version":forge_protocol::WIRE_VERSION}),
    )?)
}

fn request_failure_response(request_id: u64, error: &anyhow::Error) -> Response {
    if let Some(response) = forge_harness::service::session_lease_conflict_response(request_id, error) {
        return response;
    }
    let code = if error.is::<forge_harness::buffer::TranscriptProjectionFailure>() {
        "invalid_state"
    } else {
        forge_harness::broker::request_failure_code(error)
    };
    Response::failure(
        request_id,
        code,
        forge_harness::storage::error_message(error),
    )
}

/// How one joined request task ended. Neither failure closes the connection: an undeliverable
/// response affects only its own request, and an unanswered request still receives a failure.
enum RequestCompletion {
    Delivered,
    /// The task ran to completion, but output rejected its response.
    DeliveryFailed(anyhow::Error),
    /// The task panicked or was cancelled before it could answer `request_id`.
    Unanswered {
        request_id: u64,
        error: anyhow::Error,
    },
}

impl RequestCompletion {
    /// Report the completion as a shutdown failure, which no longer has a live request reader.
    fn into_result(self) -> Result<()> {
        match self {
            Self::Delivered => Ok(()),
            Self::DeliveryFailed(error) | Self::Unanswered { error, .. } => Err(error),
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
    let request_id = state
        .request_by_task
        .remove(&task_id)
        .context("Forge completed an unregistered request task")?;
    Ok(match outcome {
        Ok((_, Ok(()))) => RequestCompletion::Delivered,
        Ok((_, Err(error))) => RequestCompletion::DeliveryFailed(error.context(format!(
            "Forge request {request_id} failed to deliver its response"
        ))),
        Err(error) => RequestCompletion::Unanswered {
            request_id,
            error: anyhow::Error::new(error)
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
    pending: VecDeque<Response>,
}

impl RejectionQueue {
    /// Admit the rejection now when nothing precedes it and control capacity remains.
    fn deliver(&mut self, sink: &MessageSender, response: Response) -> Result<()> {
        if self.pending.is_empty() {
            match sink.send_control(Message::Response(response.clone())) {
                Ok(()) => return Ok(()),
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {}
                Err(error) => return Err(error.into()),
            }
        }
        self.pending.push_back(response);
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
                (Some(sink), Some(response)) => {
                    sink.send_control_wait(Message::Response(response)).await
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
            RequestCompletion::DeliveryFailed(error) => {
                tracing::warn!(target: "forge::ipc", event_name = "ipc.delivery_failed",
                    error = %format_args!("{error:#}"));
                Ok(())
            }
            RequestCompletion::Unanswered { request_id, error } => {
                tracing::error!(target: "forge::ipc", event_name = "ipc.task_failed",
                    request_id, error = %format_args!("{error:#}"));
                self.deliver(sink, request_failure_response(request_id, &error))
            }
        }
    }
}

fn grant_credit(credit: &ReceiveCredit, line: &[u8]) -> Result<()> {
    let envelope: RoutedRequestEnvelope = serde_json::from_slice(line)?;
    envelope.validate_context()?;
    ensure!(
        envelope.request.method == "host.transport.consumed",
        "request arrived after shutdown"
    );
    credit.grant(serde_json::from_value::<Consumption>(
        envelope.request.params,
    )?)?;
    Ok(())
}

async fn write_messages<Output: AsyncWrite + Unpin>(
    mut output: Output,
    mut stream: MessageReceiver,
    credit: Arc<ReceiveCredit>,
    handshake: Vec<u8>,
) -> Result<()> {
    write_frame(&mut output, &credit, &handshake).await?;
    while let Some(frame) = stream.recv().await? {
        write_frame(&mut output, &credit, frame.bytes()).await?;
        if frame.is_terminal() {
            break;
        }
    }
    Ok(())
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
    use tokio::io::AsyncBufReadExt;

    #[tokio::test]
    async fn markdown_preview_uses_only_the_host_handshake() -> Result<()> {
        let host = ConnectionHost::new(Arc::new(ForgeRuntime::new()?));
        let (mut editor_requests, host_input) = tokio::io::duplex(4096);
        let (host_output, editor_frames) = tokio::io::duplex(4096);
        let connection = tokio::spawn(async move { host.run(host_input, host_output).await });
        let mut replies = tokio::io::BufReader::new(editor_frames).lines();
        let initialize = json!({
            "id": 1, "method": "host.initialize",
            "params": { "protocol_version": forge_protocol::WIRE_VERSION },
        });
        editor_requests
            .write_all(format!("{initialize}\n").as_bytes())
            .await?;
        let handshake: Value =
            serde_json::from_str(&replies.next_line().await?.context("handshake")?)?;
        assert_eq!(
            handshake["result"]["protocol_version"],
            forge_protocol::WIRE_VERSION
        );

        let preview = json!({
            "id": 2, "method": "markdown.preview",
            "params": {
                "id": "preview:test", "generation": 9,
                "source": "**See** [label](https://example.test) for $x^2$",
                "width": { "columns": 40, "tabstop": 8 },
            },
        });
        editor_requests
            .write_all(format!("{preview}\n").as_bytes())
            .await?;
        let response: Value =
            serde_json::from_str(&replies.next_line().await?.context("preview result")?)?;
        let result = &response["result"];
        assert_eq!(response["id"], 2);
        assert_eq!(result["generation"], 9);
        assert_eq!(result["block"]["id"], "preview:test");
        assert_eq!(result["block"]["text"], json!(["See label for x^2"]));
        assert_eq!(result["link"][0]["destination"], "https://example.test");
        assert_eq!(
            result["block"]["metadata"]["target"][0]["id"],
            result["link"][0]["target"]
        );

        editor_requests
            .write_all(b"{\"id\":3,\"method\":\"host.shutdown\",\"params\":{}}\n")
            .await?;
        let shutdown: Value =
            serde_json::from_str(&replies.next_line().await?.context("shutdown")?)?;
        assert_eq!(shutdown["id"], 3);
        connection.await??;
        Ok(())
    }

    /// `markdown.source_style` answers after the host handshake alone, echoes the
    /// generation, and returns the source rows unchanged with rendered-mode marks.
    #[tokio::test]
    async fn markdown_source_style_uses_only_the_host_handshake() -> Result<()> {
        let host = ConnectionHost::new(Arc::new(ForgeRuntime::new()?));
        let (mut editor_requests, host_input) = tokio::io::duplex(4096);
        let (host_output, editor_frames) = tokio::io::duplex(4096);
        let connection = tokio::spawn(async move { host.run(host_input, host_output).await });
        let mut replies = tokio::io::BufReader::new(editor_frames).lines();
        let initialize = json!({
            "id": 1, "method": "host.initialize",
            "params": { "protocol_version": forge_protocol::WIRE_VERSION },
        });
        editor_requests
            .write_all(format!("{initialize}\n").as_bytes())
            .await?;
        replies.next_line().await?.context("handshake")?;

        let style = json!({
            "id": 2, "method": "markdown.source_style",
            "params": { "id": "description:test", "generation": 7, "source": "# Title\nbody" },
        });
        editor_requests
            .write_all(format!("{style}\n").as_bytes())
            .await?;
        let response: Value =
            serde_json::from_str(&replies.next_line().await?.context("style result")?)?;
        let result = &response["result"];
        assert_eq!(response["id"], 2, "{response}");
        assert_eq!(result["generation"], 7);
        assert_eq!(result["block"]["id"], "description:test");
        assert_eq!(result["block"]["text"], json!(["# Title", "body"]));
        assert!(
            result["block"]["metadata"]["conceal"]
                .as_array()
                .is_some_and(|conceal| conceal
                    .iter()
                    .any(|mark| mark["range"]["start"]["row"] == 0)),
            "{result}"
        );

        editor_requests
            .write_all(b"{\"id\":3,\"method\":\"host.shutdown\",\"params\":{}}\n")
            .await?;
        let shutdown: Value =
            serde_json::from_str(&replies.next_line().await?.context("shutdown")?)?;
        assert_eq!(shutdown["id"], 3);
        connection.await??;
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
            json!({"id":1,"method":"host.initialize","params":{"protocol_version":forge_protocol::WIRE_VERSION}})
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
                let message: Value = serde_json::from_slice(&frame)?;
                if message["id"] == 0 {
                    assert_eq!(message["error"]["code"], "invalid_request", "{message}");
                    rejection_count += 1;
                }
                if message["id"] == 2 {
                    assert_eq!(message["result"]["shutdown"], true, "{message}");
                    break;
                }
                // Acknowledge in batches, as the editor does, so the writer keeps credit.
                if consumed_frames % 512 == 0 || rejection_count == rejected {
                    let mut acknowledgement = format!(
                        "{}\n",
                        json!({"id":0,"method":"host.transport.consumed","params":{"bytes":consumed_bytes,"frames":consumed_frames}})
                    );
                    if rejection_count == rejected && !shutdown_sent {
                        shutdown_sent = true;
                        acknowledgement.push_str(&format!(
                            "{}\n",
                            json!({"id":2,"method":"host.shutdown","params":{}})
                        ));
                    }
                    editor_requests
                        .write_all(acknowledgement.as_bytes())
                        .await?;
                }
            }
            assert_eq!(rejection_count, rejected);
            Ok::<_, anyhow::Error>(())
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
                    json!({"id":1,"method":"host.initialize","params":{"protocol_version":forge_protocol::WIRE_VERSION}}),
                    json!({"id":2,"method":"host.shutdown","params":{}}),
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
