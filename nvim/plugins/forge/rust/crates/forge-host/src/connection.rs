use std::collections::VecDeque;
use std::future::Future;
use std::sync::Arc;
use std::time::Duration;

use crate::error::{Context, Result, ensure};
use crate::router::IncomingRequest;
use crate::rpc::{CacheStatus, HostInitialize, Initialized, ShutdownResult, VersionMismatch};
use crate::services::{SHUTDOWN_DEADLINE, Services};
use forge_protocol::credit::{Consumption, ReceiveCredit};
use forge_protocol::frame::JsonLineReader;
use forge_protocol::message::{Message, Response};
use forge_protocol::outbound::{self, FrameTrace, MessageReceiver, MessageSender, RequestTrace};
use serde::Deserialize;
use tokio::io::{AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::sync::{Semaphore, oneshot};
use tokio::task::JoinHandle;
use tokio::time::{Instant, timeout};
const WRITER_STOP_DEADLINE: Duration = Duration::from_millis(100);
/// Bounds the wait for cancelled requests and the terminal response after the connection deadline,
/// so the host releases stdio before the editor's three-second kill instead of relying on it.
const REQUEST_ABORT_DEADLINE: Duration = Duration::from_millis(500);
const RESERVED_CONTROL_REQUESTS: usize = 4;

mod handshake;
mod requests;
mod session_queue;
mod shutdown;
mod status;
mod writer;

use handshake::Handshake;
use requests::{RequestCompletion, RequestTasks};
use status::StatusSubscription;
use writer::{log_response, write_messages};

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

/// Owns one connection's tasks, services and status forwarding.
pub(crate) struct Connection {
    services: Arc<Services>,
    requests: RequestTasks,
    status: StatusSubscription,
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

impl Connection {
    fn new(services: Arc<Services>) -> Self {
        Self {
            services,
            requests: RequestTasks::default(),
            status: StatusSubscription::Idle {
                delivery_timing: false,
            },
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
    async fn run<Input, Output>(&mut self, input: Input, mut output: Output) -> Result<()>
    where
        Input: AsyncRead + Unpin,
        Output: AsyncWrite + Unpin + Send + 'static,
    {
        let mut input = JsonLineReader::new(BufReader::new(input));
        let Handshake {
            bytes: handshake,
            trace: initialize_trace,
            exit_log,
        } = match self.initialize(&mut input, &mut output).await {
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
            if let Some(task) = self.status.finish() {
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
            let settled = self.services.editor_disconnected(Some(&log)).await;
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

    async fn finish_startup(&self, result: Result<()>) -> Result<()> {
        let cleanup = timeout(SHUTDOWN_DEADLINE, self.services.shutdown())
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
        &mut self,
        connection: &mut ConnectionInput<Input>,
        sink: &MessageSender,
    ) -> Result<Option<Arc<RequestTrace>>> {
        let admission = RequestAdmission::new();
        let session_queue = Arc::new(session_queue::SessionQueue::default());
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
            let envelope = match forge_protocol::codec::from_slice::<IncomingRequest>(&line) {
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
            let operation = match self.services.admit(envelope) {
                Ok(operation) => operation,
                Err(error) => {
                    connection.rejections.deliver(
                        sink,
                        request_failure_response(request.request_id, &error),
                        Some(request),
                    )?;
                    continue;
                }
            };
            self.status.start(&self.services.status, sink)?;
            let turn = operation
                .ordered_session()
                .map(|id| session_queue.reserve(id))
                .transpose()?;
            let services = Arc::clone(&self.services);
            let event_sink = sink.clone();
            let sink = sink.for_request(request.clone());
            self.requests.spawn(request.clone(), async move {
                let _permit = permit;
                let request_id = request.request_id;
                let outcome =
                    route_ordered(turn, services.route(operation, &sink, &event_sink)).await;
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
            });
        }
    }
}

/// Hold the session turn until the owner admits the mutation or routing ends.
async fn route_ordered(
    turn: Option<session_queue::SessionTurn>,
    route: impl Future<Output = Result<()>>,
) -> Result<()> {
    let Some(turn) = turn else {
        return route.await;
    };
    turn.wait().await;
    let (admitted, admission) = oneshot::channel();
    let routed = forge_harness::session::ordering::observe(Some(admitted), route);
    tokio::pin!(routed);
    tokio::select! {
        result = &mut routed => result,
        _ = admission => {
            drop(turn);
            routed.await
        }
    }
}
/// Serve one editor connection over standard input and output.
pub async fn serve(diagnostic_skip_line_stats: bool) -> Result<()> {
    let runtime = Arc::new(Services::new()?);
    runtime.repositories.diagnostic_skip_line_stats.store(
        diagnostic_skip_line_stats,
        std::sync::atomic::Ordering::Relaxed,
    );
    let mut host = Connection::new(runtime);
    let input = match forge_protocol::input::ThreadInput::new(std::io::stdin()) {
        Ok(input) => input,
        Err(error) => return host.finish_startup(Err(error.into())).await,
    };
    host.run(input, tokio::io::stdout()).await
}

fn request_failure_response(request_id: u64, error: &crate::HostError) -> Response {
    let crate::HostError::Harness(error) = error.kind() else {
        return Response::failure(request_id, "request_failed", error.diagnostic_message());
    };
    forge_harness_service::request_failure_response(request_id, error)
}

fn request_trace(envelope: &IncomingRequest) -> Arc<RequestTrace> {
    Arc::new(RequestTrace {
        request_id: envelope.request.id,
        session_id: envelope.session_id.clone(),
        method: envelope.request.method.clone(),
        received: std::time::Instant::now(),
    })
}

/// How one joined request task ended. Neither failure closes the connection: an undeliverable
/// response affects only its own request, and an unanswered request still receives a failure.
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
    let envelope: IncomingRequest = forge_protocol::codec::from_slice(line)?;
    envelope.validate_context()?;
    ensure!(
        envelope.request.method == "host.transport.consumed",
        "request arrived after shutdown"
    );
    credit.grant(envelope.request.decode_params::<Consumption>()?)?;
    Ok(())
}

fn log_request(envelope: &IncomingRequest, bytes: usize) {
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rpc::Shutdown;
    use forge_protocol::RpcRequest;
    use tokio::io::AsyncBufReadExt;

    /// A test-local gate holds the decoded question before reaching its owner.
    /// The public adapter has no pre-enqueue wait to control over stdio.
    #[tokio::test]
    async fn question_admission_precedes_later_mutations() -> Result<()> {
        use std::{future::poll_fn, task::Poll};

        let services = Services::new()?;
        for decision in [
            "session.active.question.answer",
            "session.active.question.skip",
        ] {
            let queue = Arc::new(session_queue::SessionQueue::default());
            let reserve = |id, session: &str, method| -> Result<_> {
                let operation = services.admit(IncomingRequest {
                    session_id: Some(session.to_owned()),
                    request: forge_protocol::message::Request::new(id, method, ())?,
                })?;
                operation
                    .ordered_session()
                    .map(|id| queue.reserve(id))
                    .transpose()
            };
            let question = reserve(1, "first", decision)?.context("question must be ordered")?;
            let cancelled = reserve(2, "first", "session.active.command.apply")?;
            let later = reserve(5, "first", "session.active.command.apply")?
                .context("mutation must be ordered")?;
            let read = reserve(3, "first", "session.active.input.get")?;
            assert!(read.is_none());
            let other = reserve(4, "second", "session.active.command.apply")?
                .context("other session mutation must be ordered")?;

            let (release, gate) = oneshot::channel();
            let sent = std::cell::Cell::new(false);
            let deciding = route_ordered(Some(question), async {
                gate.await?;
                sent.set(true);
                Ok(())
            });
            let following = route_ordered(Some(later), async {
                assert!(sent.get(), "a mutation passed the pending question");
                Ok(())
            });
            tokio::pin!(deciding, following);

            assert!(poll_fn(|cx| Poll::Ready(deciding.as_mut().poll(cx).is_pending())).await);
            assert!(poll_fn(|cx| Poll::Ready(following.as_mut().poll(cx).is_pending())).await);
            route_ordered(read, async { Ok(()) }).await?;
            route_ordered(Some(other), async { Ok(()) }).await?;
            drop(cancelled);
            release.send(()).expect("test owns the question gate");
            deciding.await?;
            following.await?;
        }
        Ok(())
    }
    #[tokio::test]
    async fn malformed_handshake_closes_runtime_admission() -> Result<()> {
        let mut host = Connection::new(Arc::new(Services::new()?));
        let error = host
            .run(&b"malformed\n"[..], tokio::io::sink())
            .await
            .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("decode Forge initialize request")
        );
        let error = host
            .services
            .reservations
            .reserve(
                &host.services.writer,
                std::env::current_dir()?,
                forge_git::writer::GitWriteAction::Push,
            )
            .await
            .err()
            .expect("admission closed");
        assert!(error.to_string().contains("closed"));
        Ok(())
    }

    /// Rejections produced while the editor stops reading output wait for capacity in order, and
    /// the connection survives to answer each one and shut down cleanly once reading resumes.
    #[tokio::test]
    async fn saturated_output_delays_rejections_without_closing_the_connection() -> Result<()> {
        // Enough malformed requests to fill the ordinary output lane while the writer is blocked.
        let rejected = forge_protocol::MAX_PENDING_FRAMES + 64;
        let mut host = Connection::new(Arc::new(Services::new()?));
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
        let mut host = Connection::new(Arc::new(Services::new()?));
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
