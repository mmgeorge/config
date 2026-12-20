//! Output admission bounds encoded storage before serialization starts.

use std::io::{self, Write};
use std::num::NonZeroU64;
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicU64, Ordering},
};
use std::time::Instant;

use crate::message::{Message, RequestEvent, Response, SessionEvent};
use serde::Serialize;

use tokio::sync::{mpsc, watch};

use crate::{MAX_FRAME_BYTES, MAX_PENDING_FRAMES, RESERVED_CONTROL_RECORDS};

#[derive(Serialize)]
struct EventPart<'a, Part> {
    transfer_id: &'a str,
    part: Part,
}

#[derive(Serialize)]
struct TransferComplete {
    part_count: usize,
    total_bytes: usize,
}

impl From<&crate::transfer::JsonTransfer> for TransferComplete {
    fn from(transfer: &crate::transfer::JsonTransfer) -> Self {
        Self {
            part_count: transfer.part_count(),
            total_bytes: transfer.total_bytes(),
        }
    }
}

#[derive(Serialize)]
struct TransferFailure {
    operation_completed: bool,
}

#[derive(Default)]
struct Budget {
    bytes: usize,
    frames: usize,
    normal: usize,
}

type ResponseObserver = Arc<dyn Fn(&Response) -> io::Result<()> + Send + Sync>;

/// Aggregate framing and capacity waits across the frames of one logical message.
#[derive(Default, Serialize)]
pub struct SendTiming {
    wire_bytes: usize,
    frames: usize,
    frame_encode_us: u128,
    capacity_wait_us: u128,
}

impl SendTiming {
    /// Whether any frame was published, independent of time spent probing the size limit.
    pub fn has_traffic(&self) -> bool {
        self.frames != 0 || self.wire_bytes != 0
    }
}

/// Outcome of attempting to send a message as one bounded frame.
pub enum InlineDelivery {
    /// Bytes published on the ordinary lane, including the terminating newline.
    Sent { bytes: usize },
    /// No bytes published. The caller can send the message as a multipart transfer.
    NeedsTransfer { probe_us: u128 },
}

#[derive(Clone)]
pub struct MessageSender {
    sender: mpsc::Sender<EncodedFrame>,
    control_sender: mpsc::Sender<EncodedFrame>,
    budget: Arc<Mutex<Budget>>,
    failure: watch::Sender<Option<Arc<io::Error>>>,
    capacity: watch::Sender<()>,
    transfer: Arc<tokio::sync::Semaphore>,
    event_sequence: Arc<AtomicU64>,
    response_observer: Option<ResponseObserver>,
    request_trace: Option<Arc<RequestTrace>>,
}

pub struct MessageReceiver {
    receiver: mpsc::Receiver<EncodedFrame>,
    control_receiver: mpsc::Receiver<EncodedFrame>,
    failure: watch::Receiver<Option<Arc<io::Error>>>,
}

pub struct EncodedFrame {
    bytes: Vec<u8>,
    terminal: bool,
    reservation: usize,
    control: bool,
    trace: FrameTrace,
    budget: Arc<Mutex<Budget>>,
    capacity: watch::Sender<()>,
}

/// Describe safe correlation fields for one encoded IPC message.
#[derive(Clone, Default)]
pub enum FrameTrace {
    /// The frame carries a response to a Lua request.
    Response {
        request_id: u64,
        request: Option<Arc<RequestTrace>>,
        error_code: Option<Arc<str>>,
        part: bool,
    },
    /// The frame carries a session event to Lua.
    Notification { session_id: String, event: String },
    /// The frame carries another IPC message.
    #[default]
    Other,
}

/// Request metadata retained only in the local output queue.
pub struct RequestTrace {
    pub request_id: u64,
    pub session_id: Option<String>,
    pub method: String,
    pub received: std::time::Instant,
}

struct LimitedWriter {
    bytes: Vec<u8>,
    limit: usize,
}

#[derive(Debug)]
struct SharedIoError(Arc<io::Error>);

impl std::fmt::Display for SharedIoError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(formatter)
    }
}

impl std::error::Error for SharedIoError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        Some(self.0.as_ref())
    }
}

fn shared_failure(failure: Arc<io::Error>) -> io::Error {
    io::Error::new(failure.kind(), SharedIoError(failure))
}

pub fn channel() -> (MessageSender, MessageReceiver) {
    let (sender, receiver) = mpsc::channel(MAX_PENDING_FRAMES);
    let (control_sender, control_receiver) = mpsc::channel(RESERVED_CONTROL_RECORDS);
    let (failure, failed) = watch::channel(None);
    let (capacity, _) = watch::channel(());
    (
        MessageSender {
            sender,
            control_sender,
            budget: Arc::new(Mutex::new(Budget::default())),
            failure,
            capacity,
            transfer: Arc::new(tokio::sync::Semaphore::new(2)),
            event_sequence: Arc::new(AtomicU64::new(0)),
            response_observer: None,
            request_trace: None,
        },
        MessageReceiver {
            receiver,
            control_receiver,
            failure: failed,
        },
    )
}

pub fn encode(message: &impl Serialize, limit: usize) -> io::Result<Vec<u8>> {
    let mut output = LimitedWriter {
        bytes: Vec::new(),
        limit,
    };
    serde_json::to_writer(&mut output, message).map_err(io::Error::from)?;
    output.write_all(b"\n")?;
    Ok(output.bytes)
}

impl MessageSender {
    /// Get whether this output can no longer admit frames, without sending or recording a failure.
    pub fn is_closed(&self) -> bool {
        self.sender.is_closed() || self.failure.borrow().is_some()
    }

    /// Attempt one session-event frame without poisoning the connection when output capacity is unavailable.
    /// A caller retaining the event may retry; this method never waits or begins a multipart transfer.
    pub fn try_send_event(&self, event: &SessionEvent) -> io::Result<()> {
        event.validate().map_err(io::Error::other)?;
        self.try_admit(
            event,
            false,
            false,
            FrameTrace::Notification {
                session_id: event.session_id.clone(),
                event: event.event.clone(),
            },
        )
    }

    /// Offer a retained event with its durable sequence while borrowing the producer payload.
    /// Saturation or an oversized frame leaves the event available to the outbox drain.
    pub fn try_send_publication(
        &self,
        event: &SessionEvent,
        sequence: NonZeroU64,
    ) -> io::Result<()> {
        event.validate().map_err(io::Error::other)?;
        self.try_admit(
            event.publication(sequence),
            false,
            false,
            FrameTrace::Notification {
                session_id: event.session_id.clone(),
                event: event.event.clone(),
            },
        )
    }

    /// Carry safe request metadata to the writer without serializing it on the wire.
    pub fn for_request(&self, request: Arc<RequestTrace>) -> Self {
        let mut sender = self.clone();
        sender.request_trace = Some(request);
        sender
    }

    /// Records a response before transport can fail, without changing event delivery.
    pub fn observe_responses(
        &self,
        observer: impl Fn(&Response) -> io::Result<()> + Send + Sync + 'static,
    ) -> Self {
        let mut sender = self.clone();
        sender.response_observer = Some(Arc::new(observer));
        sender
    }

    /// Use reserved capacity up to the frame ceiling and transfer larger responses losslessly.
    pub async fn send_control_response(&self, response: Response) -> io::Result<()> {
        let trace = self.response_trace(&response, false);
        let mut encoded = serde_json::to_string(&response).map_err(io::Error::other)?;
        encoded.push('\n');
        if encoded.len() <= MAX_FRAME_BYTES {
            if let Some(observer) = &self.response_observer {
                observer(&response)?;
            }
            return self.send_encoded_wait(encoded.into_bytes(), true, trace).await;
        }
        self.send_response_encoded(response, encoded).await
    }

    /// Try to admit one control response while retaining its request ID for transport tracing.
    pub fn try_send_control_response(&self, response: Response) -> io::Result<()> {
        let trace = self.response_trace(&response, false);
        self.admit_traced(Message::Response(response), true, false, trace)
    }

    /// Wait for control capacity while retaining the response request ID for transport tracing.
    pub async fn send_control_response_wait(&self, response: Response) -> io::Result<()> {
        let trace = self.response_trace(&response, false);
        self.send_control_wait_traced(Message::Response(response), trace)
            .await
    }
    /// Deliver a session receipt on reserved output capacity while preserving large event support.
    pub async fn send_control_event(&self, event: SessionEvent) -> io::Result<()> {
        event.validate().map_err(io::Error::other)?;
        let trace = FrameTrace::Notification {
            session_id: event.session_id.clone(),
            event: event.event.clone(),
        };
        if let Ok(encoded) = encode(&event, MAX_FRAME_BYTES) {
            return self.send_encoded_wait(encoded, true, trace).await;
        }
        self.send_event(event).await
    }

    /// Transfers a session event atomically through bounded frames without discarding its payload.
    pub async fn send_event(&self, event: SessionEvent) -> io::Result<()> {
        event.validate().map_err(io::Error::other)?;
        let session_id = event.session_id.clone();
        let trace = FrameTrace::Notification {
            session_id: event.session_id.clone(),
            event: event.event.clone(),
        };
        let message = Message::Event(event);
        let mut encoded = serde_json::to_string(&message).map_err(io::Error::other)?;
        encoded.push('\n');
        if encoded.len() <= MAX_FRAME_BYTES {
            return self.send_encoded_wait(encoded.into_bytes(), false, trace).await;
        }
        let _permit = self.begin_transfer().await?;
        let transfer = crate::transfer::JsonTransfer::from_encoded(encoded);
        let transfer_id = self
            .event_sequence
            .fetch_add(1, Ordering::Relaxed)
            .to_string();
        let completion = TransferComplete::from(&transfer);
        for part in transfer {
            self.send_wait_traced(
                Message::Event(SessionEvent {
                    session_id: session_id.clone(),
                    event: "event.part".into(),
                    payload: serde_json::value::to_raw_value(&EventPart {
                        transfer_id: &transfer_id,
                        part,
                    })
                    .map_err(io::Error::other)?,
                }),
                trace.clone(),
            )
            .await?;
        }
        self.send_wait_traced(
            Message::Event(SessionEvent {
                session_id,
                event: "event.complete".into(),
                payload: serde_json::value::to_raw_value(&EventPart {
                    transfer_id: &transfer_id,
                    part: completion,
                })
                .map_err(io::Error::other)?,
            }),
            trace,
        )
        .await
    }

    /// Records a terminal response before attempting synchronous transport admission.
    pub fn send_terminal_response(&self, response: Response) -> io::Result<()> {
        if let Some(observer) = &self.response_observer {
            observer(&response)?;
        }
        let trace = self.response_trace(&response, false);
        self.admit_traced(Message::Response(response), false, true, trace)
    }

    /// Transfers a complete response without exceeding individual frame limits.
    pub async fn send_response(&self, response: Response) -> io::Result<()> {
        let mut encoded = match serde_json::to_string(&response) {
            Ok(encoded) => encoded,
            Err(error) => {
                if let Some(observer) = &self.response_observer {
                    observer(&response)?;
                }
                let request_id = response.id;
                let failure = Response::failure_with_details(
                    request_id,
                    "result_encoding_failed",
                    format!(
                        "Forge operation completed, but its result cannot be transferred: {error}"
                    ),
                    TransferFailure {
                        operation_completed: true,
                    },
                )
                .map_err(io::Error::other)?;
                let trace = self.response_trace(&failure, false);
                return self
                    .send_wait_traced(Message::Response(failure), trace)
                    .await;
            }
        };
        encoded.push('\n');
        self.send_response_encoded(response, encoded).await
    }

    fn response_trace(&self, response: &Response, part: bool) -> FrameTrace {
        FrameTrace::Response {
            request_id: response.id,
            request: self
                .request_trace
                .as_ref()
                .filter(|request| request.request_id == response.id)
                .cloned(),
            error_code: response.error().map(|error| Arc::from(error.code.as_str())),
            part,
        }
    }

    async fn send_response_encoded(&self, response: Response, encoded: String) -> io::Result<()> {
        if let Some(observer) = &self.response_observer {
            observer(&response)?;
        }
        let request_id = response.id;
        let trace = self.response_trace(&response, false);
        if encoded.len() <= MAX_FRAME_BYTES {
            self.send_encoded_wait(encoded.into_bytes(), false, trace)
                .await?;
            return Ok(());
        }
        let _permit = self.begin_transfer().await?;
        let transfer = crate::transfer::JsonTransfer::from_encoded(encoded);
        let complete = TransferComplete::from(&transfer);
        let part_trace = self.response_trace(&response, true);
        for part in transfer {
            self.send_wait_traced(
                Message::RequestEvent(RequestEvent {
                    request_id,
                    event: "result.part".into(),
                    payload: serde_json::value::to_raw_value(&part).map_err(io::Error::other)?,
                }),
                part_trace.clone(),
            )
            .await?;
            tokio::task::yield_now().await;
        }
        self.send_wait_traced(
            Message::RequestEvent(RequestEvent {
                request_id,
                event: "result.complete".into(),
                payload: serde_json::value::to_raw_value(&complete).map_err(io::Error::other)?,
            }),
            trace,
        )
        .await?;
        Ok(())
    }

    /// Waits for an encoding slot while preserving transport shutdown handling.
    pub async fn begin_transfer(&self) -> io::Result<tokio::sync::OwnedSemaphorePermit> {
        tokio::select! {
            permit = self.transfer.clone().acquire_owned() => permit.map_err(|_| {
                io::Error::new(io::ErrorKind::BrokenPipe, "result transfer admission closed")
            }),
            _ = self.sender.closed() => Err(io::Error::new(io::ErrorKind::BrokenPipe, "output receiver closed")),
            error = self.failed() => Err(error),
        }
    }

    /// Waits for output capacity while the caller retains ownership of the source value.
    ///
    /// Saturation does not poison the connection. Cancellation before admission sends nothing.
    pub async fn send_wait(&self, message: impl Serialize) -> io::Result<()> {
        self.send_wait_with_timing(message, None).await
    }

    /// Wait for ordinary capacity, encode once, and publish those bytes if they fit.
    /// Only a frame-size overflow requests a transfer. Other errors propagate to the caller.
    pub async fn send_inline(
        &self,
        message: &impl Serialize,
        mut timing: Option<&mut SendTiming>,
    ) -> io::Result<InlineDelivery> {
        let frame = self
            .reserve_frame_wait(false, timing.as_deref_mut())
            .await?;
        let started = Instant::now();
        match self.encode_and_publish(frame, message, timing, FrameTrace::default()) {
            Ok(bytes) => Ok(InlineDelivery::Sent { bytes }),
            Err(error) if error.kind() == io::ErrorKind::FileTooLarge => {
                Ok(InlineDelivery::NeedsTransfer {
                    probe_us: started.elapsed().as_micros(),
                })
            }
            Err(error) => Err(error),
        }
    }

    /// Send under the usual admission policy and optionally accumulate successful frame sizes and timings.
    pub async fn send_wait_with_timing(
        &self,
        message: impl Serialize,
        mut timing: Option<&mut SendTiming>,
    ) -> io::Result<()> {
        let frame = self
            .reserve_frame_wait(false, timing.as_deref_mut())
            .await?;
        let result = self.encode_and_publish(frame, message, timing, FrameTrace::default());
        result
            .map(|_| ())
            .map_err(|error| self.record_failure(error))
    }

    /// Admit one ordinary frame, or return `WouldBlock` without closing the transport.
    pub fn send(&self, message: impl Serialize) -> io::Result<()> {
        self.admit(message, false, false)
    }

    /// Admit one advisory frame, such as request progress, that a later frame supersedes.
    ///
    /// Saturation discards the frame instead of waiting, because a stalled consumer must not hold
    /// the producing work. Encoding and transport failures still return an error.
    pub fn send_progress(&self, message: impl Serialize) -> io::Result<()> {
        match self.send(message) {
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => Ok(()),
            result => result,
        }
    }

    /// Admit one reserved control frame, or return `WouldBlock` without closing the transport.
    pub fn send_control(&self, message: impl Serialize) -> io::Result<()> {
        self.admit(message, true, false)
    }

    /// Waits for reserved control capacity without treating congestion as transport failure.
    pub async fn send_control_wait(&self, message: impl Serialize) -> io::Result<()> {
        self.send_control_wait_traced(message, FrameTrace::default())
            .await
    }

    async fn send_control_wait_traced(
        &self,
        message: impl Serialize,
        trace: FrameTrace,
    ) -> io::Result<()> {
        let mut capacity = self.capacity.subscribe();
        loop {
            match self.try_admit(&message, true, false, trace.clone()) {
                Ok(()) => return Ok(()),
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => {}
                Err(error) => return Err(error),
            }
            tokio::select! {
                _ = capacity.changed() => {},
                error = self.failed() => return Err(error),
                _ = self.control_sender.closed() => return Err(io::Error::new(io::ErrorKind::BrokenPipe, "control output closed")),
            }
        }
    }

    pub fn send_terminal(&self, message: impl Serialize) -> io::Result<()> {
        self.admit(message, false, true)
    }

    pub async fn failed(&self) -> io::Error {
        let mut failure = self.failure.subscribe();
        loop {
            if let Some(message) = failure.borrow().clone() {
                return shared_failure(message);
            }
            if failure.changed().await.is_err() {
                return io::Error::new(io::ErrorKind::BrokenPipe, "output failure channel closed");
            }
        }
    }

    fn admit(&self, message: impl Serialize, control: bool, terminal: bool) -> io::Result<()> {
        self.admit_traced(message, control, terminal, FrameTrace::default())
    }

    fn admit_traced(
        &self,
        message: impl Serialize,
        control: bool,
        terminal: bool,
        trace: FrameTrace,
    ) -> io::Result<()> {
        match self.try_admit(message, control, terminal, trace) {
            Err(error) if error.kind() != io::ErrorKind::WouldBlock => {
                Err(self.record_failure(error))
            }
            result => result,
        }
    }

    /// Publish a terminal producer failure to waiting senders and the receiver.
    pub fn record_failure(&self, error: io::Error) -> io::Error {
        let retained = Arc::new(error);
        self.failure.send_if_modified(|slot| {
            if slot.is_some() {
                return false;
            }
            *slot = Some(Arc::clone(&retained));
            true
        });
        shared_failure(retained)
    }

    /// Wait for a lane reservation while retaining the single successful encoding.
    async fn send_encoded_wait(
        &self,
        bytes: Vec<u8>,
        control: bool,
        trace: FrameTrace,
    ) -> io::Result<()> {
        let mut frame = self.reserve_frame_wait(control, None).await?;
        frame.trace = trace;
        self.set_frame_bytes(&mut frame, bytes);
        self.publish_frame(frame)
    }

    async fn send_wait_traced(&self, message: impl Serialize, trace: FrameTrace) -> io::Result<()> {
        let frame = self.reserve_frame_wait(false, None).await?;
        let result = self.encode_and_publish(frame, message, None, trace);
        result
            .map(|_| ())
            .map_err(|error| self.record_failure(error))
    }

    /// Wait for a reservation before allocating the frame or running its serializer.
    async fn reserve_frame_wait(
        &self,
        control: bool,
        mut timing: Option<&mut SendTiming>,
    ) -> io::Result<EncodedFrame> {
        let mut capacity = self.capacity.subscribe();
        loop {
            match self.reserve_frame(control, false) {
                Ok(frame) => return Ok(frame),
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => {}
                Err(error) => return Err(error),
            }
            let waiting = timing.as_ref().map(|_| Instant::now());
            tokio::select! {
                _ = capacity.changed() => {},
                error = self.failed() => return Err(error),
                _ = self.sender.closed() => return Err(io::Error::new(io::ErrorKind::BrokenPipe, "output receiver closed")),
            }
            if let (Some(timing), Some(started)) = (timing.as_deref_mut(), waiting) {
                timing.capacity_wait_us += started.elapsed().as_micros();
            }
        }
    }

    /// Reserve one queue entry before allocating its encoded contents.
    fn reserve_frame(&self, control: bool, terminal: bool) -> io::Result<EncodedFrame> {
        if let Some(failure) = self.failure.borrow().clone() {
            return Err(shared_failure(failure));
        }
        let limit = MAX_FRAME_BYTES;
        {
            let mut budget = self.budget.lock().expect("output budget lock");
            if budget.frames == MAX_PENDING_FRAMES
                || (control && budget.frames - budget.normal == RESERVED_CONTROL_RECORDS)
                || (!control && budget.normal == MAX_PENDING_FRAMES - RESERVED_CONTROL_RECORDS)
            {
                return Err(io::Error::new(
                    io::ErrorKind::WouldBlock,
                    format!(
                        "output admission capacity exhausted: {} queued frames ({} normal), {} queued bytes, requested frame reservation {limit}",
                        budget.frames, budget.normal, budget.bytes
                    ),
                ));
            }
            budget.bytes += limit;
            budget.frames += 1;
            budget.normal += usize::from(!control);
        }
        Ok(EncodedFrame {
            bytes: Vec::new(),
            terminal,
            reservation: limit,
            control,
            trace: FrameTrace::default(),
            budget: Arc::clone(&self.budget),
            capacity: self.capacity.clone(),
        })
    }

    /// Replace the provisional maximum reservation with the actual encoded length.
    fn set_frame_bytes(&self, frame: &mut EncodedFrame, bytes: Vec<u8>) {
        let mut budget = self.budget.lock().expect("output budget lock");
        budget.bytes -= frame.reservation - bytes.len();
        frame.reservation = bytes.len();
        frame.bytes = bytes;
    }

    /// Publish an already reserved frame to its FIFO lane.
    fn publish_frame(&self, frame: EncodedFrame) -> io::Result<()> {
        let sender = if frame.control {
            &self.control_sender
        } else {
            &self.sender
        };
        sender
            .try_send(frame)
            .map_err(|error| io::Error::new(io::ErrorKind::BrokenPipe, error))
    }

    /// Encode only after queue admission succeeds, and release failed reservations by drop.
    fn try_admit(
        &self,
        message: impl Serialize,
        control: bool,
        terminal: bool,
        trace: FrameTrace,
    ) -> io::Result<()> {
        let frame = self.reserve_frame(control, terminal)?;
        self.encode_and_publish(frame, message, None, trace)
            .map(|_| ())
    }

    fn encode_and_publish(
        &self,
        mut frame: EncodedFrame,
        message: impl Serialize,
        timing: Option<&mut SendTiming>,
        trace: FrameTrace,
    ) -> io::Result<usize> {
        let started = timing.as_ref().map(|_| Instant::now());
        let bytes = encode(&message, MAX_FRAME_BYTES)?;
        if let (Some(timing), Some(started)) = (timing, started) {
            timing.frame_encode_us += started.elapsed().as_micros();
            timing.wire_bytes += bytes.len();
            timing.frames += 1;
        }
        let len = bytes.len();
        frame.trace = trace;
        self.set_frame_bytes(&mut frame, bytes);
        self.publish_frame(frame)?;
        Ok(len)
    }
}

impl MessageReceiver {
    pub fn check(&self) -> io::Result<()> {
        match self.failure.borrow().clone() {
            Some(failure) => Err(shared_failure(failure)),
            None => Ok(()),
        }
    }

    /// Drain accepted frames after a producer failure without admitting more writes.
    pub fn try_drain(&mut self) -> io::Result<EncodedFrame> {
        if let Ok(frame) = self.control_receiver.try_recv() {
            return Ok(frame);
        }
        self.receiver.try_recv().map_err(|error| {
            let kind = match error {
                mpsc::error::TryRecvError::Empty => io::ErrorKind::WouldBlock,
                mpsc::error::TryRecvError::Disconnected => io::ErrorKind::UnexpectedEof,
            };
            io::Error::new(kind, error)
        })
    }

    pub fn try_recv(&mut self) -> io::Result<EncodedFrame> {
        self.check()?;
        if let Ok(frame) = self.control_receiver.try_recv() {
            return Ok(frame);
        }
        self.receiver.try_recv().map_err(|error| {
            if let Err(failure) = self.check() {
                return failure;
            }
            let kind = match error {
                mpsc::error::TryRecvError::Empty => io::ErrorKind::WouldBlock,
                mpsc::error::TryRecvError::Disconnected => io::ErrorKind::UnexpectedEof,
            };
            io::Error::new(kind, error)
        })
    }

    pub async fn recv(&mut self) -> io::Result<Option<EncodedFrame>> {
        if let Some(failure) = self.failure.borrow().clone() {
            return Err(shared_failure(failure));
        }
        if let Ok(frame) = self.control_receiver.try_recv() {
            return Ok(Some(frame));
        }
        let frame = tokio::select! {
            biased;
            changed = self.failure.changed() => {
                if changed.is_ok() {
                    self.check()?;
                }
                self.receiver.recv().await
            }
            frame = self.control_receiver.recv() => match frame {
                Some(frame) => Some(frame),
                None => self.receiver.recv().await,
            },
            frame = self.receiver.recv() => frame,
        };
        self.check()?;
        Ok(frame)
    }
}

impl EncodedFrame {
    /// Get the safe correlation metadata attached to this encoded frame.
    pub fn trace(&self) -> &FrameTrace {
        &self.trace
    }

    pub fn decode<T: serde::de::DeserializeOwned>(&self) -> serde_json::Result<T> {
        crate::codec::from_slice(self.bytes())
    }

    pub fn is_terminal(&self) -> bool {
        self.terminal
    }
    pub fn bytes(&self) -> &[u8] {
        &self.bytes
    }
}

impl Drop for EncodedFrame {
    fn drop(&mut self) {
        let mut budget = self.budget.lock().expect("output budget lock");
        budget.bytes -= self.reservation;
        budget.frames -= 1;
        budget.normal -= usize::from(!self.control);
        drop(budget);
        self.capacity.send_replace(());
    }
}

impl Write for LimitedWriter {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        if bytes.len() > self.limit - self.bytes.len() {
            return Err(io::Error::new(
                io::ErrorKind::FileTooLarge,
                format!(
                    "protocol frame encoding requires at least {} bytes, frame budget is {} bytes",
                    self.bytes.len() + bytes.len(),
                    self.limit
                ),
            ));
        }
        self.bytes.extend_from_slice(bytes);
        Ok(bytes.len())
    }
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;
    use std::future::{Future, poll_fn};
    use std::task::Poll;

    #[derive(Debug, thiserror::Error)]
    #[error("typed output cause")]
    struct TypedOutputCause;

    #[test]
    fn failure_latch_preserves_the_original_io_error_source() {
        let (sender, receiver) = channel();
        let returned = sender.record_failure(io::Error::other(TypedOutputCause));
        let received = receiver.check().unwrap_err();

        for error in [&returned, &received] {
            let mut source = std::error::Error::source(error);
            let mut found = false;
            while let Some(cause) = source {
                found |= cause.is::<TypedOutputCause>()
                    || cause
                        .downcast_ref::<io::Error>()
                        .and_then(io::Error::get_ref)
                        .is_some_and(|inner| inner.is::<TypedOutputCause>());
                source = cause.source();
            }
            assert!(
                found,
                "the original output error source must remain inspectable"
            );
        }
    }

    /// Simulate reservations at the private budget boundary without filling a real channel.
    #[tokio::test]
    async fn control_overtakes_bulk_while_inline_encoding_waits_for_frame_release() {
        struct Counted(Cell<usize>);
        impl Serialize for Counted {
            fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                self.0.set(self.0.get() + 1);
                serializer.serialize_u64(42)
            }
        }
        let (sender, mut receiver) = channel();
        let reserved = MAX_PENDING_FRAMES - RESERVED_CONTROL_RECORDS - 1;
        *sender.budget.lock().unwrap() = Budget {
            frames: reserved,
            normal: reserved,
            bytes: 0,
        };
        sender.send("first").unwrap();
        sender.send_progress("discarded").unwrap();
        let expected = Response::success(73, "control".repeat(4096)).unwrap();
        sender
            .send_control_response(expected.clone())
            .await
            .unwrap();
        let frame = receiver.recv().await.unwrap().unwrap();
        let actual: Response = serde_json::from_slice(frame.bytes()).unwrap();
        assert_eq!(
            actual.result().map(serde_json::value::RawValue::get),
            expected.result().map(serde_json::value::RawValue::get)
        );

        let message = Counted(Cell::new(0));
        let mut timing = SendTiming::default();
        {
            let send = sender.send_inline(&message, Some(&mut timing));
            tokio::pin!(send);
            let first = receiver.try_recv().unwrap();
            assert_eq!(first.bytes(), b"\"first\"\n");
            assert!(
                poll_fn(|cx| Poll::Ready(send.as_mut().poll(cx)))
                    .await
                    .is_pending()
            );
            assert_eq!(message.0.get(), 0);
            drop(first);
            assert!(matches!(
                send.await.unwrap(),
                InlineDelivery::Sent { bytes: 3 }
            ));
        }
        assert_eq!(message.0.get(), 1);
        assert_eq!(receiver.try_recv().unwrap().bytes(), b"42\n");
        assert_eq!((timing.frames, timing.wire_bytes), (1, 3));
    }
}
