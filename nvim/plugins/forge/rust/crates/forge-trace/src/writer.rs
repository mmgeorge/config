use std::fs::{self, File, OpenOptions};
use std::io::{self, ErrorKind, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, mpsc};
use std::thread::JoinHandle;
use std::time::{SystemTime, UNIX_EPOCH};

use serde::{Deserialize, Serialize};
use serde_json::Value;

#[derive(serde::Serialize)]
struct Record<'a, T> {
    timestamp_ms: i64,
    session_id: &'a str,
    event: &'a str,
    payload: T,
}
#[derive(serde::Serialize)]
struct Loss {
    count: u64,
    bytes: u64,
    queue_full_count: u64,
    oversize_count: u64,
    encoding_error_count: u64,
    obsolete_count: u64,
    contention_count: u64,
    queue_count: usize,
    queue_bytes: usize,
}
#[derive(serde::Serialize)]
struct Chunk<'a> {
    id: &'a str,
    sequence: usize,
    part_count: usize,
    payload_hex: String,
}
#[derive(serde::Serialize)]
struct Fragment<'a> {
    trace_chunk: Chunk<'a>,
}

use super::level::LogLevel;
use super::policy::{bounded_text, diagnostic_payload};

pub(super) const MAX_TRACE_BYTES: u64 = 100 * 1024 * 1024;
pub(super) const MAX_PENDING_RECORDS: usize = 4096;
pub(super) const ROTATED_TRACE_FILES: usize = 10;

/// Describe optional diagnostic admission independently of command execution.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TraceAdmission {
    /// The owned writer accepted the diagnostic record.
    Queued,
    /// Optional diagnostics were disabled.
    Disabled,
    /// The producing lease or writer was closed.
    Closed,
    /// The approved record queue was full.
    Saturated,
    /// Another producer held this lease's admission boundary.
    Contended,
    /// The logging period changed before admission.
    Obsolete,
    /// Encoding or allocation failed before admission.
    EncodingFailed,
}

/// Preserve diagnostic writer failures independently of execution outcomes.
#[derive(Debug, thiserror::Error)]
pub enum TraceError {
    /// The disposable trace directory could not retain its state lease.
    #[error("acquire Harness trace state: {0}")]
    State(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// An owned trace file or writer thread could not be accessed.
    #[error("{operation} {}: {source}", path.display())]
    Io {
        operation: &'static str,
        path: PathBuf,
        #[source]
        source: io::Error,
    },
    /// A retained diagnostic record could not be encoded or decoded.
    #[error("encode Harness trace: {0}")]
    Encoding(serde_json::Error),
    /// Persistent logging settings could not be decoded without losing the saved preference.
    #[error("read Harness logging configuration {}: {source}", path.display())]
    Configuration {
        path: PathBuf,
        #[source]
        source: serde_json::Error,
    },
    /// The writer was closed before the requested control completed.
    #[error("Harness trace writer is closed")]
    Closed,
    /// An owned writer synchronization primitive was poisoned.
    #[error("Harness trace writer ownership lock is poisoned")]
    Poisoned,
    /// The owned writer thread failed before collection.
    #[error("Harness trace writer failed during thread collection")]
    Panicked {
        #[source]
        source: WriterPanicError,
    },
    /// A preceding write failed; the original typed cause remains available.
    #[error("Harness trace writer failed: {0}")]
    WriterFailed(Arc<TraceError>),
    /// Both operations failed while writing or clearing trace data.
    #[error("{primary}\nAdditional trace failure: {secondary}")]
    Combined {
        #[source]
        primary: Box<TraceError>,
        secondary: Box<TraceError>,
    },
}

/// Retain an owned thread panic without printing its private payload.
#[derive(thiserror::Error)]
#[error("trace writer thread panicked")]
pub struct WriterPanicError(std::sync::Mutex<Box<dyn std::any::Any + Send>>);

impl WriterPanicError {
    /// Inspect the payload type without exposing its contents to diagnostics.
    pub fn is<T: 'static>(&self) -> bool {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .is::<T>()
    }
}

impl std::fmt::Debug for WriterPanicError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("WriterPanicError")
    }
}

impl TraceError {
    /// Distinguish lost diagnostics from a writer that could not be collected.
    pub(super) fn is_diagnostic(&self) -> bool {
        match self {
            Self::Io { .. } | Self::Encoding(_) | Self::Configuration { .. } | Self::State(_) => {
                true
            }
            Self::WriterFailed(source) => source.is_diagnostic(),
            Self::Combined { primary, secondary } => {
                primary.is_diagnostic() && secondary.is_diagnostic()
            }
            Self::Closed | Self::Poisoned | Self::Panicked { .. } => false,
        }
    }
}

/// Retain typed diagnostic and collection failures at explicit trace controls.
pub type TraceResult<T> = Result<T, TraceError>;
type Reply = mpsc::Sender<TraceResult<()>>;

enum Command {
    Record(EncodedRecord),
    Configure {
        level: LogLevel,
        default_only: bool,
        reply: Reply,
    },
    Clear(Reply),
    ClearSession {
        session_id: String,
        reply: Reply,
    },
    Flush(Reply),
    Close(Reply),
}

/// Linearize one store's accepted records with its explicit close operation.
pub(super) struct Admission {
    closed: AtomicBool,
    commit: Mutex<()>,
}

impl Admission {
    /// Create open admission without retaining any producer or payload registry.
    pub(super) fn new() -> Self {
        Self {
            closed: AtomicBool::new(false),
            commit: Mutex::new(()),
        }
    }

    /// Get whether this lease has closed record admission.
    pub(super) fn is_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }

    /// Close admission after all previously committed enqueue operations.
    pub(super) fn close(&self) -> TraceResult<()> {
        let _commit = self.commit.lock().map_err(|_| TraceError::Poisoned)?;
        self.closed.store(true, Ordering::Release);
        Ok(())
    }

    /// Serialize coarse diagnostics with close while verbose producers may yield under contention.
    fn enqueue(
        &self,
        sender: &mpsc::SyncSender<Command>,
        record: EncodedRecord,
        level: tracing::Level,
    ) -> Commit {
        let _commit = if level <= tracing::Level::INFO {
            self.commit
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        } else {
            let Ok(commit) = self.commit.try_lock() else {
                return Commit::Contended;
            };
            commit
        };
        if self.is_closed() {
            return Commit::Obsolete;
        }
        match sender.try_send(Command::Record(record)) {
            Ok(()) => Commit::Accepted,
            Err(mpsc::TrySendError::Full(_)) => Commit::Full,
            Err(mpsc::TrySendError::Disconnected(_)) => Commit::Obsolete,
        }
    }
}

enum Commit {
    Accepted,
    Obsolete,
    Contended,
    Full,
}

#[derive(Clone, Copy, Eq, PartialEq)]
struct TraceEpoch(u64);

/// Hold the state lease and persist level changes on the ordered writer thread.
pub trait TraceStorage: Send + 'static {
    /// Get the validated state directory protected until the writer exits.
    fn directory(&self) -> &Path;

    /// Get the preference loaded before acquiring the lease.
    fn saved_level(&self) -> Option<LogLevel>;

    /// Persist a new level before the writer publishes it to producers.
    fn save_level(&self, level: LogLevel) -> TraceResult<()>;
}

/// Own one record-bounded diagnostic queue and its filesystem thread.
pub(super) struct TraceWriter {
    directory: PathBuf,
    sender: mpsc::SyncSender<Command>,
    shared: Arc<Shared>,
    join: Mutex<Option<JoinHandle<()>>>,
    leases: AtomicUsize,
    pub(super) admission: Admission,
}

impl TraceWriter {
    /// Create the only filesystem owner for a canonical data root.
    pub(super) fn open(root: &Path, storage: impl TraceStorage) -> TraceResult<Self> {
        let directory = storage.directory().to_owned();
        let files = Files::new(storage);
        let shared = Arc::new(Shared::new(files.level, files.configured));
        let (sender, receiver) = mpsc::sync_channel(MAX_PENDING_RECORDS);
        let worker_shared = shared.clone();
        let join = std::thread::Builder::new()
            .name("forge-trace".into())
            .spawn(move || files.run(receiver, worker_shared))
            .map_err(|source| io_error("start Harness trace writer", root, source))?;
        Ok(Self {
            directory,
            sender,
            shared,
            join: Mutex::new(Some(join)),
            leases: AtomicUsize::new(0),
            admission: Admission::new(),
        })
    }

    /// Get the state directory shared by all leases on this writer.
    pub(super) fn directory(&self) -> &Path {
        &self.directory
    }

    /// Get the aggregate log path reported to the editor.
    pub(super) fn path(&self) -> PathBuf {
        global_path(&self.directory)
    }

    /// Retain a store lease while the open registry serializes acquisition.
    pub(super) fn acquire(&self) {
        self.leases.fetch_add(1, Ordering::AcqRel);
    }

    /// Release a store lease and identify its final owning close.
    pub(super) fn release(&self) -> bool {
        self.leases.fetch_sub(1, Ordering::AcqRel) == 1
    }

    /// Get enablement without filesystem queries or writer locks.
    pub(super) fn level(&self) -> LogLevel {
        LogLevel::decode(self.shared.level.load(Ordering::Acquire))
    }

    /// Get whether an explicit persistent preference has been saved.
    pub(super) fn configured(&self) -> bool {
        self.shared.configured.load(Ordering::Acquire)
    }

    /// Accept safe owned metadata without waiting for the filesystem owner.
    pub(super) fn record(
        &self,
        admission: &Admission,
        session_id: &str,
        event: &str,
        payload: &Value,
        level: tracing::Level,
    ) -> TraceAdmission {
        let result = self.admit(admission, session_id, event, payload, level);
        // Count only records the writer failed to keep. A verbose record that yields to another
        // producer and a record from a logging period that a clear or level change ended are
        // designed omissions; the `trace.loss` summary still reports both.
        if matches!(
            result,
            TraceAdmission::Saturated | TraceAdmission::EncodingFailed
        ) {
            self.shared
                .rejected_record_count
                .fetch_add(1, Ordering::Relaxed);
        }
        result
    }

    /// Serialize optional metadata without blocking the lifecycle owner.
    fn admit(
        &self,
        admission: &Admission,
        session_id: &str,
        event: &str,
        payload: &Value,
        level: tracing::Level,
    ) -> TraceAdmission {
        let epoch = TraceEpoch(self.shared.epoch.load(Ordering::Acquire));
        let received_at = timestamp_ms();
        if self.shared.closed.load(Ordering::Acquire) {
            return TraceAdmission::Closed;
        }
        if self.level() == LogLevel::None {
            return TraceAdmission::Disabled;
        }
        let Some(mut buffer) = RecordBuffer::reserve(self.shared.clone()) else {
            self.shared
                .losses
                .queue_full
                .fetch_add(1, Ordering::Relaxed);
            return TraceAdmission::Saturated;
        };
        let record = BorrowedRecord {
            timestamp_ms: received_at,
            session_id,
            event,
            payload: &diagnostic_payload(payload),
        };
        if serde_json::to_writer(&mut buffer, &record).is_err() {
            self.shared.losses.encoding.fetch_add(1, Ordering::Relaxed);
            self.shared.losses.bytes.fetch_add(
                u64::try_from(buffer.bytes.len()).unwrap_or(u64::MAX),
                Ordering::Relaxed,
            );
            return TraceAdmission::EncodingFailed;
        }
        if epoch != TraceEpoch(self.shared.epoch.load(Ordering::Acquire)) {
            self.shared.losses.obsolete.fetch_add(1, Ordering::Relaxed);
            return TraceAdmission::Obsolete;
        }
        match admission.enqueue(&self.sender, EncodedRecord { epoch, buffer }, level) {
            Commit::Accepted => TraceAdmission::Queued,
            Commit::Obsolete => {
                self.shared.losses.obsolete.fetch_add(1, Ordering::Relaxed);
                TraceAdmission::Closed
            }
            Commit::Contended => {
                self.shared
                    .losses
                    .contention
                    .fetch_add(1, Ordering::Relaxed);
                TraceAdmission::Contended
            }
            Commit::Full => {
                self.shared
                    .losses
                    .queue_full
                    .fetch_add(1, Ordering::Relaxed);
                TraceAdmission::Saturated
            }
        }
    }

    /// Get cumulative diagnostics lost to a full queue or a failed encoding, without consuming
    /// loss summaries.
    pub(super) fn rejected_record_count(&self) -> u64 {
        self.shared.rejected_record_count.load(Ordering::Acquire)
    }

    /// Order a persisted enablement update after preceding accepted records.
    pub(super) fn configure(&self, level: LogLevel, default_only: bool) -> TraceResult<()> {
        self.control(|reply| Command::Configure {
            level,
            default_only,
            reply,
        })
    }

    /// Order a global clear after preceding accepted records.
    pub(super) fn clear(&self) -> TraceResult<()> {
        self.control(Command::Clear)
    }

    /// Order a session clear after preceding accepted records.
    pub(super) fn clear_session(&self, session_id: &str) -> TraceResult<()> {
        self.control(|reply| Command::ClearSession {
            session_id: session_id.to_owned(),
            reply,
        })
    }

    /// Finish preceding accepted records and publish any diagnostic loss summary.
    pub(super) fn flush(&self) -> TraceResult<()> {
        self.control(Command::Flush)
    }

    /// Drain accepted records and collect the owned filesystem thread exactly once.
    pub(super) fn close(&self) -> TraceResult<()> {
        let mut join = self.join.lock().map_err(|_| TraceError::Poisoned)?;
        let Some(task) = join.take() else {
            return Ok(());
        };
        self.admission.close()?;
        self.shared.closed.store(true, Ordering::Release);
        let result = self.control(Command::Close);
        combine_trace_results(
            result,
            task.join().map_err(|payload| TraceError::Panicked {
                source: WriterPanicError(std::sync::Mutex::new(payload)),
            }),
        )
    }

    /// Wait for a control operation outside the record hot path.
    fn control(&self, command: impl FnOnce(Reply) -> Command) -> TraceResult<()> {
        let (reply, receiver) = mpsc::channel();
        self.sender
            .send(command(reply))
            .map_err(|_| TraceError::Closed)?;
        receiver.recv().map_err(|_| TraceError::Closed)?
    }
}

impl Drop for TraceWriter {
    /// Collect the filesystem owner when explicit shutdown was omitted.
    fn drop(&mut self) {
        let _ = self.close();
    }
}

struct Shared {
    level: AtomicU8,
    configured: AtomicBool,
    closed: AtomicBool,
    record_count: AtomicUsize,
    rejected_record_count: AtomicU64,
    bytes: AtomicUsize,
    losses: Losses,
    epoch: AtomicU64,
}

impl Shared {
    /// Create cached state and budgets independent of filesystem ownership.
    fn new(level: LogLevel, configured: bool) -> Self {
        Self {
            level: AtomicU8::new(level.encode()),
            configured: AtomicBool::new(configured),
            closed: AtomicBool::new(false),
            record_count: AtomicUsize::new(0),
            rejected_record_count: AtomicU64::new(0),
            bytes: AtomicUsize::new(0),
            losses: Losses::default(),
            epoch: AtomicU64::new(0),
        }
    }
}

#[derive(Default)]
struct Losses {
    queue_full: AtomicU64,
    oversize: AtomicU64,
    encoding: AtomicU64,
    bytes: AtomicU64,
    obsolete: AtomicU64,
    contention: AtomicU64,
}

#[derive(Serialize)]
struct BorrowedRecord<'a> {
    timestamp_ms: i64,
    session_id: &'a str,
    event: &'a str,
    payload: &'a Value,
}

#[derive(Deserialize)]
struct OwnedRecord {
    timestamp_ms: i64,
    session_id: String,
    event: String,
    payload: Value,
}

struct RecordBuffer {
    shared: Arc<Shared>,
    bytes: Vec<u8>,
    charged_bytes: usize,
}

impl RecordBuffer {
    /// Reserve one record before any owned payload allocation.
    fn reserve(shared: Arc<Shared>) -> Option<Self> {
        shared
            .record_count
            .try_update(Ordering::AcqRel, Ordering::Acquire, |count| {
                (count < MAX_PENDING_RECORDS).then_some(count + 1)
            })
            .ok()?;
        Some(Self {
            shared,
            bytes: Vec::new(),
            charged_bytes: 0,
        })
    }
}

impl Write for RecordBuffer {
    /// Account retained encoded bytes without imposing an unapproved byte cap.
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.bytes
            .try_reserve(bytes.len())
            .map_err(io::Error::other)?;
        self.shared.bytes.fetch_add(bytes.len(), Ordering::AcqRel);
        self.charged_bytes += bytes.len();
        self.bytes.extend_from_slice(bytes);
        Ok(bytes.len())
    }

    /// Keep serialization flush free of filesystem effects.
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl Drop for RecordBuffer {
    /// Release queue reservations on writes, rejected enqueue, and early encoding failure.
    fn drop(&mut self) {
        self.shared
            .bytes
            .fetch_sub(self.charged_bytes, Ordering::AcqRel);
        self.shared.record_count.fetch_sub(1, Ordering::AcqRel);
    }
}

struct EncodedRecord {
    epoch: TraceEpoch,
    buffer: RecordBuffer,
}

struct Files {
    path: PathBuf,
    configured: bool,
    file: Option<File>,
    level: LogLevel,
    // Drop the file before releasing its state lease.
    storage: Box<dyn TraceStorage>,
}

impl Files {
    /// Load the saved configuration and defer opening diagnostics to the first write.
    fn new(storage: impl TraceStorage) -> Self {
        let saved = storage.saved_level();
        let configured = saved.is_some();
        let level = saved.unwrap_or(LogLevel::Info);
        let path = global_path(storage.directory());
        Self {
            path,
            configured,
            file: None,
            level,
            storage: Box::new(storage),
        }
    }

    /// Process ordered records and controls on the sole filesystem thread.
    fn run(mut self, receiver: mpsc::Receiver<Command>, shared: Arc<Shared>) {
        let mut failure = None;
        while let Ok(command) = receiver.recv() {
            if let Err(error) = self.report_losses(&shared) {
                failure.get_or_insert_with(|| Arc::new(error));
            }
            let result = match command {
                Command::Record(record) => {
                    if record.epoch != TraceEpoch(shared.epoch.load(Ordering::Acquire))
                        || self.level == LogLevel::None
                    {
                        shared.losses.obsolete.fetch_add(1, Ordering::Relaxed);
                        continue;
                    }
                    self.write_encoded(&record.buffer.bytes)
                }
                Command::Configure {
                    level,
                    default_only,
                    reply,
                } => {
                    let result = self.configure(level, default_only, &shared, &mut failure);
                    let _ = reply.send(result);
                    continue;
                }
                Command::Clear(reply) => {
                    let result = self.clear();
                    let _ = reply.send(result);
                    continue;
                }
                Command::ClearSession { session_id, reply } => {
                    let result = self.clear_session(&session_id);
                    let _ = reply.send(result);
                    continue;
                }
                Command::Flush(reply) => {
                    let result = combine_trace_results(prior_failure(&failure), self.flush());
                    let _ = reply.send(result);
                    continue;
                }
                Command::Close(reply) => {
                    let result = combine_trace_results(prior_failure(&failure), self.flush());
                    if let Err(error) = result {
                        let _ = writeln!(
                            std::io::stderr(),
                            "Forge Harness diagnostic trace write failed: {error}"
                        );
                    }
                    // A joined writer with lost diagnostics is collected. Only
                    // thread/command collection failures may fail host shutdown.
                    let _ = reply.send(Ok(()));
                    break;
                }
            };
            if let Err(error) = result {
                failure.get_or_insert_with(|| Arc::new(error));
            }
        }
        shared.closed.store(true, Ordering::Release);
    }

    /// Persist a preference before publishing cached enablement.
    fn configure(
        &mut self,
        level: LogLevel,
        default_only: bool,
        shared: &Shared,
        failure: &mut Option<Arc<TraceError>>,
    ) -> TraceResult<()> {
        if default_only && self.configured {
            return Ok(());
        }
        self.storage.save_level(level)?;
        self.configured = true;
        if level == LogLevel::None {
            self.file = None;
        }
        if self.level != level {
            shared.epoch.fetch_add(1, Ordering::AcqRel);
        }
        self.level = level;
        shared.configured.store(true, Ordering::Release);
        shared.level.store(level.encode(), Ordering::Release);
        if level == LogLevel::Trace {
            #[derive(serde::Serialize)]
            struct Configured {
                level: LogLevel,
            }
            if let Err(error) = self.write_record(
                timestamp_ms(),
                "global",
                "trace.configured",
                &Configured { level },
            ) {
                failure.get_or_insert_with(|| Arc::new(error));
            }
        }
        Ok(())
    }

    /// Clear the same global inode so other processes retain valid append handles.
    fn clear(&mut self) -> TraceResult<()> {
        let file = open_global(&self.path)?;
        file.lock()
            .map_err(|source| io_error("lock trace clear", &self.path, source))?;
        let result = file
            .set_len(0)
            .map_err(|source| io_error("clear trace", &self.path, source));
        let unlocked = file
            .unlock()
            .map_err(|source| io_error("unlock trace clear", &self.path, source));
        combine_trace_results(result, unlocked)?;
        self.file = (self.level != LogLevel::None).then_some(file);
        if self.level == LogLevel::Trace {
            self.write_record(timestamp_ms(), "global", "trace.cleared", &())?;
        }
        Ok(())
    }

    /// Clear one detail stream and its retained segments under its cross-process lock.
    fn clear_session(&self, session_id: &str) -> TraceResult<()> {
        let path = session_path(self.storage.directory(), session_id);
        let lock = detail_lock(&path)?;
        let result = (|| {
            for generation in 1..=ROTATED_TRACE_FILES {
                remove_if_present(&path.with_extension(format!("jsonl.{generation}")))?;
            }
            OpenOptions::new()
                .create(true)
                .write(true)
                .truncate(true)
                .open(&path)
                .map_err(|source| io_error("clear session trace", &path, source))?;
            Ok(())
        })();
        let unlocked = lock
            .unlock()
            .map_err(|source| io_error("unlock session trace", &path, source));
        combine_trace_results(result, unlocked)
    }

    /// Decode owned metadata away from the provider event reducer.
    fn write_encoded(&mut self, bytes: &[u8]) -> TraceResult<()> {
        let mut decoder = serde_json::Deserializer::from_slice(bytes);
        decoder.disable_recursion_limit();
        let OwnedRecord {
            timestamp_ms,
            session_id,
            event,
            payload,
        } = OwnedRecord::deserialize(serde_stacker::Deserializer::new(&mut decoder))
            .map_err(TraceError::Encoding)?;
        self.write_record(timestamp_ms, &session_id, &event, &payload)
    }

    /// Preserve safe diagnostic metadata with one receipt timestamp.
    fn write_record(
        &mut self,
        timestamp_ms: i64,
        session_id: &str,
        event: &str,
        payload: &impl serde::Serialize,
    ) -> TraceResult<()> {
        let detail_result = self.write_detail(timestamp_ms, session_id, event, payload);
        let record = Record {
            timestamp_ms,
            session_id: bounded_text(session_id),
            event: bounded_text(event),
            payload,
        };
        let global_result = self.write_global(&record);
        combine_trace_results(detail_result, global_result)
    }

    /// Keep the aggregate descriptor after its first successful open.
    fn write_global(&mut self, record: &impl serde::Serialize) -> TraceResult<()> {
        let line = serde_json::to_vec(record).map_err(TraceError::Encoding)?;
        let file = match &mut self.file {
            Some(file) => file,
            slot @ None => slot.insert(open_global(&self.path)?),
        };
        append_global(file, &self.path, &line)
    }

    /// Rotate by rename so active readers retain their original detail segment.
    fn write_detail(
        &self,
        timestamp_ms: i64,
        session_id: &str,
        event: &str,
        payload: &impl serde::Serialize,
    ) -> TraceResult<()> {
        let path = session_path(self.storage.directory(), session_id);
        let lock = detail_lock(&path)?;
        let result = (|| {
            let line = serde_json::to_vec(&Record {
                timestamp_ms,
                session_id,
                event,
                payload,
            })
            .map_err(TraceError::Encoding)?;
            physical_records(&line, MAX_TRACE_BYTES, |part| {
                append_detail(&path, part, MAX_TRACE_BYTES)
            })
        })();
        let unlocked = lock
            .unlock()
            .map_err(|source| io_error("unlock session trace", &path, source));
        combine_trace_results(result, unlocked)
    }

    /// Publish diagnostic-only losses even when no subsequent record is accepted.
    fn report_losses(&mut self, shared: &Shared) -> TraceResult<()> {
        let queue_full_count = shared.losses.queue_full.swap(0, Ordering::AcqRel);
        let oversize_count = shared.losses.oversize.swap(0, Ordering::AcqRel);
        let encoding_error_count = shared.losses.encoding.swap(0, Ordering::AcqRel);
        let obsolete_count = shared.losses.obsolete.swap(0, Ordering::AcqRel);
        let contention_count = shared.losses.contention.swap(0, Ordering::AcqRel);
        let bytes = shared.losses.bytes.swap(0, Ordering::AcqRel);
        let count = queue_full_count
            .saturating_add(oversize_count)
            .saturating_add(encoding_error_count)
            .saturating_add(obsolete_count)
            .saturating_add(contention_count);
        if count == 0 || self.level == LogLevel::None {
            return Ok(());
        }
        // Obsolete in-flight input can finish after disable. Publish only its
        // scalar loss summary, never that input's private body or event metadata.
        self.write_record(
            timestamp_ms(),
            "global",
            "trace.loss",
            &Loss {
                count,
                bytes,
                queue_full_count,
                oversize_count,
                encoding_error_count,
                obsolete_count,
                contention_count,
                queue_count: shared.record_count.load(Ordering::Acquire),
                queue_bytes: shared.bytes.load(Ordering::Acquire),
            },
        )
    }

    /// Finish buffered file writes before acknowledging a snapshot barrier.
    fn flush(&mut self) -> TraceResult<()> {
        if let Some(file) = self.file.as_mut() {
            file.flush()
                .map_err(|source| io_error("flush trace", &self.path, source))?;
        }
        Ok(())
    }
}

/// Get the receipt time before a record enters the bounded writer queue.
fn timestamp_ms() -> i64 {
    i64::try_from(
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis(),
    )
    .unwrap_or(i64::MAX)
}

/// Preserve the first actual writer failure for explicit barriers and shutdown.
fn prior_failure(failure: &Option<Arc<TraceError>>) -> TraceResult<()> {
    match failure {
        Some(error) => Err(TraceError::WriterFailed(error.clone())),
        None => Ok(()),
    }
}

/// Attach the failing trace path and operation to its original I/O cause.
fn io_error(operation: &'static str, path: &Path, source: io::Error) -> TraceError {
    TraceError::Io {
        operation,
        path: path.to_owned(),
        source,
    }
}

/// Open a stable global inode for lock-protected append and clear operations.
fn open_global(path: &Path) -> TraceResult<File> {
    OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(path)
        .map_err(|source| io_error("open Harness trace", path, source))
}

/// Acquire the session lock before detail rotation, append, or clear.
fn detail_lock(path: &Path) -> TraceResult<File> {
    fs::create_dir_all(path.parent().expect("session traces have a logs directory"))
        .map_err(|source| io_error("create session trace directory", path, source))?;
    let lock = open_global(&path.with_extension("lock"))?;
    lock.lock()
        .map_err(|source| io_error("lock session trace", path, source))?;
    Ok(lock)
}

/// Remove a retained segment while tolerating a previously absent generation.
fn remove_if_present(path: &Path) -> TraceResult<()> {
    match fs::remove_file(path) {
        Ok(()) => Ok(()),
        Err(error) if error.kind() == ErrorKind::NotFound => Ok(()),
        Err(source) => Err(io_error("remove session trace segment", path, source)),
    }
}

/// Append bounded public metadata under the existing cross-process file lock.
fn append_global(file: &mut File, path: &Path, line: &[u8]) -> TraceResult<()> {
    file.lock()
        .map_err(|source| io_error("lock Harness trace", path, source))?;
    let result = physical_records(line, MAX_TRACE_BYTES, |part| {
        let result = (|| -> io::Result<()> {
            if file
                .metadata()?
                .len()
                .saturating_add(u64::try_from(part.len()).unwrap_or(u64::MAX))
                .saturating_add(1)
                > MAX_TRACE_BYTES
            {
                file.set_len(0)?;
            }
            file.seek(SeekFrom::End(0))?;
            file.write_all(part)?;
            file.write_all(b"\n")
        })();
        result.map_err(|source| io_error("append Harness trace", path, source))
    });
    let unlocked = file.unlock();
    let unlocked = unlocked.map_err(|source| io_error("unlock Harness trace", path, source));
    combine_trace_results(result, unlocked)
}

/// Retain both causes when independently attempted trace operations fail.
fn combine_trace_results(first: TraceResult<()>, second: TraceResult<()>) -> TraceResult<()> {
    match (first, second) {
        (Ok(()), result) | (result, Ok(())) => result,
        (Err(primary), Err(secondary)) => Err(TraceError::Combined {
            primary: Box::new(primary),
            secondary: Box::new(secondary),
        }),
    }
}

/// Emit bounded physical records while preserving an oversized logical JSON record losslessly.
fn physical_records(
    line: &[u8],
    file_limit: u64,
    mut append: impl FnMut(&[u8]) -> TraceResult<()>,
) -> TraceResult<()> {
    if u64::try_from(line.len())
        .unwrap_or(u64::MAX)
        .saturating_add(1)
        <= file_limit
    {
        return append(line);
    }
    let id = uuid::Uuid::new_v4().to_string();
    let envelope = |sequence: usize, part_count: usize, payload_hex: String| Fragment {
        trace_chunk: Chunk {
            id: &id,
            sequence,
            part_count,
            payload_hex,
        },
    };
    let overhead = serde_json::to_vec(&envelope(usize::MAX, usize::MAX, String::new()))
        .map_err(TraceError::Encoding)?
        .len()
        + 1;
    let available = usize::try_from(file_limit)
        .unwrap_or(usize::MAX)
        .checked_sub(overhead)
        .filter(|available| *available >= 2)
        .ok_or_else(|| {
            io_error(
                "split Harness trace",
                Path::new("trace_chunk"),
                io::Error::new(
                    ErrorKind::InvalidInput,
                    "trace file budget cannot hold a chunk envelope",
                ),
            )
        })?;
    let part_bytes = (available / 2).min(256 * 1024);
    let part_count = line.len().div_ceil(part_bytes);
    for (sequence, payload) in line.chunks(part_bytes).enumerate() {
        let part = serde_json::to_vec(&envelope(sequence, part_count, hex::encode(payload)))
            .map_err(TraceError::Encoding)?;
        append(&part)?;
    }
    Ok(())
}

/// Rotate one physical record without exceeding the selected file budget.
fn append_detail(path: &Path, line: &[u8], file_limit: u64) -> TraceResult<()> {
    if path.metadata().is_ok_and(|metadata| {
        metadata
            .len()
            .saturating_add(u64::try_from(line.len()).unwrap_or(u64::MAX))
            .saturating_add(1)
            > file_limit
    }) {
        remove_if_present(&path.with_extension(format!("jsonl.{ROTATED_TRACE_FILES}")))?;
        for generation in (1..=ROTATED_TRACE_FILES).rev() {
            let source = if generation == 1 {
                path.to_owned()
            } else {
                path.with_extension(format!("jsonl.{}", generation - 1))
            };
            let destination = path.with_extension(format!("jsonl.{generation}"));
            match fs::rename(&source, destination) {
                Ok(()) => {}
                Err(error) if error.kind() == ErrorKind::NotFound => {}
                Err(source_error) => {
                    return Err(io_error("rotate session trace", &source, source_error));
                }
            }
        }
    }
    let mut file = OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)
        .map_err(|source| io_error("open session trace", path, source))?;
    file.write_all(line)
        .and_then(|()| file.write_all(b"\n"))
        .map_err(|source| io_error("append session trace", path, source))
}

/// Resolve the aggregate log in the leased state directory.
fn global_path(directory: &Path) -> PathBuf {
    directory.join("harness-trace.jsonl")
}

/// Resolve private session detail paths without permitting traversal.
pub(super) fn session_path(directory: &Path, session_id: &str) -> PathBuf {
    let name = if !session_id.is_empty()
        && session_id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
    {
        session_id.to_owned()
    } else {
        format!("_{}", hex::encode(session_id.as_bytes()))
    };
    directory.join("logs").join(format!("{name}.jsonl"))
}

#[cfg(test)]
mod tests {
    use super::*;

    struct TestStorage(PathBuf);

    impl TraceStorage for TestStorage {
        fn directory(&self) -> &Path {
            &self.0
        }

        fn saved_level(&self) -> Option<LogLevel> {
            None
        }

        fn save_level(&self, _: LogLevel) -> TraceResult<()> {
            Ok(())
        }
    }

    // The public writer owns its writable aggregate descriptor. Verify that both destination
    // failures survive by providing a read-only descriptor at the internal filesystem boundary.
    #[test]
    fn report_both_trace_destination_failures() -> TraceResult<()> {
        let root = tempfile::tempdir().unwrap();
        let detail = session_path(root.path(), "session");
        File::create(root.path().join("logs")).unwrap();
        let mut files = Files::new(TestStorage(root.path().to_owned()));
        File::create(&files.path).unwrap();
        files.file = Some(File::open(&files.path).unwrap());

        let error = files
            .write_record(0, "session", "example", &())
            .unwrap_err();
        assert!(error.is_diagnostic());
        let TraceError::Combined { primary, secondary } = error else {
            panic!("expected failures from both trace destinations");
        };
        assert!(matches!(*primary, TraceError::Io { path, .. } if path == detail));
        assert!(matches!(*secondary, TraceError::Io { path, .. } if path == files.path));
        Ok(())
    }
}
