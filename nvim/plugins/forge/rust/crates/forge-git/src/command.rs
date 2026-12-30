//! Native commands own their process group until complete output collection
//! finishes.

#[cfg(not(windows))]
use process_wrap::tokio::{CommandWrap, KillOnDrop};
use {
  crate::error::{Context, Result, ensure},
  std::{
    future::Future,
    io,
    pin::Pin,
    process::{Command, ExitStatus, Output, Stdio},
    sync::{
      Arc, OnceLock,
      atomic::{AtomicBool, AtomicU64, Ordering},
    },
    time::{Duration, Instant},
  },
  tokio::io::{AsyncRead, AsyncReadExt, AsyncWriteExt},
};

type ProgressDelivery = Pin<Box<dyn Future<Output = Result<()>> + Send>>;

/// Defines diagnostic tail retention and the command deadline for native
/// commands.
#[derive(Clone, Copy, Debug)]
pub struct CommandLimits {
  pub stderr_bytes: usize,
  pub timeout: Duration,
}

/// A native output stream.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CommandStream {
  Stdout,
  Stderr,
}

/// One bounded progress update from a native command.
#[derive(Debug)]
pub struct CommandProgress {
  pub stream: CommandStream,
  pub sequence: u64,
  pub bytes: Vec<u8>,
}

/// Deliver progress in sequence across all commands in one write.
pub(crate) struct CommandProgressSink {
  deliver: Box<dyn Fn(CommandProgress) -> ProgressDelivery + Send + Sync>,
  stdout: AtomicU64,
  stderr: AtomicU64,
}

impl CommandProgressSink {
  /// Create the shared progress sender for a write.
  pub(crate) fn new<Delivery: Future<Output = Result<()>> + Send + 'static>(
    deliver: impl Fn(CommandProgress) -> Delivery + Send + Sync + 'static,
  ) -> Self {
    Self {
      deliver: Box::new(move |chunk| Box::pin(deliver(chunk))),
      stdout: AtomicU64::new(0),
      stderr: AtomicU64::new(0),
    }
  }

  async fn send(&self, stream: CommandStream, bytes: &[u8]) -> Result<()> {
    // Commands finish collecting their single reader per stream before the next starts.
    let counter = match stream {
      CommandStream::Stdout => &self.stdout,
      CommandStream::Stderr => &self.stderr,
    };
    let sequence = counter
      .try_update(Ordering::Relaxed, Ordering::Relaxed, |sequence| sequence.checked_add(1))
      .map_err(|_| crate::error::rejected!("operation progress sequence exhausted"))?;
    (self.deliver)(CommandProgress { stream, sequence, bytes: bytes.to_vec() }).await
  }
}

/// Collects a command from a blocking repository worker.
///
/// The caller owns admission. Multithreaded Tokio callers release their worker
/// while collecting; current-thread runtimes must use a blocking worker.
/// Cancellation, timeout, and stream failures terminate the group or job before
/// releasing it.
pub fn read_command(
  command: &mut Command,
  limits: CommandLimits,
  check: impl FnMut() -> Result<()>,
) -> Result<Output> {
  progress_command(command, limits, None, None, check)
}

/// Collect two independent reads concurrently, retaining admission until both
/// children exit.
pub fn read_command_pair(
  first: Command,
  second: Command,
  limits: CommandLimits,
  mut check: impl FnMut() -> Result<()>,
) -> Result<(Output, Output)> {
  ensure!(!limits.timeout.is_zero(), "command timeout must be positive");
  check()?;
  let check = std::cell::RefCell::new(check);
  collect_blocking(|| async {
    let mut first_check = || (check.borrow_mut())();
    let mut second_check = || (check.borrow_mut())();
    let (first, second) = tokio::join!(
      collect_async(first, limits, CommandStreams::default(), &mut first_check),
      collect_async(second, limits, CommandStreams::default(), &mut second_check),
    );
    Ok((first?, second?))
  })
}

/// Write complete input while collecting complete output.
pub(crate) fn write_command(
  command: &mut Command,
  limits: CommandLimits,
  input: &[u8],
  check: impl FnMut() -> Result<()>,
) -> Result<Output> {
  progress_command(command, limits, Some(input), None, check)
}

/// Publishes bounded chunks in independent stream order.
pub(crate) fn progress_command(
  command: &mut Command,
  limits: CommandLimits,
  input: Option<&[u8]>,
  progress: Option<&Arc<CommandProgressSink>>,
  check: impl FnMut() -> Result<()>,
) -> Result<Output> {
  collect_command(
    command,
    limits,
    CommandStreams {
      input: input.map(ToOwned::to_owned),
      progress: progress.cloned(),
      diagnostic: false,
      destination: None,
    },
    check,
  )
}

/// Retain a bounded diagnostic tail while draining both streams to EOF.
pub(crate) fn diagnostic_command(
  command: &mut Command,
  limits: CommandLimits,
  input: Option<&[u8]>,
  progress: Option<&Arc<CommandProgressSink>>,
  check: impl FnMut() -> Result<()>,
) -> Result<Output> {
  collect_command(
    command,
    limits,
    CommandStreams {
      input: input.map(ToOwned::to_owned),
      progress: progress.cloned(),
      diagnostic: true,
      destination: None,
    },
    check,
  )
}

/// Drains stdout directly to an owned file while retaining bounded stderr and
/// process deadlines.
pub(crate) fn file_command(
  command: &mut Command,
  destination: std::fs::File,
  limits: CommandLimits,
  check: impl FnMut() -> Result<()>,
) -> Result<Output> {
  collect_command(
    command,
    limits,
    CommandStreams {
      destination: Some(destination),
      ..CommandStreams::default()
    },
    check,
  )
}

/// Per-invocation stream wiring for a bounded command: optional stdin bytes, a
/// progress sink, whether stream lines are reported as diagnostics, and an
/// optional file that receives stdout.
#[derive(Default)]
struct CommandStreams {
  input: Option<Vec<u8>>,
  progress: Option<Arc<CommandProgressSink>>,
  diagnostic: bool,
  destination: Option<std::fs::File>,
}

fn collect_command(
  command: &mut Command,
  limits: CommandLimits,
  streams: CommandStreams,
  mut check: impl FnMut() -> Result<()>,
) -> Result<Output> {
  ensure!(!limits.timeout.is_zero(), "command timeout must be positive");
  check()?;
  collect_blocking(|| {
    let command = std::mem::replace(command, Command::new(""));
    async move { collect_async(command, limits, streams, &mut check).await }
  })
}

/// Collect native I/O without nesting a runtime on an async worker.
fn collect_blocking<Output, Work>(work: impl FnOnce() -> Work) -> Result<Output>
where
  Work: std::future::Future<Output = Result<Output>>,
{
  match tokio::runtime::Handle::try_current() {
    Ok(runtime) if runtime.runtime_flavor() == tokio::runtime::RuntimeFlavor::MultiThread => {
      tokio::task::block_in_place(|| runtime.block_on(work()))
    },
    Ok(_) => crate::error::bail!(
      "synchronous native commands require a blocking worker on a current-thread runtime"
    ),
    Err(_) => command_runtime()?.block_on(work()),
  }
}

/// Enter the command runtime only from an already admitted blocking worker.
pub(crate) fn blocking_worker<Output>(work: impl FnOnce() -> Output) -> Result<Output> {
  let runtime = command_runtime()?;
  let _context = runtime.enter();
  Ok(work())
}

fn command_runtime() -> Result<tokio::runtime::Handle> {
  static RUNTIME: OnceLock<std::result::Result<tokio::runtime::Runtime, Arc<crate::GitError>>> =
    OnceLock::new();
  Ok(
    RUNTIME
      .get_or_init(|| {
        tokio::runtime::Builder::new_multi_thread()
          .worker_threads(1)
          .enable_all()
          .build()
          .map_err(|error| {
            Arc::new(crate::GitError::external("build native command runtime", error))
          })
      })
      .as_ref()
      .map_err(|error| {
        crate::GitError::external("start native command runtime", Arc::clone(error))
      })?
      .handle()
      .clone(),
  )
}

async fn collect_async(
  command: Command,
  limits: CommandLimits,
  streams: CommandStreams,
  check: &mut impl FnMut() -> Result<()>,
) -> Result<Output> {
  let CommandStreams {
    input,
    progress,
    diagnostic,
    destination,
  } = streams;
  let started = Instant::now();
  let mut command = tokio::process::Command::from(command);
  command
    .stdin(if input.is_some() {
      Stdio::piped()
    }
    else {
      Stdio::null()
    })
    .stdout(destination.map(Stdio::from).unwrap_or_else(Stdio::piped))
    .stderr(Stdio::piped());
  #[cfg(windows)]
  let mut child = {
    command.creation_flags(windows::Win32::System::Threading::CREATE_NO_WINDOW.0);
    process_wrap::tokio::JobObject::spawn(&mut command).context("start bounded command")?
  };
  #[cfg(not(windows))]
  let mut child = {
    let mut wrapped = CommandWrap::from(command);
    wrapped.wrap(KillOnDrop);
    #[cfg(unix)]
    wrapped.wrap(process_wrap::tokio::ProcessGroup::leader());
    wrapped.spawn().context("start bounded command")?
  };
  tracing::trace!(target: "forge::record", event_name = "git.process.started");
  let stdout = child.stdout().take();
  let stderr = child.stderr().take().context("command stderr is missing")?;
  let failed = Arc::new(AtomicBool::new(false));
  let stdout_reader = match stdout {
    Some(stdout) => spawn_reader(
      stdout,
      limits.stderr_bytes,
      CommandStream::Stdout,
      progress.clone(),
      diagnostic,
      Arc::clone(&failed),
    ),
    None => tokio::spawn(async { Ok(Vec::new()) }),
  };
  let stderr_reader = spawn_reader(
    stderr,
    limits.stderr_bytes,
    CommandStream::Stderr,
    progress,
    diagnostic,
    Arc::clone(&failed),
  );
  let input_writer = input.map(|input| {
    let mut stdin = child.stdin().take().expect("piped command stdin");
    let failed = Arc::clone(&failed);
    tokio::spawn(async move {
      let result = stdin.write_all(&input).await.context("write command input");
      if result.is_err() {
        failed.store(true, Ordering::Release);
      }
      result
    })
  });

  let mut exit_status: Option<ExitStatus> = None;
  let stopped = loop {
    if let Err(error) = check() {
      break Some(error);
    }
    if started.elapsed() >= limits.timeout {
      break Some(crate::error::rejected!("command exceeded {:?} deadline", limits.timeout));
    }
    if failed.load(Ordering::Acquire) {
      break None;
    }
    let streams_finished = stdout_reader.is_finished() && stderr_reader.is_finished();
    if exit_status.is_none() && (cfg!(windows) || streams_finished) {
      match child.try_wait().context("observe command exit") {
        Ok(status) => exit_status = status,
        Err(error) => break Some(error),
      }
    }
    if exit_status.is_some()
      && streams_finished
      && input_writer
        .as_ref()
        .is_none_or(tokio::task::JoinHandle::is_finished)
    {
      break None;
    }
    tokio::time::sleep(Duration::from_millis(5)).await;
  };

  if exit_status.is_none() || failed.load(Ordering::Acquire) || stopped.is_some() {
    #[cfg(unix)]
    let _ = child.signal(libc::SIGKILL);
    #[cfg(windows)]
    let _ = child.start_kill();
    child.wait().await.context("reap bounded command")?;
  }
  let stdout = stdout_reader
    .await
    .context("command stdout reader panicked")?;
  let stderr = stderr_reader
    .await
    .context("command stderr reader panicked")?;
  let written = match input_writer {
    Some(writer) => Some(writer.await.context("command input writer panicked")?),
    None => None,
  };
  if let Some(error) = stopped {
    return Err(error);
  }
  let stdout = stdout?;
  let stderr = stderr?;
  let status = exit_status.context("command stopped before exit")?;
  check()?;
  if status.success() {
    written.transpose()?;
  }
  Ok(Output {
    status,
    stdout,
    stderr,
  })
}

fn spawn_reader(
  source: impl AsyncRead + Unpin + Send + 'static,
  limit: usize,
  stream: CommandStream,
  progress: Option<Arc<CommandProgressSink>>,
  diagnostic: bool,
  failed: Arc<AtomicBool>,
) -> tokio::task::JoinHandle<Result<Vec<u8>>> {
  tokio::spawn(async move {
    let result = read_stream(source, limit, stream, progress.as_deref(), diagnostic).await;
    if result.is_err() {
      failed.store(true, Ordering::Release);
    }
    result
  })
}

async fn read_stream(
  mut source: impl AsyncRead + Unpin,
  limit: usize,
  stream: CommandStream,
  progress: Option<&CommandProgressSink>,
  diagnostic: bool,
) -> Result<Vec<u8>> {
  let notice = b"\n[Command output truncated]\n";
  let notice = &notice[..notice.len().min(limit)];
  let capacity = limit - notice.len();
  let mut output = if diagnostic {
    Vec::with_capacity(capacity)
  }
  else {
    Vec::new()
  };
  let mut chunk = [0; 8192];
  let mut published = 0;
  let mut truncated = false;
  loop {
    let requested = chunk.len();
    let received = match source.read(&mut chunk[..requested]).await {
      Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
      result => result.context("read command output")?,
    };
    if received == 0 {
      if diagnostic && truncated {
        let mut retained = Vec::with_capacity(limit);
        retained.extend_from_slice(notice);
        retained.extend(output);
        return Ok(retained);
      }
      return Ok(output);
    }
    if !diagnostic {
      output
        .try_reserve(received)
        .context("reserve command output")?;
      output.extend_from_slice(&chunk[..received]);
    }
    else {
      let retained = received.min(capacity);
      let removed = (output.len() + retained).saturating_sub(capacity);
      output.drain(..removed);
      output.extend_from_slice(&chunk[received - retained..received]);
    }
    let visible = if diagnostic {
      received.min(capacity.saturating_sub(published))
    }
    else {
      received
    };
    if let Some(progress) = progress {
      if visible > 0 {
        progress.send(stream, &chunk[..visible]).await?;
      }
      if diagnostic && visible < received && !truncated && !notice.is_empty() {
        progress.send(stream, notice).await?;
      }
    }
    published += visible;
    truncated |= diagnostic && visible < received;
  }
}
