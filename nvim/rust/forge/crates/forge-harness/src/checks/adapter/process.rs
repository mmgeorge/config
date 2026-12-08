use super::{AdapterError, RunExit};
use std::{
    path::{Path, PathBuf},
    process::Stdio,
};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    sync::{mpsc, watch},
    task::JoinHandle,
    time::Instant,
};
use tracing::{Instrument, instrument::WithSubscriber};

const READ_SIZE: usize = 8192;
const LINE_LIMIT: usize = 8 * 1024 * 1024;
const STDERR_LIMIT: usize = 16 * 1024;

/// Display format declared by the adapter for a process's stdout.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum OutputFormat {
    /// Opaque text with no structured preview.
    #[default]
    Text,
    /// One JSON document for the command.
    Json,
    /// One independent JSON value per stdout line.
    Jsonl,
}

impl OutputFormat {
    /// Get the format recorded in a retained log's extension.
    pub(crate) fn for_path(path: &Path) -> Self {
        match path.extension().and_then(std::ffi::OsStr::to_str) {
            Some("json") => Self::Json,
            Some("jsonl") => Self::Jsonl,
            _ => Self::Text,
        }
    }

    /// Locate the retained stdout dedicated to a structured preview.
    pub(crate) fn preview_path(self, log: &Path) -> Option<PathBuf> {
        let extension = match self {
            Self::Text => return None,
            Self::Json => "preview.json",
            Self::Jsonl => "preview.jsonl",
        };
        Some(log.with_extension(extension))
    }
}

/// Launch child trees with one command's cancellation, absolute deadline, and log.
pub struct AdapterProcesses {
    pub(in crate::checks) watchdog: crate::checks::watchdog::CheckWatchdog,
    category: crate::checks::CheckCategory,
    cancelled: watch::Receiver<bool>,
    deadline: Instant,
    log: PathBuf,
    structured_log: std::sync::OnceLock<PathBuf>,
    owner: Option<std::sync::Arc<dyn forge_shell::process::ProcessOwner>>,
}

impl AdapterProcesses {
    /// Create a launcher from the supervisor's execution resources.
    pub fn new(
        category: crate::checks::CheckCategory,
        cancelled: watch::Receiver<bool>,
        deadline: Instant,
        log: PathBuf,
    ) -> Self {
        Self {
            watchdog: crate::checks::watchdog::CheckWatchdog::new(),
            category,
            cancelled,
            deadline,
            log,
            structured_log: Default::default(),
            owner: None,
        }
    }

    /// Attach the admitted source owner before any native process can start.
    pub(crate) fn owner_bind(
        mut self,
        owner: Option<std::sync::Arc<dyn forge_shell::process::ProcessOwner>>,
    ) -> Self {
        self.owner = owner;
        self
    }

    /// Append adapter event output to the command log owned by this launcher.
    pub(in crate::checks) async fn log_append(&self, text: &str) -> Result<(), AdapterError> {
        let mut log = tokio::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(&self.log)
            .await
            .map_err(AdapterError::Storage)?;
        log.write_all(text.as_bytes())
            .await
            .map_err(AdapterError::Storage)?;
        log.flush().await.map_err(AdapterError::Storage)
    }

    /// Collect the path and length of structured stdout without rereading its contents.
    pub(in crate::checks) async fn structured_log(
        &self,
    ) -> Result<Option<(PathBuf, u64)>, AdapterError> {
        let Some(path) = self.structured_log.get() else {
            return Ok(None);
        };
        let bytes = tokio::fs::metadata(path)
            .await
            .map_err(AdapterError::Storage)?
            .len();
        Ok((bytes > 0).then(|| (path.clone(), bytes)))
    }

    /// Start an owned process with concurrent stdin delivery and stdout/stderr drainage.
    pub async fn spawn(&self, spec: ProcessSpec<'_>) -> Result<AdapterProcess, AdapterError> {
        self.spawn_with_stdout_format(spec, OutputFormat::default())
            .await
    }

    /// Start a process and retain its stdout separately for the declared display format.
    ///
    /// Use JSON for one document per command. Multiple JSONL processes may contribute records.
    pub async fn spawn_with_stdout_format(
        &self,
        spec: ProcessSpec<'_>,
        format: OutputFormat,
    ) -> Result<AdapterProcess, AdapterError> {
        self.active()?;
        let mut log = tokio::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(&self.log)
            .await
            .map_err(AdapterError::Storage)?;
        let mut stdout_log = tokio::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(self.log.with_extension("stdout"))
            .await
            .map_err(AdapterError::Storage)?;
        let mut stderr_log = tokio::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(self.log.with_extension("stderr"))
            .await
            .map_err(AdapterError::Storage)?;
        let mut preview_log = match format.preview_path(&self.log) {
            Some(path) => {
                let file = tokio::fs::OpenOptions::new()
                    .create(true)
                    .append(true)
                    .open(&path)
                    .await
                    .map_err(AdapterError::Storage)?;
                if self.structured_log.get_or_init(|| path.clone()) != &path {
                    return Err(AdapterError::Protocol(
                        "conflicting stdout formats for a check log".into(),
                    ));
                }
                Some(tokio::io::BufWriter::new(file))
            }
            None => None,
        };
        let mut command = crate::process::command(spec.program, spec.args);
        command
            .current_dir(spec.directory)
            .envs(spec.env.iter().cloned())
            .stdin(if spec.stdin.is_some() {
                Stdio::piped()
            } else {
                Stdio::null()
            })
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        // Opening logs may consume the remaining budget; never launch after that boundary.
        self.active()?;
        let owner = self.owner.clone();
        let mut child = match &owner {
            Some(owner) => owner.spawn(command),
            None => crate::process::spawn_owned(command),
        }
        .map_err(AdapterError::Launch)?;
        let pid = child.id();
        let check_log = self.log.clone();
        tracing::info!(target: "forge::harness", event_name = "check.process.started",
            ?pid, log = %check_log.display(), "Started check process");
        let stdin = child.stdin().take();
        let mut stdout = child
            .stdout()
            .take()
            .ok_or_else(|| AdapterError::Protocol("process stdout unavailable".into()))?;
        let mut stderr = child
            .stderr()
            .take()
            .ok_or_else(|| AdapterError::Protocol("process stderr unavailable".into()))?;
        let request = spec.stdin;
        let log_stdout = spec.log_stdout;
        let mut cancelled = self.cancelled.clone();
        let deadline = self.deadline;
        let category = self.category;
        let watchdog = self.watchdog.clone();
        let (stop, mut stopped) = watch::channel(false);
        let (send, recv) = mpsc::channel(16);
        let collect = async move {
            let input = async move {
                if let (Some(mut stdin), Some(request)) = (stdin, request) {
                    stdin.write_all(&request).await?;
                    stdin.shutdown().await?;
                }
                Ok::<_, std::io::Error>(())
            };
            tokio::pin!(input);
            let operation = async {
                let mut exit = if category == crate::checks::CheckCategory::Test {
                    child.wait_with_job_cleanup()
                } else {
                    child.wait()
                };
                let mut stdout_buffer = [0; READ_SIZE];
                let mut stderr_buffer = [0; READ_SIZE];
                let mut stderr_tail = StderrTail::default();
                let mut stdout_done = false;
                let mut stderr_done = false;
                let mut input_done = false;
                let mut status = None;
                let mut pending = None;
                while !stdout_done
                    || !stderr_done
                    || !input_done
                    || status.is_none()
                    || pending.is_some()
                {
                    tokio::select! {
                        biased;
                        _ = cancellation(&mut cancelled, &mut stopped) => return Err(AdapterError::Cancelled),
                        _ = tokio::time::sleep_until(deadline) => return Err(AdapterError::Timeout),
                        result = &mut exit, if status.is_none() => {
                            let exit = result.map_err(AdapterError::Process)?;
                            tracing::info!(target: "forge::harness", event_name = "check.process.exit_collected",
                                ?pid, log = %check_log.display(), exit_code = ?exit.code(),
                                stdout_done, stderr_done, "Collected check process exit");
                            status = Some(exit);
                        }
                        result = &mut input, if !input_done => {
                            result.map_err(AdapterError::Process)?;
                            input_done = true;
                        }
                        permit = send.reserve(), if pending.is_some() => {
                            permit.map_err(|_| AdapterError::Cancelled)?.send(pending.take().expect("pending stdout chunk"));
                        }
                        result = stdout.read(&mut stdout_buffer), if !stdout_done && pending.is_none() => {
                            let count = result.map_err(AdapterError::Process)?;
                            stdout_done = count == 0;
                            if stdout_done {
                                tracing::info!(target: "forge::harness", event_name = "check.process.stdout_eof",
                                    ?pid, log = %check_log.display(), "Check process stdout reached EOF");
                            }
                            if count > 0 {
                                watchdog.update();
                                stdout_log.write_all(&stdout_buffer[..count]).await.map_err(AdapterError::Storage)?;
                                if log_stdout { log.write_all(&stdout_buffer[..count]).await.map_err(AdapterError::Storage)?; }
                                if let Some(preview) = &mut preview_log {
                                    preview.write_all(&stdout_buffer[..count]).await.map_err(AdapterError::Storage)?;
                                }
                                pending = Some(stdout_buffer[..count].to_vec());
                            }
                        }
                        result = stderr.read(&mut stderr_buffer), if !stderr_done => {
                            let count = result.map_err(AdapterError::Process)?;
                            stderr_done = count == 0;
                            if stderr_done {
                                tracing::info!(target: "forge::harness", event_name = "check.process.stderr_eof",
                                    ?pid, log = %check_log.display(), "Check process stderr reached EOF");
                            }
                            if count > 0 {
                                watchdog.update();
                                stderr_tail.append(&stderr_buffer[..count]);
                                stderr_log.write_all(&stderr_buffer[..count]).await.map_err(AdapterError::Storage)?;
                                log.write_all(&stderr_buffer[..count]).await.map_err(AdapterError::Storage)?;
                            }
                        }
                    }
                }
                log.flush().await.map_err(AdapterError::Storage)?;
                stdout_log.flush().await.map_err(AdapterError::Storage)?;
                stderr_log.flush().await.map_err(AdapterError::Storage)?;
                if let Some(preview) = &mut preview_log {
                    preview.flush().await.map_err(AdapterError::Storage)?;
                }
                let status = status.expect("process exit collected before loop finishes");
                Ok(ProcessOutput {
                    exit: RunExit {
                        code: status.code(),
                        success: status.success(),
                    },
                    stderr_tail,
                })
            };
            let result = operation.await;
            tracing::info!(target: "forge::harness", event_name = "check.process.drain_finished",
                ?pid, log = %check_log.display(), succeeded = result.is_ok(),
                "Check process collection and output drain finished");
            if result.is_err() {
                // Collect the owned tree before exposing an interrupted or failed command.
                child.start_kill().map_err(AdapterError::Process)?;
                child.wait().await.map_err(AdapterError::Process)?;
                let _ = log.flush().await;
                if let Some(preview) = &mut preview_log {
                    let _ = preview.flush().await;
                }
            }
            drop(owner);
            result
        };
        let worker = tokio::spawn(collect.in_current_span().with_current_subscriber());
        Ok(AdapterProcess {
            worker: Some(worker),
            stop,
            stdout: recv,
            pending: Vec::new(),
        })
    }

    /// Reject new work after the owner's cancellation or deadline.
    pub(super) fn active(&self) -> Result<(), AdapterError> {
        if *self.cancelled.borrow() {
            return Err(AdapterError::Cancelled);
        }
        if Instant::now() >= self.deadline {
            return Err(AdapterError::Timeout);
        }
        Ok(())
    }
}

/// Supply fixed argv and protocol input for an owned adapter invocation.
pub struct ProcessSpec<'a> {
    pub program: &'a str,
    pub args: &'a [String],
    pub directory: &'a Path,
    pub env: &'a [(String, String)],
    pub stdin: Option<Vec<u8>>,
    pub log_stdout: bool,
}

/// Own a running process; dropping it requests tree cleanup by its worker.
pub struct AdapterProcess {
    worker: Option<JoinHandle<Result<ProcessOutput, AdapterError>>>,
    stop: watch::Sender<bool>,
    stdout: mpsc::Receiver<Vec<u8>>,
    pending: Vec<u8>,
}

impl AdapterProcess {
    /// Collect stdout byte for byte before waiting for a formatter's exit status.
    pub(super) async fn stdout_bytes(&mut self) -> Vec<u8> {
        let mut bytes = std::mem::take(&mut self.pending);
        while let Some(chunk) = self.stdout.recv().await {
            bytes.extend(chunk);
        }
        bytes
    }

    /// Read one UTF-8 stdout line, bounded independently of command log retention.
    pub async fn next_line(&mut self) -> Result<Option<String>, AdapterError> {
        loop {
            if let Some(end) = self.pending.iter().position(|byte| *byte == b'\n') {
                if end > LINE_LIMIT {
                    return Err(AdapterError::Protocol(
                        "process stdout line exceeds 8 MiB".into(),
                    ));
                }
                let mut bytes: Vec<_> = self.pending.drain(..=end).collect();
                bytes.pop();
                if bytes.last() == Some(&b'\r') {
                    bytes.pop();
                }
                return String::from_utf8(bytes).map(Some).map_err(|error| {
                    AdapterError::Protocol(format!("process stdout is not UTF-8: {error}"))
                });
            }
            if self.pending.len() > LINE_LIMIT {
                return Err(AdapterError::Protocol(
                    "process stdout line exceeds 8 MiB".into(),
                ));
            }
            match self.stdout.recv().await {
                Some(bytes) => self.pending.extend(bytes),
                None if self.pending.is_empty() => return Ok(None),
                None => {
                    return String::from_utf8(std::mem::take(&mut self.pending))
                        .map(Some)
                        .map_err(|error| {
                            AdapterError::Protocol(format!("process stdout is not UTF-8: {error}"))
                        });
                }
            }
        }
    }

    /// Request cancellation; `wait` still collects the process tree before returning.
    pub fn cancel(&self) {
        self.stop.send_replace(true);
    }

    /// Drain remaining stdout and collect the process result exactly once.
    pub async fn wait(&mut self) -> Result<RunExit, AdapterError> {
        self.collect().await.map(|output| output.exit)
    }

    /// Drain stdout and collect the exit and this process's bounded stderr tail exactly once.
    pub(super) async fn collect(&mut self) -> Result<ProcessOutput, AdapterError> {
        while self.stdout.recv().await.is_some() {}
        let worker = self
            .worker
            .as_mut()
            .ok_or_else(|| AdapterError::Protocol("process already collected".into()))?;
        let result = worker
            .await
            .map_err(|error| AdapterError::Protocol(format!("process worker failed: {error}")))?;
        self.worker = None;
        result
    }
}

/// Retain an invocation's exit and diagnostic output separately from the shared command log.
pub(super) struct ProcessOutput {
    pub exit: RunExit,
    stderr_tail: StderrTail,
}

impl ProcessOutput {
    /// Get diagnostic text with explicit omitted-byte accounting and valid UTF-8.
    pub(super) fn stderr(&self) -> String {
        self.stderr_tail.display()
    }
}

#[derive(Default)]
struct StderrTail {
    bytes: Vec<u8>,
    omitted: usize,
}

impl StderrTail {
    /// Retain the last bounded bytes even when one read exceeds the capacity.
    fn append(&mut self, bytes: &[u8]) {
        let overflow = self
            .bytes
            .len()
            .saturating_add(bytes.len())
            .saturating_sub(STDERR_LIMIT);
        self.omitted = self.omitted.saturating_add(overflow);
        if overflow >= self.bytes.len() {
            self.bytes.clear();
            self.bytes
                .extend_from_slice(&bytes[bytes.len().saturating_sub(STDERR_LIMIT)..]);
        } else {
            self.bytes.drain(..overflow);
            self.bytes.extend_from_slice(bytes);
        }
    }

    /// Render arbitrary process bytes without allowing invalid UTF-8 through the transport.
    fn display(&self) -> String {
        let text = String::from_utf8_lossy(&self.bytes);
        if self.omitted == 0 {
            text.into_owned()
        } else {
            format!(
                "[{} earlier stderr bytes omitted; full output in command log]\n{text}",
                self.omitted
            )
        }
    }
}

impl Drop for AdapterProcess {
    /// Keep cleanup active even if the adapter future is abandoned.
    fn drop(&mut self) {
        self.stop.send_replace(true);
    }
}

/// Observe owner cancellation or an abandoned process handle without polling.
async fn cancellation(cancelled: &mut watch::Receiver<bool>, stopped: &mut watch::Receiver<bool>) {
    loop {
        if *cancelled.borrow_and_update() || *stopped.borrow_and_update() {
            return;
        }
        tokio::select! {
            result = cancelled.changed() => if result.is_err() { return; },
            result = stopped.changed() => if result.is_err() { return; },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(windows)]
    const JOB_FIXTURE: &str = "checks::adapter::process::tests::job_fixture";

    /// Run as a test CLI that exits with one live descendant sharing its output pipes.
    #[cfg(windows)]
    #[test]
    #[ignore = "subprocess fixture for test_runner_collects_job_on_exit"]
    fn job_fixture() {
        let Ok(role) = std::env::var("FORGE_TEST_JOB_FIXTURE") else {
            return;
        };
        if role == "child" {
            loop {
                std::thread::park();
            }
        }
        let exit_code = role.parse::<i32>().unwrap();
        let child = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--ignored", "--exact", JOB_FIXTURE])
            .env("FORGE_TEST_JOB_FIXTURE", "child")
            .spawn()
            .unwrap();
        std::fs::write("child.pid", child.id().to_string()).unwrap();
        eprintln!("runner finished");
        std::process::exit(exit_code);
    }

    /// Preserve both exit outcomes and collect a child whose inherited pipes would stay open.
    #[cfg(windows)]
    #[tokio::test]
    async fn test_runner_collects_job_on_exit() -> anyhow::Result<()> {
        let directory = tempfile::tempdir()?;
        let program = std::env::current_exe()?;
        let args = ["--ignored", "--exact", JOB_FIXTURE, "--nocapture"].map(String::from);
        let (_cancel, receiver) = watch::channel(false);
        let processes = AdapterProcesses::new(
            crate::checks::CheckCategory::Test,
            receiver,
            Instant::now() + std::time::Duration::from_secs(5),
            directory.path().join("run.log"),
        );
        for exit_code in [0, 23] {
            let env = [("FORGE_TEST_JOB_FIXTURE".to_owned(), exit_code.to_string())];
            let mut runner = processes
                .spawn(ProcessSpec {
                    program: program.to_str().unwrap(),
                    args: &args,
                    directory: directory.path(),
                    env: &env,
                    stdin: None,
                    log_stdout: true,
                })
                .await?;
            let collected = runner.collect().await?;
            assert_eq!(collected.exit.code, Some(exit_code));
            assert!(collected.stderr().contains("runner finished"));
            let child = std::fs::read_to_string(directory.path().join("child.pid"))?.parse()?;
            assert!(forge_shell::process_tree::identity(child)?.is_none());
        }
        Ok(())
    }

    /// Keep only this invocation's latest diagnostics and count discarded raw bytes.
    #[test]
    fn stderr_tail_bounds_bytes_and_handles_split_utf8() {
        let mut tail = StderrTail::default();
        for byte in "é\n".as_bytes() {
            tail.append(&[*byte]);
        }
        assert_eq!(tail.display(), "é\n");
        tail.append(&vec![b'x'; STDERR_LIMIT + 7]);
        assert_eq!(tail.bytes.len(), STDERR_LIMIT);
        assert_eq!(tail.omitted, 10);
        tail.append("é".as_bytes());
        assert_eq!(tail.omitted, 12);
        assert!(tail.display().ends_with('é'));
        tail.append(&[0xff]);
        assert!(tail.display().ends_with('\u{fffd}'));
    }

    /// Collect stderr and exit once without spawning an operating-system process.
    #[tokio::test]
    async fn collection_retains_stderr_and_rejects_a_second_wait() {
        let mut process = output(vec![b"unconsumed stdout".to_vec()]);
        process.worker = Some(tokio::spawn(async {
            let mut stderr_tail = StderrTail::default();
            stderr_tail.append(b"compiler failure");
            Ok(ProcessOutput {
                exit: RunExit {
                    code: Some(101),
                    success: false,
                },
                stderr_tail,
            })
        }));
        let collected = process.collect().await.unwrap();
        assert_eq!(collected.exit.code, Some(101));
        assert_eq!(collected.stderr(), "compiler failure");
        assert!(matches!(
            process.wait().await,
            Err(AdapterError::Protocol(_))
        ));
    }

    /// Assemble ordinary process output state without starting an operating-system process.
    fn output(chunks: Vec<Vec<u8>>) -> AdapterProcess {
        let (sender, stdout) = mpsc::channel(16);
        for chunk in chunks {
            sender.try_send(chunk).unwrap();
        }
        drop(sender);
        let (stop, _) = watch::channel(false);
        AdapterProcess {
            worker: None,
            stop,
            stdout,
            pending: Vec::new(),
        }
    }

    #[tokio::test]
    async fn stdout_preserves_split_utf8_crlf_and_final_unterminated_line() {
        let bytes = "é\r\nnext\nfinal".as_bytes();
        let mut process = output(bytes.iter().map(|byte| vec![*byte]).collect());
        assert_eq!(process.next_line().await.unwrap().as_deref(), Some("é"));
        assert_eq!(process.next_line().await.unwrap().as_deref(), Some("next"));
        assert_eq!(process.next_line().await.unwrap().as_deref(), Some("final"));
        assert_eq!(process.next_line().await.unwrap(), None);
    }

    #[tokio::test]
    async fn stdout_rejects_invalid_utf8_and_oversized_lines() {
        let mut invalid = output(vec![vec![0xff, b'\n']]);
        assert!(matches!(
            invalid.next_line().await,
            Err(AdapterError::Protocol(_))
        ));
        let mut oversized = output(vec![vec![b'x'; LINE_LIMIT + 1]]);
        assert!(matches!(
            oversized.next_line().await,
            Err(AdapterError::Protocol(_))
        ));
    }

    #[tokio::test]
    async fn cancellation_observes_already_requested_and_later_owner_stop() {
        let (sender, mut receiver) = watch::channel(true);
        let (_stop, mut stopped) = watch::channel(false);
        cancellation(&mut receiver, &mut stopped).await;
        sender.send_replace(false);
        let (stop, mut stopped) = watch::channel(false);
        let cancelled = cancellation(&mut receiver, &mut stopped);
        tokio::pin!(cancelled);
        tokio::select! { biased; _ = &mut cancelled => panic!("owner has not cancelled"), _ = std::future::ready(()) => {} }
        stop.send_replace(true);
        cancelled.await;
    }
}
