use super::connection::CodexConnection;
use anyhow::{Context, Result};
use forge_process::process;
use forge_provider_api::{ProviderError, error::RuntimeLaunchFailure};
use process_wrap::tokio::ChildWrapper;
use std::net::TcpListener;
use std::process::Stdio;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};
use tokio::io::{AsyncRead, AsyncReadExt};
use tokio::sync::Mutex;
use tokio::task::JoinHandle;

/// Retain what the app-server writes to its diagnostic pipe while the server runs.
struct DiagnosticReader {
    output: Arc<std::sync::Mutex<Vec<u8>>>,
    task: Option<JoinHandle<()>>,
}

impl DiagnosticReader {
    fn start(mut pipe: impl AsyncRead + Unpin + Send + 'static) -> Self {
        let output = Arc::new(std::sync::Mutex::new(Vec::new()));
        let retained = Arc::clone(&output);
        let task = tokio::spawn(async move {
            let mut chunk = [0_u8; 4096];
            while let Ok(length) = pipe.read(&mut chunk).await {
                if length == 0 {
                    break;
                }
                retained
                    .lock()
                    .unwrap_or_else(|error| error.into_inner())
                    .extend(&chunk[..length]);
            }
        });
        Self {
            output,
            task: Some(task),
        }
    }

    /// Stop reading and join the reader once the app-server's own processes have exited.
    ///
    /// The pipe does not reach end of file with the server: every process the server started
    /// inherited the pipe's write end, and one that left the server's job, as a command run
    /// through a packaged shell does on Windows, outlives the server. Waiting for end of file
    /// would hold this collection, and the next prompt behind it, until that process exits.
    async fn stop(&mut self) -> Result<()> {
        if let Some(task) = self.task.as_mut() {
            task.abort();
            let result = task.await;
            self.task.take();
            match result {
                Err(error) if !error.is_cancelled() => {
                    return Err(error).context("collect Codex diagnostic reader");
                }
                _ => {}
            }
        }
        Ok(())
    }

    fn text(&self) -> String {
        let bytes = self
            .output
            .lock()
            .unwrap_or_else(|error| error.into_inner());
        String::from_utf8_lossy(&bytes).trim().to_owned()
    }
}

impl Drop for DiagnosticReader {
    fn drop(&mut self) {
        if let Some(task) = &self.task {
            task.abort();
        }
    }
}

struct CodexAppServer {
    child: Box<dyn ChildWrapper>,
    models: super::rpc::ModelCatalog,
    endpoint: String,
    diagnostics: DiagnosticReader,
}

impl CodexAppServer {
    /// Stop the native process and join its owned diagnostic reader before releasing the server.
    async fn collect(&mut self) -> Result<()> {
        self.child
            .start_kill()
            .context("terminate shared Codex app-server")?;
        self.child
            .wait()
            .await
            .context("collect shared Codex app-server")?;
        self.diagnostics.stop().await
    }

    fn diagnostic(&self) -> String {
        self.diagnostics.text()
    }
}

impl Drop for CodexAppServer {
    fn drop(&mut self) {
        let _ = self.child.start_kill();
    }
}

/// Select who owns the native process and the model catalog shared by its sockets.
#[derive(Clone)]
enum ServerSource {
    Managed(Vec<String>),
    Local {
        port: std::num::NonZeroU16,
        models: super::rpc::ModelCatalog,
    },
}

/// Own one app-server or connect to a server whose lifetime the caller controls.
pub struct CodexRuntime {
    source: ServerSource,
    server: Mutex<Option<CodexAppServer>>,
    closed: AtomicBool,
    process_owner: Option<Arc<dyn process::ProcessOwner>>,
}

impl CodexRuntime {
    /// Build a lazy provider runtime from the configured Codex command.
    pub fn new(command: Vec<String>) -> Self {
        Self::from_source(ServerSource::Managed(command))
    }

    /// Connect to a caller-owned app-server without launching a child.
    pub(super) fn local(port: std::num::NonZeroU16) -> Self {
        Self::from_source(ServerSource::Local {
            port,
            models: Default::default(),
        })
    }

    /// Keep conversation shutdown independent while preserving the server selection.
    pub(super) fn conversation(&self) -> Self {
        Self::from_source(self.source.clone())
    }

    /// Start with no live process or host reservation.
    fn from_source(source: ServerSource) -> Self {
        Self {
            source,
            server: Mutex::new(None),
            closed: AtomicBool::new(false),
            process_owner: None,
        }
    }

    /// Bind this conversation's process startup to its retained host reservation.
    pub fn owner_bind(mut self, owner: Option<Arc<dyn process::ProcessOwner>>) -> Self {
        self.process_owner = owner;
        self
    }

    /// Check whether the app-server that owns this socket can still hold native threads.
    pub(super) async fn owns_connection(&self, rpc: &super::rpc::NativeRpc) -> Result<bool> {
        if let ServerSource::Local { models, .. } = &self.source {
            return Ok(
                !self.closed.load(Ordering::Acquire) && models.same_runtime(rpc.model_catalog())
            );
        }
        let mut server = self.server.lock().await;
        match server.as_mut() {
            Some(server) if server.models.same_runtime(rpc.model_catalog()) => {
                Ok(server.child.try_wait()?.is_none())
            }
            _ => Ok(false),
        }
    }

    /// Open an inspection socket on the exact running app-server without starting a replacement.
    pub(super) async fn connect_for_usage(
        &self,
        rpc: &super::rpc::NativeRpc,
    ) -> Result<Option<CodexConnection>> {
        if matches!(self.source, ServerSource::Local { .. }) {
            if !self.owns_connection(rpc).await? {
                return Ok(None);
            }
            return self.connect().await.map(Some);
        }
        let (endpoint, models) = {
            let mut server = self.server.lock().await;
            let Some(server) = server.as_mut() else {
                return Ok(None);
            };
            if !server.models.same_runtime(rpc.model_catalog())
                || server.child.try_wait()?.is_some()
            {
                return Ok(None);
            }
            (server.endpoint.clone(), server.models.clone())
        };
        let mut connection = CodexConnection::connect(&endpoint).await?;
        connection.models = models;
        Ok(Some(connection))
    }

    /// Connect one session channel without starting another app-server.
    pub async fn connect(&self) -> Result<CodexConnection> {
        let started = Instant::now();
        let mut server = self.server.lock().await;
        tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
            provider = "codex", phase = "runtime_lock", elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
        anyhow::ensure!(
            !self.closed.load(Ordering::Acquire),
            "shared Codex runtime is shut down"
        );
        let command = match &self.source {
            ServerSource::Managed(command) => command,
            ServerSource::Local { port, models } => {
                let mut connection =
                    CodexConnection::connect(&format!("ws://127.0.0.1:{port}")).await?;
                connection.models = models.clone();
                return Ok(connection);
            }
        };
        let running = match server.as_mut() {
            Some(server) => server.child.try_wait()?.is_none(),
            None => false,
        };
        if !running {
            if let Some(previous) = server.as_mut() {
                previous.collect().await?;
            }
            let started = Instant::now();
            tracing::info!(target: "forge::provider", event_name = "provider.startup.started",
                provider = "codex", phase = "process_spawn");
            let result = self.start(command);
            tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
                provider = "codex", phase = "process_spawn", success = result.is_ok(),
                elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
            *server = Some(result?);
        }
        let endpoint = server
            .as_ref()
            .map(|server| server.endpoint.clone())
            .context("shared Codex app-server did not retain its endpoint")?;
        let connection_started = Instant::now();
        let mut retry_attempt = 0_u64;
        let mut retry_wait = Duration::ZERO;
        tracing::info!(target: "forge::provider", event_name = "provider.startup.started",
            provider = "codex", phase = "websocket_connect", cached = running);
        loop {
            super::operations::check().map_err(anyhow::Error::from)?;
            let attempt_started = Instant::now();
            let result = CodexConnection::connect(&endpoint)
                .await
                .map_err(anyhow::Error::from);
            tracing::trace!(target: "forge::provider", event_name = "provider.startup.connect_attempt",
                provider = "codex", retry_attempt, success = result.is_ok(),
                elapsed_ms = attempt_started.elapsed().as_secs_f64() * 1000.0);
            match result {
                Ok(mut connection) => {
                    tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
                        provider = "codex", phase = "websocket_connect", success = true, cached = running,
                        retry_attempt, retry_wait_ms = retry_wait.as_secs_f64() * 1000.0,
                        elapsed_ms = connection_started.elapsed().as_secs_f64() * 1000.0);
                    connection.models = server
                        .as_ref()
                        .expect("connected app-server owns its model catalog")
                        .models
                        .clone();
                    return Ok(connection);
                }
                Err(error) => {
                    if let Some(running) = server.as_mut()
                        && let Some(status) = running
                            .child
                            .try_wait()
                            .context("collect Codex app-server during startup")?
                    {
                        anyhow::bail!(
                            "shared Codex app-server exited during startup with {status}: {error:#}\n{}",
                            running.diagnostic()
                        );
                    }
                    // The websocket is not listening yet. Retry a failed connection inside
                    // the adapter; established sessions use pushed native observations.
                    let wait_started = Instant::now();
                    tokio::time::sleep(Duration::from_millis(25)).await;
                    retry_wait += wait_started.elapsed();
                    retry_attempt += 1;
                }
            }
        }
    }

    /// Terminate and collect the shared provider after session work has drained.
    pub async fn shutdown(&self) -> Result<()> {
        self.closed.store(true, Ordering::Release);
        let mut server = self.server.lock().await;
        if let Some(running) = server.as_mut() {
            running.collect().await?;
        }
        *server = None;
        Ok(())
    }

    fn start(&self, command: &[String]) -> Result<CodexAppServer> {
        let listener = TcpListener::bind(("127.0.0.1", 0))
            .context("reserve a loopback port for the shared Codex app-server")?;
        let address = listener.local_addr()?;
        drop(listener);
        let endpoint = format!("ws://{address}");
        let (program, argument_list) = command
            .split_first()
            .context("Codex provider launch command is empty")?;
        let mut command = process::command(program, argument_list);
        command
            .arg("--listen")
            .arg(&endpoint)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::piped());
        let mut child = match &self.process_owner {
            Some(owner) => owner.spawn(command),
            None => process::spawn_owned(command),
        }.map_err(|error| {
            tracing::error!(target: "forge::provider", event_name = "provider.startup.failed",
                provider = "codex", error = %format_args!("start shared Codex app-server {program}: {error}"));
            ProviderError::RuntimeLaunch {
                provider: crate::REGISTRATION.identity(),
                runtime: program.into(),
                failure: match error.kind() {
                    std::io::ErrorKind::NotFound => RuntimeLaunchFailure::NotFound,
                    std::io::ErrorKind::PermissionDenied => RuntimeLaunchFailure::PermissionDenied,
                    _ => RuntimeLaunchFailure::Unavailable,
                },
            }
        })?;
        // SAFETY: Taking stderr preserves the process identity and lifecycle owned by the wrappers.
        let stderr_pipe = unsafe { child.try_inner_child_mut() }
            .context("owned Codex app-server has no native child")?
            .stderr
            .take()
            .context("owned Codex app-server has no stderr pipe")?;
        Ok(CodexAppServer {
            models: Default::default(),
            child,
            endpoint,
            diagnostics: DiagnosticReader::start(stderr_pipe),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::DiagnosticReader;
    use std::time::Duration;
    use tokio::io::AsyncWriteExt;

    /// A process that left the app-server's job keeps the diagnostic pipe's write end open
    /// after the server exits. Collection must not wait for that process to close it.
    #[tokio::test(start_paused = true)]
    async fn collection_does_not_wait_for_a_diagnostic_pipe_held_open() {
        let (mut held_open, pipe) = tokio::io::duplex(64);
        let mut diagnostics = DiagnosticReader::start(pipe);
        held_open.write_all(b"listening failed").await.unwrap();
        while diagnostics.text().is_empty() {
            tokio::task::yield_now().await;
        }

        tokio::time::timeout(Duration::from_secs(1), diagnostics.stop())
            .await
            .expect("collection waited for the pipe to close")
            .unwrap();

        assert_eq!(diagnostics.text(), "listening failed");
        drop(held_open);
    }
}
