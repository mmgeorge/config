use crate::error::CodexError;
use crate::transport::connection::CodexConnection;
use forge_process::process;
use forge_provider_api::{
    ProviderError, error::RuntimeLaunchError, registry::InstanceLossReporter,
};
use forge_provider_runtime::running_operation;
use process_wrap::tokio::ChildWrapper;
use std::net::TcpListener;
use std::process::Stdio;
use std::sync::Arc;
use std::time::Duration;
use tokio::io::{AsyncRead, AsyncReadExt};
use tokio::sync::{Mutex, watch};
use tokio::task::JoinHandle;

type Result<T> = std::result::Result<T, CodexError>;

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
                    return Err(CodexError::DiagnosticReader(error));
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
    id: Arc<()>,
    address: std::net::SocketAddr,
    endpoint: String,
    diagnostics: DiagnosticReader,
}

impl CodexAppServer {
    /// Stop the native process and join its owned diagnostic reader before releasing the server.
    async fn collect(&mut self) -> Result<()> {
        if self.child.try_wait()?.is_none() {
            self.child
                .start_kill()
                .map_err(CodexError::TerminateServer)?;
            self.child.wait().await.map_err(CodexError::CollectServer)?;
        }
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

/// Select who owns the native process.
enum ServerSource {
    Managed(Vec<String>),
    Local {
        port: std::num::NonZeroU16,
        id: Arc<()>,
    },
}

/// Own one app-server or connect to a server whose lifetime the caller controls.
pub(crate) struct CodexRuntime {
    source: ServerSource,
    /// Binding routes shared by readers in each server generation.
    pub(crate) routes: std::sync::Mutex<crate::transport::rpc::ThreadRoutes>,
    pub(super) models: Arc<crate::transport::rpc::ModelCatalog>,
    server: Arc<Mutex<Option<CodexAppServer>>>,
    loss_reporter: InstanceLossReporter,
    monitor: Mutex<Option<JoinHandle<()>>>,
    closed: watch::Sender<bool>,
    process_owner: Option<Arc<dyn process::ProcessOwner>>,
}

impl CodexRuntime {
    /// Build a lazy provider runtime from the configured Codex command.
    pub(crate) fn new(
        command: Vec<String>,
        models: Arc<crate::transport::rpc::ModelCatalog>,
    ) -> Self {
        Self::from_source(ServerSource::Managed(command), models)
    }

    /// Connect to a caller-owned app-server without launching a child.
    pub(super) fn local(
        port: std::num::NonZeroU16,
        models: Arc<crate::transport::rpc::ModelCatalog>,
    ) -> Self {
        Self::from_source(
            ServerSource::Local {
                port,
                id: Arc::new(()),
            },
            models,
        )
    }

    /// Start with no live process or host reservation.
    fn from_source(source: ServerSource, models: Arc<crate::transport::rpc::ModelCatalog>) -> Self {
        Self {
            source,
            routes: std::sync::Mutex::default(),
            models,
            server: Arc::default(),
            loss_reporter: InstanceLossReporter::default(),
            monitor: Mutex::new(None),
            closed: watch::channel(false).0,
            process_owner: None,
        }
    }

    /// Attach instance-owned process containment and death reporting before startup.
    pub(super) fn with_resources(
        mut self,
        resources: &forge_provider_api::registration::ProviderResources,
    ) -> Self {
        self.process_owner = resources.process_owner();
        self.loss_reporter = resources.loss_reporter();
        self
    }

    /// Check whether the registry owns the server behind this connection.
    pub(super) fn manages_process(&self) -> bool {
        matches!(self.source, ServerSource::Managed(_))
    }

    /// Report a process-wide failure independently of its per-binding sockets.
    pub(super) async fn report_exit(&self) -> bool {
        if *self.closed.borrow() && self.manages_process() {
            return true;
        }
        let mut slot = self.server.lock().await;
        if slot.as_mut().is_some_and(|server| {
            process::root_exited(server.child.as_mut()).is_ok_and(|exited| exited)
        }) {
            self.loss_reporter.report();
            self.closed.send_replace(true);
            return true;
        }
        false
    }

    /// Resolve socket EOF before publishing a binding fault. The OS can close all
    /// sockets before it signals the process handle, particularly on Windows.
    pub(super) async fn check_disconnect(&self) {
        if !self.manages_process() || self.report_exit().await {
            return;
        }
        let address = {
            let slot = self.server.lock().await;
            let Some(server) = slot.as_ref() else { return };
            server.address
        };
        let mut closed = self.closed.subscribe();
        tokio::select! {
            _ = closed.wait_for(|closed| *closed) => {}
            probe = tokio::net::TcpStream::connect(address) => {
                // A single broken socket is local while the managed listener still accepts work.
                if probe.is_err_and(|error| error.kind() == std::io::ErrorKind::ConnectionRefused) {
                    self.loss_reporter.report();
                    self.closed.send_replace(true);
                }
            }
        }
    }

    fn monitor_exit(&self) -> JoinHandle<()> {
        let server = Arc::downgrade(&self.server);
        let mut closed = self.closed.subscribe();
        let stopped = self.closed.clone();
        let report = self.loss_reporter.clone();
        tokio::spawn(async move {
            loop {
                tokio::select! {
                    _ = closed.wait_for(|closed| *closed) => break,
                    _ = tokio::time::sleep(Duration::from_millis(100)) => {}
                }
                let Some(server) = server.upgrade() else {
                    break;
                };
                let mut slot = server.lock().await;
                if slot.as_mut().is_some_and(|server| {
                    process::root_exited(server.child.as_mut()).is_ok_and(|exited| exited)
                }) {
                    report.report();
                    stopped.send_replace(true);
                    break;
                }
            }
        })
    }

    /// Check whether the app-server that owns this socket can still hold native threads.
    pub(super) async fn owns_connection(
        &self,
        rpc: &crate::transport::rpc::NativeRpc,
    ) -> Result<bool> {
        if let ServerSource::Local { id, .. } = &self.source {
            return Ok(!*self.closed.borrow() && rpc.belongs_to(id));
        }
        let mut server = self.server.lock().await;
        match server.as_mut() {
            Some(server) if rpc.belongs_to(&server.id) => {
                Ok(!process::root_exited(server.child.as_mut())?)
            }
            _ => Ok(false),
        }
    }

    /// Open an inspection socket on the exact running app-server without starting a replacement.
    pub(super) async fn connect_for_usage(
        &self,
        rpc: &crate::transport::rpc::NativeRpc,
    ) -> Result<Option<CodexConnection>> {
        if matches!(self.source, ServerSource::Local { .. }) {
            if !self.owns_connection(rpc).await? {
                return Ok(None);
            }
            return self.connect().await.map(Some);
        }
        let (endpoint, id) = {
            let mut server = self.server.lock().await;
            let Some(server) = server.as_mut() else {
                return Ok(None);
            };
            if !rpc.belongs_to(&server.id) || process::root_exited(server.child.as_mut())? {
                return Ok(None);
            }
            (server.endpoint.clone(), Arc::clone(&server.id))
        };
        let mut connection = CodexConnection::connect(&endpoint).await?;
        connection.runtime_id = id;
        connection.models = Arc::clone(&self.models);
        Ok(Some(connection))
    }

    /// Connect one session channel without starting another app-server.
    pub(crate) async fn connect(&self) -> Result<CodexConnection> {
        let mut closed = self.closed.subscribe();
        tokio::select! {
            biased;
            _ = closed.wait_for(|closed| *closed) => Err(CodexError::RuntimeClosed),
            result = self.connect_open() => result,
        }
    }

    async fn connect_open(&self) -> Result<CodexConnection> {
        let command = match &self.source {
            ServerSource::Managed(command) => command,
            ServerSource::Local { port, id } => {
                let mut connection =
                    CodexConnection::connect(&format!("ws://127.0.0.1:{port}")).await?;
                connection.runtime_id = Arc::clone(id);
                connection.models = Arc::clone(&self.models);
                return Ok(connection);
            }
        };
        let (endpoint, id) = {
            let mut server = self.server.lock().await;
            if *self.closed.borrow() {
                return Err(CodexError::RuntimeClosed);
            }
            if server.is_none() {
                *server = Some(self.start(command)?);
            }
            let server = server.as_ref().ok_or(CodexError::MissingEndpoint)?;
            (server.endpoint.clone(), server.id.clone())
        };
        loop {
            running_operation::check()?;
            let result = CodexConnection::connect(&endpoint).await;
            match result {
                Ok(mut connection) => {
                    connection.runtime_id = id;
                    let mut monitor = self.monitor.lock().await;
                    if *self.closed.borrow() {
                        return Err(CodexError::RuntimeClosed);
                    }
                    monitor.get_or_insert_with(|| self.monitor_exit());
                    connection.models = Arc::clone(&self.models);
                    return Ok(connection);
                }
                Err(error) => {
                    let mut server = self.server.lock().await;
                    if let Some(running) = server.as_mut()
                        && let Some(status) = running
                            .child
                            .try_wait()
                            .map_err(CodexError::StartupCollection)?
                    {
                        self.loss_reporter.report();
                        return Err(CodexError::StartupExit {
                            status,
                            error,
                            diagnostics: running.diagnostic(),
                        });
                    }
                    // The websocket is not listening yet. Retry a failed connection inside
                    // the adapter; established sessions use pushed native observations.
                    tokio::time::sleep(Duration::from_millis(25)).await;
                }
            }
        }
    }

    /// Terminate and collect the shared provider after session work has drained.
    pub(crate) async fn shutdown(&self) -> Result<()> {
        self.closed.send_replace(true);
        if let Some(monitor) = self.monitor.lock().await.take() {
            monitor.abort();
            let _ = monitor.await;
        }
        let mut server = self.server.lock().await;
        if let Some(running) = server.as_mut() {
            running.collect().await?;
        }
        *server = None;
        Ok(())
    }

    fn start(&self, command: &[String]) -> Result<CodexAppServer> {
        let listener = TcpListener::bind(("127.0.0.1", 0)).map_err(CodexError::ReservePort)?;
        let address = listener.local_addr()?;
        drop(listener);
        let endpoint = format!("ws://{address}");
        let (program, argument_list) = command.split_first().ok_or(CodexError::EmptyCommand)?;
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
        }
        .map_err(|error| {
            ProviderError::RuntimeLaunch {
                provider: crate::REGISTRATION.identity(),
                runtime: program.into(),
                failure: match error.kind() {
                    std::io::ErrorKind::NotFound => RuntimeLaunchError::NotFound,
                    std::io::ErrorKind::PermissionDenied => RuntimeLaunchError::PermissionDenied,
                    _ => RuntimeLaunchError::Unavailable,
                },
            }
            .with_source(error)
        })?;
        // SAFETY: Taking stderr preserves the process identity and lifecycle owned by the wrappers.
        let stderr_pipe = unsafe { child.try_inner_child_mut() }
            .ok_or(CodexError::MissingChild)?
            .stderr
            .take()
            .ok_or(CodexError::MissingStderr)?;
        Ok(CodexAppServer {
            id: Arc::new(()),
            child,
            address,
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
