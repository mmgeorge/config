//! Intercept check commands before the supervisor can start a process.
use anyhow::{Context, Result};
use forge_harness::checks::{
    CheckCommandExecutor,
    adapter::{AdapterError, AdapterProcesses, ProcessSpec, RunExit},
};
use serde_json::json;
use std::sync::Arc;
use tokio::sync::{mpsc, oneshot};

/// Hold only command execution so the real owner admits, collects, and delivers each run.
struct Commands {
    names: Arc<[String]>,
    started: mpsc::UnboundedSender<Command>,
}

/// Hold admitted commands independently even if their arrival order changes.
pub struct Checks {
    names: Arc<[String]>,
    incoming: mpsc::UnboundedReceiver<Command>,
    pending: std::collections::VecDeque<Command>,
}

impl Checks {
    pub async fn started(&mut self, name: &str) -> Result<Command> {
        anyhow::ensure!(
            self.names.iter().any(|known| known == name),
            "undeclared check {name}"
        );
        if let Some(index) = self
            .pending
            .iter()
            .position(|command| command.program == name)
        {
            return self
                .pending
                .remove(index)
                .context("missing buffered command");
        }
        loop {
            let command = self
                .incoming
                .recv()
                .await
                .with_context(|| format!("check {name} never started"))?;
            if command.program == name {
                return Ok(command);
            }
            self.pending.push_back(command);
        }
    }
}

pub struct Command {
    program: String,
    finish: oneshot::Sender<i32>,
    cancelled: oneshot::Receiver<()>,
}

impl Command {
    pub async fn cancelled(&mut self) -> Result<()> {
        (&mut self.cancelled)
            .await
            .context("command ended before cancellation")
    }

    /// Complete collection with the given process exit code.
    pub fn exit(self, code: i32) -> Result<()> {
        self.finish
            .send(code)
            .map_err(|_| anyhow::anyhow!("check {} ended before exit {code}", self.program))
    }
}

#[async_trait::async_trait]
impl CheckCommandExecutor for Commands {
    async fn execute(
        &self,
        processes: &AdapterProcesses,
        command: ProcessSpec<'_>,
    ) -> Result<RunExit, AdapterError> {
        if !self.names.iter().any(|name| name == command.program) || !command.args.is_empty() {
            return Err(AdapterError::Protocol(format!(
                "unexpected test command {} {:?}",
                command.program, command.args
            )));
        }
        let (finish, mut finished) = oneshot::channel();
        let (cancel, cancelled) = oneshot::channel();
        self.started
            .send(Command {
                program: command.program.into(),
                finish,
                cancelled,
            })
            .map_err(|_| AdapterError::Cancelled)?;
        tokio::select! {
            result = &mut finished => {
                let code = result.map_err(|_| AdapterError::Cancelled)?;
                Ok(RunExit { code: Some(code), success: code == 0 })
            }
            () = processes.cancelled() => {
                let _ = cancel.send(());
                // Cancellation can precede collection while a process owner drains output.
                let _ = finished.await;
                Err(AdapterError::Cancelled)
            }
        }
    }
}

/// Give each check a distinct argv so the test can identify concurrent runs.
pub(crate) fn check_service(
    providers: &crate::MockProvider,
    root: &tempfile::TempDir,
    names: Vec<String>,
) -> Result<(Arc<forge_harness_service::HarnessService>, Checks)> {
    if !names.is_empty() {
        let definitions = names
            .iter()
            .map(|name| {
                let selection = json!({"type":"all", "argv":[name]});
                json!({"name":name, "command":{"type":"build","run":{"select":[selection]}}})
            })
            .collect::<Vec<_>>();
        std::fs::create_dir_all(root.path().join(".forge"))?;
        std::fs::write(
            root.path().join(forge_checks::config::CHECK_CONFIG_PATH),
            serde_json::to_vec(&json!({"checks":definitions}))?,
        )?;
    } else {
        let legacy = root.path().join(".forge.json");
        if !legacy.try_exists()?
            && !root
                .path()
                .join(forge_checks::config::CHECK_CONFIG_PATH)
                .try_exists()?
        {
            std::fs::write(legacy, r#"{"checks":[]}"#)?;
        }
    }
    let names: Arc<[String]> = names.into();
    let (commands, receiver) = mpsc::unbounded_channel();
    let mut host = crate::build_service(providers);
    host.sessions = host.sessions.with_check_commands(Arc::new(Commands {
        names: names.clone(),
        started: commands,
    }));
    Ok((
        Arc::new(host),
        Checks {
            names,
            incoming: receiver,
            pending: Default::default(),
        },
    ))
}
