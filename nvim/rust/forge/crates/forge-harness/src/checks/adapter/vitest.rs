use std::{path::Path, time::Duration};

use serde::Deserialize;
use tokio::io::AsyncReadExt;
#[cfg(unix)]
use tokio::net::UnixListener;
#[cfg(windows)]
use tokio::net::windows::named_pipe::{NamedPipeServer, ServerOptions};
use uuid::Uuid;

use super::{
    AdapterContext, AdapterError, CheckAdapter, DiscoverRequest, Discovery, ProcessSpec, RunExit,
    TestAdapter, TestSelection,
    events::{JsonLines, TestEvent, TestEventSink},
};

const REPORTER: &str = include_str!("vitest.mjs");

/// Run a pnpm package's installed Vitest and receive its reporter events over local IPC.
pub(in crate::checks) struct VitestAdapter;

impl VitestAdapter {
    /// Show the fixed CLI prefix without exposing per-run IPC arguments.
    pub(in crate::checks) const COMMAND: &str = "pnpm exec vitest run --browser.headless";

    /// Only leaf IDs emitted by the Forge reporter can select exact tests.
    pub(in crate::checks) fn cases(ids: &[String]) -> Result<TestSelection, AdapterError> {
        if ids.is_empty() || ids.iter().any(|id| {
            id.strip_prefix("case:").is_none_or(|task| task.trim().is_empty())
        }) {
            return Err(AdapterError::Selection("expected exact Vitest case IDs".into()));
        }
        let mut selection = TestSelection {
            ids: ids.iter().cloned().map(super::TestItemId::try_from)
                .collect::<Result<_, _>>()?,
            affected: Vec::new(),
        };
        selection.normalize()?;
        Ok(selection)
    }

    /// Run the suite, one exact file, or a set of exact Vitest task IDs.
    pub(in crate::checks) async fn run_selected(
        &self,
        context: &AdapterContext<'_>,
        file: Option<&Path>,
        selection: &TestSelection,
        events: &mut TestEventSink,
    ) -> Result<RunExit, AdapterError> {
        // Keep the socket path short, independent of the session and worktree paths.
        let directory = tempfile::Builder::new()
            .prefix("fv")
            .tempdir()
            .map_err(AdapterError::Storage)?;
        let reporter = directory.path().join("reporter.mjs");
        tokio::fs::write(&reporter, REPORTER)
            .await
            .map_err(AdapterError::Storage)?;
        let token = Uuid::new_v4();
        let (endpoint, listener) = endpoint_bind(directory.path())?;
        let mut env = vec![
            ("FORGE_VITEST_ENDPOINT".into(), endpoint),
            ("FORGE_VITEST_TOKEN".into(), token.to_string()),
            (
                "FORGE_VITEST_WORKSPACE".into(),
                path_argument(context.workspace)?,
            ),
            ("VITEST_HEADLESS".into(), "1".into()),
        ];
        let mut args = vec![
            "exec".into(),
            "vitest".into(),
            "run".into(),
            "--browser.headless".into(),
            "--passWithNoTests=false".into(),
            "--includeTaskLocation".into(),
            "--reporter=default".into(),
            format!("--reporter={}", cli_path(&reporter)?),
        ];
        if !selection.ids.is_empty() {
            let script = directory.path().join("cases.mjs");
            let ids = directory.path().join("ids.json");
            tokio::fs::write(&script, include_str!("vitest_cases.mjs"))
                .await
                .map_err(AdapterError::Storage)?;
            let encoded = serde_json::to_vec(&selection.ids)
                .map_err(|error| AdapterError::Protocol(error.to_string()))?;
            tokio::fs::write(&ids, encoded)
                .await
                .map_err(AdapterError::Storage)?;
            env.push(("FORGE_VITEST_FILE".into(), String::new()));
            args = vec!["exec".into(), "node".into(), path_argument(&script)?];
        } else if let Some(file) = file {
            env.push(("FORGE_VITEST_FILE".into(), path_argument(file)?));
            // Vitest only treats arguments before `--` as positional file filters.
            args.push(cli_path(file)?);
        } else {
            env.push(("FORGE_VITEST_FILE".into(), String::new()));
        }

        // Drain regular logs and events concurrently so neither channel can stall the child.
        let mut process = context
            .processes
            .spawn(ProcessSpec {
                program: "pnpm",
                args: &args,
                directory: context.directory,
                env: &env,
                stdin: None,
                log_stdout: true,
            })
            .await?;
        let stream = events_read(listener, context, token, events);
        tokio::pin!(stream);
        tokio::select! {
            biased;
            result = &mut stream => {
                tracing::info!(target: "forge::harness", event_name = "check.vitest.reporter_finished",
                    log = %context.scratch.display(), succeeded = result.is_ok(),
                    "Vitest reporter finished before process collection");
                if result.is_err() {
                    process.cancel();
                }
                let exited = process.wait().await;
                result?;
                exited
            }
            exited = process.collect() => {
                tracing::info!(target: "forge::harness", event_name = "check.vitest.process_collected",
                    log = %context.scratch.display(), succeeded = exited.is_ok(),
                    "Vitest process collection finished before reporter EOF");
                let exited = exited?;
                // A failed launch may never connect. A finished CLI cannot supply new events,
                // but the socket may still have buffered records to drain.
                match tokio::time::timeout(Duration::from_secs(1), &mut stream).await {
                    Ok(Ok(())) => {}
                    Ok(Err(_)) | Err(_) if !exited.exit.success => {
                        return Err(AdapterError::Command {
                            command: Self::COMMAND.into(),
                            code: exited.exit.code,
                            stderr: exited.stderr(),
                        });
                    }
                    Ok(Err(error)) => return Err(error),
                    Err(_) => return Err(AdapterError::Protocol(
                        "Vitest exited without delivering a complete reporter stream".into(),
                    )),
                }
                Ok(exited.exit)
            }
        }
    }
}

impl CheckAdapter for VitestAdapter {
    fn kind(&self) -> &'static str {
        "vitest"
    }

    fn evidence_identity(&self) -> serde_json::Value {
        serde_json::json!({ "command": Self::COMMAND })
    }
}

#[async_trait::async_trait]
impl TestAdapter for VitestAdapter {
    async fn discover(
        &self,
        _context: &AdapterContext<'_>,
        _request: &DiscoverRequest,
    ) -> Result<Discovery, AdapterError> {
        Err(AdapterError::Unsupported("Vitest test discovery".into()))
    }

    async fn run(
        &self,
        context: &AdapterContext<'_>,
        selection: &TestSelection,
        events: &mut TestEventSink,
    ) -> Result<RunExit, AdapterError> {
        if !selection.affected.is_empty() {
            return Err(AdapterError::Unsupported(
                "Vitest impact selection".into(),
            ));
        }
        self.run_selected(context, None, selection, events).await
    }
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ReporterRecord {
    Hello { token: Uuid },
    Event(TestEvent),
}

/// Read a single authenticated reporter stream, preserving partial records until EOF.
async fn events_read(
    listener: Listener,
    context: &AdapterContext<'_>,
    expected: Uuid,
    events: &mut TestEventSink,
) -> Result<(), AdapterError> {
    #[cfg(unix)]
    let (mut stream, _) = listener.accept().await.map_err(AdapterError::Process)?;
    #[cfg(windows)]
    let mut stream = {
        listener.connect().await.map_err(AdapterError::Process)?;
        listener
    };
    let mut decoder = JsonLines::new();
    let mut connected = false;
    let mut bytes = [0; 8192];
    loop {
        let count = stream
            .read(&mut bytes)
            .await
            .map_err(AdapterError::Process)?;
        if count == 0 {
            tracing::info!(target: "forge::harness", event_name = "check.vitest.reporter_eof",
                log = %context.scratch.display(), "Vitest reporter socket reached EOF");
            break;
        }
        decoder.push(&bytes[..count], |record| match record {
            ReporterRecord::Hello { token } if !connected && token == expected => {
                connected = true;
                Ok(())
            }
            ReporterRecord::Event(event) if connected => {
                let complete = matches!(&event, TestEvent::Complete);
                events.accept(event)?;
                if complete {
                    tracing::info!(target: "forge::harness", event_name = "check.vitest.reporter_complete",
                        log = %context.scratch.display(), "Accepted Vitest reporter completion");
                }
                context.processes.watchdog.update();
                Ok(())
            }
            ReporterRecord::Hello { .. } | ReporterRecord::Event(_) => Err(AdapterError::Protocol(
                "invalid Vitest reporter handshake".into(),
            )),
        })?;
    }
    decoder.finish()?;
    if !connected {
        return Err(AdapterError::Protocol(
            "Vitest reporter disconnected before its handshake".into(),
        ));
    }
    Ok(())
}

#[cfg(unix)]
type Listener = UnixListener;
#[cfg(windows)]
type Listener = NamedPipeServer;

/// Reserve a local endpoint before starting pnpm so the reporter can connect immediately.
#[cfg(unix)]
fn endpoint_bind(directory: &Path) -> Result<(String, Listener), AdapterError> {
    let path = directory.join("events.sock");
    let address = path_argument(&path)?;
    let listener = UnixListener::bind(&path).map_err(AdapterError::Process)?;
    Ok((address, listener))
}

/// Reserve a unique Windows named pipe and exclude remote clients.
#[cfg(windows)]
fn endpoint_bind(_directory: &Path) -> Result<(String, Listener), AdapterError> {
    let address = format!(r"\\.\pipe\forge-vitest-{}", Uuid::new_v4());
    let listener = ServerOptions::new()
        .first_pipe_instance(true)
        .reject_remote_clients(true)
        .create(&address)
        .map_err(AdapterError::Process)?;
    Ok((address, listener))
}

/// Reject paths that cannot be represented losslessly in the launch arguments.
fn path_argument(path: &Path) -> Result<String, AdapterError> {
    path.to_str()
        .map(str::to_owned)
        .ok_or_else(|| AdapterError::Selection(format!("non-UTF-8 Vitest path: {path:?}")))
}

/// Format a path for Vite's slash-separated module IDs.
fn cli_path(path: &Path) -> Result<String, AdapterError> {
    let path = path_argument(path)?;
    #[cfg(windows)]
    let path = path.replace('\\', "/");
    Ok(path)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checks::{CheckCategory, adapter::AdapterProcesses};
    use tokio::{
        io::{AsyncWrite, AsyncWriteExt},
        sync::watch,
        time::Instant,
    };

    #[test]
    fn exact_cases_preserve_distinct_tasks_and_reject_module_ids() -> anyhow::Result<()> {
        let selection = VitestAdapter::cases(&[
            "case:2_0".into(), "case:1_0".into(), "case:2_0".into(),
        ])?;
        assert_eq!(serde_json::to_value(selection.ids)?, serde_json::json!(["case:1_0", "case:2_0"]));
        assert!(VitestAdapter::cases(&["module:1".into()]).is_err());
        assert!(VitestAdapter::cases(&[]).is_err());
        Ok(())
    }

    /// Observe progress before EOF and isolate two simultaneous reporter streams.
    #[tokio::test]
    async fn vitest_streams_cases_before_exit_and_isolates_runs() -> anyhow::Result<()> {
        tokio::time::timeout(Duration::from_secs(3), async {
            tokio::try_join!(reporter_run("first"), reporter_run("second"))?;
            Ok::<_, anyhow::Error>(())
        })
        .await??;
        Ok(())
    }

    /// Exercise the IPC reader against a peer that waits for live progress before finishing.
    async fn reporter_run(id: &str) -> anyhow::Result<()> {
        let directory = tempfile::Builder::new().prefix("fv").tempdir()?;
        let (endpoint, listener) = endpoint_bind(directory.path())?;
        let token = Uuid::new_v4();
        let (_cancel, stopped) = watch::channel(false);
        let processes = AdapterProcesses::new(
            CheckCategory::Test,
            stopped,
            Instant::now() + Duration::from_secs(3),
            directory.path().join("test.log"),
        );
        let context = AdapterContext {
            workspace: directory.path(),
            directory: directory.path(),
            processes: &processes,
            scratch: directory.path(),
        };
        let mut events = TestEventSink::new(TestSelection::default(), directory.path())?;
        let mut progress = events.progress_subscribe();
        let report = async {
            let mut socket = reporter_connect(&endpoint).await?;
            let first = format!(
                "{{\"token\":\"{token}\"}}\n\
                 {{\"event\":\"collected\",\"items\":[{{\"id\":\"{id}\",\"case\":true,\"label\":\"case\"}}]}}\n\
                 {{\"event\":\"started\",\"id\":\"{id}\"}}\n"
            );
            socket.write_all(first.as_bytes()).await?;
            progress
                .wait_for(|progress| !progress.running.is_empty())
                .await?;
            let observed = progress.borrow_and_update();
            assert_eq!(observed.running[0].as_str(), id);
            assert_eq!(observed.total, None);
            drop(observed);

            let final_records = format!(
                "{{\"event\":\"finished\",\"id\":\"{id}\",\"status\":\"passed\",\"duration_ms\":42}}\n\
                 {{\"event\":\"collection_finished\"}}\n\
                 {{\"event\":\"complete\"}}\n"
            );
            socket.write_all(final_records.as_bytes()).await?;
            Ok::<_, anyhow::Error>(())
        };
        let read = async {
            events_read(listener, &context, token, &mut events).await?;
            Ok::<_, anyhow::Error>(())
        };
        tokio::try_join!(read, report)?;
        assert_eq!(events.progress().total, Some(1));
        let report = events.finish(
            Some(RunExit {
                success: true,
                code: Some(0),
            }),
            false,
        );
        assert_eq!(report.state(), crate::checks::CheckState::Passed);
        assert_eq!(report.cases[0].duration_ms, Some(42));
        Ok(())
    }

    /// Connect a fixture peer to the same endpoint passed to a real reporter.
    async fn reporter_connect(endpoint: &str) -> std::io::Result<impl AsyncWrite + Unpin> {
        #[cfg(unix)]
        return tokio::net::UnixStream::connect(endpoint).await;
        #[cfg(windows)]
        return tokio::net::windows::named_pipe::ClientOptions::new().open(endpoint);
    }
}
