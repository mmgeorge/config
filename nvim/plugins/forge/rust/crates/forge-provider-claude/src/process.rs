//! Claude Code executable resolution, command line, environment, and version floor.

use super::transport::ProcessIo;
use async_trait::async_trait;
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::resource_cleanup::{NativeResource, ResourceCleanup};
use serde::Serialize;
use std::collections::BTreeMap;
use std::path::PathBuf;

/// Oldest CLI release whose stream-json behavior this adapter was verified against.
pub(crate) const MINIMUM_VERSION: semver::Version = semver::Version::new(2, 1, 317);

/// Bind the adapter's single CLI minimum to the selected executable.
pub(crate) fn runtime_requirement(
    executable: PathBuf,
) -> forge_provider_api::version::RuntimeRequirement {
    forge_provider_api::version::RuntimeRequirement::new(
        crate::REGISTRATION.identity(),
        executable,
        MINIMUM_VERSION,
    )
}

/// Select how a process opens its conversation history.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum SessionStart {
    /// Create a new persisted conversation under an adapter-minted id.
    Fresh { session_id: String },
    /// Resume a persisted conversation, optionally truncated after one transcript entry.
    Resume {
        session_id: String,
        resume_at: Option<String>,
        drops_turn: Option<String>,
    },
    /// Copy a persisted conversation into a new id, optionally truncated after one entry.
    Fork {
        source_id: String,
        target_id: String,
        resume_at: Option<String>,
    },
    /// Run without writing a transcript.
    Ephemeral,
    /// Load user and workspace agent definitions without submitting a prompt.
    AgentCatalog,
}

/// Describe a Claude server without exposing credentials in debug output.
#[derive(Clone, Serialize)]
#[serde(tag = "type", rename_all = "lowercase")]
pub(super) enum McpServer {
    Stdio {
        command: String,
        args: Vec<String>,
        env: BTreeMap<String, String>,
    },
    Http {
        url: String,
        headers: BTreeMap<String, String>,
    },
    Sse {
        url: String,
        headers: BTreeMap<String, String>,
    },
    Sdk {
        name: &'static str,
    },
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Settings<'a> {
    auto_memory_enabled: bool,
    permissions: Permissions,
    #[serde(skip_serializing_if = "Option::is_none")]
    env: Option<Foreground>,
    #[serde(flatten)]
    resources: &'a ResourceSettings,
}

/// Use process settings because Claude's live MCP toggle persists project preferences.
#[derive(Clone, Default, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ResourceSettings {
    #[serde(skip)]
    pub(crate) native_agents: bool,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    skill_overrides: BTreeMap<String, &'static str>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    denied_mcp_servers: Vec<ServerName>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    enabled_mcpjson_servers: Vec<String>,
}

#[derive(Clone, Serialize)]
#[serde(rename_all = "camelCase")]
struct ServerName {
    server_name: String,
}

impl ResourceSettings {
    pub(crate) fn new(resources: &forge_provider_api::session::ResourceOverrides) -> Self {
        let mut settings = Self {
            native_agents: resources.native_agents,
            ..Self::default()
        };
        for (name, enabled) in &resources.skill_overrides {
            settings
                .skill_overrides
                .insert(name.clone(), if *enabled { "on" } else { "off" });
        }
        for (name, enabled) in &resources.mcp_overrides {
            if name == crate::tools::targets::HOST_TOOL_SERVER {
                continue;
            }
            if *enabled {
                settings.enabled_mcpjson_servers.push(name.clone());
            } else {
                settings.denied_mcp_servers.push(ServerName {
                    server_name: name.clone(),
                });
            }
        }
        settings
    }
}

#[derive(Serialize)]
struct Foreground {
    #[serde(rename = "CLAUDE_CODE_DISABLE_BACKGROUND_TASKS")]
    disable_background: &'static str,
}

#[derive(Serialize)]
struct Permissions {
    ask: [&'static str; 1],
}

/// Every launch-time choice of one CLI process.
#[derive(Clone)]
pub(crate) struct LaunchSpec {
    pub start: SessionStart,
    pub model: Option<String>,
    pub effort: Option<String>,
    pub planning: bool,
    pub mcp_config: McpConfig,
    pub resources: ResourceSettings,
}

/// Where the CLI reads its MCP server configuration.
///
/// Server entries can carry credentials such as bearer headers, and any local process can read
/// another process's command line, so a session's configuration lives in its private profile.
#[derive(Clone, Debug)]
pub(crate) enum McpConfig {
    /// A configuration that holds no credentials, passed as JSON text.
    Inline(String),
    /// A configuration file inside the session's private profile directory.
    File(PathBuf),
}

/// Native tools whose effects bypass Harness ownership of agents, goals, schedules, shells,
/// worktrees, and questions. Harness supplies each of these through its own control tools.
pub(crate) const DISALLOWED_TOOLS: &[&str] = &[
    "Agent",
    "Task",
    "ListAgents",
    "ProposeGoal",
    "CronCreate",
    "CronDelete",
    "CronList",
    "RemoteTrigger",
    "ScheduleWakeup",
    "EnterWorktree",
    "ExitWorktree",
    "Workflow",
    "PushNotification",
    "SendMessage",
    "Monitor",
    "TaskStop",
    "TaskOutput",
    "AskUserQuestion",
    "EnterPlanMode",
    "ExitPlanMode",
    "TaskCreate",
    "TaskGet",
    "TaskList",
    "TaskUpdate",
    "TodoWrite",
];

impl LaunchSpec {
    /// Build the CLI arguments that follow the executable and its fixed launcher arguments.
    pub(crate) fn arguments(&self) -> Vec<String> {
        let delegation = self.resources.native_agents
            && !matches!(self.start, SessionStart::Ephemeral | SessionStart::AgentCatalog);
        let disallowed = DISALLOWED_TOOLS
            .iter()
            .copied()
            // Claude also checks the Task alias when matching an Agent deny rule.
            .filter(|name| !delegation || !matches!(*name, "Agent" | "Task" | "ListAgents"))
            .collect::<Vec<_>>();
        let mut arguments = vec![
            "-p".to_owned(),
            "--input-format=stream-json".to_owned(),
            "--output-format=stream-json".to_owned(),
            "--verbose".to_owned(),
            "--include-partial-messages".to_owned(),
            "--permission-prompt-tool=stdio".to_owned(),
            "--thinking-display=summarized".to_owned(),
            format!(
                "--settings={}",
                serde_json::to_string(&Settings {
                    auto_memory_enabled: false,
                    env: delegation.then_some(Foreground { disable_background: "1" }),
                    permissions: Permissions { ask: ["*"] },
                    resources: &self.resources,
                })
                .expect("Claude launch settings serialize")
            ),
            "--mcp-config".to_owned(),
            match &self.mcp_config {
                McpConfig::Inline(config) => config.clone(),
                McpConfig::File(path) => path.display().to_string(),
            },
            format!("--disallowedTools={}", disallowed.join(",")),
            format!(
                "--permission-mode={}",
                if self.planning { "plan" } else { "default" }
            ),
        ];
        if delegation {
            arguments.push("--forward-subagent-text".to_owned());
        }
        if let Some(model) = &self.model {
            arguments.push(format!("--model={model}"));
        }
        if let Some(effort) = &self.effort {
            arguments.push(format!("--effort={effort}"));
        }
        match &self.start {
            SessionStart::Fresh { session_id } => {
                arguments.push(format!("--session-id={session_id}"));
            }
            SessionStart::Resume {
                session_id,
                resume_at,
                drops_turn,
            } => {
                arguments.push(format!("--resume={session_id}"));
                if let Some(entry) = resume_at {
                    arguments.push(format!("--resume-session-at={entry}"));
                }
                if let Some(prompt) = drops_turn {
                    arguments.push(format!("--resume-drops-turn={prompt}"));
                }
            }
            SessionStart::Fork {
                source_id,
                target_id,
                resume_at,
            } => {
                arguments.push(format!("--resume={source_id}"));
                arguments.push("--fork-session".to_owned());
                arguments.push(format!("--session-id={target_id}"));
                if let Some(entry) = resume_at {
                    arguments.push(format!("--resume-session-at={entry}"));
                }
            }
            SessionStart::Ephemeral | SessionStart::AgentCatalog => {
                // Safe mode hides custom agent definitions. Keep it on for all background work.
                if matches!(self.start, SessionStart::Ephemeral) {
                    arguments.push("--setting-sources=project,local".to_owned());
                    arguments.push("--safe-mode".to_owned());
                }
                arguments.push("--strict-mcp-config".to_owned());
                arguments.push("--no-session-persistence".to_owned());
                arguments.push("--tools=".to_owned());
                arguments.push("--permission-prompts=none".to_owned());
                arguments.push(
                    "--settings={\"disableAllHooks\":true,\"autoMemoryEnabled\":false}".to_owned(),
                );
            }
        }
        arguments
    }
}

/// Describe one Claude invocation after the adapter has encoded the session options.
pub struct ClaudeCommand<'a> {
    /// Owner that must admit and spawn the process when supplied by the host.
    pub process_owner: Option<&'a dyn forge_process::process::ProcessOwner>,
    /// Working directory of the CLI.
    pub workspace: &'a str,
    /// Stream-json arguments following any fixed launcher arguments.
    pub arguments: Vec<String>,
}

/// Start CLI processes and report the installed CLI version.
#[async_trait]
pub trait ClaudeLauncher: Send + Sync {
    /// Report whether a CLI executable is installed.
    fn available(&self) -> bool;
    /// Name the executable for version diagnostics.
    fn executable(&self) -> PathBuf;
    /// Report the installed CLI version.
    async fn version(
        &self,
        context: &forge_provider_api::OperationContext,
        cleanup: &ResourceCleanup,
    ) -> Result<String, ProviderError>;
    /// Locate durable native transcripts when the launcher's transport has a filesystem history.
    fn transcript_projects(&self) -> Option<PathBuf> {
        None
    }
    /// Start one CLI through its supplied process owner and transfer its streams and
    /// collection handle to the adapter. Report launch failures before handing off ownership.
    fn launch(&self, invocation: ClaudeCommand<'_>) -> Result<ProcessIo, ProviderError>;
}

/// Launch the installed `claude` executable.
pub(crate) struct ProcessLauncher {
    command: Vec<String>,
}

impl ProcessLauncher {
    /// Resolve `CLAUDE_CODE_EXECUTABLE` first, then the configured command.
    pub(crate) fn new(mut command: Vec<String>) -> Self {
        if let Some(executable) =
            std::env::var_os("CLAUDE_CODE_EXECUTABLE").filter(|value| !value.is_empty())
        {
            command = vec![executable.to_string_lossy().into_owned()];
        }
        if let Some(program) = command.first_mut()
            && let Some(resolved) = forge_process::process::executable(program)
        {
            *program = resolved.to_string_lossy().into_owned();
        }
        Self { command }
    }

    fn program(&self) -> Option<(&String, &[String])> {
        self.command.split_first()
    }
}

#[async_trait]
impl ClaudeLauncher for ProcessLauncher {
    fn transcript_projects(&self) -> Option<PathBuf> {
        let config = std::env::var_os("CLAUDE_CONFIG_DIR")
            .filter(|value| !value.is_empty())
            .map(PathBuf::from)
            .or_else(|| std::env::home_dir().map(|home| home.join(".claude")))?;
        Some(config.join("projects"))
    }

    fn available(&self) -> bool {
        self.program()
            .is_some_and(|(program, _)| std::path::Path::new(program).is_file())
    }

    fn executable(&self) -> PathBuf {
        self.program()
            .map(|(program, _)| PathBuf::from(program))
            .unwrap_or_else(|| PathBuf::from("claude"))
    }

    async fn version(
        &self,
        context: &forge_provider_api::OperationContext,
        cleanup: &ResourceCleanup,
    ) -> Result<String, ProviderError> {
        use tokio::io::AsyncReadExt;
        let (program, fixed) = self
            .program()
            .ok_or_else(|| version_failure(ProviderFailureKind::Runtime))?;
        context.check_admission(ProviderOperation::Inspect)?;
        let mut command = forge_process::process::command(program, fixed);
        command.arg("--version");
        command
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::null());
        let probe = std::sync::Arc::new(VersionProbe::default());
        let mut process = probe.process.lock().await;
        cleanup.retain_native(probe.clone());
        if !cleanup.is_admitting() {
            return Err(version_failure(ProviderFailureKind::BindingClosed));
        }
        let child = forge_process::process::spawn_owned(command)
            .map_err(|error| version_failure(ProviderFailureKind::Runtime).with_source(error))?;
        let child = process.insert(child);
        let mut stdout = child.stdout().take()
            .ok_or_else(|| version_failure(ProviderFailureKind::Runtime))?;
        let finished = async {
            let mut output = Vec::new();
            let (status, _) = tokio::try_join!(child.wait(), stdout.read_to_end(&mut output))
                .map_err(|error| {
                    version_failure(ProviderFailureKind::Runtime).with_source(error)
                })?;
            Ok::<_, ProviderError>((status, output))
        };
        let (status, output) = tokio::select! {
            biased;
            result = finished => result?,
            interruption = context.interrupted() => return Err(interruption.failure(
                ProviderOperation::Inspect,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            )),
            _ = probe.closing.cancelled() => return Err(version_failure(ProviderFailureKind::BindingClosed)),
        };
        process.take();
        probe
            .collected
            .store(true, std::sync::atomic::Ordering::Release);
        if !status.success() {
            return Err(version_failure(ProviderFailureKind::Runtime));
        }
        parse_version(&output)
    }

    fn launch(&self, invocation: ClaudeCommand<'_>) -> Result<ProcessIo, ProviderError> {
        let (program, fixed) = self
            .program()
            .ok_or_else(|| launch_failure(ProviderFailureKind::Runtime))?;
        let mut arguments = fixed.to_vec();
        arguments.extend(invocation.arguments);
        let mut command = forge_process::process::command(program, &arguments);
        // Mark the session as programmatic so interactive session pickers can exclude it.
        command.env("CLAUDE_CODE_ENTRYPOINT", "sdk-rust");
        command.env("CLAUDE_CODE_SDK_READS_SESSION_STATE", "1");
        // The CLI owns no background work, so no notification can start a turn on its own.
        command.env("CLAUDE_CODE_DISABLE_BACKGROUND_TASKS", "1");
        command.env("CLAUDE_CODE_DISABLE_AUTO_MEMORY", "1");
        command.env(
            "CLAUDE_AGENT_SDK_CLIENT_APP",
            format!("forge/{}", env!("CARGO_PKG_VERSION")),
        );
        command.env_remove("NODE_OPTIONS");
        command
            .current_dir(invocation.workspace)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::null());
        let mut process = match invocation.process_owner {
            Some(owner) => owner.spawn(command),
            None => forge_process::process::spawn_owned(command),
        }
        .map_err(|error| launch_failure(ProviderFailureKind::Runtime).with_source(error))?;
        let stdin = process
            .stdin()
            .take()
            .ok_or_else(|| launch_failure(ProviderFailureKind::Runtime))?;
        let stdout = process
            .stdout()
            .take()
            .ok_or_else(|| launch_failure(ProviderFailureKind::Runtime))?;
        Ok(ProcessIo {
            stdout: Box::new(stdout),
            stdin: Box::new(stdin),
            process: Some(process),
        })
    }
}

/// Retain a version probe with the adapter that launched it.
#[derive(Default)]
struct VersionProbe {
    closing: tokio_util::sync::CancellationToken,
    process: tokio::sync::Mutex<Option<Box<dyn process_wrap::tokio::ChildWrapper>>>,
    collected: std::sync::atomic::AtomicBool,
}

#[async_trait]
impl NativeResource for VersionProbe {
    async fn shutdown(&self) -> Result<(), ProviderError> {
        self.closing.cancel();
        let mut process = self.process.lock().await;
        if let Some(child) = process.as_mut() {
            tokio::time::timeout(std::time::Duration::from_secs(5), child.wait())
                .await
                .map_err(|error| version_failure(ProviderFailureKind::Timeout).with_source(error))?
                .map_err(|error| {
                    version_failure(ProviderFailureKind::Runtime).with_source(error)
                })?;
            process.take();
        }
        self.collected
            .store(true, std::sync::atomic::Ordering::Release);
        Ok(())
    }

    async fn terminate(&self) -> Result<(), ProviderError> {
        self.closing.cancel();
        let mut process = self.process.lock().await;
        if let Some(child) = process.as_mut() {
            Box::into_pin(child.kill()).await.map_err(|error| {
                version_failure(ProviderFailureKind::Runtime).with_source(error)
            })?;
            process.take();
        }
        self.collected
            .store(true, std::sync::atomic::Ordering::Release);
        Ok(())
    }

    fn is_collected(&self) -> bool {
        self.collected.load(std::sync::atomic::Ordering::Acquire)
    }
}

/// Parse `claude --version` output such as `2.1.317 (Claude Code)`.
pub(crate) fn parse_version(output: &[u8]) -> Result<String, ProviderError> {
    let malformed = || version_failure(ProviderFailureKind::Protocol);
    let output = std::str::from_utf8(output).map_err(|error| malformed().with_source(error))?;
    let version = output.split_whitespace().next().ok_or_else(malformed)?;
    semver::Version::parse(version).map_err(|error| malformed().with_source(error))?;
    Ok(version.to_owned())
}

fn version_failure(kind: ProviderFailureKind) -> ProviderError {
    ProviderFailure::new(ProviderOperation::Inspect, kind).into()
}

fn launch_failure(kind: ProviderFailureKind) -> ProviderError {
    ProviderFailure::new(ProviderOperation::ThreadOpen, kind)
        .at_phase(ProviderPhase::Preparation, FailureDisposition::Unchanged)
        .into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn versions_parse_from_the_cli_banner() {
        assert_eq!(
            parse_version(b"2.1.317 (Claude Code)\n").unwrap(),
            "2.1.317"
        );
        assert!(parse_version(b"not a version").is_err());
    }

    #[test]
    fn malformed_version_retains_the_semver_error_source() {
        let error = parse_version(b"not a version").unwrap_err();
        let mut source = std::error::Error::source(&error);
        let mut retained = false;
        while let Some(error) = source {
            retained |= error.is::<semver::Error>();
            source = error.source();
        }
        assert!(retained);
    }
}
