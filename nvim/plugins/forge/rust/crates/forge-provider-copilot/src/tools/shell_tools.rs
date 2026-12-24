//! Replace model-facing native shells without changing their argument vocabulary.

use std::sync::Arc;

use async_trait::async_trait;
use copilot_sdk::{Tool, ToolInvocation, ToolResult, tool::ToolHandler};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::tools::shell_session::ShellSession;

/// Identify a supported native shell vocabulary without passing open tool names internally.
#[derive(Clone, Copy)]
pub(crate) enum ShellTool {
    PowerShell,
    ReadPowerShell,
    StopPowerShell,
    ListPowerShell,
    Bash,
    ReadBash,
    StopBash,
    ListBash,
}

/// Native syntax of each validated invocation.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Arguments {
    Launch(LaunchArguments),
    Read(ReadArguments),
    Stop(StopArguments),
    List(ListArguments),
}

impl Arguments {
    /// Get the terminal selected for native delivery.
    pub(crate) fn shell_id(&self) -> Option<&str> {
        match self {
            Self::Launch(args) => args.shell_id.as_deref(),
            Self::Read(args) => Some(&args.shell_id),
            Self::Stop(args) => Some(&args.shell_id),
            Self::List(_) => None,
        }
    }
    /// Get the requested wait before reading new output.
    pub(crate) fn delay(&self) -> Option<f64> {
        match self {
            Self::Read(args) => Some(args.delay),
            _ => None,
        }
    }
    /// Address the runtime's terminal, leaving the wait with the adapter.
    pub(crate) fn target(&mut self, id: String) {
        match self {
            Self::Read(args) => {
                args.shell_id = id;
                args.delay = 0.;
            }
            Self::Stop(args) => args.shell_id = id,
            Self::Launch(_) | Self::List(_) => {
                unreachable!("only reads and stops select an existing terminal")
            }
        }
    }
    /// Read the current output immediately after the launch wait ends.
    pub(crate) fn read(id: &str) -> Self {
        Self::Read(ReadArguments {
            shell_id: id.to_owned(),
            delay: 0.,
        })
    }
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
enum LaunchMode {
    Sync,
    Async,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct LaunchArguments {
    command: String,
    description: String,
    #[serde(rename = "shellId")]
    shell_id: Option<String>,
    mode: Option<LaunchMode>,
    #[serde(skip_serializing_if = "Option::is_none")]
    detach: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    initial_wait: Option<f64>,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ReadArguments {
    #[serde(rename = "shellId")]
    shell_id: String,
    delay: f64,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct StopArguments {
    #[serde(rename = "shellId")]
    shell_id: String,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ListArguments {}

impl LaunchArguments {
    /// Switch to an asynchronous launch and get the shell ID and caller's initial wait.
    pub(crate) fn use_async_launch(&mut self) -> (String, f64) {
        let delay = self.initial_wait.take().unwrap_or(30.);
        let wait = if matches!(self.mode, Some(LaunchMode::Async)) {
            0.
        } else {
            delay
        };
        self.mode = Some(LaunchMode::Async);
        let id = self
            .shell_id
            .get_or_insert_with(|| uuid::Uuid::new_v4().to_string());
        (id.clone(), wait)
    }
}

impl ShellTool {
    /// Parse the SDK tool name once at the external callback boundary.
    fn parse(name: &str) -> Option<Self> {
        Some(match name {
            "powershell" => Self::PowerShell,
            "read_powershell" => Self::ReadPowerShell,
            "stop_powershell" => Self::StopPowerShell,
            "list_powershell" => Self::ListPowerShell,
            "bash" => Self::Bash,
            "read_bash" => Self::ReadBash,
            "stop_bash" => Self::StopBash,
            "list_bash" => Self::ListBash,
            _ => return None,
        })
    }

    /// Get the native wire name for this supported operation.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::PowerShell => "powershell",
            Self::ReadPowerShell => "read_powershell",
            Self::StopPowerShell => "stop_powershell",
            Self::ListPowerShell => "list_powershell",
            Self::Bash => "bash",
            Self::ReadBash => "read_bash",
            Self::StopBash => "stop_bash",
            Self::ListBash => "list_bash",
        }
    }

    /// Identify launches whose soft initial wait belongs to the main invocation.
    pub(crate) fn is_command(self) -> bool {
        matches!(self, Self::PowerShell | Self::Bash)
    }

    /// Identify explicit output reads whose delay must remain interruptible by the owner.
    pub(crate) fn is_read(self) -> bool {
        matches!(self, Self::ReadPowerShell | Self::ReadBash)
    }

    /// Reject malformed native arguments before allocating resources or entering permissions.
    pub(crate) fn arguments(
        self,
        arguments: Value,
    ) -> Result<Arguments, forge_provider_api::ProviderError> {
        let invalid = || {
            forge_provider_api::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Rejected,
            ))
        };
        Ok(match self {
            Self::PowerShell | Self::Bash => {
                let args: LaunchArguments =
                    serde_json::from_value(arguments).map_err(|_| invalid())?;
                if args.command.trim().is_empty()
                    || args.description.trim().is_empty()
                    || args
                        .shell_id
                        .as_ref()
                        .is_some_and(|id| id.trim().is_empty())
                    || args
                        .initial_wait
                        .is_some_and(|delay| !delay.is_finite() || delay < 0.0)
                    || (args.detach == Some(true) && !matches!(args.mode, Some(LaunchMode::Async)))
                {
                    return Err(invalid());
                }
                Arguments::Launch(args)
            }
            Self::ReadPowerShell | Self::ReadBash => {
                let args: ReadArguments =
                    serde_json::from_value(arguments).map_err(|_| invalid())?;
                if args.shell_id.trim().is_empty() || !args.delay.is_finite() || args.delay < 0.0 {
                    return Err(invalid());
                }
                Arguments::Read(args)
            }
            Self::StopPowerShell | Self::StopBash => {
                let args: StopArguments =
                    serde_json::from_value(arguments).map_err(|_| invalid())?;
                if args.shell_id.trim().is_empty() {
                    return Err(invalid());
                }
                Arguments::Stop(args)
            }
            Self::ListPowerShell | Self::ListBash => {
                Arguments::List(serde_json::from_value(arguments).map_err(|_| invalid())?)
            }
        })
    }

    /// Get the matching nonblocking native reader after a launch's soft wait.
    pub(crate) fn read_name(self) -> &'static str {
        match self {
            Self::PowerShell
            | Self::ReadPowerShell
            | Self::StopPowerShell
            | Self::ListPowerShell => "read_powershell",
            Self::Bash | Self::ReadBash | Self::StopBash | Self::ListBash => "read_bash",
        }
    }
}

/// Advertise the platform shell tools using an implementation that cannot wake the model.
pub(crate) fn tools(shell: Arc<ShellSession>) -> Vec<Tool> {
    let handler: Arc<dyn ToolHandler> = Arc::new(ShellHandler { shell });
    let name = if cfg!(windows) { "powershell" } else { "bash" };
    #[derive(Serialize)]
    #[serde(tag = "type", rename_all = "lowercase")]
    enum Property {
        String {
            #[serde(skip_serializing_if = "Option::is_none")]
            description: Option<&'static str>,
            #[serde(rename = "enum", skip_serializing_if = "Option::is_none")]
            choices: Option<[LaunchMode; 2]>,
        },
        Number {
            minimum: u32,
        },
        Boolean,
    }
    #[derive(Serialize)]
    #[serde(untagged)]
    enum Properties {
        Launch {
            command: Property,
            description: Property,
            #[serde(rename = "shellId")]
            shell_id: Property,
            mode: Property,
            detach: Property,
            initial_wait: Property,
        },
        Read {
            #[serde(rename = "shellId")]
            shell_id: Property,
            delay: Property,
        },
        Stop {
            #[serde(rename = "shellId")]
            shell_id: Property,
        },
        List {},
    }
    #[derive(Serialize)]
    struct Schema {
        #[serde(rename = "type")]
        kind: &'static str,
        properties: Properties,
        #[serde(skip_serializing_if = "Vec::is_empty")]
        required: Vec<&'static str>,
    }
    let string = || Property::String {
        description: None,
        choices: None,
    };
    let schema = |properties, required| Schema {
        kind: "object",
        properties,
        required,
    };
    let command = schema(
        Properties::Launch {
            command: string(),
            description: string(),
            shell_id: Property::String {
                description: Some(
                    "Optional fresh unique label. A label already issued by this conversation cannot be reused for another command.",
                ),
                choices: None,
            },
            mode: Property::String {
                description: None,
                choices: Some([LaunchMode::Sync, LaunchMode::Async]),
            },
            detach: Property::Boolean,
            initial_wait: Property::Number { minimum: 0 },
        },
        vec!["command", "description"],
    );
    let read = schema(
        Properties::Read {
            shell_id: string(),
            delay: Property::Number { minimum: 0 },
        },
        vec!["shellId", "delay"],
    );
    let stop = schema(Properties::Stop { shell_id: string() }, vec!["shellId"]);
    [
        (name.to_owned(), "Run a shell command. Sync waits up to initial_wait seconds (default 30) for initial output; the end of this soft wait never terminates the command, but a user interruption during it stops the command. Async returns a shellId immediately. Commands that outlive their wait and async commands remain available across turns. Use read to retrieve output and stop to terminate a command. Completion updates the terminal inventory without starting a new model turn.", command),
        (format!("read_{name}"), "Read output from a shellId returned by the shell command tool; delay controls how long to wait for new output.", read),
        (format!("stop_{name}"), "Stop the command identified by shellId.", stop),
        (format!("list_{name}"), "List shell commands owned by this conversation.", schema(Properties::List {}, vec![])),
    ].into_iter().map(|(name, description, schema)| {
        Tool::new(name).with_description(description).with_parameters(serde_json::to_value(schema).expect("shell schema contains only JSON primitives"))
            .with_overrides_built_in_tool(true).with_skip_permission(true).with_handler(handler.clone())
    }).collect()
}

struct ShellHandler {
    shell: Arc<ShellSession>,
}

#[async_trait]
impl ToolHandler for ShellHandler {
    /// Preserve native tool output while keeping native failures behind the adapter boundary.
    async fn call(
        &self,
        invocation: ToolInvocation,
    ) -> Result<ToolResult, copilot_sdk::Error> {
        if invocation.agent_id.is_some() {
            return Ok(ToolResult::Expanded(copilot_sdk::ToolResultExpanded::new(
                "The root shell helper is unavailable to subagents", "failure",
            )));
        }
        let Some(tool) = ShellTool::parse(&invocation.tool_name) else {
            return Ok(ToolResult::Expanded(
                copilot_sdk::ToolResultExpanded::new(
                    "Unsupported shell operation",
                    "failure",
                ),
            ));
        };
        let result = match tool.arguments(invocation.arguments) {
            Ok(arguments) => {
                self.shell
                    .execute(&invocation.tool_call_id, tool, arguments)
                    .await
            }
            Err(error) => Err(error),
        };
        Ok(match result {
            Ok(output) => output.into_sdk(),
            Err(error) => {
                let message = match error {
                    forge_provider_api::ProviderError::Cancelled => "Shell operation was cancelled",
                    forge_provider_api::ProviderError::Failure { failure, .. }
                        if matches!(
                            failure.kind(),
                            forge_provider_api::ProviderErrorKind::Authorization
                                | forge_provider_api::ProviderErrorKind::Rejected
                                | forge_provider_api::ProviderErrorKind::OperationConflict
                        ) =>
                    {
                        "Shell operation was not authorized or its identifier is already in use"
                    }
                    _ => "Shell operation failed",
                };
                ToolResult::Expanded(
                    copilot_sdk::ToolResultExpanded::new(message, "failure")
                        .with_error(message),
                )
            }
        })
    }
}
