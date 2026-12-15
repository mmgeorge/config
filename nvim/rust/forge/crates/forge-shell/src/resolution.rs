use crate::command::{normalize_command_in, shell_token_list};
use crate::shell::{CommandAnalysisFailure, CommandShell};
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::sync::Arc;
use std::time::Duration;
use tokio::io::AsyncReadExt;

// Names travel as JSON data, never as executable PowerShell source. Disable module
// autoloading: discovery must not execute module initialization before approval.
const DISCOVER: &str = r#"
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [System.Text.UTF8Encoding]::new($false)
$names = @(Microsoft.PowerShell.Utility\ConvertFrom-Json -InputObject $env:FORGE_COMMAND_NAMES)
$PSModuleAutoLoadingPreference = 'None'
$missing = @($names | Microsoft.PowerShell.Core\ForEach-Object {
    if (-not (Microsoft.PowerShell.Core\Get-Command -Name $_ -ListImported -ErrorAction SilentlyContinue)) { $_ }
})
if ($missing.Count -gt 0) {
    $modules = @(Microsoft.PowerShell.Core\Get-Module -ListAvailable)
    $missing = @($missing | Microsoft.PowerShell.Core\Where-Object {
        $name = $_
        -not ($modules | Microsoft.PowerShell.Core\Where-Object {
            $prefix = $_.Name + '\'
            $_.ExportedCommands.ContainsKey($name) -or (
                $name.StartsWith($prefix, [System.StringComparison]::OrdinalIgnoreCase) -and
                $_.ExportedCommands.ContainsKey($name.Substring($prefix.Length))
            )
        })
    })
}
Microsoft.PowerShell.Utility\ConvertTo-Json -InputObject $missing -Compress
"#;

/// Separates a command that analysis rejects from a discovery process that could not answer.
#[derive(Clone, Debug)]
pub enum ResolutionFailure {
    /// The command itself is malformed, unsupported, or names unresolved commands.
    Analysis(CommandAnalysisFailure),
    /// The discovery interpreter could not be launched or did not produce a usable answer, so
    /// the command was not checked; this says nothing about the command.
    DiscoveryUnavailable {
        /// Gives the approval UI a safe explanation without exposing process output.
        message: String,
        /// Retains the parser, process, timeout, or serialization failure for Rust callers.
        source: Option<Arc<dyn std::error::Error + Send + Sync>>,
    },
}

impl PartialEq for ResolutionFailure {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Analysis(left), Self::Analysis(right)) => left == right,
            (
                Self::DiscoveryUnavailable { message: left, .. },
                Self::DiscoveryUnavailable { message: right, .. },
            ) => left == right,
            _ => false,
        }
    }
}

impl Eq for ResolutionFailure {}

impl std::fmt::Display for ResolutionFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Analysis(failure) => write!(formatter, "command analysis failed: {failure:?}"),
            Self::DiscoveryUnavailable { message, .. } => formatter.write_str(message),
        }
    }
}

impl std::error::Error for ResolutionFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Analysis(_) => None,
            Self::DiscoveryUnavailable { source, .. } => source
                .as_deref()
                .map(|source| source as &(dyn std::error::Error + 'static)),
        }
    }
}

fn unavailable(message: impl Into<String>) -> ResolutionFailure {
    ResolutionFailure::DiscoveryUnavailable {
        message: message.into(),
        source: None,
    }
}

fn unavailable_with_source(
    message: impl Into<String>,
    source: impl std::error::Error + Send + Sync + 'static,
) -> ResolutionFailure {
    ResolutionFailure::DiscoveryUnavailable {
        message: message.into(),
        source: Some(Arc::new(source)),
    }
}

impl From<CommandAnalysisFailure> for ResolutionFailure {
    fn from(failure: CommandAnalysisFailure) -> Self {
        Self::Analysis(failure)
    }
}

/// Resolve literal PowerShell commands without executing the submitted source or loading profiles.
///
/// Discover built-in aliases, imported commands, installed module exports, and executables in
/// the host environment. Other shells retain syntax-only analysis. Profile-only definitions
/// are unavailable; callers must not treat this preflight as proof that execution will succeed.
pub async fn validate_command_resolution(
    command: &str,
    shell: CommandShell,
    working_directory: &Path,
) -> Result<(), ResolutionFailure> {
    let names = discovery_names(command, shell)?;
    if names.is_empty() {
        return Ok(());
    }
    let executable = powershell_executable()
        .ok_or_else(|| unavailable("PowerShell command discovery is unavailable"))?;
    let mut probe = tokio::process::Command::new(executable);
    probe
        .args([
            "-NoLogo",
            "-NoProfile",
            "-NonInteractive",
            "-Command",
            DISCOVER,
        ])
        .env(
            "FORGE_COMMAND_NAMES",
            serde_json::to_string(&names).map_err(|error| {
                unavailable_with_source(
                    "PowerShell command discovery could not encode its request",
                    error,
                )
            })?,
        )
        .current_dir(working_directory)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null());
    let mut child = forge_process::process::spawn_owned(probe).map_err(|error| {
        unavailable_with_source("PowerShell command discovery could not start", error)
    })?;
    let output = tokio::time::timeout(Duration::from_secs(5), async {
        let mut output = Vec::new();
        child
            .stdout()
            .take()
            .expect("discovery stdout is piped")
            .take(1_048_576)
            .read_to_end(&mut output)
            .await?;
        let status = child.wait().await?;
        Ok::<_, std::io::Error>((status, output))
    })
    .await
    .map_err(|error| unavailable_with_source("PowerShell command discovery timed out", error))?
    .map_err(|error| unavailable_with_source("PowerShell command discovery failed", error))?;
    if !output.0.success() {
        return Err(unavailable_with_source(
            "PowerShell command discovery exited unsuccessfully",
            DiscoveryExitFailure(output.0),
        ));
    }
    resolution_result(&output.1)
}

/// Extract literal invocation names before consulting the interpreter.
fn discovery_names(
    command: &str,
    shell: CommandShell,
) -> Result<BTreeSet<String>, ResolutionFailure> {
    let normalized = normalize_command_in(command, shell);
    if let Some(failure) = normalized.failure {
        return Err(failure.into());
    }
    let mut names = BTreeSet::new();
    for invocation in normalized.invocation_list {
        if invocation.shell != CommandShell::PowerShell {
            continue;
        }
        let tokens = shell_token_list(&invocation.source, invocation.shell)
            .map_err(CommandAnalysisFailure::Tokenization)?;
        let mut tokens = tokens.into_iter();
        let name = tokens
            .next()
            .filter(|name| name != "&")
            .or_else(|| tokens.next());
        if let Some(name) = name {
            names.insert(name);
        }
    }
    Ok(names)
}

/// An empty JSON list means every invocation resolved.
fn resolution_result(output: &[u8]) -> Result<(), ResolutionFailure> {
    let missing: Vec<String> = serde_json::from_slice(output).map_err(|error| {
        unavailable_with_source("PowerShell command discovery returned invalid data", error)
    })?;
    if missing.is_empty() {
        return Ok(());
    }
    Err(CommandAnalysisFailure::UnresolvedCommands(missing).into())
}

#[derive(Debug)]
struct DiscoveryExitFailure(std::process::ExitStatus);

impl std::fmt::Display for DiscoveryExitFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "PowerShell exited with status {}", self.0)
    }
}

impl std::error::Error for DiscoveryExitFailure {}

/// Find the discovery interpreter on the host PATH without searching the working directory.
fn powershell_executable() -> Option<PathBuf> {
    let search_path = std::env::var_os("PATH")?;
    for program in ["pwsh", "powershell"] {
        for directory in std::env::split_paths(&search_path).filter(|path| path.is_absolute()) {
            let candidate = directory.join(program);
            if let Some(executable) = candidate
                .to_str()
                .and_then(forge_process::process::executable)
            {
                return Some(executable);
            }
        }
    }
    None
}

#[cfg(test)]
mod resolution_error_tests {
    use super::{ResolutionFailure, unavailable_with_source};
    use std::error::Error as _;

    /// Keep process details available to Rust callers while showing only the safe discovery reason.
    #[test]
    fn discovery_failure_keeps_source_without_rendering_it() {
        let failure = unavailable_with_source(
            "PowerShell command discovery could not start",
            std::io::Error::other("sensitive executable path"),
        );
        assert!(matches!(
            &failure,
            ResolutionFailure::DiscoveryUnavailable { .. }
        ));
        assert_eq!(
            failure.to_string(),
            "PowerShell command discovery could not start"
        );
        assert_eq!(
            failure
                .source()
                .and_then(|source| source.downcast_ref::<std::io::Error>())
                .map(std::io::Error::kind),
            Some(std::io::ErrorKind::Other)
        );
    }
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;

    /// Answer discovery with the relevant executable, alias and module exports.
    fn resolve(command: &str) -> Result<(), ResolutionFailure> {
        let names = discovery_names(command, CommandShell::PowerShell)?;
        let missing: Vec<_> = names
            .into_iter()
            .filter(|name| {
                !matches!(
                    name.as_str(),
                    "git" | "Write-Output" | "%" | r"Microsoft.PowerShell.Management\Get-Item"
                )
            })
            .collect();
        resolution_result(&serde_json::to_vec(&missing).unwrap())
    }

    /// Reject unquoted Git placeholders without executing any pipeline stage.
    #[test]
    fn rejects_unresolved_pipeline_commands() {
        let failure = resolve("git log -n 25 --format=%h|%ad|%s --date=short").unwrap_err();
        assert_eq!(
            failure,
            CommandAnalysisFailure::UnresolvedCommands(vec!["%ad".into(), "%s".into()]).into()
        );
    }

    /// Preserve literal format arguments and the built-in percent alias without executing them.
    #[test]
    fn accepts_percent_alias_and_quoted_format_without_execution() {
        let command = r"git log --format='%h|%ad|%s'; Write-Output 1 | % { Write-Output $_ }; Microsoft.PowerShell.Management\Get-Item .";
        let names = discovery_names(command, CommandShell::PowerShell).unwrap();
        assert!(names.contains("%"));
        assert!(names.contains("git"));
        assert!(names.contains(r"Microsoft.PowerShell.Management\Get-Item"));
        resolve(command).unwrap();
    }
}
