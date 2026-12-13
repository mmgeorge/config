use crate::error::{Result, ensure};
pub use forge_checks::CheckShell;
use std::path::PathBuf;

pub(crate) trait ShellCommand {
    fn executable(self) -> Result<PathBuf>;
    fn command(
        self,
        executable: &std::path::Path,
        source: &str,
        piped_input: bool,
    ) -> Result<tokio::process::Command>;
}

impl ShellCommand for CheckShell {
    /// Resolve the selected interpreter without substituting another shell.
    fn executable(self) -> Result<PathBuf> {
        let program = match self {
            Self::Nushell => "nu".to_owned(),
            Self::System => {
                #[cfg(windows)]
                {
                    "pwsh".to_owned()
                }
                #[cfg(not(windows))]
                {
                    std::env::var("SHELL").unwrap_or_else(|_| "/bin/zsh".into())
                }
            }
        };
        let path = PathBuf::from(&program);
        if path.is_absolute() {
            ensure!(path.is_file(), "selected shell is unavailable: {program}");
            return Ok(path);
        }
        for directory in std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default()) {
            for suffix in if cfg!(windows) {
                &[".exe", ""][..]
            } else {
                &[""][..]
            } {
                let candidate = directory.join(format!("{program}{suffix}"));
                if candidate.is_file() {
                    return Ok(candidate);
                }
            }
        }
        crate::error::bail!("selected shell {program} is unavailable. Change Shell in /config")
    }

    /// Construct a noninteractive invocation that propagates native command failures.
    fn command(
        self,
        executable: &std::path::Path,
        source: &str,
        piped_input: bool,
    ) -> Result<tokio::process::Command> {
        ensure!(!source.trim().is_empty(), "check command is empty");
        let mut command = tokio::process::Command::new(executable);
        match self {
            Self::Nushell => {
                if piped_input {
                    command.arg("--stdin");
                }
                command.args(["--no-config-file", "--no-history", "-c", source]);
            }
            Self::System => {
                #[cfg(windows)]
                {
                    command.args(["-NoLogo", "-NoProfile", "-NonInteractive", "-Command"]);
                    command.arg(format!("$ErrorActionPreference='Stop'; & {{ {source} }}; $checkSucceeded=$?; if ($null -ne $LASTEXITCODE -and $LASTEXITCODE -ne 0) {{ exit $LASTEXITCODE }}; if (-not $checkSucceeded) {{ exit 1 }}"));
                }
                #[cfg(not(windows))]
                {
                    command.args(["-c", source]);
                }
            }
        }
        command.stdin(if piped_input {
            std::process::Stdio::piped()
        } else {
            std::process::Stdio::null()
        });
        Ok(command)
    }
}
