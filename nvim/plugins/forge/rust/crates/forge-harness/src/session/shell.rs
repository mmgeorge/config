use crate::error::{Result, ensure};
use forge_checks::CheckShell;
use std::path::PathBuf;

/// Resolve the selected interpreter without substituting another shell.
pub(crate) fn executable(shell: CheckShell) -> Result<PathBuf> {
    let program = match shell {
        CheckShell::Nushell => "nu".to_owned(),
        CheckShell::System => {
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
