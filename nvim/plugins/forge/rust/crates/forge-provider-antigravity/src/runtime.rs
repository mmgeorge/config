use std::path::Path;

/// Explain why the configured Antigravity launcher cannot be resolved.
#[derive(Debug, thiserror::Error)]
pub(crate) enum RuntimeError {
    #[error(
        "The standalone ACP server is retired. Remove the Antigravity command override to use agy acp."
    )]
    RetiredStandaloneServer,
    #[error("Antigravity CLI is unavailable. Install agy and make it available on PATH.")]
    CliUnavailable,
    #[error(
        "Antigravity command override is unavailable. Correct the executable path or remove the override to use agy acp."
    )]
    OverrideUnavailable,
}

/// Resolve the launch command's program without implicitly downloading software.
pub(crate) fn resolve(command: &[String]) -> Result<Vec<String>, RuntimeError> {
    let Some((program, arguments)) = command.split_first() else {
        return Err(RuntimeError::OverrideUnavailable);
    };
    if Path::new(program)
        .file_stem()
        .and_then(|name| name.to_str())
        .is_some_and(|name| name.eq_ignore_ascii_case("agy_acp_server"))
    {
        return Err(RuntimeError::RetiredStandaloneServer);
    }
    // A bare Antigravity launcher selects the installed CLI regardless of the launch directory.
    let executable = if uses_installed_cli(program) {
        forge_process::process::executable_on_path(program)
    } else {
        forge_process::process::executable(program)
    };
    let Some(executable) = executable else {
        return Err(if program == "agy" {
            RuntimeError::CliUnavailable
        } else {
            RuntimeError::OverrideUnavailable
        });
    };
    let mut resolved = vec![executable.to_string_lossy().into_owned()];
    resolved.extend_from_slice(arguments);
    Ok(resolved)
}

/// Recognize unqualified CLI names while preserving explicit paths to launchers.
fn uses_installed_cli(program: &str) -> bool {
    if cfg!(windows) {
        return ["agy", "agy.exe", "agy.com", "agy.cmd", "agy.bat"]
            .iter()
            .any(|name| program.eq_ignore_ascii_case(name));
    }
    program == "agy"
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;

    /// Treat bare spellings consistently and keep an explicit path outside implicit lookup.
    #[test]
    fn windows_bare_agy_spellings_use_installed_lookup() {
        for program in [
            "agy", "AGY", "agy.exe", "AGY.EXE", "AgY.CmD", "agy.bat", "agy.com",
        ] {
            assert!(uses_installed_cli(program), "{program}");
        }
        for program in [
            ".\\agy.exe",
            "bin/agy.exe",
            "C:\\Tools\\agy.exe",
            "launcher.exe",
        ] {
            assert!(!uses_installed_cli(program), "{program}");
        }
    }

    /// Resolve an absolute agy override even when the installation is outside PATH.
    #[test]
    fn absolute_override_resolves_without_searching_path() -> std::io::Result<()> {
        let directory = tempfile::tempdir()?;
        let program = directory.path().join("agy.exe");
        std::fs::write(&program, [])?;
        let command = vec![
            program
                .to_str()
                .expect("temporary paths are Unicode")
                .into(),
            "acp".into(),
        ];
        let resolved = resolve(&command).expect("the executable fixture exists");
        assert_eq!(resolved, command);
        Ok(())
    }
}
