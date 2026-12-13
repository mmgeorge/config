//! Exercise the native resolver separately from deterministic command analysis tests.
use forge_shell::{
    resolution::validate_command_resolution,
    shell::{CommandAnalysisFailure, CommandShell},
};

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let workspace = tempfile::tempdir().unwrap();
    let failure = validate_command_resolution(
        "git log -n 25 --format=%h|%ad|%s --date=short",
        CommandShell::PowerShell,
        workspace.path(),
    )
    .await
    .unwrap_err();
    assert_eq!(
        failure,
        CommandAnalysisFailure::UnresolvedCommands(vec!["%ad".into(), "%s".into()]).into()
    );

    validate_command_resolution(
        r"git log --format='%h|%ad|%s'; Write-Output 1 | % { Write-Output $_ }; Microsoft.PowerShell.Management\Get-Item .",
        CommandShell::PowerShell,
        workspace.path(),
    )
    .await
    .unwrap();
}
