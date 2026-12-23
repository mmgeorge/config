use super::*;
use crate::error::Result;
use std::sync::{Arc, Mutex};

/// Open a supervisor over disposable storage without starting a worker.
fn make_runner(workspace: &std::path::Path, data: &std::path::Path) -> Arc<CheckSupervisor> {
    let mut presentation =
        crate::session::presentation::session::SessionPresentation::new("checks-test".into());
    presentation.initialize(Vec::new()).unwrap();
    CheckSupervisor::open(
        super::CheckSupervisorContext {
            executor: Arc::new(super::LocalCheckCommands),
            session_id: "checks-test".into(),
            data_root: data.into(),
            workspace: workspace.into(),
            root: data.into(),
        },
        Arc::new(Mutex::new(presentation)),
    )
    .unwrap()
}

/// Publish to the shared configuration without replacing the worktree link.
#[cfg(unix)]
#[tokio::test]
async fn check_edit_writes_to_a_linked_forge_directory() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let shared = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::history::layout::prepare(data.path())?;
    let link = workspace.path().join(".forge");
    std::os::unix::fs::symlink(shared.path(), &link)?;
    let config = shared.path().join("checks.toml");
    let original = "[[checks]]\nname = 'shared'\nbuiltin = 'rust-nextest'\n";
    std::fs::write(&config, original)?;
    let runner = make_runner(workspace.path(), data.path());
    let revision = runner.catalog(None)?.revision;
    let request = super::ConfigureChecks {
        expected_revision: revision,
        config: Vec::new(),
        helpers: vec![forge_checks::request::CheckHelper {
            path: ".forge/checks/sample.nu".into(),
            source: "print 'shared'".into(),
            expected_digest: None,
        }],
    };
    let directory = super::config::checks_directory(workspace.path())?;

    // Identical config bytes at a different destination do not authorize a retargeted link.
    let other = tempfile::tempdir()?;
    std::fs::write(other.path().join("checks.toml"), original)?;
    std::fs::remove_file(&link)?;
    std::os::unix::fs::symlink(other.path(), &link)?;
    let owner = || crate::session::updates::TimelineOwner::session("checks-test");
    let result = runner
        .configure_with_authority(
            owner(),
            request.clone(),
            directory.clone(),
            None,
            None,
            None,
        )
        .await;
    assert!(
        result
            .unwrap_err()
            .to_string()
            .contains("directory changed")
    );
    assert_eq!(
        std::fs::read_to_string(other.path().join("checks.toml"))?,
        original
    );
    assert!(!other.path().join("checks").exists());

    std::fs::remove_file(&link)?;
    std::os::unix::fs::symlink(shared.path(), &link)?;
    runner
        .configure_with_authority(owner(), request, directory, None, None, None)
        .await?;
    assert!(
        super::explicit::definitions(&super::config::read_document(workspace.path())?)?.is_empty()
    );
    assert_eq!(
        std::fs::read_to_string(shared.path().join("checks/sample.nu"))?,
        "print 'shared'"
    );
    assert_eq!(std::fs::read_link(&link)?, shared.path());
    Ok(())
}
