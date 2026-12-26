use super::*;
use crate::error::Result;
use std::sync::{Arc, Mutex};

/// Open a supervisor over disposable storage without starting a worker.
fn make_runner(workspace: &std::path::Path, data: &std::path::Path) -> Arc<CheckSupervisor> {
    let mut timeline = crate::session::timeline::SessionTimeline::new("checks-test".into());
    timeline.initialize_with_status(Vec::new(), None).unwrap();
    CheckSupervisor::open(
        super::CheckSupervisorContext {
            executor: Arc::new(super::LocalCheckCommands),
            session_id: "checks-test".into(),
            data_root: data.into(),
            workspace: workspace.into(),
        },
        Arc::new(Mutex::new(timeline)),
        None,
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
    let mut store = crate::history::HistoryStore::open(data.path())?;
    store.save_session(&crate::history::test::session("checks-test", "."))?;
    let mut exchange = crate::history::test::running_exchange("check-setup");
    exchange.session_id = "checks-test".into();
    exchange.agent_id = "checks-test:agent:primary".into();
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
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
    let editing = std::sync::atomic::AtomicBool::new(true);
    let placement = || crate::session::timeline::TimelinePlacement::exchange(&exchange);
    let result = runner
        .replace_definitions(
            placement(),
            request.clone(),
            directory.clone(),
            &editing,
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
        .replace_definitions(placement(), request, directory, &editing, None)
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
