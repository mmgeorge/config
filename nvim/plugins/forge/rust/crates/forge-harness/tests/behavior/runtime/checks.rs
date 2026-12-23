use forge_harness::error::Result;
use forge_harness::history::state;
use forge_harness::session::checks::{
    CheckRun, CheckState, CheckSupervisor, CheckSupervisorContext,
};
use forge_harness::session::presentation::session::SessionPresentation;
use forge_harness::session::updates::TimelineOwner;
use std::{
    fs,
    sync::{Arc, Mutex},
};

#[test]
fn reopening_checks_skips_incompatible_and_torn_runs_without_erasing_them() -> Result<()> {
    #[derive(serde::Serialize)]
    struct RetainedRun {
        version: u32,
        run: CheckRun,
    }
    let root = tempfile::tempdir()?;
    let workspace = tempfile::tempdir()?;
    let data = root.path();
    let checks = state::directory(data).join("session/checks");
    let mut presentation = SessionPresentation::new("session".into());
    presentation.initialize(Vec::new())?;
    let torn = checks.join("torn");
    fs::create_dir_all(&torn)?;
    fs::write(torn.join("record.json"), b"{")?;
    for (id, version) in [
        ("old", state::VERSION - 1),
        ("current", state::VERSION),
        ("new", state::VERSION + 1),
    ] {
        let run = CheckRun {
            owner: Box::new(TimelineOwner::session("session")),
            revision: 1,
            workspace: "workspace".into(),
            environment_digest: String::new(),
            completed_at_ms: Some(2),
            state: CheckState::Passed,
            ..forge_exchange::test_support::check_run(id, "session", "1", 1)
        };
        let directory = checks.join(id);
        fs::create_dir_all(&directory)?;
        fs::write(
            directory.join("record.json"),
            serde_json::to_vec(&RetainedRun { version, run })?,
        )?;
    }
    let supervisor = CheckSupervisor::open(
        CheckSupervisorContext {
            executor: Arc::new(forge_harness::session::checks::LocalCheckCommands),
            session_id: "session".into(),
            data_root: data.into(),
            workspace: workspace.path().into(),
            root: checks.clone(),
        },
        Arc::new(Mutex::new(presentation)),
    )?;
    let history = supervisor.history()?;
    assert_eq!(history.len(), 1);
    assert_eq!(history[0].id, "current");
    assert_eq!(history[0].state, CheckState::Passed);
    for id in ["old", "new", "torn"] {
        assert!(checks.join(id).join("record.json").exists());
    }
    Ok(())
}
