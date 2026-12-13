use anyhow::Result;
use forge_harness::{
    buffer::session::SessionPresentation,
    checks::{CheckRun, CheckState, CheckSupervisor, CheckSupervisorContext},
    storage::state,
    timeline::TimelineOwner,
};
use serde_json::json;
use std::{
    fs,
    sync::{Arc, Mutex},
};

#[test]
fn reopening_checks_skips_incompatible_and_torn_runs_without_erasing_them() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = tempfile::tempdir()?;
    let data = root.path();
    let checks = state::directory(data).join("session/checks");
    let trace = Arc::new(forge_harness::trace::open(data)?);
    let mut presentation = SessionPresentation::new("session".into());
    presentation.initialize(Vec::new())?;
    let torn = checks.join("torn");
    fs::create_dir_all(&torn)?;
    fs::write(torn.join("record.json"), br#"{"version":"#)?;
    for (id, version) in [
        ("old", state::VERSION - 1),
        ("current", state::VERSION),
        ("new", state::VERSION + 1),
    ] {
        let run: CheckRun = CheckRun {
            id: id.into(),
            owner: Box::new(TimelineOwner::session("session")),
            revision: 1,
            context: None,
            lifecycle: Vec::new(),
            shell: Default::default(),
            executable: None,
            workspace: "workspace".into(),
            environment_digest: String::new(),
            started_at_ms: 1,
            completed_at_ms: Some(2),
            cancelled_inputs: None,
            cancelled_run_id: None,
            state: CheckState::Passed,
            progress: Default::default(),
            planned_tests: None,
            workspace_identity: None,
            workspace_digest: Default::default(),
            commands: Vec::new(),
        };
        let directory = checks.join(id);
        fs::create_dir_all(&directory)?;
        fs::write(
            directory.join("record.json"),
            serde_json::to_vec(&json!({"version":version,"run":run}))?,
        )?;
    }
    let supervisor = CheckSupervisor::open(
        CheckSupervisorContext {
            executor: Arc::new(forge_harness::checks::LocalCheckCommands),
            session_id: "session".into(),
            data_root: data.into(),
            workspace: workspace.path().into(),
            root: checks.clone(),
        },
        Arc::new(Mutex::new(presentation)),
        trace,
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
