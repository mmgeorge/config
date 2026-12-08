use super::*;
use anyhow::Result;
use std::sync::{Arc, Mutex};

/// Write a command check for lifecycle tests that do not exercise a native runner.
fn save_command(workspace: &std::path::Path, name: &str) {
    let document = serde_json::json!({"checks":[{"name":name,"command":{"type":"custom",
        "run":{"select":[{"type":"all","argv":["unused"]}]}}}]});
    std::fs::write(workspace.join(".forge.json"), document.to_string()).unwrap();
}

/// Configure the builtin for tests that retain case results without invoking nextest.
fn save_nextest(workspace: &std::path::Path) {
    std::fs::write(
        workspace.join(".forge.json"),
        r#"{"checks":[{"name":"unit","builtin":"rust-nextest"}]}"#,
    )
    .unwrap();
}

/// Preserve repeated selections in the accepted order without admitting unrelated commands.
#[test]
fn plan_invocations_keep_scope_and_order() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    std::fs::write(
        workspace.path().join(".forge.json"),
        r#"{"checks":[
        {"name":"unit","builtin":"rust-nextest"},
        {"name":"build","command":{"type":"build","run":{"select":[{"type":"all","argv":["unused"]}]}}}
    ]}"#,
    )?;
    let runner = make_runner(workspace.path(), data.path());
    let requests = serde_json::from_value::<Vec<explicit::Invocation>>(serde_json::json!([
        {"check":"unit","operation":"run","select":{"type":"case","ids":["crate a"]}},
        {"check":"build","operation":"run","select":{"type":"all"}},
        {"check":"unit","operation":"run","select":{"type":"case","ids":["crate b"]}}
    ]))?;
    let snapshot = ConfigSnapshot::load(workspace.path())?;
    let run = runner.prepare_explicit_plan(
        snapshot.clone(),
        CheckAdmission {
            request: Default::default(),
            owner: runner.session_owner(),
            overrides: Default::default(),
            task_overrides: Default::default(),
            inventory: ChangeInventory::Known(vec!["other.rs".into()]),
            shell: Default::default(),
            trigger: "explicit".into(),
            task_id: None,
            revision: 1,
        },
        &requests,
    )?;
    let restored: CheckRun = serde_json::from_value(serde_json::to_value(run.into_record())?)?;
    assert_eq!(restored.context.as_ref().unwrap().snapshot, snapshot);
    let selected: Vec<_> = restored
        .commands
        .iter()
        .map(|command| {
            assert!(command.selected);
            match &command.context.as_ref().unwrap().selection {
                CheckSelection::Explicit { invocation } => invocation.clone(),
                other => panic!("unexpected selection {other:?}"),
            }
        })
        .collect();
    assert_eq!(selected, requests);
    Ok(())
}

fn make_runner(workspace: &std::path::Path, data: &std::path::Path) -> Arc<CheckSupervisor> {
    let mut presentation = crate::buffer::session::SessionPresentation::new("checks-test".into());
    presentation.initialize(Vec::new()).unwrap();
    CheckSupervisor::open(
        super::CheckSupervisorContext {
            session_id: "checks-test".into(),
            data_root: data.into(),
            workspace: workspace.into(),
            root: data.into(),
        },
        Arc::new(Mutex::new(presentation)),
        Arc::new(crate::trace::TraceStore::open(data).unwrap()),
    )
    .unwrap()
}

/// Admit two readers before either worker runs, then cancel only the requested one.
#[tokio::test]
async fn verification_runs_overlap_and_cancel_independently() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    std::fs::write(
        workspace.path().join(".forge.json"),
        r#"{"checks":[{"name":"verify","command":{"type":"custom","run":{"select":[
          {"type":"all","argv":["git","--version"]}
        ]}}}]}"#,
    )?;
    let runner = make_runner(workspace.path(), data.path());
    let prepare = || {
        let invocation: explicit::Invocation = serde_json::from_value(serde_json::json!({
            "check":"verify", "operation":"run", "select":{"type":"all"}
        }))?;
        runner.prepare_request(
            runner.session_owner(),
            invocation.into(),
            None,
            Default::default(),
            "concurrent verification".into(),
        )
    };
    let first_run = runner.resolve(prepare()?).await?;
    let second_run = runner.resolve(prepare()?).await?;
    let (first, first_result) = runner.launch_owned(first_run, None, None)?;
    let (second, second_result) = runner.launch_owned(second_run, None, None)?;
    assert_ne!(first, second);
    assert_eq!(
        runner.active_summaries()?["runs"].as_array().unwrap().len(),
        2
    );
    let conflict = MutationReservation::acquire(data.path(), workspace.path()).unwrap_err();
    assert!(
        conflict.to_string().contains("repository_busy"),
        "{conflict}"
    );
    runner.cancel(&second)?;
    let (first_result, second_result) = tokio::join!(first_result, second_result);
    let finished = first_result?.map_err(anyhow::Error::msg)?;
    assert_eq!(
        finished.state,
        CheckState::Passed,
        "{:?}",
        finished.commands
    );
    assert_eq!(
        second_result?.map_err(anyhow::Error::msg)?.state,
        CheckState::Interrupted
    );
    assert!(runner.active()?.is_none());
    MutationReservation::acquire(data.path(), workspace.path())?.recorded()?;
    Ok(())
}

/// Reject removed authored input sources without rewriting the user's configuration.
#[test]
fn removed_planned_case_input_reports_migration_without_changing_configuration() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let source = serde_json::to_vec(&serde_json::json!({"checks":{
        "legacy":{"action":{"category":"custom","command":["unused","{cases}"],"inputs":{
            "cases":{"type":"array","description":"planned cases","source":"planned_cases"}
        }}}
    }}))?;
    let path = workspace.path().join(".forge.json");
    std::fs::write(&path, &source)?;
    let error = ConfigSnapshot::load(workspace.path()).unwrap_err();
    assert!(error.is::<explicit::OutdatedChecksFormat>());
    assert_eq!(std::fs::read(path)?, source);
    Ok(())
}

/// Restore the retained custom result without consulting obsolete callback sidecars.
#[test]
fn custom_history_ignores_legacy_sidecars_and_excludes_other_versions() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    save_command(workspace.path(), "custom");
    let runner = make_runner(workspace.path(), data.path());
    let mut run = runner
        .prepare(
            ConfigSnapshot::load(workspace.path())?,
            CheckAdmission {
                owner: runner.session_owner(),
                request: RunRequest::Selected(SelectedChecks {
                    ids: vec!["custom".into()],
                    selections: [("custom".into(), CheckSelection::All)].into(),
                    ..Default::default()
                }),
                overrides: Default::default(),
                task_overrides: Default::default(),
                inventory: super::ChangeInventory::Known(Vec::new()),
                shell: Default::default(),
                trigger: "history test".into(),
                task_id: None,
                revision: 0,
            },
        )?
        .into_record();
    run.state = CheckState::Passed;
    run.commands[0].state = CheckState::Passed;
    let directory = data.path().join(&run.id);
    let path = directory.join("record.json");
    super::supervisor::write_record(&path, &run)?;
    for name in ["0.selection.json", "0.selection.report.json"] {
        std::fs::write(directory.join(name), b"malformed obsolete callback data")?;
    }
    let restored = CheckSupervisor::saved_history(data.path())?;
    assert_eq!(restored.len(), 1);
    assert_eq!(restored[0].state, CheckState::Passed);
    assert!(restored[0].commands[0].result.is_none());
    let original = std::fs::read(&path)?;
    let mut record: serde_json::Value = serde_json::from_slice(&original)?;
    let version = record["version"].as_u64().unwrap();
    for incompatible in [version - 1, version + 1] {
        record["version"] = incompatible.into();
        std::fs::write(&path, serde_json::to_vec(&record)?)?;
        assert!(CheckSupervisor::saved_history(data.path())?.is_empty());
    }
    std::fs::write(&path, original)?;
    assert_eq!(CheckSupervisor::saved_history(data.path())?.len(), 1);
    Ok(())
}

/// Recovery retains collected cases, unfinished cases, and an already committed outcome.
#[test]
fn recovery_preserves_partial_results_and_committed_outcomes() -> Result<()> {
    use adapter::events::{CaseStatus, TestEvent, TestEventSink};

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    save_nextest(workspace.path());
    let runner = make_runner(workspace.path(), data.path());
    let admitted = runner
        .prepare(
            ConfigSnapshot::load(workspace.path())?,
            CheckAdmission {
                owner: runner.session_owner(),
                request: RunRequest::All,
                overrides: Default::default(),
                task_overrides: Default::default(),
                inventory: super::ChangeInventory::Untracked,
                shell: Default::default(),
                trigger: "recovery".into(),
                task_id: None,
                revision: 1,
            },
        )?
        .into_record();
    let mut observed = admitted.clone();
    let mut events = TestEventSink::new(Default::default(), data.path())?;
    events.accept(TestEvent::Plan {
        cases: vec![
            "first".to_owned().try_into()?,
            "second".to_owned().try_into()?,
            "third".to_owned().try_into()?,
        ],
        widened: None,
        items: vec![],
    })?;
    events.accept(TestEvent::Started {
        id: "first".to_owned().try_into()?,
    })?;
    events.accept(TestEvent::Finished {
        id: "first".to_owned().try_into()?,
        status: CaseStatus::Passed,
        duration_ms: Some(1),
        failures: vec![],
    })?;
    events.accept(TestEvent::Started {
        id: "second".to_owned().try_into()?,
    })?;
    observed.commands[0].state = CheckState::Running;
    observed.commands[0].started_at_ms = Some(observed.started_at_ms);
    observed.commands[0].result = Some(adapter::AdapterResult::Tests(events.finish(None, true)));
    let path = data.path().join(&admitted.id).join("record.json");
    super::supervisor::write_record(&path, &observed)?;
    let recovered =
        super::recover_runs(data.path(), "checks-test", std::slice::from_ref(&admitted))?;
    let run = &recovered[0];
    assert_eq!(run.state, CheckState::Interrupted);
    assert!(run.completed_at_ms.is_some());
    assert_eq!(run.commands[0].state, CheckState::Interrupted);
    assert_eq!(run.commands[0].completed_at_ms, run.completed_at_ms);
    let cases = &run.commands[0]
        .result
        .as_ref()
        .unwrap()
        .tests()
        .unwrap()
        .cases;
    assert_eq!(cases[0].status, Some(CaseStatus::Passed));
    assert!(cases[1..].iter().all(|case| case.status.is_none()));
    let repeated =
        super::recover_runs(data.path(), "checks-test", std::slice::from_ref(&admitted))?;
    assert_eq!(
        serde_json::to_value(&recovered)?,
        serde_json::to_value(repeated)?
    );

    let mut uncommitted = observed.clone();
    uncommitted.state = CheckState::Passed;
    uncommitted.commands[0].state = CheckState::Passed;
    let Some(adapter::AdapterResult::Tests(result)) = &mut uncommitted.commands[0].result else {
        anyhow::bail!("test fixture lost its test result");
    };
    result.cancelled = false;
    result.exit = Some(0);
    for case in &mut result.cases {
        case.status = Some(CaseStatus::Passed);
    }
    super::supervisor::write_record(&path, &uncommitted)?;
    let unfinished =
        super::recover_runs(data.path(), "checks-test", std::slice::from_ref(&admitted))?;
    assert_eq!(unfinished[0].state, CheckState::Interrupted);
    assert_eq!(unfinished[0].commands[0].state, CheckState::Passed);

    let mut committed = run.clone();
    committed.state = CheckState::Failed;
    super::supervisor::write_record(&path, &observed)?;
    let recovered =
        super::recover_runs(data.path(), "checks-test", std::slice::from_ref(&committed))?;
    assert_eq!(
        serde_json::to_value(&recovered[0])?,
        serde_json::to_value(&committed)?
    );
    let restored = CheckSupervisor::saved_history(data.path())?;
    assert_eq!(
        serde_json::to_value(restored)?,
        serde_json::to_value(recovered)?
    );
    Ok(())
}

/// A torn run record is skipped rather than failing the supervisor that session open builds.
#[test]
fn undecodable_check_record_does_not_block_session_open() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    std::fs::create_dir_all(data.path().join("torn-run"))?;
    std::fs::write(data.path().join("torn-run/record.json"), br#"{"version":"#)?;
    let runner = make_runner(workspace.path(), data.path());
    assert!(runner.history()?.is_empty());
    assert!(CheckSupervisor::saved_history(data.path())?.is_empty());
    assert!(data.path().join("torn-run/record.json").exists());
    Ok(())
}

/// Prepare the same selection twice without inheriting outcomes or inspecting a baseline.
#[test]
fn identical_checks_get_independent_runs() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    std::fs::write(data.path().join("change-baseline.json"), "not a checkpoint")?;
    save_nextest(workspace.path());
    let runner = make_runner(workspace.path(), data.path());
    let prepare = || {
        runner.prepare(
            ConfigSnapshot::load(workspace.path())?,
            CheckAdmission {
                owner: runner.session_owner(),
                request: RunRequest::Selected(SelectedChecks {
                    ids: vec!["unit".into()],
                    selections: [("unit".into(), CheckSelection::All)].into(),
                    ..Default::default()
                }),
                overrides: Default::default(),
                task_overrides: Default::default(),
                inventory: super::ChangeInventory::Known(Vec::new()),
                shell: Default::default(),
                trigger: "independent check".into(),
                task_id: Some("task".into()),
                revision: 0,
            },
        )
    };
    let first = prepare()?;
    let second = prepare()?;
    assert_ne!(first.id, second.id);
    assert_eq!(second.commands.len(), 1);
    assert_eq!(second.commands[0].state, CheckState::Pending);
    assert!(second.commands[0].evidence.is_none());
    assert!(second.commands[0].reused_from.is_none());
    Ok(())
}

#[tokio::test]
async fn revoked_callback_cannot_write_check_configuration() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    save_command(workspace.path(), "unit");
    let before = std::fs::read(workspace.path().join(".forge.json"))?;
    let runner = make_runner(workspace.path(), data.path());
    let catalog = runner.catalog(None)?;
    let (_root, mut task_store, controller) = crate::task::SessionTaskController::test_goal();
    let task = controller.current()?.unwrap();
    let mut context = crate::tools::ControlTurnContext::inactive(crate::provider::PromptMode::Chat);
    context.bind_test_task_controller(controller.clone());
    let authority = crate::tools::TaskAuthority::capture(&context).unwrap();
    controller.change(
        &mut task_store,
        Some(&task.revision),
        crate::task::TaskChange::Clear,
        2,
    )?;
    let result = runner
        .configure_with_authority(
            crate::timeline::TimelineOwner::session("checks-test"),
            crate::checks::ConfigureChecks {
                expected_revision: catalog["revision"].as_str().unwrap().into(),
                config: Vec::new(),
                helpers: Vec::new(),
            },
            workspace.path().join(".forge"),
            None,
            None,
            Some(&authority),
        )
        .await;
    assert!(result.is_err());
    assert_eq!(std::fs::read(workspace.path().join(".forge.json"))?, before);
    Ok(())
}

/// Publish to the shared configuration without replacing the worktree link.
#[cfg(unix)]
#[tokio::test]
async fn check_edit_writes_to_a_linked_forge_directory() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let shared = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    let link = workspace.path().join(".forge");
    std::os::unix::fs::symlink(shared.path(), &link)?;
    let config = shared.path().join("checks.json");
    let original = r#"{"checks":[{"name":"shared","builtin":"rust-nextest"}]}"#;
    std::fs::write(&config, original)?;
    let runner = make_runner(workspace.path(), data.path());
    let revision = runner.catalog(None)?["revision"].as_str().unwrap().to_owned();
    let request: super::ConfigureChecks = serde_json::from_value(serde_json::json!({
        "expected_revision": revision,
        "config": [],
        "helpers": [{"path": ".forge/checks/sample.nu", "source": "print 'shared'"}],
    }))?;
    let directory = super::config::checks_directory(workspace.path())?;

    // Identical config bytes at a different destination do not authorize a retargeted link.
    let other = tempfile::tempdir()?;
    std::fs::write(other.path().join("checks.json"), original)?;
    std::fs::remove_file(&link)?;
    std::os::unix::fs::symlink(other.path(), &link)?;
    let owner = || crate::timeline::TimelineOwner::session("checks-test");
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
    assert!(result.unwrap_err().to_string().contains("directory changed"));
    assert_eq!(
        std::fs::read_to_string(other.path().join("checks.json"))?,
        original
    );
    assert!(!other.path().join("checks").exists());

    std::fs::remove_file(&link)?;
    std::os::unix::fs::symlink(shared.path(), &link)?;
    runner
        .configure_with_authority(owner(), request, directory, None, None, None)
        .await?;
    assert_eq!(
        super::config::read_document(workspace.path())?["checks"],
        serde_json::json!([])
    );
    assert_eq!(
        std::fs::read_to_string(shared.path().join("checks/sample.nu"))?,
        "print 'shared'"
    );
    assert_eq!(std::fs::read_link(&link)?, shared.path());
    Ok(())
}
/// Prefer the dedicated file, including an explicit empty list, and surface parse errors.
#[test]
fn check_document_prefers_dedicated_file_over_legacy_settings() -> anyhow::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    save_nextest(root);
    assert_eq!(
        super::config::read_document(root)?["checks"][0]["name"],
        "unit"
    );

    std::fs::create_dir(root.join(".forge"))?;
    let path = root.join(super::CHECK_CONFIG_PATH);
    std::fs::write(&path, r#"{"checks":[]}"#)?;
    assert_eq!(
        super::config::read_document(root)?["checks"],
        serde_json::json!([])
    );
    std::fs::write(&path, "{")?;
    let error = super::config::read_document(root).unwrap_err();
    assert!(error.to_string().contains(".forge/checks.json"));
    Ok(())
}

/// Read shared definitions and helper digests through `.forge`, but not through nested links.
#[cfg(unix)]
#[test]
fn check_document_reads_a_linked_forge_directory() -> anyhow::Result<()> {
    let workspace = tempfile::tempdir()?;
    let shared = tempfile::tempdir()?;
    let config = shared.path().join("checks.json");
    std::fs::write(
        &config,
        r#"{"checks":[{"name":"shared","builtin":"rust-nextest"}]}"#,
    )?;
    std::fs::create_dir(shared.path().join("checks"))?;
    std::fs::write(shared.path().join("checks/sample.nu"), "print 'shared'")?;
    std::os::unix::fs::symlink(shared.path(), workspace.path().join(".forge"))?;

    let snapshot = ConfigSnapshot::load(workspace.path())?;
    assert_eq!(snapshot.explicit.unwrap()[0].name(), "shared");
    assert!(
        snapshot
            .helper_digest
            .contains_key(".forge/checks/sample.nu")
    );
    std::os::unix::fs::symlink(config, shared.path().join("checks/linked.nu"))?;
    let error = ConfigSnapshot::load(workspace.path()).unwrap_err();
    assert!(error.to_string().contains("symlinks"));
    Ok(())
}
