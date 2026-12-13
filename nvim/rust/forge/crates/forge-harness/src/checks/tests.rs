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

/// Admit filtered nextest requests in order even when the definition omits its group.
#[test]
fn nextest_serial_group_queues_filtered_runs_by_default() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    save_nextest(workspace.path());
    let runner = make_runner(workspace.path(), data.path());
    let mut tickets = std::collections::VecDeque::new();
    for index in 0..5 {
        let invocation = explicit::Invocation {
            check: "unit".into(),
            operation: explicit::Operation::Run,
            select: explicit::Selector::Filter {
                filter: format!("case_{index}"),
            },
        };
        let run = runner.prepare_request(
            runner.session_owner(),
            invocation.into(),
            None,
            Default::default(),
            "check_run".into(),
        )?;
        tickets.push_back(
            serial_group::Ticket::register(workspace.path(), &run, Arc::default())
                .expect("nextest should join the cargo group"),
        );
    }
    while let Some(first) = tickets.pop_front() {
        assert!(first.ready());
        assert!(tickets.iter().all(|ticket| !ticket.ready()));
    }
    Ok(())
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
        {"name":"unit","builtin":"rust-nextest","serial_group":"cargo"},
        {"name":"build","serial_group":"cargo","command":{"type":"build","run":{"select":[{"type":"all","argv":["unused"]}]}}}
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
    let first = serial_group::Ticket::register(workspace.path(), &run, Arc::default()).unwrap();
    let second = serial_group::Ticket::register(workspace.path(), &run, Arc::default()).unwrap();
    assert!(first.ready());
    assert!(!second.ready());
    drop(first);
    assert!(second.ready());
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

/// Open a supervisor over disposable storage without starting a worker.
pub(super) fn make_runner(
    workspace: &std::path::Path,
    data: &std::path::Path,
) -> Arc<CheckSupervisor> {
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
        Arc::new(crate::trace::open(data).unwrap()),
    )
    .unwrap()
}

/// Corrupt records must not block session opening or hide a compatible result.
#[test]
fn check_history_skips_torn_and_incompatible_records() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    crate::storage::layout::prepare(data.path())?;
    std::fs::create_dir_all(data.path().join("torn-run"))?;
    std::fs::write(data.path().join("torn-run/record.json"), br#"{"version":"#)?;
    save_command(workspace.path(), "custom");
    let runner = make_runner(workspace.path(), data.path());
    assert!(runner.history()?.is_empty());
    assert!(data.path().join("torn-run/record.json").exists());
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
    let restored = CheckSupervisor::saved_history(data.path())?;
    assert_eq!(restored.len(), 1);
    assert_eq!(restored[0].state, CheckState::Passed);
    let mut record: serde_json::Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    let version = record["version"].as_u64().unwrap();
    for incompatible in [version - 1, version + 1] {
        record["version"] = incompatible.into();
        std::fs::write(&path, serde_json::to_vec(&record)?)?;
        assert!(CheckSupervisor::saved_history(data.path())?.is_empty());
    }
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
    let revision = runner.catalog(None)?["revision"]
        .as_str()
        .unwrap()
        .to_owned();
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
    assert!(
        result
            .unwrap_err()
            .to_string()
            .contains("directory changed")
    );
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
