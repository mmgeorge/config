//! Verify durable behavior against independent owners of a disposable history.
#![allow(
    clippy::disallowed_methods,
    reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

mod retention;

use anyhow::Result;
use forge_harness::{
    plan::PlanRecord,
    session::{HarnessSession, SessionStore},
    settings::{PortableSettings, SettingScope, SettingsStore},
    storage::SqliteStore,
};

#[test]
fn clear_versions_excludes_live_owners() -> Result<()> {
    let root = tempfile::tempdir()?;
    use forge_harness::storage::state::{clear, directory};
    use forge_harness_storage::{layout, state::StateLease};
    use std::fs;
    layout::prepare(root.path())?;
    let old = root.path().join("state/v1");
    fs::create_dir_all(old.join("objects"))?;
    fs::write(old.join("objects/retained"), "captured file")?;
    fs::create_dir_all(old.join("plan-workspaces/session/plan/files"))?;
    fs::write(
        old.join("plan-workspaces/session/plan/files/retained.rs"),
        "pub fn retained();",
    )?;
    let old_owner = StateLease::open_version(root.path(), 1)?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("session", "workspace")?)?;
    let locked = clear(root.path())?;
    assert!(!locked.current_cleared);
    assert_eq!(locked.retained.len(), 2);
    assert!(old.join("objects/retained").is_file());
    assert!(
        old.join("plan-workspaces/session/plan/files/retained.rs")
            .is_file()
    );
    drop(store);

    let partial = clear(root.path())?;
    assert!(partial.current_cleared);
    assert_eq!(partial.removed, vec![directory(root.path())]);
    assert_eq!(partial.retained.len(), 1);
    assert!(old.join("objects/retained").is_file());
    assert!(
        old.join("plan-workspaces/session/plan/files/retained.rs")
            .is_file()
    );
    drop(old_owner);
    let complete = clear(root.path())?;
    assert!(complete.retained.is_empty());
    assert!(!old.exists());
    let fresh = SqliteStore::open(root.path())?;
    assert!(fresh.load_session("session")?.is_none());
    Ok(())
}

#[test]
fn history_clear_preserves_host_preferences_and_permission_rules() -> Result<()> {
    use std::fs;
    let root = tempfile::tempdir()?;
    let store = SqliteStore::open(root.path())?;
    let mut pins = forge_harness_storage::model_pin::ModelPinStore::open(root.path())?;
    pins.set("mock", "chosen-model", true)?;
    forge_harness_storage::preferences::host_set(root.path(), "provider", &"mock")?;
    forge_harness_storage::preferences::host_set(
        root.path(),
        "logging",
        &forge_trace::LogLevel::Warn,
    )?;
    use forge_harness::permissions::document::{
        PermissionDecision, default_permission_document, parse_permission_document,
        serialize_permission_document, set_permission_rule,
    };
    let mut permissions = default_permission_document();
    set_permission_rule(
        &mut permissions,
        "read",
        "retained/**",
        PermissionDecision::Allow,
    )?;
    set_permission_rule(
        &mut permissions,
        "edit",
        "protected/**",
        PermissionDecision::Deny,
    )?;
    fs::write(
        root.path().join("permissions.json"),
        serialize_permission_document(&permissions)?,
    )?;
    drop(store);
    assert!(forge_harness::storage::state::clear(root.path())?.current_cleared);
    assert_eq!(
        forge_harness_storage::preferences::host_get::<String>(root.path(), "provider")?.as_deref(),
        Some("mock")
    );
    assert_eq!(
        forge_harness_storage::preferences::host_get::<forge_trace::LogLevel>(
            root.path(),
            "logging"
        )?,
        Some(forge_trace::LogLevel::Warn)
    );
    assert_eq!(
        parse_permission_document(&fs::read_to_string(root.path().join("permissions.json"))?)?,
        permissions
    );
    assert_eq!(pins.load("mock")?, vec!["chosen-model"]);
    Ok(())
}

#[test]
fn history_clear_preserves_workspace_and_provider_settings() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("session", "workspace")?)?;
    let preference = forge_harness::session::HarnessPreference {
        access: Default::default(),
        shell: Default::default(),
        model: "chosen-model".into(),
        effort: "high".into(),
        model_setting: Default::default(),
        service_tier: forge_harness::provider::ServiceTier::Fast,
        plan_executor: Default::default(),
        plan_compact: true,
        approval_timeout: Default::default(),
        tool_timeout: Default::default(),
        confirmed_revision: None,
    };
    store.save_preference("workspace", "mock", &preference)?;
    let mut settings = forge_harness::settings::SettingsStore::open(root.path())?;
    settings.save_provider(
        0,
        "mock",
        &serde_json::to_value(forge_harness::protocol::settings::ProviderDefaults {
            model: Some("provider-default".into()),
            effort: Some("medium".into()),
            ..Default::default()
        })?,
    )?;
    let revision = settings.get("workspace", "session", "mock")?.revision;
    settings.update(
        revision,
        forge_harness::settings::SettingScope::Workspace,
        "workspace",
        "session",
        &forge_harness::settings::PortableSettings {
            status_thoughts: Some(true),
            ..Default::default()
        },
    )?;
    let captured = settings.get("workspace", "session", "mock")?;
    let captured_settings =
        serde_json::to_value((&captured.desired, &captured.provider, captured.revision))?;
    drop(settings);
    drop(store);
    assert!(forge_harness::storage::state::clear(root.path())?.current_cleared);
    let fresh = SqliteStore::open(root.path())?;
    let reopened = forge_harness::settings::SettingsStore::open(root.path())?;
    let after = reopened.get("workspace", "session", "mock")?;
    assert_eq!(
        serde_json::to_value((&after.desired, &after.provider, after.revision))?,
        captured_settings
    );
    assert_eq!(
        serde_json::to_value(fresh.load_preference("workspace", "mock")?.unwrap())?,
        serde_json::to_value(preference)?
    );
    Ok(())
}

#[test]
fn execution_update_commits_without_selecting_a_durable_predecessor() -> Result<()> {
    use forge_harness::plan::PlanExecutionState;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let root = tempfile::tempdir()?;
    let mut history = SqliteStore::open(root.path())?;
    history.save_session(&session("session", ".")?)?;
    history.save_plan(&draft("plan", "session")?)?;
    drop(history);
    let mut connection =
        rusqlite::Connection::open(forge_harness::storage::state::database(root.path()))?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    let original = execution("session", "plan")?;
    let mut completed = original.clone();
    completed.state = PlanExecutionState::Complete;
    completed.completed_at_ms = Some(4);
    completed
        .findings
        .push("Verified the accepted workflow".into());
    let transaction = connection.transaction()?;
    forge_harness_storage::plan::execution_record::commit(&transaction, &original, None)?;
    forge_harness_storage::plan::execution_record::commit(
        &transaction,
        &completed,
        Some(&original),
    )?;
    transaction.commit()?;

    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let saved =
        forge_harness_storage::plan::execution_record::get(&connection, &original.id)?.unwrap();
    assert_eq!(saved.state, PlanExecutionState::Complete);
    assert_eq!(saved.completed_at_ms, Some(4));
    assert_eq!(saved.findings, completed.findings);
    Ok(())
}

#[test]
fn aside_context_uses_current_origin_and_plan_view_clears_it() -> Result<()> {
    use forge_harness::storage::state;
    use forge_harness_storage::session::{
        SessionParent,
        record::{ForkRecord, create_fork},
    };
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    let database = rusqlite::Connection::open(state::database(root.path()))?;
    for (id, origin) in [
        ("workspace", SessionParent::Background),
        ("aside", SessionParent::Aside("workspace".into())),
        ("fork", SessionParent::Fork("aside".into())),
        ("nested", SessionParent::Aside("fork".into())),
        (
            "review",
            SessionParent::InlineDiscussion(Some("fork".into())),
        ),
    ] {
        store.save_session(&session(id, "/workspace")?)?;
        let (kind, parent) = origin.columns();
        database.execute(
            "UPDATE session SET session_type = ?1, parent_id = ?2 WHERE id = ?3",
            rusqlite::params![kind, parent, id],
        )?;
        if origin.history_source().is_some() {
            let transaction = database.unchecked_transaction()?;
            create_fork(
                &transaction,
                id,
                &ForkRecord::Ready {
                    source_turn_id: None,
                },
            )?;
            transaction.commit()?;
        }
    }
    database.execute(
        "UPDATE session SET name = 'renamed' WHERE id = 'workspace'",
        [],
    )?;
    let fork = store.load_session("fork")?.unwrap();
    assert!(fork.background);
    let origin = fork.aside.unwrap();
    assert_eq!(origin.session_id, "workspace");
    assert_eq!(origin.session_name, "renamed");
    let nested = store.load_session("nested")?.unwrap();
    assert!(nested.background);
    assert_eq!(nested.aside.unwrap().session_id, "fork");
    let review = store.load_session("review")?.unwrap();
    assert!(review.background);
    assert!(review.aside.is_none());
    Ok(())
}

pub(super) fn session(id: &str, workspace: &str) -> Result<HarnessSession> {
    Ok(HarnessSession {
        id: id.into(),
        primary_agent_id: forge_thread_identity::primary_agent_id(id),
        name: id.into(),
        workspace: workspace.into(),
        provider: "mock".into(),
        provider_fork_state: Default::default(),
        model: "default".into(),
        effort: "medium".into(),
        approval_mode: forge_harness::session::ApprovalMode::Ask,
        created_at_ms: 1,
        updated_at_ms: 1,
        aside: None,
        purpose: Default::default(),
        background: false,
        git_checkpoints_disabled: false,
        auto_compaction: Default::default(),
        last_compaction_turn: None,
        provider_session_id: None,
        provider_checkpoint_id: None,
        model_label: None,
        provider_label: String::new(),
        resolved_model: None,
        plan_executor: Default::default(),
        plan_compact: false,
        approval_timeout: Default::default(),
        tool_timeout: Default::default(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        shell: Default::default(),
        active_task: None,
        lease_owner: None,
        native_fork: false,
        native_compact: false,
        context_usage: None,
    })
}

/// An older provider callback cannot replace the confirmed layer while a newer one is pending.
#[test]
fn stale_application_cannot_replace_the_last_confirmed_settings() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut history = SqliteStore::open(root.path())?;
    let source = session("source", "/workspace")?;
    history.save_session(&source)?;
    let mut store = SettingsStore::open(root.path())?;
    let first = PortableSettings {
        lsp_tools: Some(true),
        ..Default::default()
    };
    let revision = store.get(&source.workspace, &source.id, "mock")?.revision;
    let applied = store.update(
        revision,
        SettingScope::Global,
        &source.workspace,
        &source.id,
        &first,
    )?;
    store.begin_application(&source.id, "first", applied)?;
    store.confirm_application(&source.id, "first", applied, first)?;
    let desired = store.update(
        applied,
        SettingScope::Session,
        &source.workspace,
        &source.id,
        &PortableSettings {
            lsp_tools: Some(false),
            ..Default::default()
        },
    )?;
    store.begin_application(&source.id, "second", desired)?;
    assert!(
        store
            .confirm_application(&source.id, "first", applied, PortableSettings::default())
            .is_err()
    );
    drop(store);
    let reopened = SettingsStore::open(root.path())?;
    let current = reopened.application(&source.id)?;
    assert_eq!(current.operation_id.as_deref(), Some("second"));
    assert_eq!(current.desired_revision, desired);
    assert_eq!(current.applied_revision, Some(applied));
    assert_eq!(
        current.effective.and_then(|settings| settings.lsp_tools),
        Some(true)
    );
    assert_eq!(
        reopened
            .get(&source.workspace, &source.id, "mock")?
            .desired
            .lsp_tools,
        Some(false)
    );
    Ok(())
}

#[test]
fn incompatible_settings_report_their_cause_without_reset() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SettingsStore::open(root.path())?;
    let obsolete = r#"{"format_version":4,"payload":{"status_thoughts":false}}"#;
    let connection = rusqlite::Connection::open(root.path().join("settings.db"))?;
    connection.execute(
        "INSERT INTO persistent_setting_layer VALUES ('global','',?1)",
        [obsolete],
    )?;
    let error = store.get("workspace", "session", "mock").unwrap_err();
    assert!(error.to_string().contains("unsupported"), "{error:#}");
    let saved: String = connection.query_row(
        "SELECT payload FROM persistent_setting_layer WHERE scope='global'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(saved, obsolete);
    Ok(())
}

#[test]
fn runtime_plan_evidence_preserves_ownership_and_original_admission_order() -> Result<()> {
    use forge_harness::plan::{PlanDeviation, PlanDeviationDisposition, PlanResolutionKind};
    let directory = tempfile::tempdir()?;
    let mut store = plan_execution_store(directory.path())?;
    let mut deviation = pending_deviation();
    assert!(store.save_plan_deviation("foreign", &deviation).is_err());
    store.save_plan_deviation("owner", &deviation)?;
    store.save_plan_deviation(
        "owner",
        &PlanDeviation {
            id: "second".into(),
            created_at_ms: 3,
            ..deviation.clone()
        },
    )?;
    deviation.disposition = PlanDeviationDisposition::UserApproved;
    deviation.resolved_at_ms = Some(4);
    store.save_plan_deviation("owner", &deviation)?;
    store.save_plan_deviation("owner", &deviation)?;
    let foreign_update = PlanDeviation {
        plan_id: "foreign-plan".into(),
        ..deviation.clone()
    };
    assert!(
        store
            .save_plan_deviation("foreign", &foreign_update)
            .is_err()
    );

    complete_audit(&mut store, deviation.id)?;
    drop(store);

    let reopened = SqliteStore::open(directory.path())?;
    let deviations = reopened.list_plan_deviation("owner")?;
    assert_eq!(
        deviations
            .iter()
            .map(|record| record.id.as_str())
            .collect::<Vec<_>>(),
        ["first", "second"]
    );
    assert_eq!(
        deviations[0].disposition,
        PlanDeviationDisposition::UserApproved
    );
    assert_eq!(reopened.list_plan_audit("owner")?[0].passed_tests, 1);
    assert_eq!(
        reopened.list_plan_resolution("owner")?[0].kind,
        PlanResolutionKind::Completed
    );
    assert!(reopened.list_plan_deviation("foreign")?.is_empty());
    assert_eq!(reopened.list_plan_audit("owner")?.len(), 1);
    assert_eq!(reopened.list_plan_resolution("owner")?.len(), 1);
    Ok(())
}

fn plan_execution_store(directory: &std::path::Path) -> Result<SqliteStore> {
    let workspace = directory.to_string_lossy();
    let mut store = SqliteStore::open(directory)?;
    store.save_session(&session("owner", &workspace)?)?;
    store.save_session(&session("foreign", &workspace)?)?;
    assert!(store.list_plan_deviation("owner")?.is_empty());
    assert!(store.list_plan_audit("owner")?.is_empty());
    assert!(store.list_plan_resolution("owner")?.is_empty());
    store.save_plan(&draft("plan", "owner")?)?;
    store.save_plan(&draft("foreign-plan", "foreign")?)?;
    store.save_plan_execution(&execution("owner", "plan")?)?;

    Ok(store)
}

fn pending_deviation() -> forge_harness::plan::PlanDeviation {
    use forge_harness::plan::{PlanDeviation, PlanDeviationDisposition, PlanDeviationKind};
    PlanDeviation {
        id: "first".into(),
        plan_id: "plan".into(),
        execution_id: "execution".into(),
        kind: PlanDeviationKind::Scope,
        disposition: PlanDeviationDisposition::Pending,
        summary: "Scope change".into(),
        reason: "Observed constraint".into(),
        task_path: None,
        subtask_path: None,
        affected_paths: Vec::new(),
        proposed_changes: Default::default(),
        created_at_ms: 2,
        resolved_at_ms: None,
    }
}

fn complete_audit(store: &mut SqliteStore, deviation_id: String) -> Result<()> {
    use forge_harness::plan::{
        PlanAudit, PlanResolutionKind, PlanResolutionRecord, PlanTaskSummary, PlanTestSummary,
    };
    let audit = PlanAudit {
        id: "audit".into(),
        plan_id: "plan".into(),
        execution_id: "execution".into(),
        task: Vec::new(),
        deviation_ids: vec![deviation_id.clone()],
        unplanned_paths: Vec::new(),
        unchanged_planned_paths: Vec::new(),
        passed_tests: 1,
        failed_tests: 0,
        skipped_tests: 0,
        unrun_tests: 0,
        created_at_ms: 5,
    };
    store.save_plan_audit("owner", &audit)?;
    store.save_plan_audit("owner", &audit)?;
    let resolution = PlanResolutionRecord {
        anchor: None,
        id: "resolution".into(),
        session_id: "owner".into(),
        plan_id: "plan".into(),
        execution_id: "execution".into(),
        accepted_revision: 1,
        kind: PlanResolutionKind::Completed,
        task_summary: PlanTaskSummary {
            completed: 1,
            blocked: 0,
            total: 1,
        },
        test_summary: PlanTestSummary {
            passed: 1,
            failed: 0,
            skipped: 0,
            not_run: 0,
        },
        deviation_ids: vec![deviation_id],
        audit_id: audit.id,
        resolved_at_ms: 6,
    };
    store.save_plan_resolution(&resolution)?;
    store.save_plan_resolution(&resolution)?;
    Ok(())
}

pub(super) fn draft(id: &str, session_id: &str) -> Result<PlanRecord> {
    Ok(PlanRecord {
        id: id.into(),
        session_id: session_id.into(),
        title: "Structured plan".into(),
        request: "Implement the plan".into(),
        state: forge_harness::plan::PlanState::Generating,
        working_path: "working.json".into(),
        document_version: 1,
        model_revision: 0,
        user_revision: 0,
        created_at_ms: 1,
        updated_at_ms: 1,
        submitted_version: None,
        accepted_revision: None,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        review_digest: None,
        accepted_digest: None,
        elicitation: None,
        review: None,
        question_ledger: Default::default(),
        generation: Default::default(),
        validation_warning: Vec::new(),
    })
}

fn execution(session_id: &str, plan_id: &str) -> Result<forge_harness::plan::PlanExecutionRecord> {
    Ok(forge_harness::plan::PlanExecutionRecord {
        id: "execution".into(),
        session_id: session_id.into(),
        plan_id: plan_id.into(),
        state: forge_harness::plan::PlanExecutionState::Active,
        original_revision: 1,
        revision: 1,
        generation: 0,
        baseline_checkpoint: None,
        manual_verification: Vec::new(),
        implementation_report: None,
        planning_provider_session_id: None,
        execution_provider_session_id: None,
        lifecycle: Vec::new(),
        findings: Vec::new(),
        progress: Default::default(),
        revision_history: Vec::new(),
        approval_comments: Vec::new(),
        pending_revision_reason: None,
        resume_after_review: false,
        observed_source: Default::default(),
        observed_checkpoint: None,
        observed_document_version: 0,
        created_at_ms: 1,
        completed_at_ms: None,
    })
}
