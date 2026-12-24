//! Preserve the saved implementation and its evidence across history connections.
#![allow(
    clippy::disallowed_methods,
    reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

use super::fixtures::{draft, implementation, session};
use forge_harness::error::Result;
use forge_harness::history::HistoryStore;

#[test]
fn implementation_update_saves_without_rereading_the_previous_record() -> Result<()> {
    use forge_harness::session::planning::PlanExecutionState;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let root = tempfile::tempdir()?;
    let mut history = HistoryStore::open(root.path())?;
    history.save_session(&session("session", ".")?)?;
    history.save_plan(&draft("plan", "session")?)?;
    drop(history);
    let mut connection =
        rusqlite::Connection::open(forge_harness::history::state::database(root.path()))?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    let original = implementation("session", "plan")?;
    let mut completed = original.clone();
    completed.state = PlanExecutionState::Complete;
    completed.completed_at_ms = Some(4);
    completed
        .findings
        .push("Verified the accepted workflow".into());
    let transaction = connection.transaction()?;
    forge_history::plan::execution_record::commit(&transaction, &original, None)?;
    forge_history::plan::execution_record::commit(&transaction, &completed, Some(&original))?;
    transaction.commit()?;

    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let saved = forge_history::plan::execution_record::get(&connection, &original.id)?.unwrap();
    assert_eq!(saved.state, PlanExecutionState::Complete);
    assert_eq!(saved.completed_at_ms, Some(4));
    assert_eq!(saved.findings, completed.findings);
    Ok(())
}

#[test]
fn plan_evidence_stays_with_its_session_and_preserves_admission_order() -> Result<()> {
    use forge_harness::session::planning::{
        PlanDeviation, PlanDeviationDisposition, PlanResolutionKind,
    };
    let directory = tempfile::tempdir()?;
    let mut store = plan_execution_store(directory.path())?;
    let mut deviation = pending_deviation();
    assert!(store.save_plan_deviation("foreign", &deviation).is_err());
    store.save_plan_deviation("plan-session", &deviation)?;
    store.save_plan_deviation(
        "plan-session",
        &PlanDeviation {
            id: "second".into(),
            created_at_ms: 3,
            ..deviation.clone()
        },
    )?;
    deviation.disposition = PlanDeviationDisposition::UserApproved;
    deviation.resolved_at_ms = Some(4);
    store.save_plan_deviation("plan-session", &deviation)?;
    store.save_plan_deviation("plan-session", &deviation)?;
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

    let reopened = HistoryStore::open(directory.path())?;
    let deviations = reopened.list_plan_deviation("plan-session")?;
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
    assert_eq!(reopened.list_plan_audit("plan-session")?[0].passed_tests, 1);
    assert_eq!(
        reopened.list_plan_resolution("plan-session")?[0].kind,
        PlanResolutionKind::Completed
    );
    assert!(reopened.list_plan_deviation("foreign")?.is_empty());
    assert_eq!(reopened.list_plan_audit("plan-session")?.len(), 1);
    assert_eq!(reopened.list_plan_resolution("plan-session")?.len(), 1);
    Ok(())
}

fn plan_execution_store(directory: &std::path::Path) -> Result<HistoryStore> {
    let workspace = directory.to_string_lossy();
    let mut store = HistoryStore::open(directory)?;
    store.save_session(&session("plan-session", &workspace)?)?;
    store.save_session(&session("foreign", &workspace)?)?;
    assert!(store.list_plan_deviation("plan-session")?.is_empty());
    assert!(store.list_plan_audit("plan-session")?.is_empty());
    assert!(store.list_plan_resolution("plan-session")?.is_empty());
    store.save_plan(&draft("plan", "plan-session")?)?;
    store.save_plan(&draft("foreign-plan", "foreign")?)?;
    store.save_plan_execution(&implementation("plan-session", "plan")?)?;

    Ok(store)
}

fn pending_deviation() -> forge_harness::session::planning::PlanDeviation {
    use forge_harness::session::planning::{
        PlanDeviation, PlanDeviationDisposition, PlanDeviationKind,
    };
    PlanDeviation {
        id: "first".into(),
        plan_id: "plan".into(),
        execution_id: "execution".into(),
        kind: PlanDeviationKind::Scope,
        disposition: PlanDeviationDisposition::Pending,
        summary: "Scope change".into(),
        reason: "Workspace constraint".into(),
        task_path: None,
        subtask_path: None,
        affected_paths: Vec::new(),
        proposed_changes: Default::default(),
        created_at_ms: 2,
        resolved_at_ms: None,
    }
}

fn complete_audit(store: &mut HistoryStore, deviation_id: String) -> Result<()> {
    use forge_harness::session::planning::{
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
    store.save_plan_audit("plan-session", &audit)?;
    store.save_plan_audit("plan-session", &audit)?;
    let resolution = PlanResolutionRecord {
        anchor: None,
        id: "resolution".into(),
        session_id: "plan-session".into(),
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
