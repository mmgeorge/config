use anyhow::Result;
use rusqlite::Connection;
use serde_json::json;

use crate::{
    plan::{
        PlanFileStore, PlanLifecycleKind, PlanLifecycleRecord, PlanRecord, PlanState,
        state_machine::{PlanEvent, PlanStateMachine},
        test_fixture,
    },
    storage::event_store::schema,
};

use super::{PlanRow, freeze_reviewed, get, list, read_frozen, reconcile_files, write};

#[test]
fn revision_opening_and_review_anchor_commit_together() -> Result<()> {
    use crate::{
        session::SessionStore,
        storage::{
            SqliteStore,
            test::{running_exchange, session},
        },
    };

    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("session", &directory.path().to_string_lossy()))?;
    let plan = draft("plan", "session")?;
    store.save_plan(&plan)?;
    let decision = PlanLifecycleRecord {
        id: "review-decision".into(),
        title: plan.title.clone(),
        anchor: None,
        session_id: plan.session_id.clone(),
        plan_id: plan.id.clone(),
        kind: PlanLifecycleKind::ChangesRequested,
        model_revision: plan.model_revision,
        user_revision: plan.user_revision,
        overall_comment: Some("Revise the proposal".into()),
        annotation: Vec::new(),
        question: None,
        answer: None,
        created_at_ms: 2,
    };
    store.save_plan_lifecycle(&decision)?;
    assert_eq!(
        store
            .unanchored_revision_request(&plan.session_id, &plan.id)?
            .as_deref(),
        Some(decision.id.as_str())
    );

    let mut exchange = running_exchange("revision");
    exchange.ordinal = store.next_exchange_ordinal("session")?;
    store.save_allocated_exchange_opening(&mut exchange, None, Some(&decision.id))?;
    let mut duplicate = running_exchange("duplicate");
    duplicate.ordinal = store.next_exchange_ordinal("session")?;
    let unadmitted = duplicate.id.clone();
    assert!(
        store
            .save_allocated_exchange_opening(&mut duplicate, None, Some(&decision.id))
            .is_err()
    );
    assert_eq!(duplicate.id, unadmitted);
    drop(store);

    let reopened = SqliteStore::open(directory.path())?;
    assert_eq!(
        reopened
            .load_exchange(&exchange.id)?
            .map(|recovered| recovered.ordinal),
        Some(exchange.ordinal),
    );
    assert_eq!(
        reopened.next_exchange_ordinal("session")?,
        exchange.ordinal + 1
    );
    assert!(
        reopened
            .unanchored_revision_request(&plan.session_id, &plan.id)?
            .is_none()
    );
    let lifecycle = reopened.list_plan_lifecycle(&plan.session_id)?;
    let [record] = lifecycle.as_slice() else {
        panic!("expected one decision, got {lifecycle:?}");
    };
    assert_eq!(record.id, decision.id);
    assert_eq!(
        record
            .anchor
            .as_ref()
            .map(|anchor| (anchor.exchange_id.as_str(), anchor.node_count)),
        Some((exchange.id.as_str(), exchange.source_node_count()))
    );
    Ok(())
}

#[test]
fn runtime_plan_evidence_preserves_ownership_and_original_admission_order() -> Result<()> {
    use crate::{
        plan::{
            PlanAudit, PlanDeviation, PlanDeviationDisposition, PlanDeviationKind,
            PlanResolutionKind, PlanResolutionRecord, PlanTaskSummary, PlanTestSummary,
        },
        session::SessionStore,
        storage::{SqliteStore, test::session},
    };

    let directory = tempfile::tempdir()?;
    let workspace = directory.path().to_string_lossy();
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("owner", &workspace))?;
    store.save_session(&session("foreign", &workspace))?;
    assert!(store.list_plan_deviation("owner")?.is_empty());
    assert!(store.list_plan_audit("owner")?.is_empty());
    assert!(store.list_plan_resolution("owner")?.is_empty());
    store.save_plan(&draft("plan", "owner")?)?;
    store.save_plan(&draft("foreign-plan", "foreign")?)?;
    store.save_plan_execution(&execution("owner", "plan")?)?;

    let mut deviation = PlanDeviation {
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
    };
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

    let audit = PlanAudit {
        id: "audit".into(),
        plan_id: "plan".into(),
        execution_id: "execution".into(),
        task: Vec::new(),
        deviation_ids: vec![deviation.id.clone()],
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
        deviation_ids: vec![deviation.id],
        audit_id: audit.id,
        resolved_at_ms: 6,
    };
    store.save_plan_resolution(&resolution)?;
    store.save_plan_resolution(&resolution)?;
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
    let evidence_count: i64 = reopened.connection.query_row(
        "SELECT count(*) FROM plan_execution, json_each(evidence_json)
         WHERE plan_execution.id = 'execution'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(evidence_count, 4);
    Ok(())
}

#[test]
fn execution_update_commits_without_selecting_a_durable_predecessor() -> Result<()> {
    use crate::{plan::PlanExecutionState, storage::SqliteStore};
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let mut connection = Connection::open_in_memory()?;
    initialize(&mut connection)?;
    let transaction = connection.transaction()?;
    let plan = draft("plan", "session")?;
    super::record::save(&transaction, &PlanRow::from(&plan), None)?;
    transaction.commit()?;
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
    SqliteStore::plan_execution_write(&transaction, &original, None)?;
    SqliteStore::plan_execution_write(&transaction, &completed, Some(&original))?;
    transaction.commit()?;

    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let saved = super::execution_record::get(&connection, &original.id)?.unwrap();
    assert_eq!(saved.state, PlanExecutionState::Complete);
    assert_eq!(saved.completed_at_ms, Some(4));
    assert_eq!(saved.findings, completed.findings);
    let duplicated_fields: bool = connection.query_row(
        "SELECT json_type(record_json, '$.id') IS NOT NULL
             OR json_type(record_json, '$.state') IS NOT NULL
             OR json_type(record_json, '$.created_at_ms') IS NOT NULL
         FROM plan_execution WHERE id = ?1",
        [&original.id],
        |row| row.get(0),
    )?;
    assert!(!duplicated_fields);
    Ok(())
}

#[test]
fn committed_plan_metadata_reopens_and_keeps_accepted_revision_during_review() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("plan-metadata.sqlite");
    let files = PlanFileStore::new(directory.path(), directory.path())?;
    let mut connection = Connection::open(&path)?;
    initialize(&mut connection)?;
    let mut plan = draft("z-plan", "session")?;
    let other = draft("a-plan", "session")?;
    let unrelated = draft("b-plan", "other")?;
    let transaction = connection.transaction()?;
    for record in [&plan, &other, &unrelated] {
        write(&transaction, &files, None, None, record, &[])?;
    }
    transaction.commit()?;

    let expected = PlanRow::from(&plan);
    let original = test_fixture(&plan.id, "Original revision");
    files.create_working_document(&plan.session_id, &plan.id, &original)?;
    files.submit_document_revision(&plan.session_id, &plan.id, 1, original.version)?;
    plan.model_revision = 1;
    plan.submitted_version = Some(original.version);
    PlanStateMachine::apply(&mut plan, PlanEvent::PlanSubmitted, 2)?;
    let transaction = connection.transaction()?;
    write(&transaction, &files, Some(&expected), None, &plan, &[])?;
    transaction.commit()?;

    let expected = PlanRow::from(&plan);
    PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, 3)?;
    plan.accepted_revision = Some(1);
    let accepted = PlanLifecycleRecord {
        id: "acceptance".into(),
        plan_id: plan.id.clone(),
        session_id: plan.session_id.clone(),
        title: plan.title.clone(),
        kind: PlanLifecycleKind::Accepted,
        model_revision: 1,
        user_revision: 1,
        anchor: None,
        overall_comment: None,
        annotation: Vec::new(),
        question: None,
        answer: None,
        created_at_ms: 3,
    };
    let transaction = connection.transaction()?;
    assert!(write(&transaction, &files, Some(&expected), None, &plan, &[]).is_err());
    write(
        &transaction,
        &files,
        Some(&expected),
        None,
        &plan,
        &[accepted],
    )?;
    transaction.commit()?;

    let expected = PlanRow::from(&plan);
    let mut amendment = original.clone();
    amendment.version += 1;
    amendment.overview = "Amended revision".into();
    files.write_working_document(&plan.session_id, &plan.id, &amendment)?;
    files.submit_document_revision(&plan.session_id, &plan.id, 2, amendment.version)?;
    plan.state = PlanState::AwaitingReview;
    plan.model_revision = 2;
    plan.document_version = amendment.version;
    plan.submitted_version = Some(amendment.version);
    let transaction = connection.transaction()?;
    write(&transaction, &files, Some(&expected), None, &plan, &[])?;
    transaction.commit()?;
    drop(connection);

    let connection = Connection::open(&path)?;
    schema::validate_current(&connection)?;
    let rows = list(&connection, "session")?;
    assert_eq!(
        rows.iter().map(|row| row.id.as_str()).collect::<Vec<_>>(),
        ["a-plan", "z-plan"]
    );
    assert_eq!(rows[1].state, PlanState::AwaitingReview);
    assert_eq!(rows[1].accepted_revision, Some(1));
    assert_eq!(rows[1].submitted_revision, Some(2));
    assert_eq!(
        read_frozen(&connection, &files, &plan.id, 1)?,
        Some(original)
    );
    assert_eq!(
        read_frozen(&connection, &files, &plan.id, 2)?,
        Some(amendment)
    );
    Ok(())
}

#[test]
fn frozen_paths_require_a_commit_and_reject_conflicting_contents() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let files = PlanFileStore::new(directory.path(), directory.path())?;
    let mut connection = Connection::open_in_memory()?;
    initialize(&mut connection)?;
    let mut prior = draft("plan", "session")?;
    let original = test_fixture(&prior.id, "Distinct contents at revision two");
    files.create_working_document(&prior.session_id, &prior.id, &original)?;
    files.submit_document_revision(&prior.session_id, &prior.id, 2, original.version)?;
    let mut amendment = original;
    amendment.version += 1;
    amendment.overview = "Current working review".into();
    files.write_working_document(&prior.session_id, &prior.id, &amendment)?;
    let (_, _, checksum) =
        files.submit_document_revision(&prior.session_id, &prior.id, 3, amendment.version)?;
    prior.document_version = amendment.version;
    let transaction = connection.transaction()?;
    write(&transaction, &files, None, None, &prior, &[])?;
    transaction.commit()?;
    let reviewed = files.capture_review_source(&prior.session_id, &prior.id, None, &checksum)?;
    let mut target = prior.clone();
    target.model_revision = 2;
    target.submitted_version = Some(amendment.version);
    PlanStateMachine::apply(&mut target, PlanEvent::PlanSubmitted, 2)?;
    assert!(
        freeze_reviewed(&connection, &files, &prior, &target, &reviewed)
            .unwrap_err()
            .to_string()
            .contains("already has different contents")
    );
    assert!(read_frozen(&connection, &files, &prior.id, 2)?.is_none());

    target.model_revision = 4;
    freeze_reviewed(&connection, &files, &prior, &target, &reviewed)?;
    assert!(
        files
            .read_submitted_document(&prior.session_id, &prior.id, 4)
            .is_ok()
    );
    let expected = PlanRow::from(&prior);
    let transaction = connection.transaction()?;
    write(&transaction, &files, Some(&expected), None, &target, &[])?;
    transaction.rollback()?;
    assert_eq!(get(&connection, &prior.id)?, Some(expected));
    assert!(read_frozen(&connection, &files, &prior.id, 4)?.is_none());
    reconcile_files(&connection, &files, &prior)?;
    assert!(
        files
            .read_submitted_document(&prior.session_id, &prior.id, 4)
            .is_err()
    );
    Ok(())
}

fn initialize(connection: &mut Connection) -> Result<()> {
    schema::initialize_current(connection)?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('session', '/workspace', 'Session', 0, 'codex', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'codex', '{}', 0, 1, 1);",
    )?;
    Ok(())
}

fn draft(id: &str, session_id: &str) -> Result<PlanRecord> {
    Ok(serde_json::from_value(json!({
        "id": id,
        "session_id": session_id,
        "title": "Structured plan",
        "request": "Implement the plan",
        "state": "generating",
        "working_path": "working.json",
        "document_version": 1,
        "model_revision": 0,
        "user_revision": 0,
        "created_at_ms": 1,
        "updated_at_ms": 1
    }))?)
}

fn execution(session_id: &str, plan_id: &str) -> Result<crate::plan::PlanExecutionRecord> {
    Ok(serde_json::from_value(json!({
        "id": "execution",
        "session_id": session_id,
        "plan_id": plan_id,
        "state": "active",
        "original_revision": 1,
        "revision": 1,
        "generation": 0,
        "lifecycle": [],
        "findings": [],
        "progress": crate::plan::execution::SemanticProgress::default(),
        "revision_history": [],
        "resume_after_review": false,
        "observed_source": {},
        "created_at_ms": 1
    }))?)
}
