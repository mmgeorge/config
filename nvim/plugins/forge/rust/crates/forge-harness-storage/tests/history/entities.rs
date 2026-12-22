use forge_harness_storage::{Context, Result};
#[test]
fn close_preserves_the_original_owner_and_committed_outcome() -> Result<()> {
    use forge_harness_storage::exchange::{
        ExchangeOwner,
        lifecycle::{self as runtime, ExchangeCloseIntent},
    };
    let mut connection = super::database(&["source", "other"])?;
    let owner = ExchangeOwner {
        session_id: "source",
        exchange_id: "1",
    };
    let other = ExchangeOwner {
        session_id: "other",
        exchange_id: "1",
    };
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id,session_id,state,opened_at_ms,opening_kind, workspace_path)
         VALUES (1,'source',1,1,0, '.'),(2,'source',0,2,0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);
         COMMIT;",
    )?;

    super::deny_selects(&connection)?;
    let transaction = connection.transaction()?;
    let intended = ExchangeCloseIntent {
        outcome: ExchangeOutcome::Failed,
        occurred_at_ms: 5,
    };
    let interrupted = ExchangeCloseIntent {
        outcome: ExchangeOutcome::Interrupted,
        occurred_at_ms: 6,
    };
    assert!(runtime::write_close_intent(&transaction, other, &intended).is_err());
    runtime::write_close_intent(&transaction, owner, &intended)?;
    assert!(runtime::write_close_intent(&transaction, owner, &interrupted).is_err());
    runtime::write_close(&transaction, owner, &intended, None)?;
    assert!(runtime::write_close(&transaction, owner, &interrupted, None).is_err());
    transaction.commit()?;
    super::allow_reads(&connection)?;
    let state = |id| {
        connection.query_row("SELECT state FROM exchange WHERE id=?1", [id], |row| {
            row.get::<_, StateCode<ExchangeState>>(0)
        })
    };
    assert_eq!(state(1)?.0, ExchangeState::Failed);
    assert_eq!(state(2)?.0, ExchangeState::Queued);
    Ok(())
}

#[test]
fn terminal_receipts_survive_reopen_and_reject_conflicting_intent() -> Result<()> {
    use forge_harness_storage::terminal::{self, TerminalCommit, TerminalDisposition};
    let root = tempfile::tempdir()?;
    let path = root.path().join("receipts.db");
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise receipt recovery on a disposable database"
    )]
    let mut db = Connection::open(&path)?;
    forge_harness_storage::schema::initialize_current(&mut db)?;
    let tx = db.transaction()?;
    tx.execute("INSERT INTO session (id,workspace_path,name,session_type,provider,settings,deleted,created_at_ms,updated_at_ms)
        VALUES ('session','.','name',0,'mock','{}',0,0,0)", [])?;
    let intent = r#"{"phase":"implement"}"#;
    assert!(terminal::record(
        &tx,
        "session",
        "request",
        None,
        intent,
        Some("selection")
    )?);
    assert!(!terminal::record(
        &tx,
        "session",
        "request",
        None,
        intent,
        Some("selection")
    )?);
    assert!(terminal::record(&tx, "session", "request", None, "{}", Some("selection")).is_err());
    assert!(terminal::record(
        &tx, "session", "rejected", None, intent, None
    )?);
    terminal::reject(&tx, "session", "rejected", "cancelled")?;
    #[derive(Clone, Debug, PartialEq, serde::Serialize, serde::Deserialize)]
    struct NextPhase {
        next: String,
    }
    let result = NextPhase {
        next: "checking".into(),
    };
    let receipt = |id: &str| TerminalCommit {
        id: id.into(),
        result: result.clone(),
    };
    assert!(terminal::commit(&tx, "session", receipt("rejected")).is_err());
    tx.commit()?;
    let tx = db.transaction()?;
    terminal::commit(&tx, "session", receipt("request"))?;
    tx.rollback()?;
    assert_eq!(
        terminal::disposition::<NextPhase>(&db, "session", "request")?,
        Some(TerminalDisposition::Pending)
    );
    assert_eq!(
        terminal::committed_plan_acceptance(&db, "session", "selection")?,
        None
    );
    let tx = db.transaction()?;
    terminal::commit(&tx, "session", receipt("request"))?;
    tx.commit()?;
    drop(db);
    #[expect(
        clippy::disallowed_methods,
        reason = "read the receipt independently after commit"
    )]
    let db = Connection::open(path)?;
    assert_eq!(
        terminal::committed_plan_acceptance(&db, "session", "selection")?.as_deref(),
        Some("request")
    );
    assert_eq!(
        terminal::disposition::<NextPhase>(&db, "session", "request")?,
        Some(TerminalDisposition::Committed {
            result: receipt("request").result
        })
    );
    Ok(())
}
use forge_checks::CheckState;
use forge_exchange::{ExchangeMetrics, ExchangeOutcome, ExchangeState, HistoryDisposition};
use forge_harness_storage::{
    authored_prompt::PromptId,
    check::{CheckRunState, runtime::*},
    objects,
    state_code::*,
    steering::retain_row,
    turn::{InterruptionCause, TurnFinish, TurnOwner, record},
    usage::{commit_report, ledger},
};
use forge_plan::PlanState;
use forge_provider_api::{
    InvocationScope, ServiceTier, TurnAddress, TurnId, TurnUsageReport, UsageReportId,
    turn::TurnOutcome, usage::TokenUsage,
};
use forge_thread_identity::ThreadOwner;
use rusqlite::{Connection, params};

#[test]
fn live_check_lifecycle_and_result_commit_without_selects() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = objects::open(directory.path())?;
    let mut connection = super::database(&["session"])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'session', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         COMMIT;",
    )?;
    let mut run = forge_exchange::test_support::check_run("collected-check", "session", "1", 30);
    run.commands
        .push(forge_exchange::test_support::command_check("lint"));
    connection.flush_prepared_statement_cache();
    super::deny_selects(&connection)?;
    admit_live_check(&mut connection, &objects, &run, Some(b"admitted tool"))?;
    run.state = CheckState::Running;
    start_live_check(&mut connection, &run)?;
    let mut finding = run.clone();
    finding.state = CheckState::Failed;
    finding.commands[0].state = CheckState::Failed;
    finding.commands[0].completed_at_ms = Some(40);
    finding.commands[0].exit_code = Some(1);
    super::deny_selects(&connection)?;
    let early = save_live_check_finding(&mut connection, &objects, 0, &finding, true)?
        .context("missing early failure")?;
    assert_eq!(early.id, format!("check-result:{}:failure:0", run.id));
    finding.completed_at_ms = Some(50);
    let pending = finish_live_check(&mut connection, &objects, &finding, true)?;
    assert_eq!(pending.len(), 1);
    super::allow_reads(&connection)?;
    let history = history(&connection, &objects, "session")?;
    assert_eq!(history[0].state, CheckState::Failed);
    assert_eq!(
        history_since(&connection, &objects, "session", 30)?[0].id,
        run.id
    );
    assert!(history_since(&connection, &objects, "session", 31)?.is_empty());
    assert_ne!(pending[0].id, early.id);
    Ok(())
}

#[test]
fn stored_states_round_trip_assigned_codes() -> Result<()> {
    let connection = super::database(&[])?;
    let check_states = [
        CheckState::Pending,
        CheckState::Running,
        CheckState::Passed,
        CheckState::Failed,
        CheckState::Blocked,
        CheckState::Interrupted,
        CheckState::Skipped,
        CheckState::ConfigurationError,
        CheckState::ExecutionError,
        CheckState::Stale,
        CheckState::Stopped,
    ];
    assert_codes(&connection, 0, check_states)?;
    assert_codes(&connection, 0, check_states.map(CheckRunState::Command))?;
    assert_codes(&connection, 11, [CheckRunState::Collecting])?;
    assert_codes(
        &connection,
        0,
        [
            PlanState::ConfiguringChecks,
            PlanState::Generating,
            PlanState::AwaitingInput,
            PlanState::AwaitingReview,
            PlanState::Revising,
            PlanState::Accepted,
            PlanState::Rejected,
            PlanState::Cancelled,
            PlanState::Failed,
        ],
    )?;
    assert_codes(
        &connection,
        0,
        [
            HistoryDisposition::Current,
            HistoryDisposition::RolledBack,
            HistoryDisposition::Superseded,
        ],
    )?;
    assert_codes(
        &connection,
        0,
        [
            ServiceTier::Standard,
            ServiceTier::Fast,
            ServiceTier::Ultrafast,
        ],
    )?;
    assert_codes(
        &connection,
        0,
        [
            ExchangeState::Queued,
            ExchangeState::Running,
            ExchangeState::Finalizing,
            ExchangeState::Complete,
            ExchangeState::Failed,
            ExchangeState::Cancelled,
            ExchangeState::Interrupted,
        ],
    )?;
    assert_codes(
        &connection,
        3,
        [
            ExchangeOutcome::Complete,
            ExchangeOutcome::Failed,
            ExchangeOutcome::Cancelled,
            ExchangeOutcome::Interrupted,
        ],
    )?;
    Ok(())
}

#[test]
fn nullable_codes_distinguish_unknown_values_and_zero_from_absence() -> Result<()> {
    let connection = super::database(&[])?;
    let absence = connection.query_row("SELECT NULL", [], |row| {
        row.get::<_, Option<StateCode<ServiceTier>>>(0)
    })?;
    assert_eq!(absence, None);
    let zero = connection.query_row("SELECT 0", [], |row| {
        row.get::<_, Option<StateCode<ServiceTier>>>(0)
    })?;
    assert_eq!(zero, Some(StateCode(ServiceTier::Standard)));
    let error = connection
        .query_row("SELECT 256", [], |row| {
            row.get::<_, Option<StateCode<ServiceTier>>>(0)
        })
        .unwrap_err();
    let rusqlite::Error::FromSqlConversionFailure(_, _, source) = error else {
        panic!("expected typed conversion error, found {error:?}");
    };
    assert_eq!(
        source.downcast_ref::<UnknownStateCode>(),
        Some(&UnknownStateCode::new("ServiceTier", 256))
    );
    assert!(ExchangeOutcome::decode_storage_code(2).is_err());
    assert!(CheckState::decode_storage_code(11).is_err());
    Ok(())
}

fn assert_codes<T: StoredState + Eq + std::fmt::Debug>(
    connection: &Connection,
    first_code: i64,
    states: impl IntoIterator<Item = T>,
) -> rusqlite::Result<()> {
    for (state, code) in states.into_iter().zip(first_code..) {
        let (encoded, decoded) =
            connection.query_row("SELECT ?1, ?2", params![StateCode(state), code], |row| {
                Ok((row.get::<_, i64>(0)?, row.get::<_, StateCode<T>>(1)?.0))
            })?;
        assert_eq!(encoded, code);
        assert_eq!(decoded, state);
    }
    Ok(())
}

#[test]
fn accepted_steering_writes_original_prompt_and_turn_without_selects() -> Result<()> {
    let mut connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         PRAGMA foreign_keys = ON;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'source', 1), (2, 'other', 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path) VALUES (1, 'source', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 3), (2, 1, 'mock', 0, 4);
         COMMIT;",
    )?;
    let scope = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let retry = TurnOwner {
        turn_id: "2",
        ..scope
    };
    let prompt = PromptId::new(1)?;
    super::deny_selects(&connection)?;

    let transaction = connection.transaction()?;
    for (confirmed, at) in [(false, 4), (true, 5), (false, 6)] {
        retain_row(
            &transaction,
            scope,
            prompt,
            "input",
            Some("attempt"),
            confirmed,
            at,
        )?;
    }
    retain_row(&transaction, scope, prompt, "prelude", None, true, 6)?;
    retain_row(
        &transaction,
        scope,
        prompt,
        "prelude",
        Some("late-attempt"),
        false,
        7,
    )?;
    assert!(retain_row(&transaction, retry, prompt, "input", Some("later"), true, 7).is_err());
    assert!(
        retain_row(
            &transaction,
            scope,
            PromptId::new(2)?,
            "other",
            Some("other"),
            false,
            8
        )
        .is_err()
    );
    transaction.commit()?;

    super::allow_reads(&connection)?;
    let saved = connection.query_row(
        "SELECT turn_id, prompt_id, display_at_ms, submission_id FROM steer WHERE input_id = 'input'",
        [],
        |row| Ok((row.get::<_, i64>(0)?, row.get::<_, i64>(1)?, row.get::<_, i64>(2)?, row.get::<_, String>(3)?)),
    )?;
    assert_eq!(saved, (1, 1, 5, "attempt".into()));
    let prelude: (i64, String) = connection.query_row(
        "SELECT display_at_ms, submission_id FROM steer WHERE input_id = 'prelude'",
        [],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert_eq!(prelude, (6, "late-attempt".into()));
    Ok(())
}

#[test]
fn turn_evidence_remains_on_its_admitted_owner() -> Result<()> {
    let mut connection = super::database(&[])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, '.'), (2, 'other', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);",
    )?;
    let owner = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let other = TurnOwner {
        session_id: "other",
        exchange_id: "2",
        turn_id: "1",
    };
    let native_id = TurnId::new("native-turn")?;
    let finish = TurnFinish {
        outcome: TurnOutcome::Interrupted,
        checkpoint_id: None,
        observed_duration_ms: Some(3),
        reported_duration_ms: None,
        cause: Some(InterruptionCause::OwnerLost),
    };
    assert!(record::start(&transaction, owner, 2, Some(&native_id), None).is_err());
    assert!(!record::settle(&transaction, owner, 2, None, &finish)?);
    transaction.execute(
        "INSERT INTO turn(id,exchange_id,provider,state,requested_at_ms) VALUES(1,1,'codex',0,2)",
        [],
    )?;
    assert!(record::start(&transaction, other, 3, Some(&native_id), None).is_err());
    record::start(&transaction, owner, 3, Some(&native_id), None)?;
    assert!(record::settle(&transaction, owner, 5, None, &finish)?);
    assert!(!record::settle(&transaction, owner, 6, None, &finish)?);
    assert!(!record::settle(&transaction, other, 6, None, &finish)?);
    transaction.commit()?;

    assert_eq!(
        record::retained_finish(&connection, owner)?,
        Some((5, finish))
    );
    let saved = connection.query_row(
        "SELECT state, native_turn_id, started_at_ms, finished_at_ms, observed_duration_ms
         FROM turn WHERE id = 1",
        [],
        |row| {
            Ok((
                row.get::<_, StateCode<record::Lifecycle>>(0)?.0,
                row.get::<_, String>(1)?,
                row.get::<_, i64>(2)?,
                row.get::<_, i64>(3)?,
                row.get::<_, i64>(4)?,
            ))
        },
    )?;
    assert_eq!(
        saved,
        (
            record::Lifecycle::Interrupted,
            "native-turn".to_owned(),
            3,
            5,
            3
        )
    );
    Ok(())
}

#[test]
fn unknown_turn_result_remains_terminal_when_reloaded() -> Result<()> {
    let mut connection = super::database(&[])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('orchard', '/orchard', 'Orchard', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'orchard', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms) VALUES (1, 1, 'codex', 0, 2);",
    )?;
    let owner = TurnOwner {
        session_id: "orchard",
        exchange_id: "1",
        turn_id: "1",
    };
    let finish = TurnFinish {
        outcome: TurnOutcome::Unknown,
        checkpoint_id: None,
        observed_duration_ms: Some(3),
        reported_duration_ms: None,
        cause: None,
    };
    record::start(&transaction, owner, 3, Some(&TurnId::new("survey")?), None)?;
    assert!(record::settle(&transaction, owner, 6, None, &finish)?);
    transaction.commit()?;

    assert_eq!(
        record::retained_finish(&connection, owner)?,
        Some((6, finish))
    );
    Ok(())
}

#[test]
fn resident_usage_correction_writes_only_changed_totals() -> Result<()> {
    let mut connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'codex', 1, 1), (2, 1, 'codex', 1, 2), (3, 1, 'codex', 1, 3);
         CREATE TEMP TABLE amended_usage (turn_id INTEGER NOT NULL);
         CREATE TEMP TRIGGER record_usage_write AFTER UPDATE OF input_tokens ON turn
         BEGIN INSERT INTO amended_usage VALUES (NEW.id); END;
         COMMIT;",
    )?;
    let mut metrics = ExchangeMetrics::default();
    let snapshot = |id, time, amount| -> Result<_> {
        let tokens = TokenUsage {
            input: Some(amount),
            ..Default::default()
        };
        Ok(TurnUsageReport::tokens(
            UsageReportId::new(id)?,
            None,
            time,
            Some(tokens.clone()),
            Some(tokens),
            Some(amount),
        )?)
    };
    let first = snapshot("first", 10, 10)?;
    let second = snapshot("second", 30, 30)?;
    let independent = TurnUsageReport::accounting(
        UsageReportId::new("independent")?,
        40,
        Some(TokenUsage {
            input: Some(7),
            ..Default::default()
        }),
        None,
    )?;
    for (turn_id, report) in [("1", first), ("2", second), ("3", independent)] {
        apply_usage(&mut connection, &mut metrics, turn_id, &report, 3)?;
    }
    connection.execute("DELETE FROM amended_usage", [])?;
    connection.flush_prepared_statement_cache();
    super::deny_selects(&connection)?;
    let correction = snapshot("late snapshot", 20, 15)?;
    let address = apply_usage(&mut connection, &mut metrics, "1", &correction, 4)?;
    super::allow_reads(&connection)?;

    let written = connection
        .prepare("SELECT turn_id FROM amended_usage ORDER BY turn_id")?
        .query_map([], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(written, [1, 2]);
    let totals = connection
        .prepare("SELECT input_tokens FROM turn ORDER BY id")?
        .query_map([], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(totals, [15, 15, 7]);
    let reopened = ledger(&connection, "source", "1")?;
    assert!(
        reopened
            .prepare_usage_report(&address, &correction)?
            .is_none()
    );
    assert_eq!(reopened.usage().input, Some(37));
    assert_eq!(reopened.observed_elapsed_ms, 4);
    Ok(())
}
#[test]
fn report_retry_reuses_notice_and_replacement_keeps_the_original_body() -> Result<()> {
    use forge_exchange::{Exchange, ExchangeOpening};
    use forge_harness_storage::{
        exchange::report::{ImplementationReportHistory, read_saved, record},
        notice::{self, NoticeKind},
    };
    use forge_provider_api::turn::TurnCompletionReason;

    let directory = tempfile::tempdir()?;
    let objects = objects::open(directory.path())?;
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 0, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, completion_reason)
         VALUES (1, 1, 'codex', 2, 1, 2, '\"normal\"'), (2, 1, 'codex', 2, 3, 4, '\"normal\"');",
    )?;
    let mut exchange = Exchange::retained_root(
        "1".into(),
        "source".into(),
        1,
        String::new(),
        ExchangeOpening::user_text(String::new()),
        ExchangeState::Running,
        0,
    )?;
    let mut artifacts = Vec::new();
    for (turn_id, revision) in [("1", 1), ("2", 2)] {
        let address = fixture_address(TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id,
        })?;
        exchange.start_turn(address.clone(), i64::from(revision))?;
        exchange.turn_mut(&address)?.finish(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            i64::from(revision),
        )?;
        let node = report_node(&objects, revision)?;
        let history = ImplementationReportHistory {
            exchange: &exchange,
            turn_id,
            node: &node,
        };
        let persist = || {
            record(
                &transaction,
                &objects,
                "source",
                &history,
                i64::from(revision),
                false,
            )
        };
        persist()?;
        let notices = notice::current_for_exchanges(&transaction, &[1])?;
        let [saved] = notices.as_slice() else {
            forge_harness_storage::bail!("missing report notice");
        };
        let NoticeKind::ImplementationReport(artifact_id) = saved.kind else {
            forge_harness_storage::bail!("expected implementation report");
        };
        artifacts.push(artifact_id);
        persist()?;
        assert_eq!(notice::current_for_exchanges(&transaction, &[1])?, notices);
    }
    transaction.commit()?;
    assert_ne!(artifacts[0], artifacts[1]);
    assert_eq!(
        read_saved(&connection, &objects, artifacts[0])?.accepted_revision,
        1
    );
    assert_eq!(
        read_saved(&connection, &objects, artifacts[1])?.accepted_revision,
        2
    );
    Ok(())
}

fn report_node(
    objects: &objects::ObjectStore,
    revision: u32,
) -> Result<forge_exchange::ExchangeNode> {
    use forge_exchange::ExchangeNode;
    use forge_plan::implementation_report::{ImplementationReport, ImplementationReportRef};
    let report = ImplementationReport {
        original_revision: 1,
        accepted_revision: revision,
        review: None,
        revisions: Vec::new(),
        file: Vec::new(),
        unavailable: Vec::new(),
    };
    let node = ExchangeNode::ImplementationReport {
        id: "1:implementation-report".into(),
        reference: ImplementationReportRef {
            object_id: objects.put(&serde_json::to_vec(&report)?)?,
            files: 0,
            helpers: 0,
            incomplete: false,
        },
        report: Some(std::sync::Arc::new(report)),
    };
    Ok(node)
}

fn apply_usage(
    connection: &mut Connection,
    metrics: &mut ExchangeMetrics,
    turn_id: &str,
    report: &TurnUsageReport,
    elapsed_ms: u64,
) -> Result<TurnAddress> {
    let owner = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id,
    };
    let address = fixture_address(owner)?;
    let mutation = metrics
        .prepare_usage_report(&address, report)?
        .context("new report")?;
    let transaction = connection.transaction()?;
    commit_report(&transaction, owner, &mutation, elapsed_ms)?;
    transaction.commit()?;
    metrics
        .project_usage(mutation)
        .context("prepared report lost its predecessor")?;
    Ok(address)
}

#[test]
fn reported_changes_keep_the_final_patch_and_opening_visibility() -> Result<()> {
    use forge_harness_storage::{
        activity::{self, FileChangeCount},
        tool::changes::saved as saved_patch,
    };
    use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    let tool = completed_patch_tool(&transaction, forge_provider_api::ToolOutcome::Succeeded)?;
    let changes = |diff: &str| {
        ProviderChangeSet::from(vec![ProviderFileChange {
            path: "seed.txt".into(),
            move_path: None,
            kind: ProviderChangeKind::Update,
            diff: diff.into(),
        }])
    };
    tool.changes(
        &transaction,
        4,
        &changes("@@ -1 +1 @@\n-before\n+first patch"),
    )?;
    let saved = activity::exchange(&transaction, 1)?.into_iter().find(|row| {
        row.turn_id == Some(1) && matches!(&row.activity, activity::Activity::Tool(tool) if tool.item_id == "native-tool")
    }).context("missing saved tool")?;
    let first_changes = activity::visible_local_tool_by_id(&transaction, "source", saved.id)?
        .and_then(|tool| tool.file_changes)
        .context("missing saved patch")?;
    assert_eq!(
        first_changes.count,
        Some(FileChangeCount {
            files: 1,
            added_lines: 1,
            deleted_lines: 1,
        })
    );
    assert!(activity::visible_local_tool_by_id(&transaction, "foreign", saved.id)?.is_none());
    transaction.execute(
        "UPDATE exchange SET history_disposition = 1 WHERE id = 1",
        [],
    )?;
    assert!(activity::visible_local_tool_by_id(&transaction, "source", saved.id)?.is_none());
    transaction.commit()?;

    let retained = saved_patch(&connection, "source", saved.id)?;
    assert_eq!(retained, changes("@@ -1 +1 @@\n-before\n+first patch"));
    Ok(())
}

#[test]
fn saved_history_distinguishes_unknown_exchange_and_tool_outcomes() -> Result<()> {
    use forge_harness_storage::{
        activity::{self, Activity},
        exchange::{
            ExchangeOwner,
            lifecycle::{self, ExchangeCloseIntent},
        },
        exchange_summary::record::CompletedExchangeSummary,
        projection::exchange::collapsed_exchanges,
    };

    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    completed_patch_tool(&transaction, forge_provider_api::ToolOutcome::Unknown)?;
    let owner = ExchangeOwner {
        session_id: "source",
        exchange_id: "1",
    };
    let intent = ExchangeCloseIntent {
        outcome: ExchangeOutcome::Unknown,
        occurred_at_ms: 5,
    };
    lifecycle::write_close_intent(&transaction, owner, &intent)?;
    CompletedExchangeSummary::new(1, ExchangeOutcome::Unknown).write_row(&transaction)?;
    lifecycle::write_close(&transaction, owner, &intent, None)?;
    transaction.commit()?;

    let exchanges = collapsed_exchanges(&connection, "source", &[], 80)?;
    let [exchange] = exchanges.as_slice() else {
        forge_harness_storage::bail!("expected one saved exchange")
    };
    assert!(exchange.closed);
    assert_eq!(exchange.state, ExchangeState::Unknown);
    assert_eq!(
        exchange
            .summary
            .as_ref()
            .context("missing saved summary")?
            .exchange_outcome,
        ExchangeOutcome::Unknown
    );
    let tools = activity::exchange(&connection, exchange.id)?;
    assert!(tools.iter().any(|row| matches!(
        &row.activity,
        Activity::Tool(tool) if tool.item_id == "native-tool"
            && tool.outcome == Some(activity::ToolOutcome::Unknown)
    )));
    Ok(())
}

fn completed_patch_tool(
    transaction: &Connection,
    outcome: forge_provider_api::ToolOutcome,
) -> Result<forge_harness_storage::tool::ToolOwner<'static>> {
    use forge_harness_storage::tool::{
        ToolDisplay, ToolFinish, ToolOpening, ToolOwner, changes::ChangeFacts,
    };
    use forge_provider_api::{InspectableArguments, ItemId, ToolDescriptor};
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 0, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'codex', 1, 0);",
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let tool = ToolOwner {
        display: ToolDisplay {
            outcome: |_| None,
            changes: |_| {
                Ok(ChangeFacts {
                    files: Some(1),
                    additions: Some(1),
                    deletions: Some(1),
                })
            },
        },
        turn,
        item_id: "native-tool",
    };
    tool.open(
        transaction,
        2,
        &ToolOpening {
            native_item_id: ItemId::new("native-tool")?,
            kind: forge_exchange::turn::ToolKind::FileChange,
            descriptor: ToolDescriptor {
                name: "patch".into(),
                title: "Edit file".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            },
            runtime: None,
        },
    )?;
    tool.finish(
        transaction,
        3,
        &ToolFinish {
            outcome,
            observed_duration_ms: None,
            cause: None,
        },
    )?;
    Ok(tool)
}

fn fixture_address(owner: TurnOwner<'_>) -> Result<TurnAddress> {
    let thread_id = ThreadOwner::root(owner.session_id).thread_id();
    let turn_id = TurnId::new(owner.turn_id)?;
    Ok(TurnAddress {
        scope: InvocationScope {
            thread_id: thread_id.clone(),
            exchange_id: owner.exchange_id.into(),
            turn_id: turn_id.clone(),
        },
        thread_id,
        turn_id,
    })
}
