use anyhow::{Context, Result};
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
        "INSERT INTO exchange (id,session_id,state,opened_at_ms,opening_kind)
         VALUES (1,'source',1,1,0),(2,'source',0,2,0);",
    )?;

    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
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
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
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
    let receipt = |id: &str| TerminalCommit {
        id: id.into(),
        result: serde_json::json!({"next":"checking"}),
    };
    assert!(terminal::commit(&tx, "session", receipt("rejected")).is_err());
    tx.commit()?;
    let tx = db.transaction()?;
    terminal::commit(&tx, "session", receipt("request"))?;
    tx.rollback()?;
    assert_eq!(
        terminal::disposition(&db, "session", "request")?,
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
        terminal::disposition(&db, "session", "request")?,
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
    objects, pending_messages,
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
use rusqlite::{
    Connection,
    hooks::{AuthAction, AuthContext, Authorization},
    params,
};

#[test]
fn live_check_lifecycle_and_result_commit_without_selects() -> Result<()> {
    use serde_json::json;
    let directory = tempfile::tempdir()?;
    let objects = objects::open(directory.path())?;
    let mut connection = super::database(&["session"])?;
    connection.execute("INSERT INTO exchange (id,session_id,state,opened_at_ms,opening_kind) VALUES (1,'session',1,1,0)", [])?;
    let mut run: forge_exchange::checks::CheckRun = serde_json::from_value(json!({
        "id":"collected-check", "owner":{"kind":"exchange", "session_id":"session",
            "exchange_id":"1", "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "state":"pending", "workspace_digest":{},
        "commands":[{"id":"lint", "command":"lint", "selected":true, "state":"pending", "output_bytes":0}], "progress":forge_plan::verification::SemanticProgress::default()
    }))?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| {
        if matches!(context.action, AuthAction::Select) {
            Authorization::Deny
        } else {
            Authorization::Allow
        }
    }))?;
    admit_live_check(&mut connection, &objects, &run, Some(b"admitted tool"))?;
    run.state = CheckState::Running;
    start_live_check(&mut connection, &run)?;
    let mut finding = run.clone();
    finding.state = CheckState::Failed;
    finding.commands[0].state = CheckState::Failed;
    finding.commands[0].completed_at_ms = Some(40);
    finding.commands[0].exit_code = Some(1);
    connection.authorizer(Some(|context: AuthContext<'_>| {
        if matches!(
            context.action,
            AuthAction::Select
                | AuthAction::Insert {
                    table_name: "pending_messages"
                }
        ) {
            Authorization::Deny
        } else {
            Authorization::Allow
        }
    }))?;
    assert!(save_live_check_finding(&mut connection, &objects, 0, &finding, true).is_err());
    connection.authorizer(Some(|context: AuthContext<'_>| {
        if matches!(context.action, AuthAction::Select) {
            Authorization::Deny
        } else {
            Authorization::Allow
        }
    }))?;
    let early = save_live_check_finding(&mut connection, &objects, 0, &finding, true)?
        .context("missing early failure")?;
    assert_eq!(early.id, format!("check-result:{}:failure:0", run.id));
    finding.completed_at_ms = Some(50);
    let pending = finish_live_check(&mut connection, &objects, &finding, true)?;
    assert_eq!(pending.len(), 1);
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let history = history(&connection, &objects, "session")?;
    assert_eq!(history[0].state, CheckState::Failed);
    assert_eq!(
        history_since(&connection, &objects, "session", 30)?[0].id,
        run.id
    );
    assert!(history_since(&connection, &objects, "session", 31)?.is_empty());
    assert_eq!(
        pending_messages::load_for_recipient(&connection, "session")?,
        std::iter::once(early).chain(pending).collect::<Vec<_>>()
    );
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
        "PRAGMA foreign_keys = ON;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'source', 1), (2, 'other', 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind) VALUES (1, 'source', 1, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 3), (2, 1, 'mock', 0, 4);",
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
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    let transaction = connection.transaction()?;
    retain_row(
        &transaction,
        scope,
        prompt,
        "input",
        Some("attempt"),
        false,
        4,
    )?;
    retain_row(
        &transaction,
        scope,
        prompt,
        "input",
        Some("attempt"),
        true,
        5,
    )?;
    retain_row(
        &transaction,
        scope,
        prompt,
        "input",
        Some("attempt"),
        false,
        6,
    )?;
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

    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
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
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 1, 0), (2, 'other', 1, 1, 0);",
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
fn resident_usage_correction_writes_only_changed_totals() -> Result<()> {
    let mut connection = super::database(&[])?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'codex', 1, 1), (2, 1, 'codex', 1, 2), (3, 1, 'codex', 1, 3);
         CREATE TEMP TABLE amended_usage (turn_id INTEGER NOT NULL);
         CREATE TEMP TRIGGER record_usage_write AFTER UPDATE OF input_tokens ON turn
         BEGIN INSERT INTO amended_usage VALUES (NEW.id); END;",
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
        let owner = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id,
        };
        let address = fixture_address(owner)?;
        let mutation = metrics
            .prepare_usage_report(&address, &report)?
            .context("new report")?;
        let transaction = connection.transaction()?;
        commit_report(&transaction, owner, &mutation, 3)?;
        transaction.commit()?;
        metrics
            .project_usage(mutation)
            .context("prepared report lost its predecessor")?;
    }
    connection.execute("DELETE FROM amended_usage", [])?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    let owner = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let address = fixture_address(owner)?;
    let correction = snapshot("late snapshot", 20, 15)?;
    let mutation = metrics
        .prepare_usage_report(&address, &correction)?
        .context("new report")?;
    let transaction = connection.transaction()?;
    commit_report(&transaction, owner, &mutation, 4)?;
    transaction.commit()?;
    metrics
        .project_usage(mutation)
        .context("prepared correction lost its predecessor")?;
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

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
    use forge_exchange::{Exchange, ExchangeNode, ExchangeOpening};
    use forge_harness_storage::{
        exchange::report::{ImplementationReportHistory, read_saved, record},
        notice::{self, NoticeKind},
    };
    use forge_plan::implementation_report::{ImplementationReport, ImplementationReportRef};
    use forge_provider_api::turn::TurnCompletionReason;

    let directory = tempfile::tempdir()?;
    let objects = objects::open(directory.path())?;
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 0, 0);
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
        let history = ImplementationReportHistory {
            exchange: &exchange,
            turn_id,
            node: &node,
        };
        record(
            &transaction,
            &objects,
            "source",
            &history,
            i64::from(revision),
            false,
        )?;
        let notices = notice::current_for_exchanges(&transaction, &[1])?;
        let [saved] = notices.as_slice() else {
            anyhow::bail!("missing report notice");
        };
        let NoticeKind::ImplementationReport(artifact_id) = saved.kind else {
            anyhow::bail!("expected implementation report");
        };
        artifacts.push(artifact_id);
        record(
            &transaction,
            &objects,
            "source",
            &history,
            i64::from(revision),
            false,
        )?;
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

#[test]
fn reported_changes_keep_the_final_patch_and_opening_visibility() -> Result<()> {
    use forge_harness_storage::{
        activity::{self, FileChangeCount},
        tool::{
            ToolDisplay, ToolFinish, ToolOpening, ToolOwner,
            changes::{ChangeFacts, saved as saved_patch},
        },
    };
    use forge_provider_api::{
        InspectableArguments, ItemId, ProviderChangeKind, ProviderChangeSet, ProviderFileChange,
        ToolDescriptor, ToolOutcome,
    };

    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 0, 0);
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
        &transaction,
        2,
        &ToolOpening {
            native_item_id: ItemId::new("native-tool")?,
            kind: forge_exchange::turn::ToolKind::FileChange,
            descriptor: ToolDescriptor {
                name: "patch".into(),
                title: "Edit file".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::Value::Null),
            },
            runtime: None,
        },
    )?;
    tool.finish(
        &transaction,
        3,
        &ToolFinish {
            outcome: ToolOutcome::Succeeded,
            observed_duration_ms: None,
            cause: None,
        },
    )?;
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
    assert_eq!(
        serde_json::to_value(retained)?,
        serde_json::to_value(changes("@@ -1 +1 @@\n-before\n+first patch"))?
    );
    Ok(())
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
