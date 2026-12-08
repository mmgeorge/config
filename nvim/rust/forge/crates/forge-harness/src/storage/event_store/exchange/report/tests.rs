use std::sync::Arc;

use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

use super::*;
use crate::storage::event_store::{schema, turn::TurnFinish};

#[test]
fn report_retry_reuses_notice_and_replacement_keeps_the_original_body() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = ObjectStore::open(directory.path())?;
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise report writes in disposable history"
    )]
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    schema::initialize_current(&mut connection)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', 0, 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_source_event_id)
         VALUES (1, 'source', 1, 0, 0, 1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (1, 1, 'codex', 2, 1, 2), (2, 1, 'codex', 2, 3, 4);",
    )?;
    let finish = TurnFinish {
        outcome: TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        checkpoint_id: None,
        observed_duration_ms: None,
        reported_duration_ms: None,
        cause: None,
    };
    let mut artifacts = Vec::new();
    for (turn_id, revision) in [("1", 1), ("2", 2)] {
        transaction.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
             VALUES ('source', 1, ?1, 'turn_finished', ?2, ?3)",
            params![turn_id, i64::from(revision), serde_json::to_string(&finish)?],
        )?;
        let report = ImplementationReport {
            original_revision: 1,
            accepted_revision: revision,
            revisions: Vec::new(),
            file: Vec::new(),
            unavailable: Vec::new(),
        };
        let node = ExchangeNode::ImplementationReport {
            id: "1:implementation-report".into(),
            reference: report.save(&objects, false)?,
            report: Some(Arc::new(report)),
        };
        let history = ImplementationReportHistory {
            exchange_id: "1",
            turn_id,
            node: &node,
        };
        record(
            &transaction,
            &objects,
            "source",
            &history,
            i64::from(revision),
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
