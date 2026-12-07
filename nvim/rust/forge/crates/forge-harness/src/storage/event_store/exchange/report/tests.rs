use std::sync::Arc;

use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

use super::*;
use crate::storage::event_store::{schema, turn::TurnFinish};

#[test]
fn implementation_report_position_and_body_follow_the_fork_cutoff() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = ObjectStore::open(directory.path())?;
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 107)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'running');",
    )?;
    let opening = transaction.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES ('source', 'exchange', 'exchange_opened', 0) RETURNING event_id",
        [],
        |row| row.get(0),
    )?;
    let owner = ExchangeOwner {
        session_id: "source",
        exchange_id: "exchange",
    };
    let finish = TurnFinish {
        outcome: TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        checkpoint_id: None,
        observed_duration_ms: None,
        reported_duration_ms: None,
        cause: None,
    };
    let mut cutoff = Vec::new();
    let mut report_position = Vec::new();
    for (turn_id, revision) in [("first-turn", 1), ("closing-turn", 2)] {
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "exchange",
            turn_id,
        };
        turn.request(&transaction, i64::from(revision))?;
        cutoff.push(turn.finish(&transaction, i64::from(revision), &finish)?);
        let report = ImplementationReport {
            original_revision: 1,
            accepted_revision: revision,
            revisions: Vec::new(),
            file: Vec::new(),
            unavailable: Vec::new(),
        };
        let node = ExchangeNode::ImplementationReport {
            id: "exchange:implementation-report".to_owned(),
            reference: report.save(&objects, false)?,
            report: Some(Arc::new(report)),
        };
        let history = ImplementationReportHistory {
            exchange_id: "exchange",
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
        let (position, hydrated) = visible(&transaction, owner, i64::MAX)?.unwrap();
        assert!(matches!(
            hydrated,
            ExchangeNode::ImplementationReport { report: None, .. }
        ));
        report_position.push(position);
        record(
            &transaction,
            &objects,
            "source",
            &history,
            i64::from(revision),
        )?;
        assert_eq!(visible(&transaction, owner, i64::MAX)?.unwrap().0, position);
    }

    for (child, event_id) in [("before", cutoff[0]), ("between", cutoff[1])] {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'source', ?2)",
            params![child, event_id],
        )?;
    }
    transaction.commit()?;

    for (session, expected) in [
        ("before", None),
        ("between", Some(report_position[0])),
        ("source", Some(report_position[1])),
    ] {
        let page = transcript::exchange_page(&connection, session, opening, None, 10)?;
        let visible_reports = page
            .display
            .entries
            .iter()
            .map(|entry| entry.introduction.event_id)
            .collect::<Vec<_>>();
        assert_eq!(visible_reports.as_slice(), expected.as_slice());
    }
    assert!(body(&connection, &objects, "before", report_position[0])?.is_none());
    assert!(body(&connection, &objects, "between", report_position[1])?.is_none());
    assert_eq!(
        body(&connection, &objects, "between", report_position[0])?
            .unwrap()
            .accepted_revision,
        1
    );
    assert_eq!(
        body(&connection, &objects, "source", report_position[1])?
            .unwrap()
            .accepted_revision,
        2
    );
    Ok(())
}
