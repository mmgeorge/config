use std::sync::Arc;

use forge_provider_api::{
    InvocationScope, TurnId,
    turn::{TurnCompletionReason, TurnOutcome},
};

use super::*;
use crate::{
    exchange::{Exchange, ExchangeOpening, ExchangeState},
    provider::{ThreadOwner, TurnAddress},
    storage::event_store::{
        notice::{self, NoticeKind},
        schema,
    },
};

#[test]
fn report_retry_reuses_notice_and_replacement_keeps_the_original_body() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = crate::storage::objects::open(directory.path())?;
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
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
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
        let thread_id = ThreadOwner::root("source").thread_id();
        let local_id = TurnId::new(turn_id)?;
        let address = TurnAddress {
            scope: InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: "1".into(),
                turn_id: local_id.clone(),
            },
            thread_id,
            turn_id: local_id,
        };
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
            reference: report.save(&objects, false)?,
            report: Some(Arc::new(report)),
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
