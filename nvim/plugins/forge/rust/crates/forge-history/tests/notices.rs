use forge_exchange::{Exchange, ExchangeOpening, ExchangeState};
use forge_history::{
    Result,
    notice::{
        self, NoticeKind, NoticeLocation, NoticeRowWrite, StatusNotice, current_for_session, insert_row,
    },
    objects,
    state_code::UnknownStateCodeError,
    turn::TurnKey,
};
use forge_provider_api::turn::{TurnEndReason, TurnOutcome};

#[test]
fn keyed_notice_replays_without_selecting_and_reads_in_display_order() -> Result<()> {
    let mut connection = super::database(&["parent"])?;
    let address = NoticeLocation::Session("parent");
    let notice = |item_id, heading, display_at_ms| NoticeRowWrite {
        location: address,
        item_id: Some(item_id),
        detail_json: None,
        display_at_ms,
        heading,
        body: None,
        kind: NoticeKind::Status(StatusNotice::TaskCancelled),
    };
    super::deny_selects(&connection)?;
    let transaction = connection.transaction()?;
    let recent = insert_row(&transaction, notice("later", "Recent", 20))?;
    let first = insert_row(&transaction, notice("earlier", "First", 10))?;
    let second = insert_row(&transaction, notice("tie", "Second", 10))?;
    assert_eq!(
        insert_row(&transaction, notice("earlier", "First", 10))?,
        first
    );
    assert!(insert_row(&transaction, notice("earlier", "Changed", 10)).is_err());
    transaction.commit()?;
    super::allow_reads(&connection)?;
    let rows = current_for_session(&connection, "parent")?;
    assert_eq!(
        rows.iter().map(|row| row.id).collect::<Vec<_>>(),
        [first, second, recent]
    );
    connection.execute(
        "INSERT INTO notice (session_id, display_at_ms, kind, heading)
         VALUES ('parent', 1, 513, 'Future notice')",
        [],
    )?;
    let error = current_for_session(&connection, "parent").unwrap_err();
    assert_eq!(
        error
            .chain()
            .find_map(|cause| cause.downcast_ref::<UnknownStateCodeError>()),
        Some(&UnknownStateCodeError::new("notice kind", 513)),
    );
    Ok(())
}

#[test]
fn report_retry_reuses_notice_and_replacement_keeps_the_original_body() -> Result<()> {
    use forge_history::exchange::report::{ImplementationReportHistory, read_saved, record};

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
        let address = super::fixture_address(TurnKey {
            session_id: "source",
            exchange_id: "1",
            turn_id,
        })?;
        exchange.start_turn(address.clone(), i64::from(revision))?;
        exchange.turn_mut(&address)?.finish(
            TurnOutcome::Completed {
                stop_reason: TurnEndReason::Normal,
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
            forge_history::bail!("missing report notice");
        };
        let NoticeKind::ImplementationReport(artifact_id) = saved.kind else {
            forge_history::bail!("expected implementation report");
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
