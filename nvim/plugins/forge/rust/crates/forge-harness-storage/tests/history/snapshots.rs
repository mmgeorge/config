//! Check history projections against their owning SQLite rows.
use forge_exchange::{ExchangeOutcome, agent::AgentTotals, metrics::context::TurnContext};
use forge_harness_storage::{Context, Result};
use forge_harness_storage::{
    activity::{self, Activity, ActivityRow, DisplayKind, DisplayOrder},
    context_growth::write_resident,
    exchange_summary::record::CompletedExchangeSummary,
    inspection,
    projection::{Body, exchange},
};
use rusqlite::params;

#[test]
fn checkpoint_comparison_follows_the_exchange_after_a_session_move() -> Result<()> {
    use forge_harness_storage::{
        checkpoint::IndexedCheckpointDiff, database::HistoryConnection, objects,
    };
    let data = tempfile::tempdir()?;
    let before;
    let after;
    {
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise a disposable history database"
        )]
        let mut history = HistoryConnection::open(data.path())?;
        let objects = objects::open(data.path())?;
        let transaction = history.transaction()?;
        before = checkpoint_at(&transaction, &objects, "original checkout", "first")?;
        after = checkpoint_at(&transaction, &objects, "original checkout", "second")?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', 'current checkout', 'Source', 0, 'mock', '{}', 0, 0, 0);",
        )?;
        transaction.execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   workspace_path, baseline_checkpoint_id, closing_checkpoint_id)
             VALUES (1, 'source', 3, 1, 0, 'original checkout', ?1, ?2)",
            params![before, after],
        )?;
        transaction.execute("INSERT INTO exchange_summary (exchange_id) VALUES (1)", [])?;
        transaction.commit()?;
    }
    let (initial, closing, _) =
        IndexedCheckpointDiff::new("source", 1, before, after).load(data.path())?;
    assert_eq!(initial.workspace, "original checkout");
    assert_eq!(closing.workspace, "original checkout");
    Ok(())
}

fn checkpoint_at(
    connection: &rusqlite::Connection,
    objects: &forge_checkpoint::ObjectStore,
    workspace: &str,
    head: &str,
) -> Result<String> {
    forge_harness_storage::artifact::checkpoint_put(
        connection,
        objects,
        &forge_checkpoint::CheckpointRecord {
            id: String::new(),
            session_id: "source".into(),
            workspace: workspace.into(),
            head: head.into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 0,
        },
    )
}

#[test]
fn resident_measurements_reach_their_turn_rows() -> Result<()> {
    let mut connection = super::database(&["source"])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, 'workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
         VALUES (1, 1, 'mock', 1, 2, 2), (2, 1, 'mock', 1, 4, 4);
         COMMIT;",
    )?;
    let mut exchange = forge_exchange::test_support::running_exchange("source");
    exchange.id = "1".into();
    exchange.metrics.context.apply(
        "2",
        TurnContext {
            before: Some(100),
            after: Some(40),
            compacted: Some(90),
        },
    );
    let transaction = connection.transaction()?;
    write_resident(&transaction, &exchange)?;
    let saved: Vec<[Option<i64>; 3]> = transaction
        .prepare("SELECT context_before, context_after, context_compacted FROM turn ORDER BY id")?
        .query_map([], |row| Ok([row.get(0)?, row.get(1)?, row.get(2)?]))?
        .collect::<rusqlite::Result<_>>()?;
    assert_eq!(saved, [[None, None, None], [Some(100), Some(40), Some(90)]]);
    Ok(())
}

#[test]
fn saved_opening_requires_visibility_and_keeps_its_pinned_extent() -> Result<()> {
    let mut connection = super::database(&["source", "fork"])?;
    let snapshot = connection.transaction()?;
    snapshot.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms,
                               opening_stream_id, opening_text, opening_text_end_byte, workspace_path)
         VALUES (1, 'source', 3, 1, 0, 5, 'opening', ?1, ?2, 'workspace')",
        params!["aébound", "aébound".len()],
    )?;
    snapshot.execute("INSERT INTO exchange_summary (exchange_id) VALUES (1)", [])?;
    let mut summary = CompletedExchangeSummary::new(1, ExchangeOutcome::Complete);
    summary.opening_text_end_byte = Some(3);
    summary.write_row(&snapshot)?;

    assert!(exchange::saved_exchange(&snapshot, "fork", 1, &[])?.is_none());
    let inherited = exchange::saved_exchange(&snapshot, "fork", 1, &[1])?.unwrap();
    assert_eq!(inherited.opening.session_id, "source");
    assert_eq!(inherited.summary.as_deref(), Some(&summary));
    let visible = exchange::collapsed_exchanges(&snapshot, "fork", &[1], 2)?;
    assert_eq!(visible.len(), 1);
    let stream = visible[0].opening.opening_stream_id.as_deref().unwrap();
    let end = visible[0]
        .summary
        .as_ref()
        .unwrap()
        .opening_text_end_byte
        .unwrap();
    assert_eq!(
        visible[0].opening_preview.as_deref(),
        Some(&"aé".as_bytes()[..2])
    );
    let body = Body {
        stream_id: stream,
        byte_end: Some(end.try_into()?),
    };
    let final_page = body.read(&snapshot, 2, 8)?;
    assert_eq!(final_page.content, &"aé".as_bytes()[2..]);
    assert_eq!(final_page.next_offset, None);
    assert_eq!(final_page.total, 3);
    assert!(body.read(&snapshot, 4, 1).is_err());
    Ok(())
}

/// Render a measured native Agents heading without inspecting child rows.
#[test]
fn agent_outcomes_distinguish_failed_children_from_missing_measurements() -> Result<()> {
    let mut connection = super::database(&["root", "child"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
         VALUES (1, 'root', 3, 1, 4, 0, 'workspace'), (2, 'root', 3, 5, 6, 0, 'workspace'),
                (3, 'root', 3, 7, 9, 0, 'workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2), (3);",
    )?;
    let mut measured = CompletedExchangeSummary::new(3, ExchangeOutcome::Complete);
    measured.agent_totals = AgentTotals {
        agent_completed_count: Some(0),
        agent_failed_count: Some(2),
        agent_cancelled_count: Some(0),
        agent_interrupted_count: Some(0),
        agent_elapsed_ms: Some(3200),
        agent_tool_count: Some(9),
        agent_tool_success_count: Some(6),
        agent_tool_denial_count: Some(1),
        agent_tool_duration_ms: Some(800),
        agent_token_input_count: Some(1200),
        agent_token_cached_input_count: Some(900),
        agent_token_output_count: Some(100),
        agent_file_changed_count: Some(4),
    };
    measured.write_row(&transaction)?;
    super::allow_reads(&transaction)?;

    let mut rows = exchange::collapsed_exchanges(&transaction, "root", &[], 0)?;
    rows.sort_by_key(|row| row.id);
    assert_eq!(rows.len(), 3);
    assert!(!rows[0].opening.has_agents);
    assert!(!rows[1].opening.has_agents);
    assert!(rows[2].opening.has_agents);
    assert_eq!(rows[2].summary.as_deref(), Some(&measured));
    let addressed = exchange::saved_exchange(&transaction, "root", 3, &[])?.unwrap();
    assert!(addressed.opening.has_agents);
    assert_eq!(addressed.summary.as_deref(), Some(&measured));
    Ok(())
}

#[test]
fn prepared_summary_writes_preserve_nullable_credits() -> Result<()> {
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms, workspace_path)
         VALUES (1, 'source', 3, 1, 0, 5, 'workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);",
    )?;
    let mut summary = CompletedExchangeSummary::new(1, ExchangeOutcome::Complete);
    for credits in [None, Some(0)] {
        summary.credits_used = credits;
        summary.write(&transaction)?;
        let saved = transaction.query_row(
            "SELECT saved.*, owner.state AS exchange_outcome,
                    owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                    owner.closing_checkpoint_id AS file_checkpoint_after_id
             FROM exchange_summary AS saved JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE saved.exchange_id = 1",
            [],
            CompletedExchangeSummary::read,
        )?;
        assert_eq!(saved, summary);
    }
    transaction.commit()?;
    Ok(())
}

#[test]
fn saved_inspection_uses_local_entities_without_event_reads() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', 0, 'codex', '{}', 0, 0, 0);
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('fork', '.', '', 5, 'source', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms,
                               observed_elapsed_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 3, 1, 9, 6, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms,
                           finished_at_ms, provider_boundary_id, completion_reason)
         VALUES (1, 1, 'codex', 2, 2, 3, 9, 'native-boundary', '\"normal\"');
         UPDATE session SET source_turn_id = 1 WHERE id = 'fork';
         COMMIT;",
    )?;
    super::deny_event_reads(&connection)?;

    let saved = inspection::exchange(&connection, directory.path(), "source", "1")?
        .context("source exchange is missing")?;
    assert_eq!(saved.native_checkpoint(), Some("native-boundary"));
    assert_eq!(saved.duration_ms(), 6);
    assert_eq!(saved.completed_at_ms(), Some(9));
    assert!(inspection::exchange(&connection, directory.path(), "fork", "1")?.is_none());
    inspection::exchanges(&connection, directory.path(), "fork", |_| {
        forge_harness_storage::bail!("fork must not enumerate its source exchange")
    })?;
    Ok(())
}

#[test]
fn saved_thought_breaks_equal_timestamps_by_row_kind_and_id() -> Result<()> {
    let connection = super::database(&["source"])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 1);
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title)
         VALUES (3, 'source', 1, 1, 'tool', 10, 0, 'Read source'),
                (2, 'source', 1, 1, 'other', 10, 0, 'Other tool');
         INSERT INTO skill_read (id, exchange_id, turn_id, display_at_ms, tool_call_id, resource_id,
             name, path) VALUES (1, 1, 1, 10, 3, 'catalog:skill', 'Review', 'Review.md');
         INSERT INTO instruction_read (id, exchange_id, turn_id, display_at_ms, path, file_name)
         VALUES (1, 1, 1, 9, 'AGENTS.md', 'AGENTS.md');
         COMMIT;",
    )?;
    super::deny_event_reads(&connection)?;
    let rows = activity::exchange(&connection, 1)?;
    assert_eq!(
        rows.iter()
            .map(ActivityRow::display_order)
            .collect::<Vec<_>>(),
        [
            DisplayOrder(9, DisplayKind::Instruction, 1),
            DisplayOrder(10, DisplayKind::Tool, 2),
            DisplayOrder(10, DisplayKind::Tool, 3),
            DisplayOrder(10, DisplayKind::Skill, 1),
        ]
    );
    assert!(matches!(&rows[3].activity, Activity::Skill(skill) if skill.tool_call_id == 3));
    Ok(())
}
