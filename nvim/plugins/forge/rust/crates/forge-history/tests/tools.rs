use forge_exchange::{
    Exchange, ExchangeOutcome, ExchangeState,
    turn::{
        ToolAddress,
        test_support::{ObserveEvent as _, item_event},
    },
};
use forge_history::{
    Context, Result,
    tool::ToolKey,
    turn::TurnKey,
};
use forge_provider_api::{
    FinishedItem, InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderChangeSet,
    ToolDescriptor, ToolOutcome, ToolSnapshot,
};
use forge_thread_identity::ThreadIdentity;
use rusqlite::Connection;

#[test]
fn reported_changes_keep_the_final_patch_and_opening_visibility() -> Result<()> {
    use forge_history::{
        activity::{self, FileChangeCount},
        tool::changes::saved as saved_patch,
    };
    use forge_provider_api::{ProviderChangeKind, ProviderFileChange};
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    let patch = ProviderChangeSet::from(vec![ProviderFileChange {
        path: "seed.txt".into(),
        move_path: None,
        kind: ProviderChangeKind::Update,
        diff: "@@ -1 +1,2 @@\n-Seed\n+Sprout\n+Leaf".into(),
    }]);
    let mut tool = PatchTool::start(&transaction)?;
    tool.finish(ToolOutcome::Succeeded, patch.clone())?;
    tool.save(&transaction, 32, 36)?;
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
            added_lines: 2,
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
    assert_eq!(retained, patch);
    Ok(())
}

#[test]
fn repeated_finish_keeps_the_original_tool_placement() -> Result<()> {
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    let mut tool = PatchTool::start(&transaction)?;
    super::deny_selects(&transaction)?;
    let id = tool.save(&transaction, 32, 33)?;
    tool.finish(ToolOutcome::Succeeded, ProviderChangeSet::default())?;
    assert_eq!(tool.save(&transaction, 35, 36)?, id);
    assert_eq!(tool.save(&transaction, 37, 38)?, id);
    transaction.commit()?;
    super::allow_reads(&connection)?;

    let mut rows = forge_history::tool::runtime::saved_for_exchange(&connection, 1, false)?;
    let saved = rows.pop().context("missing saved tool")?;
    assert!(rows.is_empty());
    assert_eq!((saved.id, saved.display_at_ms), (id, 32));
    let snapshot = saved.snapshot.context("missing tool facts")?;
    assert_eq!(snapshot.tool.completed_at_ms, Some(36));
    assert_eq!(snapshot.execution.outcome, Some(ToolOutcome::Succeeded));
    Ok(())
}

#[test]
fn saved_history_distinguishes_unknown_exchange_and_tool_outcomes() -> Result<()> {
    use forge_history::{
        activity::{self, Activity},
        exchange::{
            ExchangeKey,
            lifecycle::{self, ExchangeCloseIntent},
        },
        exchange_summary::record::CompletedExchangeSummary,
        timeline::exchange::collapsed_exchanges,
    };

    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    let mut tool = PatchTool::start(&transaction)?;
    tool.finish(ToolOutcome::Unknown, ProviderChangeSet::default())?;
    tool.save(&transaction, 32, 36)?;
    let exchange = ExchangeKey {
        session_id: "source",
        exchange_id: "1",
    };
    let intent = ExchangeCloseIntent {
        outcome: ExchangeOutcome::Unknown,
        occurred_at_ms: 40,
    };
    lifecycle::write_close_intent(&transaction, exchange, &intent)?;
    CompletedExchangeSummary::new(1, ExchangeOutcome::Unknown).write_row(&transaction)?;
    lifecycle::write_close(&transaction, exchange, &intent, None)?;
    transaction.commit()?;

    let exchanges = collapsed_exchanges(&connection, "source", &[], 80)?;
    let [exchange] = exchanges.as_slice() else {
        forge_history::bail!("expected one saved exchange")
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
            && tool.outcome_diagnostic.as_deref() == Some("Unknown outcome.")
    )));
    Ok(())
}

struct PatchTool {
    tool_key: ToolKey<'static>,
    exchange: Exchange,
    address: ToolAddress,
}

impl PatchTool {
    fn start(transaction: &Connection) -> Result<Self> {
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES (1, 'source', 1, 30, 0, '.');
             INSERT INTO exchange_summary (exchange_id) VALUES (1);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'codex', 1, 31);",
        )?;
        let turn = TurnKey {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        let tool_key = ToolKey {
            turn,
            item_id: "native-tool",
        };
        let address = ToolAddress {
            turn: super::fixture_address(turn)?,
            item_id: ItemId::new(tool_key.item_id)?,
        };
        let mut exchange = forge_exchange::test_support::running_exchange(turn.exchange_id);
        exchange.session_id = turn.session_id.into();
        exchange.agent_id = ThreadIdentity::root(turn.session_id).agent_id().as_str().into();
        exchange.start_turn(address.turn.clone(), 31)?;
        let started = item_event(
            &address.turn,
            tool_key.item_id,
            ItemEvent::Started(ItemStart::FileChange(ToolDescriptor {
                name: "patch".into(),
                title: "Edit file".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            })),
        );
        exchange.observe_event(&started, 32)?;
        Ok(Self {
            tool_key,
            exchange,
            address,
        })
    }

    fn finish(&mut self, outcome: ToolOutcome, changes: ProviderChangeSet) -> Result<()> {
        let result = item_event(
            &self.address.turn,
            self.tool_key.item_id,
            ItemEvent::Completed(FinishedItem::FileChange(ToolSnapshot {
                outcome,
                changes,
                descriptor: None,
                output: None,
            })),
        );
        self.exchange.observe_event(&result, 36)?;
        Ok(())
    }

    fn save(&self, connection: &Connection, display_at_ms: i64, now_ms: i64) -> Result<i64> {
        let (_, tool, execution) = self
            .exchange
            .tool_history_record(&self.address)
            .context("fixture tool was not admitted")?;
        self.tool_key.save(
            connection,
            tool,
            execution,
            &self.exchange,
            display_at_ms,
            now_ms,
        )
    }
}
