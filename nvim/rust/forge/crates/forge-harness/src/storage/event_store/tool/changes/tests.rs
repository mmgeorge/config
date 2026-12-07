use forge_provider_api::{
    InspectableArguments, ItemId, ProviderChangeKind, ProviderFileChange, ToolDescriptor,
    ToolOutcome,
    turn::{TurnCompletionReason, TurnOutcome},
};

use super::*;
use crate::storage::{
    SqliteStore,
    event_store::{
        tool::{ToolFinish, ToolOpening},
        turn::{TurnFinish, TurnOwner},
    },
};

#[test]
fn reported_changes_keep_the_selected_patch_and_opening_visibility() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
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
        |row| row.get::<_, i64>(0),
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "exchange",
        turn_id: "turn",
    };
    turn.request(&transaction, 1)?;
    let tool = ToolOwner {
        turn,
        item_id: "file-change",
    };
    let tool_opened = tool.open(
        &transaction,
        2,
        &ToolOpening {
            native_item_id: ItemId::new("native-tool")?,
            kind: crate::turn::ToolKind::FileChange,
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
    let finish = turn.finish(
        &transaction,
        3,
        &TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    for (child, cutoff) in [("before", opening), ("after", finish)] {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'source', ?2)",
            params![child, cutoff],
        )?;
    }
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
    let (summary, first) = display(&transaction, tool, "after", tool_opened)?.unwrap();
    assert_eq!(
        summary,
        EditsSummary::Compared {
            files: 1,
            additions: 1,
            deletions: 1
        }
    );

    tool.changes(
        &transaction,
        5,
        &changes("@@ -1,2 +1,2 @@\n-before\n+incomplete patch"),
    )?;
    let (summary, malformed) = display(&transaction, tool, "after", tool_opened)?.unwrap();
    assert!(matches!(summary, EditsSummary::Unavailable { .. }));
    let (_, hidden) = display(&transaction, tool, "before", tool_opened)?.unwrap();
    transaction.commit()?;

    assert!(first.load(directory.path())?.contains("+first patch"));
    assert!(
        malformed
            .load(directory.path())?
            .contains("+incomplete patch")
    );
    assert!(hidden.load(directory.path()).is_err());
    Ok(())
}
