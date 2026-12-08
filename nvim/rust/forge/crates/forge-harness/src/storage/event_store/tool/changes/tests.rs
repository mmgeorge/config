use forge_provider_api::{
    InspectableArguments, ItemId, ProviderChangeKind, ProviderFileChange, ToolDescriptor,
    ToolOutcome,
};

use super::*;
use crate::storage::{
    SqliteStore,
    event_store::{
        activity::{self, FileChangeCount},
        tool::{ToolFinish, ToolOpening},
        turn::TurnOwner,
    },
};

#[test]
fn reported_changes_keep_the_selected_patch_and_opening_visibility() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', 0, 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 0, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'codex', 1, 0);
         INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
         VALUES ('source', 1, 1, 'turn_requested', 0);",
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let tool = ToolOwner {
        turn,
        item_id: "file-change",
    };
    tool.open(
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
    let saved = activity::tool(&transaction, 1, "native-tool")?.context("missing saved tool")?;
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
    let first = IndexedFileChanges::saved_tool("source", &first_changes.stream_id);

    tool.changes(
        &transaction,
        5,
        &changes("@@ -1,2 +1,2 @@\n-before\n+incomplete patch"),
    )?;
    let malformed = activity::visible_local_tool_by_id(&transaction, "source", saved.id)?
        .and_then(|tool| tool.file_changes)
        .context("missing malformed saved patch")?;
    assert!(malformed.count.is_none());
    let malformed = IndexedFileChanges::saved_tool("source", &malformed.stream_id);
    assert!(activity::visible_local_tool_by_id(&transaction, "foreign", saved.id)?.is_none());
    transaction.execute(
        "UPDATE exchange SET history_disposition = 1 WHERE id = 1",
        [],
    )?;
    assert!(activity::visible_local_tool_by_id(&transaction, "source", saved.id)?.is_none());
    transaction.commit()?;

    assert!(first.load(directory.path())?.contains("+first patch"));
    assert!(
        malformed
            .load(directory.path())?
            .contains("+incomplete patch")
    );
    Ok(())
}
