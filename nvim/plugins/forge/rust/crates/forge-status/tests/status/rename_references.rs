use std::fs;

use forge_buffer::{block::BufferBlock, identity::DocumentId, patch::BufferSnapshot};
use forge_diff_view::view::DiffViewOptions;
use forge_git::test_support::{git, stage_and_commit};
use forge_status::{StatusAction, StatusSelection, StatusService, StatusSnapshot};
use tempfile::TempDir;

use super::{body, body_location, captured, file, fixture, input};

const BEFORE: &str =
    "function expiresAt(now: number) {\n  const lastPickup = now + 1\n  return lastPickup + 2\n}\n";
const AFTER: &str = "function expiresAt(now: number) {\n  const finalPickup = now + 1\n  return finalPickup + 2\n}\n";

#[tokio::test]
async fn toggling_references_repaints_the_loaded_file_both_ways() {
    let (_directory, service, mut snapshot, initial) = loaded_rename().await;
    assert_eq!(reference(&initial).metadata.gutter[0].chunk[4].text, " ");
    for (sequence, hide) in [(2, false), (3, true)] {
        let command = input(&snapshot, "order.ts", sequence, "toggle_rename_references");
        let [update]: [forge_status::StatusUpdate; 1] = service
            .change_diff_views(command, Vec::new())
            .await
            .unwrap()
            .try_into()
            .unwrap();
        assert_eq!(update.delta.diff_view.unwrap().hide_rename_references, hide);
        assert_eq!(update.body.len(), 1);
        snapshot = service.snapshot(&snapshot.document).await.unwrap();
        let current = body(&service, &snapshot, file(&snapshot, "order.ts", None)).await;
        let gutter = &reference(&current).metadata.gutter;
        assert_eq!(gutter[0].chunk[4].text, if hide { " " } else { "~" });
        let struck_name = gutter
            .iter()
            .flat_map(|mark| &mark.chunk)
            .any(|part| part.capture == "ForgeInlineRemovedText" && part.text.contains("last"));
        assert_eq!(struck_name, !hide);
    }
}

#[tokio::test]
async fn visual_stage_includes_the_neutral_reference_but_skips_the_neighbor() {
    let (directory, service, snapshot, loaded) = loaded_rename().await;
    assert_eq!(reference(&loaded).metadata.gutter[0].chunk[4].text, " ");
    let record = file(&snapshot, "order.ts", None);
    let target: Vec<_> = loaded
        .block
        .iter()
        .filter(|block| block.text.row(0).is_some_and(|row| row.contains("Pickup")))
        .map(|block| body_location(record, &loaded, block, 0))
        .collect();
    let command = captured(&snapshot, target[0].clone(), 2, "stage");
    let StatusAction::Accepted(_, ticket) = service
        .act(command, Some(StatusSelection { target }))
        .await
        .unwrap()
    else {
        panic!("expected a staged selection")
    };
    ticket.finish().await.unwrap();
    assert_eq!(
        git(directory.path(), &["show", ":order.ts"]),
        format!("{AFTER}const other = 1\n").as_bytes()
    );
}

/// Load a renamed local and a neighboring edit into the same Status body.
async fn loaded_rename() -> (TempDir, StatusService, StatusSnapshot, BufferSnapshot) {
    let (directory, service, _, _) = fixture().await;
    let path = directory.path().join("order.ts");
    fs::write(&path, format!("{BEFORE}const other = 1\n")).unwrap();
    stage_and_commit(directory.path(), &["order.ts"], "before");
    fs::write(path, format!("{AFTER}const other = 2\n")).unwrap();
    let options = DiffViewOptions {
        tree_sitter_diff: true,
        hide_rename_references: true,
        ..DiffViewOptions::default()
    };
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("rename".into()),
            directory.path().to_owned(),
            options,
        )
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "order.ts", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    (directory, service, snapshot, loaded)
}

/// Find the renamed use independently of its line number or display marker.
fn reference(body: &BufferSnapshot) -> &BufferBlock {
    body.block
        .iter()
        .find(|block| block.text.row(0) == Some("  return finalPickup + 2"))
        .unwrap()
}
