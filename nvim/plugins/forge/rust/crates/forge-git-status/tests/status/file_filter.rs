use forge_buffer::identity::{DocumentId, DocumentRevision};
use forge_diff_view::{
    source_filter::SourceFilters,
    view::{DiffPresentation, DiffViewOptions},
};
use forge_git::{revision::comparison::ComparisonRequest, test_support::stage};
use forge_git_status::protocol::CountTarget;

use super::{fixture, head_commit};

#[tokio::test]
async fn structural_filters_follow_view_toggles_before_demand() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    std::fs::write(
        root.join("order.ts"),
        "events.push({ orderId: id, warehouse: shipment.warehouse })\n",
    )
    .unwrap();
    forge_git::test_support::stage_and_commit(root, &["order.ts"], "before");
    std::fs::write(
        root.join("order.ts"),
        "events.push({\n  orderId: id,\n  warehouse: shipment.warehouse,\n  trackingNumber,\n})\n",
    )
    .unwrap();
    let id = DocumentId("structural-file".into());
    let mut snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    let file = snapshot
        .file
        .iter()
        .find(|file| file.path == "order.ts")
        .unwrap();
    let target = CountTarget {
        id: file.id,
        generation: file.generation,
    };
    for sequence in 1..=2 {
        service
            .change_diff_views(
                super::input(&snapshot, "order.ts", sequence, "toggle_tree_sitter_diff"),
                vec![],
            )
            .await
            .unwrap();
        snapshot = service.snapshot(&id).await.unwrap();
        let structural = sequence == 2;
        assert_eq!(snapshot.diff_view.tree_sitter_diff, structural);
        for mask in 1..8 {
            let filters = SourceFilters {
                adds: mask & 1 != 0,
                deletes: mask & 2 != 0,
                modified: mask & 4 != 0,
                comments: mask & 1 != 0,
                types: mask & 2 != 0,
                ..Default::default()
            };
            let result = service
                .filter_files(&id, snapshot.revision, vec![target], filters)
                .await
                .unwrap();
            assert!(result[0].diagnostic.is_none());
            assert_eq!(
                result[0].matches,
                !filters.adds || (!structural && !filters.deletes),
                "{structural} {filters:?}"
            );
        }
    }
    assert_eq!(
        service
            .body_snapshot(&id, target.id, target.generation)
            .await
            .unwrap()
            .state,
        forge_git_status::BodyState::Deferred
    );
}

#[tokio::test]
async fn paired_rows_determine_collapsed_membership_for_all_filters() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    std::fs::write(root.join("quota.txt"), "quota = 4\n").unwrap();
    forge_git::test_support::stage_and_commit(root, &["quota.txt"], "quota");
    std::fs::write(root.join("quota.txt"), "quota = 100\n").unwrap();
    let id = DocumentId("paired-file".into());
    let snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    let file = snapshot
        .file
        .iter()
        .find(|file| file.path == "quota.txt")
        .unwrap();
    let target = CountTarget {
        id: file.id,
        generation: file.generation,
    };
    for mask in 1..8 {
        let filters = SourceFilters {
            adds: mask & 1 != 0,
            deletes: mask & 2 != 0,
            modified: mask & 4 != 0,
            ..Default::default()
        };
        let result = service
            .filter_files(&id, snapshot.revision, vec![target], filters)
            .await
            .unwrap();
        assert!(result[0].diagnostic.is_none());
        assert_eq!(result[0].matches, !filters.modified, "{filters:?}");
    }
    let body = service
        .body_snapshot(&id, target.id, target.generation)
        .await
        .unwrap();
    assert_eq!(body.state, forge_git_status::BodyState::Deferred);
}

#[tokio::test]
async fn full_file_filter_hides_replacements_without_demanding_bodies() {
    let (temp, service, _, _) = fixture().await;
    let id = DocumentId("full-file-filter".into());
    let snapshot = service
        .open(id.clone(), temp.path().to_owned())
        .await
        .unwrap();
    let file = &snapshot.file[0];
    let target = CountTarget {
        id: file.id,
        generation: file.generation,
    };
    let filters = SourceFilters {
        adds: true,
        deletes: true,
        ..Default::default()
    };
    let matches = service
        .filter_files(&id, snapshot.revision, vec![target], filters)
        .await
        .unwrap();
    assert!(!matches[0].matches, "{matches:?}");
    let body = service
        .body_snapshot(&id, target.id, target.generation)
        .await
        .unwrap();
    assert_eq!(body.state, forge_git_status::BodyState::Deferred);
    assert!(body.snapshot.is_none());
}

#[tokio::test]
async fn branch_file_filter_reads_saved_file_and_distinguishes_binary_notices() {
    let (temp, service, _, _) = fixture().await;
    let root = temp.path();
    std::fs::write(root.join("added.txt"), b"\0staged").unwrap();
    std::fs::write(root.join("opaque"), b"\0binary").unwrap();
    stage(root, &["added.txt", "opaque"]);
    std::fs::write(root.join("added.txt"), b"worktree-only\n").unwrap();
    let id = DocumentId("index-file-filter".into());
    let request = ComparisonRequest {
        reference: head_commit(root).to_string(),
        head: None,
        worktree: true,
        path: None,
    };
    let snapshot = service
        .open_comparison(
            id.clone(),
            root.to_owned(),
            request,
            DiffViewOptions::default(),
        )
        .await
        .unwrap();
    let targets = ["added.txt", "opaque"].map(|path| {
        let file = snapshot.file.iter().find(|file| file.path == path).unwrap();
        CountTarget {
            id: file.id,
            generation: file.generation,
        }
    });
    let filters = SourceFilters {
        adds: true,
        ..Default::default()
    };
    let matches = service
        .filter_files(&id, snapshot.revision, targets.to_vec(), filters)
        .await
        .unwrap();
    assert!(!matches[0].matches, "{matches:?}");
    assert!(
        matches[1].matches && matches[1].diagnostic.is_none(),
        "{matches:?}"
    );
}

#[tokio::test]
async fn semantic_file_filter_drops_a_declaration_when_its_only_edit_is_hidden() {
    let (temp, service, _, _) = fixture().await;
    let root = temp.path();
    let path = root.join("code.ts");
    std::fs::write(&path, "export function run() {\n}\n").unwrap();
    forge_git::test_support::stage_and_commit(root, &["code.ts"], "declaration");
    std::fs::write(&path, "export function run() {\n  console.log(1);\n}\n").unwrap();
    stage(root, &["code.ts"]);
    let id = DocumentId("semantic-file-filter".into());
    let request = ComparisonRequest {
        reference: head_commit(root).to_string(),
        head: None,
        worktree: true,
        path: Some(forge_git::RepositoryPath::new(b"code.ts".to_vec()).unwrap()),
    };
    let options = DiffViewOptions {
        presentation: DiffPresentation::Semantic,
        ..Default::default()
    };
    let snapshot = service
        .open_comparison(id.clone(), root.to_owned(), request, options)
        .await
        .unwrap();
    let file = &snapshot.file[0];
    let target = CountTarget {
        id: file.id,
        generation: file.generation,
    };
    let filters = SourceFilters {
        adds: true,
        deletes: true,
        ..Default::default()
    };
    let matches = service
        .filter_files(&id, snapshot.revision, vec![target], filters)
        .await
        .unwrap();
    assert!(
        !matches[0].matches && matches[0].diagnostic.is_none(),
        "{matches:?}"
    );
}

#[tokio::test]
async fn file_filter_rejects_stale_revisions_and_default_import_hiding_alone() {
    let (temp, service, _, _) = fixture().await;
    let id = DocumentId("stale-file-filter".into());
    let snapshot = service
        .open(id.clone(), temp.path().to_owned())
        .await
        .unwrap();
    let filters = SourceFilters {
        adds: true,
        ..Default::default()
    };
    let stale = DocumentRevision(snapshot.revision.0 + 1);
    let error = service
        .filter_files(&id, stale, vec![], filters)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("stale status revision"));
    let filters = SourceFilters {
        imports: true,
        ..Default::default()
    };
    let error = service
        .filter_files(&id, snapshot.revision, vec![], filters)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("active source filter"));
}

#[tokio::test]
async fn file_filter_keeps_a_worktree_file_when_the_captured_source_changes() {
    let (temp, service, _, _) = fixture().await;
    let id = DocumentId("worktree-file-filter".into());
    let snapshot = service
        .open(id.clone(), temp.path().to_owned())
        .await
        .unwrap();
    let file = &snapshot.file[0];
    let target = CountTarget {
        id: file.id,
        generation: file.generation,
    };
    std::fs::write(temp.path().join("sample.txt"), "a different length\n").unwrap();
    let filters = SourceFilters {
        adds: true,
        deletes: true,
        ..Default::default()
    };
    let result = service
        .filter_files(&id, snapshot.revision, vec![target], filters)
        .await;
    match result {
        Ok(matches) => assert!(
            matches[0].matches && matches[0].diagnostic.is_some(),
            "{matches:?}"
        ),
        Err(error) => assert!(error.to_string().contains("superseded"), "{error:#}"),
    }
}

#[tokio::test]
async fn full_file_filter_hides_whole_comments_but_keeps_code_with_trailing_comments() {
    let (temp, service, _, _) = fixture().await;
    let root = temp.path();
    std::fs::write(root.join("comment.ts"), "// just a comment\n").unwrap();
    std::fs::write(root.join("code.ts"), "const value = 1; // trailing\n").unwrap();
    stage(root, &["comment.ts", "code.ts"]);
    let id = DocumentId("comment-file-filter".into());
    let snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    let targets = ["comment.ts", "code.ts"].map(|path| {
        let file = snapshot.file.iter().find(|file| file.path == path).unwrap();
        CountTarget {
            id: file.id,
            generation: file.generation,
        }
    });
    let filters = SourceFilters {
        comments: true,
        ..Default::default()
    };
    let matches = service
        .filter_files(&id, snapshot.revision, targets.to_vec(), filters)
        .await
        .unwrap();
    assert!(
        !matches[0].matches && matches[0].diagnostic.is_none(),
        "{matches:?}"
    );
    assert!(
        matches[1].matches && matches[1].diagnostic.is_none(),
        "{matches:?}"
    );
}
