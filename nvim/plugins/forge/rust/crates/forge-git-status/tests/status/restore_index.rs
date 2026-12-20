use std::{fs, path::Path};

use forge_buffer::identity::DocumentId;
use forge_git::{
    RepositoryPath,
    revision::comparison::ComparisonRequest,
    test_support::{git, head_commit, stage, stage_and_commit, stage_conflict},
};
use forge_git_status::{
    StatusLocation, StatusSection, StatusSelection, StatusService, StatusSnapshot,
};
use gix::{ObjectId, bstr::ByteSlice};

use super::{body_location, captured, file, fixture, input};

#[tokio::test]
async fn committed_restore_changes_only_the_saved_working_file() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let base = head_commit(root);
    stage_and_commit(root, &["sample.txt"], "branch change");
    let branch = head_commit(root);
    let staged = fs::read(root.join(".git/index")).unwrap();
    let review = open_review(&service, root, base, None).await;

    let restored = service
        .restore_branch_index(
            input(&review, "sample.txt", 1, "restore_branch_index"),
            None,
        )
        .await
        .unwrap();

    assert!(restored.file.is_empty());
    assert_eq!(fs::read(root.join(".git/index")).unwrap(), staged);
    assert_eq!(indexed_sample(root), b"new\n");
    assert_eq!(head_commit(root), branch);
    assert_eq!(fs::read(root.join("sample.txt")).unwrap(), b"old\n");
}

#[tokio::test]
async fn staged_restore_discards_worktree_edit_and_preserves_resolve_undo() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let base = head_commit(root);
    stage_conflict(root, "sample.txt", b"old\n", b"ours\n", b"theirs\n");
    git(root, &["add", "--", "sample.txt"]);
    let recorded = git(root, &["ls-files", "--resolve-undo", "-z"]);
    assert!(!recorded.is_empty());
    let path = RepositoryPath::new(b"sample.txt".to_vec()).unwrap();
    let review = open_review(&service, root, base, Some(path)).await;

    let restored = service
        .restore_branch_index(
            input(&review, "sample.txt", 1, "restore_branch_index"),
            None,
        )
        .await
        .unwrap();

    assert!(restored.file.is_empty());
    assert_ne!(indexed_sample(root), b"old\n");
    assert_eq!(git(root, &["ls-files", "--resolve-undo", "-z"]), recorded);
    assert_eq!(head_commit(root), base);
    assert_eq!(fs::read(root.join("sample.txt")).unwrap(), b"old\n");
}

#[tokio::test]
async fn hunk_restore_refuses_overlapping_worktree_edit() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    stage(root, &["sample.txt"]);
    let review = open_review(&service, root, head_commit(root), None).await;
    let selected = changed_line(&service, &review, StatusSection::Unstaged, 1, "new").await;
    fs::write(root.join("sample.txt"), b"unstaged\n").unwrap();

    let error = service
        .restore_branch_index(captured(&review, selected, 2, "restore_branch_index"), None)
        .await
        .unwrap_err();

    assert!(format!("{error:#}").contains("working file changed"));
    assert_eq!(indexed_sample(root), b"new\n");
    assert_eq!(fs::read(root.join("sample.txt")).unwrap(), b"unstaged\n");
}

#[tokio::test]
async fn visual_restore_preserves_unrelated_unstaged_edits_to_the_same_file() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    stage(root, &["sample.txt"]);
    fs::write(root.join("sample.txt"), b"new\nunstaged\n").unwrap();
    let review = open_review(&service, root, head_commit(root), None).await;
    let selected = changed_line(&service, &review, StatusSection::Unstaged, 1, "new").await;

    service
        .restore_branch_index(
            captured(&review, selected.clone(), 2, "restore_branch_index"),
            Some(StatusSelection {
                target: vec![selected],
            }),
        )
        .await
        .unwrap();

    assert_eq!(indexed_sample(root), b"new\n");
    assert_eq!(
        fs::read(root.join("sample.txt")).unwrap(),
        b"unstaged\n"
    );
}

#[tokio::test]
async fn visual_restore_of_viewed_line_preserves_the_real_index() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    fs::write(root.join("sample.txt"), b"first\nold\nsecond\n").unwrap();
    stage(root, &["sample.txt"]);
    let review = open_review(&service, root, head_commit(root), None).await;
    let first = changed_line(&service, &review, StatusSection::Unstaged, 1, "first").await;
    service
        .review(
            captured(&review, first.clone(), 2, "viewed"),
            Some(StatusSelection {
                target: vec![first],
            }),
        )
        .await
        .unwrap();
    let reviewed = service.snapshot(&review.document).await.unwrap();
    let viewed = changed_line(&service, &reviewed, StatusSection::Staged, 3, "first").await;

    service
        .restore_branch_index(
            captured(&reviewed, viewed.clone(), 4, "restore_branch_index"),
            Some(StatusSelection {
                target: vec![viewed],
            }),
        )
        .await
        .unwrap();

    assert_eq!(indexed_sample(root), b"first\nold\nsecond\n");
    assert_eq!(
        fs::read(root.join("sample.txt")).unwrap(),
        b"old\nsecond\n"
    );
}

#[tokio::test]
async fn restore_rejects_an_index_entry_changed_after_capture() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    stage(root, &["sample.txt"]);
    let review = open_review(&service, root, head_commit(root), None).await;
    fs::write(root.join("sample.txt"), b"newer\n").unwrap();
    stage(root, &["sample.txt"]);

    let error = service
        .restore_branch_index(
            input(&review, "sample.txt", 1, "restore_branch_index"),
            None,
        )
        .await
        .unwrap_err();

    assert!(format!("{error:#}").contains("working file changed"));
    assert_eq!(indexed_sample(root), b"newer\n");
}

#[tokio::test]
async fn historical_comparison_to_head_cannot_discard() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let base = head_commit(root);
    stage_and_commit(root, &["sample.txt"], "branch change");
    let review = service
        .open_comparison(
            DocumentId("historical".into()),
            root.to_owned(),
            ComparisonRequest {
                reference: base.to_string(),
                head: Some("HEAD".into()),
                worktree: false,
                path: None,
            },
            Default::default(),
        )
        .await
        .unwrap();
    let error = service
        .restore_branch_index(input(&review, "sample.txt", 1, "restore_branch_index"), None)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("current checkout"));
    assert_eq!(indexed_sample(root), b"new\n");
    assert_eq!(fs::read(root.join("sample.txt")).unwrap(), b"new\n");
}

async fn open_review(
    service: &StatusService,
    root: &Path,
    base: ObjectId,
    path: Option<RepositoryPath>,
) -> StatusSnapshot {
    service
        .open_comparison(
            DocumentId("index-restore".into()),
            root.to_owned(),
            ComparisonRequest {
                reference: base.to_string(),
                head: None,
                worktree: true,
                path,
            },
            Default::default(),
        )
        .await
        .unwrap()
}

async fn changed_line(
    service: &StatusService,
    snapshot: &StatusSnapshot,
    section: StatusSection,
    sequence: u64,
    text: &str,
) -> StatusLocation {
    let file = file(snapshot, "sample.txt", Some(section));
    let body = service
        .demand(captured(
            snapshot,
            StatusLocation::File { id: file.id },
            sequence,
            "demand",
        ))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    body.block
        .iter()
        .find_map(|block| {
            let row = block
                .text
                .wire_rows()
                .into_iter()
                .position(|row| row.ends_with(text))?;
            Some(body_location(file, &body, block, row))
        })
        .unwrap()
}

fn indexed_sample(root: &Path) -> Vec<u8> {
    let repository = gix::open(root).unwrap();
    let index = repository.open_index().unwrap();
    let id = index.entry_by_path(b"sample.txt".as_bstr()).unwrap().id;
    repository.find_blob(id).unwrap().data.clone()
}
