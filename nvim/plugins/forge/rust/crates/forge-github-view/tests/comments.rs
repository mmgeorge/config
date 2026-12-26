use forge_buffer::edit::{EditBudget, EditLimits, EditStore, RegionEdit};
use forge_buffer::identity::{DocumentId, EditSequence};
use forge_github::model::GithubRepositoryId;
use forge_github::pull_request::PullRequestTarget;
use forge_github_view::comments::*;

fn target() -> PullRequestTarget {
    PullRequestTarget {
        repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        number: 7,
        node_id: "PR_test".into(),
    }
}

fn stores() -> (CommentStore, EditStore) {
    let document = DocumentId("review".into());
    (
        CommentStore::new(document.clone(), target()).unwrap(),
        EditStore::new(document, EditLimits::default(), EditBudget::default()).unwrap(),
    )
}

fn remote(body: &str) -> RemoteComment {
    RemoteComment {
        identity: RemoteCommentIdentity {
            node_id: "COMMENT_test".into(),
            database_id: 123,
            url: "https://github.com/owner/repo/pull/7#issuecomment-123".into(),
        },
        viewer_did_author: true,
        body: body.into(),
    }
}

fn change(comments: &CommentStore, edits: &mut EditStore, comment: CommentId, body: &str) {
    let field = comments.body(edits, comment).unwrap();
    let edit = RegionEdit {
        document: edits.document_id().clone(),
        region: comments.record(comment).unwrap().region.clone(),
        base: field.revision,
        sequence: EditSequence(field.sequence.0 + 1),
        text: body.into(),
    };
    edits.prepare_capture(vec![edit], &[]).unwrap().commit();
}

#[test]
fn confirmed_comment_edit_keeps_identity_and_newer_native_text() {
    let (mut comments, mut edits) = stores();
    let (comment, _) = comments.merge(&mut edits, remote("published")).unwrap();
    change(&comments, &mut edits, comment, "submitted");
    let submitted = comments
        .save(&mut edits, comment, CommentSaveAction::Save)
        .unwrap();
    assert_eq!(submitted.as_deref(), Some("submitted"));
    change(&comments, &mut edits, comment, "newer");
    assert!(
        comments
            .save(&mut edits, comment, CommentSaveAction::Save)
            .is_err()
    );
    comments
        .complete_save(
            &mut edits,
            CommentSaveOutcome::Confirmed(remote("submitted")),
        )
        .unwrap();
    let body = comments.body(&edits, comment).unwrap();
    assert_eq!((body.text, body.baseline), ("newer", "submitted"));
    assert!(body.dirty);
    assert_eq!(
        comments.merge(&mut edits, remote("submitted")).unwrap().0,
        comment
    );
    assert!(
        comments
            .complete_save(&mut edits, CommentSaveOutcome::Rejected)
            .is_err()
    );
    let next = comments
        .save(&mut edits, comment, CommentSaveAction::Save)
        .unwrap();
    assert_eq!(next.as_deref(), Some("newer"));
}

#[test]
fn unknown_comment_edit_blocks_every_save_until_it_is_observed() {
    let (mut comments, mut edits) = stores();
    let (comment, _) = comments.merge(&mut edits, remote("published")).unwrap();
    change(&comments, &mut edits, comment, "submitted");
    comments
        .save(&mut edits, comment, CommentSaveAction::Save)
        .unwrap();
    comments
        .complete_save(&mut edits, CommentSaveOutcome::Uncertain)
        .unwrap();
    assert_eq!(comments.pending_save(), Some(comment));
    let mut foreign = remote("submitted");
    foreign.identity.node_id = "COMMENT_other".into();
    assert!(comments.reconcile_save(&mut edits, Some(foreign)).is_err());
    assert!(
        comments
            .save(&mut edits, comment, CommentSaveAction::Save)
            .is_err()
    );
    assert!(comments.body(&edits, comment).unwrap().uncertain);
    comments
        .reconcile_save(&mut edits, Some(remote("submitted")))
        .unwrap();
    assert!(
        comments
            .save(&mut edits, comment, CommentSaveAction::Save)
            .unwrap()
            .is_none()
    );
}
