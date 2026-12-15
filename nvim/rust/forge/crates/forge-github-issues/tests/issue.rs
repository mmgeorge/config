use forge_buffer::identity::{EditSequence, RegionId, RegionRevision};
use forge_buffer::{
    edit::{EditBudget, RegionEdit, SaveOutcome},
    identity::DocumentId,
    width::WidthProfile,
};
use forge_github::{
    header::{HeaderEdit, HeaderValues},
    issue_store::IssueStore,
    recovery::RecoveryPhase,
    review_mutation::{GithubReviewWriteRemote, ReviewMutation, ReviewMutationRequest},
    service::GithubService,
};
use forge_github::{
    metadata::RepositoryUsers, model::*, pull_request::*, remote::*,
    review_mutation::ReviewMutationOutcome,
};
use forge_github_issues::{
    issue::{IssueDocument, IssueEditResult},
    issue_service::IssueDocumentService,
};
use std::{future::Future, sync::Arc};
use std::{
    pin::Pin,
    sync::atomic::{AtomicUsize, Ordering},
    time::Duration,
};
struct Remote {
    writes: AtomicUsize,
}
impl GithubRemote for Remote {
    fn read_actor(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RemoteActor, RemoteFailure>> + Send + '_>> {
        Box::pin(async {
            Ok(RemoteActor {
                login: "actor".into(),
                node_id: "ACTOR".into(),
            })
        })
    }
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
        _: bool,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteFailure>> + Send + '_>> {
        unimplemented!()
    }
    fn mutate_pull_request(
        &self,
        _: PullRequestTarget,
        _: PullRequestMutation,
    ) -> Pin<Box<dyn Future<Output = PullRequestMutationOutcome> + Send + '_>> {
        unimplemented!()
    }
    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteFailure>> + Send + '_>> {
        unimplemented!()
    }
    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteFailure>> + Send + '_>> {
        unimplemented!()
    }
    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteFailure>> + Send + '_>> {
        Box::pin(async { Ok(detail()) })
    }
}
fn detail() -> IssueDetail {
    IssueDetail {
        kind: "issue".into(),
        node_id: "ISSUE_7".into(),
        repo: "owner/repo".into(),
        number: 7,
        title: "Original title".into(),
        body: "exact\r\nbody\n".into(),
        url: "https://github.com/owner/repo/issues/7".into(),
        state: "OPEN".into(),
        author: "author".into(),
        created_at: "2026-09-07T00:00:00Z".into(),
        updated_at: "2026-09-07T00:00:00Z".into(),
        labels: vec!["bug".into()],
        assignees: vec!["keep".into(), "remove".into()],
        milestone: String::new(),
        projects: Vec::new(),
        comments_count: 0,
        comments: Vec::new(),
        subscription: "subscribed".into(),
        is_draft: false,
    }
}
impl GithubReviewWriteRemote for Remote {
    fn read_review_write_result(
        &self,
        _: ReviewMutationRequest,
        _: u64,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::remote::ReviewReceipt, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        unimplemented!()
    }
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteFailure>> + Send + '_>> {
        Box::pin(async move {
            request.validate().unwrap();
            Ok(())
        })
    }
    fn mutate_review(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = ReviewMutationOutcome> + Send + '_>> {
        Box::pin(async move {
            assert_eq!(request.parent_node_id.as_deref(), Some("ISSUE_7"));
            self.writes.fetch_add(1, Ordering::SeqCst);
            ReviewMutationOutcome::OutcomeUnknown(RemoteFailure {
                source: None,
                kind: RemoteFailureKind::Transport,
                message: "connection lost after dispatch".into(),
            })
        })
    }
}
fn edit(id: &DocumentId, base: u64, sequence: u64, text: &str) -> RegionEdit {
    RegionEdit {
        document: id.clone(),
        region: RegionId("body".into()),
        base: RegionRevision(base),
        sequence: EditSequence(sequence),
        text: text.into(),
    }
}

/// Exercise the same issue in an editor and a picker with independent layouts.
#[tokio::test]
async fn issue_preview_uses_cached_conversation_without_replacing_open_editor() {
    let directory = tempfile::tempdir().unwrap();
    let database = directory.path().join("issues.redb");
    let store = IssueStore::new(database, "owner/repo", Duration::from_secs(1)).unwrap();
    let repository = GithubRepositoryId::new("github.com", "owner", "repo").unwrap();
    let remote = Arc::new(Remote {
        writes: AtomicUsize::new(0),
    });
    let service =
        IssueDocumentService::new(GithubService::default(), EditBudget::default(), analysis());
    let editor = DocumentId("issue-editor".into());
    let opened = service
        .open(
            editor.clone(),
            store.clone(),
            repository.clone(),
            7,
            remote.clone(),
        )
        .await
        .unwrap();
    let updated_at = cache_conversation(&store);
    let preview = service
        .preview(
            DocumentId("issue-picker".into()),
            store,
            IssueDetailRequest {
                repository,
                number: 7,
            },
            Some(updated_at),
            WidthProfile {
                columns: 40,
                ..WidthProfile::default()
            },
            remote,
        )
        .await
        .unwrap();
    assert_eq!(
        service.snapshot(&editor).await.unwrap().snapshot,
        opened.snapshot
    );
    assert!(service.close_collected(&editor).await);
    forge_test_support::protocol::assert_matches_recording("issue-preview.json", &preview);
}

/// Add a newer cache entry while the editor still owns its original snapshot.
fn cache_conversation(store: &IssueStore) -> String {
    let mut item = detail();
    item.updated_at = "2026-09-08T00:00:00Z".into();
    item.comments_count = 1;
    item.comments.push(ConversationComment {
        body: "See **the follow-up** for details about this change.".into(),
        author: "reviewer".into(),
        created_at: item.updated_at.clone(),
        updated_at: item.updated_at.clone(),
        url: "https://github.com/owner/repo/issues/7#issuecomment-1".into(),
    });
    let updated_at = item.updated_at.clone();
    let record = DetailRecord {
        repo: item.repo.clone(),
        number: item.number,
        fetched_at: 1_788_825_600,
        item,
    };
    store.upsert_detail(7, record).unwrap();
    updated_at
}

#[tokio::test]
async fn unknown_issue_save_survives_restart_and_requires_explicit_nonreplay_recovery() {
    let directory = tempfile::tempdir().unwrap();
    let recovery_directory = directory.path().join("forge/recovery/github/v1");
    let database = directory.path().join("issues.redb");
    let repository = GithubRepositoryId::new("github.com", "owner", "repo").unwrap();
    let remote = Arc::new(Remote {
        writes: AtomicUsize::new(0),
    });
    let github = GithubService::default();
    github
        .configure_recovery(recovery_directory.clone())
        .unwrap();
    let service = IssueDocumentService::new(github, EditBudget::default(), analysis());
    let id = DocumentId("issue-restart-recovery".into());
    service
        .open(
            id.clone(),
            IssueStore::new(database.clone(), "owner/repo", Duration::from_secs(1)).unwrap(),
            repository.clone(),
            7,
            remote.clone(),
        )
        .await
        .unwrap();
    service
        .edit(edit(&id, 0, 1, "captured before restart"))
        .await
        .unwrap();
    let saved = service.save(&id, vec![]).await.unwrap();
    let operation_id = saved
        .recovery
        .as_ref()
        .unwrap()
        .capture
        .operation_id
        .clone();
    assert!(matches!(
        saved.recovery.as_ref().unwrap().state,
        RecoveryPhase::OutcomeUnknown { .. }
    ));
    assert_eq!(remote.writes.load(Ordering::SeqCst), 1);
    assert!(service.close_collected(&id).await);

    let restarted_github = GithubService::default();
    restarted_github
        .configure_recovery(recovery_directory)
        .unwrap();
    let restarted = IssueDocumentService::new(restarted_github, EditBudget::default(), analysis());
    let reopened = restarted
        .open(
            id.clone(),
            IssueStore::new(database, "owner/repo", Duration::from_secs(1)).unwrap(),
            repository,
            7,
            remote.clone(),
        )
        .await
        .unwrap();
    assert!(matches!(
        reopened.recovery.as_ref().unwrap().state,
        RecoveryPhase::OutcomeUnknown { .. }
    ));
    assert!(reopened.fields.iter().any(|field| field.uncertain));
    assert!(restarted.save(&id, vec![]).await.is_err());
    assert_eq!(remote.writes.load(Ordering::SeqCst), 1);

    let resolved = restarted
        .resolve(
            &id,
            operation_id,
            forge_github::review_mutation::RecoveryResolution::CloseUnknown,
        )
        .await
        .unwrap();
    assert!(resolved.fresh_required);
    assert!(matches!(
        resolved.recovery.as_ref().unwrap().state,
        RecoveryPhase::UserClosedUnknown { .. }
    ));
    assert_eq!(remote.writes.load(Ordering::SeqCst), 1);
    assert!(restarted.save(&id, vec![]).await.is_err());
    assert!(restarted.close_collected(&id).await);
}

fn analysis() -> Arc<forge_syntax::workers::AnalysisPool> {
    Arc::new(forge_syntax::workers::AnalysisPool::new(
        forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 8,
        },
    ))
}

fn issue_document() -> IssueDocument {
    IssueDocument::new(
        DocumentId("issue-document".into()),
        GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        "ISSUE_7".into(),
        detail(),
        EditBudget::default(),
    )
    .unwrap()
}

fn edit_document(
    document: &mut IssueDocument,
    region: &str,
    base: u64,
    sequence: u64,
    text: &str,
) -> IssueEditResult {
    document
        .edit(RegionEdit {
            document: DocumentId("issue-document".into()),
            region: RegionId(region.into()),
            base: RegionRevision(base),
            sequence: EditSequence(sequence),
            text: text.into(),
        })
        .unwrap()
}

#[test]
fn native_issue_save_captures_exact_body_and_assignee_baseline_for_delta() {
    let mut document = issue_document();
    let initial = document.snapshot();
    assert_eq!(
        initial
            .block
            .iter()
            .find(|block| block.id.0 == "region:body")
            .unwrap()
            .text
            .wire_rows(),
        vec!["exact\r", "body", ""]
    );
    edit_document(&mut document, "title", 0, 1, "Captured title");
    edit_document(&mut document, "assignees", 0, 1, "@keep @added");
    let authored = "**Captured** [link](https://example.com)\r\n";
    edit_document(&mut document, "body", 0, 1, authored);
    let ReviewMutation::HeaderEdit { edit } = document.begin_save().unwrap().unwrap() else {
        panic!("expected issue header capture")
    };
    let observed = HeaderValues {
        title: "Original title".into(),
        body: "exact\r\nbody\n".into(),
        status: "Open".into(),
        assignees: "@keep, @remove, @later".into(),
        labels: "bug".into(),
        milestone: String::new(),
        base: String::new(),
    };
    let mut expected = HeaderEdit::issue();
    expected
        .set("title", &observed.title, "Captured title")
        .unwrap();
    expected
        .set("assignees", &observed.assignees, "keep, later, added")
        .unwrap();
    expected.set("body", &observed.body, authored).unwrap();
    assert_eq!(edit.pending(&observed).unwrap(), expected);
}

#[test]
fn confirming_an_older_save_preserves_newer_typing_and_metadata() {
    let mut document = issue_document();
    let initial = document.snapshot();
    let metadata = initial
        .block
        .iter()
        .find(|block| block.id.0 == "issue:metadata")
        .unwrap()
        .clone();
    edit_document(&mut document, "title", 0, 1, "Captured title");
    edit_document(&mut document, "assignees", 0, 1, "@keep @added");
    let authored = "**Captured** [link](https://example.com)\r\n";
    edit_document(&mut document, "body", 0, 1, authored);
    document.begin_save().unwrap().unwrap();
    edit_document(&mut document, "title", 1, 2, "Newer title");
    let newer = "**Newer** [link](https://example.com/new)\n";
    edit_document(&mut document, "body", 1, 2, newer);
    document.complete_save(SaveOutcome::Confirmed).unwrap();
    let field = document.fields().unwrap();
    let dirty = |name: &str| {
        field
            .iter()
            .find(|item| item.region.0 == name)
            .unwrap()
            .dirty
    };
    assert!(dirty("title"));
    assert!(!dirty("assignees"));
    assert!(dirty("body"));
    let snapshot = document.snapshot();
    assert_eq!(
        snapshot
            .block
            .iter()
            .find(|block| block.id.0 == "issue:metadata")
            .unwrap(),
        &metadata
    );
    assert_eq!(
        snapshot
            .block
            .iter()
            .find(|block| block.id.0 == "region:body")
            .unwrap()
            .text
            .wire_rows(),
        newer.split('\n').collect::<Vec<_>>()
    );
}

/// A single invalid scalar must leave every captured revision available for correction.
#[test]
fn invalid_issue_status_rejects_the_entire_capture() {
    let mut document = issue_document();
    let original = document.snapshot();
    let id = DocumentId("issue-document".into());
    let title = RegionEdit {
        region: RegionId("title".into()),
        ..edit(&id, 0, 1, "New title")
    };
    let status = RegionEdit {
        region: RegionId("status".into()),
        ..edit(&id, 0, 2, "Merged")
    };
    assert!(document.capture_draft(vec![title, status]).is_err());
    assert_eq!(document.snapshot(), original);
    assert!(document.begin_save().unwrap().is_none());
}

/// A new field missing in a draft takes its remote value, preserving older unsaved work.
#[test]
fn three_field_issue_draft_restores_over_current_metadata() {
    let mut earlier = issue_document();
    edit_document(&mut earlier, "title", 0, 1, "Unsaved title");
    let mut payload = earlier.draft_payload().unwrap();
    payload
        .issue_document
        .as_mut()
        .unwrap()
        .field
        .retain(|name, _| matches!(name.as_str(), "title" | "body" | "assignees"));

    let mut current = issue_document();
    current.restore_draft(&payload).unwrap();
    let snapshot = current.snapshot();
    for (id, text) in [
        ("region:title", "Unsaved title"),
        ("region:status", "Open"),
        ("region:labels", "bug"),
        ("region:milestone", ""),
    ] {
        let row = snapshot
            .block
            .iter()
            .find(|block| block.id.0 == id)
            .unwrap();
        assert_eq!(row.text.wire_rows(), vec![text]);
        assert_eq!(row.metadata.gutter.len(), 1);
        assert_eq!(row.metadata.editable_region.len(), 1);
    }
}

/// Keep a newer local label change while settling a captured header after restart.
#[test]
fn header_recovery_confirms_only_submitted_versions() {
    let mut document = issue_document();
    for (name, text) in [
        ("title", "Fix"),
        ("status", "Closed"),
        ("assignees", ""),
        ("labels", "\"docs, examples\", bug"),
        ("milestone", "v1"),
        ("body", "New body"),
    ] {
        edit_document(&mut document, name, 0, 1, text);
    }
    assert!(document.begin_save().unwrap().is_some());
    edit_document(&mut document, "labels", 1, 2, "editor");
    document.complete_save(SaveOutcome::Uncertain).unwrap();

    let mut reopened = issue_document();
    reopened
        .restore_draft(&document.draft_payload().unwrap())
        .unwrap();
    assert!(
        reopened
            .fields()
            .unwrap()
            .iter()
            .all(|field| field.uncertain)
    );
    assert!(reopened.begin_save().is_err());
    reopened.recover_save(SaveOutcome::Confirmed).unwrap();
    let mut expected = HeaderEdit::issue();
    expected
        .set("labels", "\"docs, examples\", bug", "editor")
        .unwrap();
    assert_eq!(
        reopened.begin_save().unwrap(),
        Some(ReviewMutation::HeaderEdit { edit: expected })
    );
}

/// Reordering a set or changing its spelling must not dispatch a mutation.
#[test]
fn equivalent_issue_header_edits_are_clean_after_write() {
    let mut document = issue_document();
    edit_document(&mut document, "labels", 0, 1, "BUG");
    edit_document(&mut document, "assignees", 0, 1, "remove @KEEP");
    edit_document(&mut document, "status", 0, 1, "open");
    assert!(document.begin_save().unwrap().is_none());
    assert!(document.fields().unwrap().iter().all(|field| !field.dirty));
}
