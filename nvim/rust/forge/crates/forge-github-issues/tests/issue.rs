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
#[derive(Default)]
struct Remote {
    with_comment: bool,
    writes: AtomicUsize,
    header_writes: std::sync::Mutex<Vec<HeaderEdit>>,
    reads: AtomicUsize,
    reply: Option<SaveOutcome>,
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
        self.reads.fetch_add(1, Ordering::SeqCst);
        Box::pin(async move {
            Ok(if self.with_comment {
                conversation()
            } else {
                detail()
            })
        })
    }
}
fn detail() -> IssueDetail {
    IssueDetail {
        body_edited: false,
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
            if let ReviewMutation::HeaderEdit { edit } = &request.mutation
                && self.reply == Some(SaveOutcome::Confirmed)
            {
                self.header_writes.lock().unwrap().push(edit.clone());
                return ReviewMutationOutcome::Confirmed(ReviewReceipt::Empty);
            }
            if let Some(outcome) = self.reply {
                let body = match request.mutation {
                    ReviewMutation::ConversationCreate { body } if !self.with_comment => body,
                    ReviewMutation::ConversationEdit {
                        comment_id: 42,
                        body,
                    } if self.with_comment => body,
                    _ => panic!("unexpected comment operation"),
                };
                assert_eq!(body, "first\n\nsecond\n");
                match outcome {
                    SaveOutcome::Confirmed => {
                        return ReviewMutationOutcome::Confirmed(ReviewReceipt::comment(
                            forge_github::recovery::ConfirmedComment {
                                id: 42,
                                node_id: "COMMENT_42".into(),
                                body,
                                html_url: "https://github.com/owner/repo/issues/7#issuecomment-42"
                                    .into(),
                            },
                            "ACTOR".into(),
                        ));
                    }
                    SaveOutcome::Rejected => {
                        return ReviewMutationOutcome::Rejected(RemoteFailure {
                            source: None,
                            kind: RemoteFailureKind::Unauthorized,
                            message: "comments locked".into(),
                        });
                    }
                    SaveOutcome::Uncertain => {}
                }
            }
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

/// A detached preview uses the editor's thread blocks without replacing the live editor.
#[tokio::test]
async fn issue_preview_uses_cached_conversation_without_replacing_open_editor() {
    let directory = tempfile::tempdir().unwrap();
    let database = directory.path().join("issues.redb");
    let store = IssueStore::new(database, "owner/repo", Duration::from_secs(1)).unwrap();
    let repository = GithubRepositoryId::new("github.com", "owner", "repo").unwrap();
    let remote = Arc::new(Remote::default());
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
    let cached = conversation();
    let expected = IssueDocument::new(
        DocumentId("issue-picker".into()),
        GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        cached.node_id.clone(),
        cached,
        EditBudget::default(),
    )
    .unwrap();
    assert_eq!(preview, expected.snapshot());
    forge_test_support::protocol::assert_matches_recording("issue-preview.json", &preview);
}

#[test]
fn issue_thread_preserves_markdown_for_the_shared_card_renderer() {
    let mut item = conversation();
    item.comments[0].updated_at = "2026-09-09T00:00:00Z".into();
    item.comments[0].body = "> See **the follow-up** for details about this change.".into();
    let document = IssueDocument::new(
        DocumentId("issue-thread".into()),
        GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        item.node_id.clone(),
        item,
        EditBudget::default(),
    )
    .unwrap();
    forge_test_support::protocol::assert_matches_recording(
        "issue-thread.json",
        &document.snapshot(),
    );
}

fn conversation() -> IssueDetail {
    let mut item = detail();
    item.updated_at = "2026-09-08T00:00:00Z".into();
    item.comments_count = 1;
    item.comments.push(ConversationComment {
        editable_id: Some(42),
        body: "See **the follow-up** for details about this change.".into(),
        author: "reviewer".into(),
        created_at: item.updated_at.clone(),
        updated_at: item.updated_at.clone(),
        url: "https://github.com/owner/repo/issues/7#issuecomment-1".into(),
    });
    item
}

/// Add a newer cache entry while the editor still owns its original snapshot.
fn cache_conversation(store: &IssueStore) -> String {
    let item = conversation();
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
    let remote = Arc::new(Remote::default());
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

struct Conversation {
    directory: tempfile::TempDir,
    store: IssueStore,
    repository: GithubRepositoryId,
    remote: Arc<Remote>,
    id: DocumentId,
}

impl Conversation {
    fn new(outcome: SaveOutcome) -> Self {
        let directory = tempfile::tempdir().unwrap();
        let database = directory.path().join("issues.redb");
        Self {
            directory,
            store: IssueStore::new(database, "owner/repo", Duration::from_secs(1)).unwrap(),
            repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
            remote: Arc::new(Remote {
                reply: Some(outcome),
                ..Remote::default()
            }),
            id: DocumentId("issue-conversation".into()),
        }
    }

    async fn open(&self) -> IssueDocumentService {
        let github = GithubService::default();
        github
            .configure_recovery(self.directory.path().join("forge/recovery/github/v1"))
            .unwrap();
        let service = IssueDocumentService::new(github, EditBudget::default(), analysis());
        service
            .open(
                self.id.clone(),
                self.store.clone(),
                self.repository.clone(),
                7,
                self.remote.clone(),
            )
            .await
            .unwrap();
        service
    }
}

#[tokio::test]
async fn saving_one_issue_field_leaves_a_restored_body_draft_unsent() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let id = &conversation.id;
    let first = conversation.open().await;
    first.edit(edit(id, 0, 1, "Unsent body")).await.unwrap();
    assert!(first.close_collected(id).await);
    let service = conversation.open().await;
    let reopened = service.snapshot(id).await.unwrap();
    let field = reopened
        .fields
        .iter()
        .find(|field| field.region.0 == "title")
        .unwrap();
    let title = RegionEdit {
        region: field.region.clone(),
        ..edit(id, field.revision.0, 2, "Renamed")
    };
    let saved = service
        .save_field(id, title.region.clone(), vec![title])
        .await
        .unwrap();
    let mut expected = HeaderEdit::issue();
    expected.set("title", "Original title", "Renamed").unwrap();
    assert_eq!(
        conversation.remote.header_writes.lock().unwrap().as_slice(),
        &[expected]
    );
    let body = saved
        .fields
        .iter()
        .find(|field| field.region.0 == "body")
        .unwrap();
    assert!(body.dirty);
    assert!(
        saved
            .fields
            .iter()
            .any(|field| field.region.0 == "title" && field.baseline == "Renamed")
    );
    assert_eq!(body.baseline, detail().body);
    assert!(service.close_collected(id).await);
}

#[tokio::test]
async fn a_mismatched_issue_capture_cannot_change_the_draft() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    let id = &conversation.id;
    let result = service
        .save_field(
            id,
            RegionId("title".into()),
            vec![edit(id, 0, 1, "Unsent body")],
        )
        .await;
    assert!(result.is_err());
    assert!(
        service
            .snapshot(id)
            .await
            .unwrap()
            .fields
            .iter()
            .all(|field| !field.dirty)
    );
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 0);
    assert!(service.close_collected(id).await);
}

#[tokio::test]
async fn editing_an_issue_comment_requires_a_viewer_owned_target() {
    let mut conversation = Conversation::new(SaveOutcome::Confirmed);
    Arc::get_mut(&mut conversation.remote).unwrap().with_comment = true;
    let service = conversation.open().await;
    for (id, expected) in [(43, SaveOutcome::Rejected), (42, SaveOutcome::Confirmed)] {
        let result = service
            .comment(
                &conversation.id,
                Some(id),
                "first\n\nsecond\n".into(),
                format!("edit-{id}"),
            )
            .await
            .unwrap();
        assert_eq!(result.outcome, expected);
    }
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 1);
    assert!(service.close_collected(&conversation.id).await);
}

#[tokio::test]
async fn confirmed_issue_replies_retire_each_journal_and_invalidate_the_cached_conversation() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    for operation in ["first", "second"] {
        let reply = service
            .reply(
                &conversation.id,
                "first\n\nsecond\n".into(),
                operation.into(),
            )
            .await
            .unwrap();
        assert_eq!(reply.outcome, SaveOutcome::Confirmed);
    }
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 2);
    let reads = conversation.remote.reads.load(Ordering::SeqCst);
    service
        .preview(
            DocumentId("picker".into()),
            conversation.store.clone(),
            IssueDetailRequest {
                repository: conversation.repository.clone(),
                number: 7,
            },
            Some(detail().updated_at),
            WidthProfile::default(),
            conversation.remote.clone(),
        )
        .await
        .unwrap();
    assert_eq!(conversation.remote.reads.load(Ordering::SeqCst), reads + 1);
    service.refresh(&conversation.id).await.unwrap();
    assert!(service.close_collected(&conversation.id).await);
}

#[tokio::test]
async fn rejected_issue_reply_keeps_field_edits_independent() {
    let conversation = Conversation::new(SaveOutcome::Rejected);
    let service = conversation.open().await;
    let id = &conversation.id;
    let empty = service
        .reply(id, " \n".into(), "empty".into())
        .await
        .unwrap();
    assert_eq!(empty.outcome, SaveOutcome::Rejected);
    let reply = service
        .reply(id, "first\n\nsecond\n".into(), "reply".into())
        .await
        .unwrap();
    assert_eq!(reply.outcome, SaveOutcome::Rejected);
    assert!(reply.diagnostic.unwrap().contains("comments locked"));
    service.edit(edit(id, 0, 1, "new draft")).await.unwrap();
    let blocked = service
        .reply(id, "first\n\nsecond\n".into(), "other".into())
        .await
        .unwrap();
    assert_eq!(blocked.outcome, SaveOutcome::Rejected);
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 1);
    assert!(service.close_collected(id).await);
}

#[tokio::test]
async fn uncertain_issue_reply_requires_resolution_after_restart_without_reposting() {
    let conversation = Conversation::new(SaveOutcome::Uncertain);
    let service = conversation.open().await;
    let id = &conversation.id;
    let body = "first\n\nsecond\n";
    let reply = service
        .reply(id, body.into(), "reply".into())
        .await
        .unwrap();
    assert_eq!(reply.outcome, SaveOutcome::Uncertain);
    assert!(service.close_collected(id).await);
    let restarted = conversation.open().await;
    let snapshot = restarted.snapshot(id).await.unwrap();
    assert_eq!(snapshot.recovery.unwrap().capture.operation_id, "reply");
    let blocked = restarted
        .reply(id, body.into(), "other".into())
        .await
        .unwrap();
    assert_eq!(blocked.outcome, SaveOutcome::Uncertain);
    assert!(restarted.save(id, vec![]).await.is_err());
    let result = restarted
        .resolve(
            id,
            "reply".into(),
            forge_github::review_mutation::RecoveryResolution::CloseUnknown,
        )
        .await
        .unwrap();
    assert!(matches!(
        result.recovery.unwrap().state,
        RecoveryPhase::UserClosedUnknown { .. }
    ));
    let closed = restarted
        .reply(id, body.into(), "reply".into())
        .await
        .unwrap();
    assert_eq!(closed.outcome, SaveOutcome::Rejected);
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 1);
    assert!(restarted.close_collected(id).await);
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
fn restored_issue_body_leaves_heading_marks_to_the_thread_renderer() {
    let mut editor = issue_document();
    edit_document(&mut editor, "body", 0, 1, "# Heading\n\nParagraph");
    let mut reopened = issue_document();
    reopened
        .restore_draft(&editor.draft_payload().unwrap())
        .unwrap();
    let snapshot = reopened.snapshot();
    let body = snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "region:body")
        .unwrap();
    assert_eq!(body.text.wire_rows(), ["# Heading", "", "Paragraph"]);
    assert!(body.metadata.decoration.is_empty());
    assert!(body.metadata.conceal.is_empty());
}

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
    for (id, label, text) in [
        ("region:title", "Title:", "Unsaved title"),
        ("region:status", "Status:", "Open"),
        ("region:labels", "Labels:", "bug"),
        ("region:milestone", "Milestone:", ""),
    ] {
        let row = snapshot
            .block
            .iter()
            .find(|block| block.id.0 == id)
            .unwrap();
        assert_eq!(row.text.wire_rows(), [format!("{label:<13}{text}")]);
        assert!(row.metadata.gutter.is_empty());
        assert_eq!(row.metadata.editable_region.len(), 1);
        let range = &row.metadata.editable_region[0].range;
        assert_eq!(range.start.column, 13);
        assert_eq!(range.end.column, 13 + text.len());
        assert_eq!(row.metadata.decoration[0].capture, "ForgeStatusLabel");
        assert_eq!(row.metadata.decoration[0].range.end, range.start);
    }
}

/// Inserting and clearing the first value must never move or replace the picker label.
#[test]
fn empty_issue_picker_accepts_multibyte_values_and_clears() {
    let mut document = issue_document();
    for (revision, value) in [(0, "été"), (1, "")] {
        edit_document(&mut document, "milestone", revision, revision + 1, value);
        let snapshot = document.snapshot();
        let block = snapshot
            .block
            .iter()
            .find(|block| block.id.0 == "region:milestone")
            .unwrap();
        assert_eq!(block.text.wire_rows(), [format!("Milestone:   {value}")]);
        let range = &block.metadata.editable_region[0].range;
        assert_eq!(range.start.column, 13);
        assert_eq!(range.end.column, 13 + value.len());
        assert_eq!(block.metadata.decoration[0].range.end, range.start);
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
