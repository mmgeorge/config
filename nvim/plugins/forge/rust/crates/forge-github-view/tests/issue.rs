use forge_buffer::identity::{EditSequence, RegionId, RegionRevision};
use forge_buffer::{
    edit::{EditBudget, RegionEdit, SaveOutcome},
    identity::DocumentId,
    width::WidthProfile,
};
use forge_github::{
    draft::IssueDraftSave,
    header::{HeaderEdit, HeaderValues},
    issue_store::IssueStore,
    recovery::RecoveryPhase,
    review_mutation::{ReviewMutation, ReviewMutationRequest},
    service::GithubService,
};
use forge_github::{
    metadata::RepositoryUsers, model::*, pull_request::*, remote::*,
    review_mutation::ReviewMutationOutcome,
};
use forge_github_view::issues::{document::IssueDocument, editor::IssueDocumentService};
use std::{future::Future, sync::Arc};
use std::{
    pin::Pin,
    sync::atomic::{AtomicBool, AtomicUsize, Ordering},
    time::Duration,
};
#[derive(Default)]
struct Remote {
    with_comment: bool,
    writes: AtomicUsize,
    header_writes: std::sync::Mutex<Vec<HeaderEdit>>,
    reads: AtomicUsize,
    reply: Option<SaveOutcome>,
    hold_header: AtomicBool,
    header_dispatched: tokio::sync::Notify,
    header_release: tokio::sync::Notify,
}
impl GithubRemote for Remote {
    fn read_actor(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RemoteActor, RemoteError>> + Send + '_>> {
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
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>> {
        unimplemented!()
    }
    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteError>> + Send + '_>> {
        unimplemented!()
    }
    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>> {
        unimplemented!()
    }
    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>> {
        self.reads.fetch_add(1, Ordering::SeqCst);
        Box::pin(async move {
            Ok(if self.with_comment {
                conversation()
            } else {
                detail()
            })
        })
    }
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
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
            if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
                self.header_writes.lock().unwrap().push(edit.clone());
                if self.hold_header.swap(false, Ordering::SeqCst) {
                    self.header_dispatched.notify_one();
                    self.header_release.notified().await;
                }
                return match self.reply {
                    Some(SaveOutcome::Confirmed) => {
                        ReviewMutationOutcome::Confirmed(ReviewReceipt::Empty)
                    }
                    Some(SaveOutcome::Rejected) => ReviewMutationOutcome::Rejected(RemoteError {
                        source: None,
                        kind: RemoteFailureKind::Unauthorized,
                        message: "issue locked".into(),
                    }),
                    Some(SaveOutcome::Uncertain) | None => connection_lost(),
                };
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
                        let receipt = serde_json::json!({
                            "id": 42,
                            "node_id": "COMMENT_42",
                            "body": body,
                            "html_url": "https://github.com/owner/repo/issues/7#issuecomment-42",
                            "user": { "node_id": "ACTOR" },
                        });
                        return ReviewMutationOutcome::Confirmed(
                            serde_json::from_value(receipt).unwrap(),
                        );
                    }
                    SaveOutcome::Rejected => {
                        return ReviewMutationOutcome::Rejected(RemoteError {
                            source: None,
                            kind: RemoteFailureKind::Unauthorized,
                            message: "comments locked".into(),
                        });
                    }
                    SaveOutcome::Uncertain => {}
                }
            }
            connection_lost()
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
fn connection_lost() -> ReviewMutationOutcome {
    ReviewMutationOutcome::OutcomeUnknown(RemoteError {
        source: None,
        kind: RemoteFailureKind::Transport,
        message: "connection lost after dispatch".into(),
    })
}
fn field_edit(id: &DocumentId, region: &str, base: u64, sequence: u64, text: &str) -> RegionEdit {
    RegionEdit {
        region: RegionId(region.into()),
        ..edit(id, base, sequence, text)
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

/// A detached preview keeps the description but never a cached conversation.
#[tokio::test]
async fn issue_preview_uses_index_without_replacing_open_editor() {
    let directory = tempfile::tempdir().unwrap();
    let database = directory.path().join("issues.sqlite");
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
    cache_conversation(&store);
    let preview = service
        .preview(
            DocumentId("issue-picker".into()),
            store,
            IssueDetailRequest {
                repository,
                number: 7,
            },
            None,
            WidthProfile {
                columns: 40,
                ..WidthProfile::default()
            },
        )
        .await
        .unwrap();
    assert_eq!(
        service.snapshot(&editor).await.unwrap().snapshot,
        opened.snapshot
    );
    assert!(service.close_collected(&editor).await);
    let mut cached = conversation();
    cached.comments.clear();
    cached.subscription.clear();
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
    store.upsert_detail(7, &item).unwrap();
    item.updated_at
}

#[tokio::test]
async fn unknown_issue_save_survives_restart_and_requires_explicit_nonreplay_recovery() {
    let directory = tempfile::tempdir().unwrap();
    let recovery_directory = directory.path().join("forge/recovery/github/v1");
    let database = directory.path().join("issues.sqlite");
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
    let saved = service
        .save(&id, vec![edit(&id, 0, 1, "captured before restart")])
        .await
        .unwrap();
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
        let database = directory.path().join("issues.sqlite");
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
    let mut conversation = Conversation::new(SaveOutcome::Rejected);
    let id = &conversation.id.clone();
    let first = conversation.open().await;
    let rejected = first
        .save(id, vec![edit(id, 0, 1, "Unsent body")])
        .await
        .unwrap();
    assert!(matches!(
        rejected.recovery.unwrap().state,
        RecoveryPhase::Rejected { .. }
    ));
    assert!(first.close_collected(id).await);
    conversation.remote = Arc::new(Remote {
        reply: Some(SaveOutcome::Confirmed),
        ..Remote::default()
    });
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
async fn confirmed_issue_replies_retire_each_journal_without_network_previews() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    for operation in ["first", "second"] {
        let reply = service
            .comment(
                &conversation.id,
                None,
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
            None,
            WidthProfile::default(),
        )
        .await
        .unwrap();
    assert_eq!(conversation.remote.reads.load(Ordering::SeqCst), reads);
    service.refresh(&conversation.id).await.unwrap();
    assert!(service.close_collected(&conversation.id).await);
}

#[tokio::test]
async fn rejected_issue_reply_keeps_field_edits_independent() {
    let conversation = Conversation::new(SaveOutcome::Rejected);
    let service = conversation.open().await;
    let id = &conversation.id;
    let empty = service
        .comment(id, None, " \n".into(), "empty".into())
        .await
        .unwrap();
    assert_eq!(empty.outcome, SaveOutcome::Rejected);
    let reply = service
        .comment(id, None, "first\n\nsecond\n".into(), "reply".into())
        .await
        .unwrap();
    assert_eq!(reply.outcome, SaveOutcome::Rejected);
    assert!(reply.diagnostic.unwrap().contains("comments locked"));
    let rejected = service
        .save(id, vec![edit(id, 0, 1, "new draft")])
        .await
        .unwrap();
    assert!(rejected.fields.iter().any(|field| field.dirty));
    let blocked = service
        .comment(id, None, "first\n\nsecond\n".into(), "other".into())
        .await
        .unwrap();
    assert_eq!(blocked.outcome, SaveOutcome::Rejected);
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 2);
    assert!(service.close_collected(id).await);
}

#[tokio::test]
async fn uncertain_issue_reply_requires_resolution_after_restart_without_reposting() {
    let conversation = Conversation::new(SaveOutcome::Uncertain);
    let service = conversation.open().await;
    let id = &conversation.id;
    let body = "first\n\nsecond\n";
    let reply = service
        .comment(id, None, body.into(), "reply".into())
        .await
        .unwrap();
    assert_eq!(reply.outcome, SaveOutcome::Uncertain);
    assert!(service.close_collected(id).await);
    let restarted = conversation.open().await;
    let snapshot = restarted.snapshot(id).await.unwrap();
    assert_eq!(snapshot.recovery.unwrap().capture.operation_id, "reply");
    let blocked = restarted
        .comment(id, None, body.into(), "other".into())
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
        .comment(id, None, body.into(), "reply".into())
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

fn block<'snapshot>(
    snapshot: &'snapshot forge_buffer::patch::BufferSnapshot,
    id: &str,
) -> &'snapshot forge_buffer::block::BufferBlock {
    snapshot
        .block
        .iter()
        .find(|block| block.id.0 == id)
        .unwrap()
}

#[tokio::test]
async fn native_issue_save_captures_exact_body_and_assignee_baseline_for_delta() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    let id = &conversation.id;
    let initial = service.snapshot(id).await.unwrap().snapshot;
    assert_eq!(
        block(&initial, "region:body").text.wire_rows(),
        vec!["exact\r", "body", ""]
    );
    let authored = "**Captured** [link](https://example.com)\r\n";
    service
        .save(
            id,
            vec![
                field_edit(id, "title", 0, 1, "Captured title"),
                field_edit(id, "assignees", 0, 1, "@keep @added"),
                field_edit(id, "body", 0, 1, authored),
            ],
        )
        .await
        .unwrap();
    let remote_fields = HeaderValues {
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
        .set("title", &remote_fields.title, "Captured title")
        .unwrap();
    expected
        .set("assignees", &remote_fields.assignees, "keep, later, added")
        .unwrap();
    expected.set("body", &remote_fields.body, authored).unwrap();
    let writes = conversation.remote.header_writes.lock().unwrap().clone();
    let [write] = writes.as_slice() else {
        panic!("expected one header write")
    };
    assert_eq!(write.pending(&remote_fields).unwrap(), expected);
    assert!(service.close_collected(id).await);
}

/// Refuse a second save while one is in flight, then compare newer text with the confirmed text.
#[tokio::test]
async fn newer_issue_text_saves_against_the_confirmed_text_and_keeps_metadata() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    let id = &conversation.id;
    let remote = &conversation.remote;
    let initial = service.snapshot(id).await.unwrap().snapshot;
    let authored = "**Captured** [link](https://example.com)\r\n";
    let newer = "**Newer** [link](https://example.com/new)\n";
    let newer_capture = || {
        vec![
            field_edit(id, "title", 1, 2, "Newer title"),
            field_edit(id, "body", 1, 2, newer),
        ]
    };
    remote.hold_header.store(true, Ordering::SeqCst);
    let (saved, ()) = tokio::join!(
        service.save(
            id,
            vec![
                field_edit(id, "title", 0, 1, "Captured title"),
                field_edit(id, "assignees", 0, 1, "@keep @added"),
                field_edit(id, "body", 0, 1, authored),
            ],
        ),
        async {
            remote.header_dispatched.notified().await;
            assert!(service.save(id, newer_capture()).await.is_err());
            remote.header_release.notify_one();
        }
    );
    assert!(saved.unwrap().fields.iter().all(|field| !field.dirty));

    service.save(id, newer_capture()).await.unwrap();
    let mut expected = HeaderEdit::issue();
    expected
        .set("title", "Captured title", "Newer title")
        .unwrap();
    expected.set("body", authored, newer).unwrap();
    {
        let writes = remote.header_writes.lock().unwrap();
        assert_eq!(writes.len(), 2);
        assert_eq!(writes[1], expected);
    }
    let snapshot = service.snapshot(id).await.unwrap().snapshot;
    assert_eq!(
        block(&snapshot, "issue:metadata"),
        block(&initial, "issue:metadata")
    );
    assert_eq!(
        block(&snapshot, "region:body").text.wire_rows(),
        newer.split('\n').collect::<Vec<_>>()
    );
    assert!(service.close_collected(id).await);
}

/// A single invalid scalar must leave every captured revision available for correction.
#[tokio::test]
async fn invalid_issue_status_rejects_the_entire_capture() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    let id = &conversation.id;
    let original = service.snapshot(id).await.unwrap().snapshot;
    let title = field_edit(id, "title", 0, 1, "New title");
    let status = field_edit(id, "status", 0, 2, "Merged");
    assert!(service.save(id, vec![title, status]).await.is_err());
    assert_eq!(service.snapshot(id).await.unwrap().snapshot, original);
    service.save(id, vec![]).await.unwrap();
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 0);
    assert!(service.close_collected(id).await);
}

#[tokio::test]
async fn restored_issue_body_leaves_heading_marks_to_the_thread_renderer() {
    let conversation = Conversation::new(SaveOutcome::Rejected);
    let id = &conversation.id;
    let editor = conversation.open().await;
    editor
        .save(id, vec![edit(id, 0, 1, "# Heading\n\nParagraph")])
        .await
        .unwrap();
    assert!(editor.close_collected(id).await);
    let reopened = conversation.open().await;
    let snapshot = reopened.snapshot(id).await.unwrap().snapshot;
    let body = block(&snapshot, "region:body");
    assert_eq!(body.text.wire_rows(), ["# Heading", "", "Paragraph"]);
    assert!(body.metadata.decoration.is_empty());
    assert!(body.metadata.conceal.is_empty());
    assert!(reopened.close_collected(id).await);
}

/// Inserting and clearing the first value must never move or replace the picker label.
#[tokio::test]
async fn empty_issue_picker_accepts_multibyte_values_and_clears() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    let id = &conversation.id;
    for (revision, value) in [(0, "été"), (1, "")] {
        service
            .save(
                id,
                vec![field_edit(id, "milestone", revision, revision + 1, value)],
            )
            .await
            .unwrap();
        let snapshot = service.snapshot(id).await.unwrap().snapshot;
        let row = block(&snapshot, "region:milestone");
        assert_eq!(row.text.wire_rows(), [format!("Milestone:   {value}")]);
        let range = &row.metadata.editable_region[0].range;
        assert_eq!(range.start.column, 13);
        assert_eq!(range.end.column, 13 + value.len());
        assert_eq!(row.metadata.decoration[0].range.end, range.start);
    }
    assert!(service.close_collected(id).await);
}

/// Keep a newer local label change while settling a captured header after restart.
#[test]
fn header_recovery_confirms_only_submitted_versions() {
    let submitted_labels = "\"docs, examples\", bug";
    let mut payload = issue_document().draft_payload().unwrap();
    let draft = payload.issue_document.as_mut().unwrap();
    draft.operation_id = Some("interrupted-save".into());
    for (name, text) in [
        ("title", "Fix"),
        ("status", "Closed"),
        ("assignees", ""),
        ("labels", submitted_labels),
        ("milestone", "v1"),
        ("body", "New body"),
    ] {
        let field = draft.field.get_mut(name).unwrap();
        field.text = text.into();
        field.revision = 1;
        field.sequence = 1;
        field.uncertain = true;
        field.pending = Some(IssueDraftSave {
            revision: 1,
            sequence: 1,
            text: text.into(),
        });
    }
    let labels = draft.field.get_mut("labels").unwrap();
    labels.text = "editor".into();
    labels.revision = 2;
    labels.sequence = 2;

    let mut reopened = issue_document();
    reopened.restore_draft(&payload).unwrap();
    assert!(
        reopened
            .fields()
            .unwrap()
            .iter()
            .all(|field| field.uncertain)
    );
    reopened.recover_save(SaveOutcome::Confirmed).unwrap();
    let settled = reopened.draft_payload().unwrap().issue_document.unwrap();
    assert_eq!(settled.operation_id, None);
    let dirty: Vec<_> = settled
        .field
        .iter()
        .filter(|(_, field)| field.text != field.baseline)
        .map(|(name, field)| (name.as_str(), field.baseline.as_str(), field.text.as_str()))
        .collect();
    assert_eq!(dirty, [("labels", submitted_labels, "editor")]);
    assert!(
        settled
            .field
            .values()
            .all(|field| !field.uncertain && field.pending.is_none())
    );
}

/// Reordering a set or changing its spelling must not dispatch a mutation.
#[tokio::test]
async fn equivalent_issue_header_edits_are_clean_after_write() {
    let conversation = Conversation::new(SaveOutcome::Confirmed);
    let service = conversation.open().await;
    let id = &conversation.id;
    let saved = service
        .save(
            id,
            vec![
                field_edit(id, "labels", 0, 1, "BUG"),
                field_edit(id, "assignees", 0, 1, "remove @KEEP"),
                field_edit(id, "status", 0, 1, "open"),
            ],
        )
        .await
        .unwrap();
    assert_eq!(conversation.remote.writes.load(Ordering::SeqCst), 0);
    assert!(saved.fields.iter().all(|field| !field.dirty));
    assert!(service.close_collected(id).await);
}
