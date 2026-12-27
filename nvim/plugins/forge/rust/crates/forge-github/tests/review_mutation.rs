use forge_github::error::{Context, Result};
use forge_github::header::{HeaderEdit, HeaderValues, labels_text};
use forge_github::metadata::RepositoryUsers;
use forge_github::model::{GithubRepositoryId, IssueDetail};
use forge_github::notification::{
    GithubNotificationRemote, NotificationAction, NotificationActionParams, NotificationChange,
    NotificationPage, NotificationReadRequest,
};
use forge_github::pull_request::{PullRequestState, PullRequestTarget};
use forge_github::remote::ReviewReceipt;
use forge_github::remote::{
    IssueDetailRequest, IssuePage, IssuePageRequest, RemoteActor, RemoteFailureKind,
};
use forge_github::{
    recovery::{RecoveryOperation, RecoveryPhase, RecoveryResource, RecoveryResourceKind},
    remote::{GithubRemote, RemoteError},
    review_mutation::{
        PullRequestAction, RecoveryResolution, ReviewCreationRequest, ReviewCreationResult,
        ReviewMutation, ReviewMutationOutcome, ReviewMutationRequest,
    },
    service::GithubService,
};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::{
    future::Future,
    pin::Pin,
    sync::{Arc, Mutex},
};

#[derive(Debug, Default, PartialEq, serde::Serialize, serde::Deserialize)]
struct Review {
    note: Option<String>,
}

impl forge_github::draft::ReviewPartition for Review {
    fn merge(&mut self, incoming: Self) {
        if incoming.note.is_some() {
            self.note = incoming.note;
        }
    }
}

struct Remote {
    store: forge_github::recovery::RecoveryStore,
    calls: AtomicUsize,
    changes: Mutex<Vec<NotificationChange>>,
    actor_change_after: usize,
    actor_reads: AtomicUsize,
    uncertain: bool,
}

impl GithubRemote for Remote {
    fn read_actor(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RemoteActor, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            Ok(RemoteActor {
                login: "viewer".into(),
                node_id: if self.actor_reads.fetch_add(1, Ordering::SeqCst) >= self.actor_change_after {
                    "OTHER"
                } else {
                    "ACTOR"
                }.into(),
            })
        })
    }
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>> {
        unreachable!()
    }
    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteError>> + Send + '_>> {
        unreachable!()
    }
    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>> {
        unreachable!()
    }
    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>> {
        unreachable!()
    }

    fn plan_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<Vec<ReviewMutation>, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            if self.uncertain
                && let ReviewMutation::HeaderEdit { .. } = &request.mutation
            {
                return Ok(vec![
                    ReviewMutation::PullRequestStep {
                        node_id: "PR_node".into(),
                        action: PullRequestAction::Reopen,
                    },
                    request.mutation,
                ]);
            }
            Ok(vec![request.mutation])
        })
    }
    fn read_review_write_result(
        &self,
        _: ReviewMutationRequest,
        id: u64,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewReceipt, RemoteError>> + Send + '_>> {
        Box::pin(async move { Ok(ReviewReceipt::review(id, None, None)) })
    }
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(async move {
            assert!(matches!(
                self.store
                    .inspect(&request.resource)
                    .unwrap()
                    .unwrap()
                    .state,
                RecoveryPhase::Prepared | RecoveryPhase::DispatchPossible
            ));
            Ok(())
        })
    }
    fn mutate_review(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = ReviewMutationOutcome> + Send + '_>> {
        Box::pin(async move {
            let record = self.store.inspect(&request.resource).unwrap().unwrap();
            assert!(matches!(record.state, RecoveryPhase::DispatchPossible));
            let call = self.calls.fetch_add(1, Ordering::SeqCst);
            let captured = record.capture.submitted.mutation;
            let header = matches!(captured, ReviewMutation::HeaderEdit { .. });
            if header {
                assert_eq!(record.confirmed_steps.len(), call);
            } else if !matches!(captured, ReviewMutation::PullRequestCreate { .. }) {
                assert!(
                    matches!(captured,ReviewMutation::ConversationCreate {body} if body=="exact\r\nbody")
                );
            }
            let first_step = matches!(request.mutation, ReviewMutation::PullRequestStep { .. });
            if (header || self.uncertain) && !first_step {
                ReviewMutationOutcome::OutcomeUnknown(RemoteError {
                    source: None,
                    kind: RemoteFailureKind::Transport,
                    message: "connection lost".into(),
                })
            } else if request.resource.kind == RecoveryResourceKind::Issue {
                ReviewMutationOutcome::Confirmed(receipt(serde_json::json!({
                    "id": 7,
                    "node_id": "COMMENT",
                    "body": "exact\r\nbody",
                    "html_url": "https://github.com/owner/repo/issues/1#issuecomment-7",
                    "user": { "node_id": request.actor_node_id },
                })))
            } else {
                ReviewMutationOutcome::Confirmed(ReviewReceipt::review(7, None, None))
            }
        })
    }
}

impl GithubNotificationRemote for Remote {
    fn notification_count(
        &self,
        _: GithubRepositoryId,
        number: std::num::NonZeroU64,
    ) -> Pin<Box<dyn Future<Output = Result<u64, RemoteError>> + Send + '_>> {
        assert_eq!(number.get(), 7);
        Box::pin(async { Ok(42) })
    }

    fn notification_page(
        &self,
        _: NotificationReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<NotificationPage, RemoteError>> + Send + '_>> {
        unreachable!()
    }

    fn change_notification(
        &self,
        _: GithubRepositoryId,
        thread: u64,
        change: NotificationChange,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        assert_eq!(thread, 9_007_199_254_740_993);
        Box::pin(async move {
            let mut changes = self.changes.lock().unwrap();
            changes.push(change);
            if self.uncertain && changes.len() == 1 {
                return Err(RemoteError {
                    source: None,
                    kind: RemoteFailureKind::Transport,
                    message: "lost notification reply".into(),
                });
            }
            Ok(())
        })
    }
}

/// Decode a mutation receipt from the response body GitHub sends.
fn receipt(body: serde_json::Value) -> ReviewReceipt {
    serde_json::from_value(body).unwrap()
}

fn notification(action: NotificationAction) -> NotificationActionParams {
    NotificationActionParams {
        directory: std::path::PathBuf::from("workspace"),
        repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        id: "9007199254740993".to_owned(),
        action,
        number: None,
    }
}

#[tokio::test]
async fn notification_count_is_read_only_and_actions_change_only_the_thread() -> Result<()> {
    let (_directory, service, remote) = setup(false, false);
    let mut count = notification(NotificationAction::Count);
    count.number = std::num::NonZeroU64::new(7);
    assert_eq!(
        service
            .notification_action(remote.clone(), count)
            .await?
            .comments,
        Some(42)
    );
    assert!(remote.changes.lock().unwrap().is_empty());
    for action in [
        NotificationAction::Read,
        NotificationAction::Unsubscribe,
        NotificationAction::Done,
    ] {
        service
            .notification_action(remote.clone(), notification(action))
            .await?;
    }
    assert_eq!(
        *remote.changes.lock().unwrap(),
        [
            NotificationChange::Read,
            NotificationChange::Unsubscribe,
            NotificationChange::Done,
        ]
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 0);
    Ok(())
}

#[tokio::test]
async fn notification_retry_works_after_an_unknown_outcome() -> Result<()> {
    let (_directory, service, remote) = setup(false, true);
    let failure = service
        .notification_action(
            remote.clone(),
            notification(NotificationAction::Unsubscribe),
        )
        .await
        .unwrap_err();
    assert!(failure.to_string().contains("lost notification reply"));
    service
        .notification_action(
            remote.clone(),
            notification(NotificationAction::Unsubscribe),
        )
        .await?;
    assert_eq!(
        *remote.changes.lock().unwrap(),
        [NotificationChange::Unsubscribe; 2]
    );
    Ok(())
}

fn remote_header() -> HeaderValues {
    HeaderValues {
        title: "Fix documentation".into(),
        body: String::new(),
        base: "main".into(),
        status: "Open".into(),
        milestone: String::new(),
        assignees: "@ben, @dee".into(),
        labels: labels_text(&["docs, examples".into(), "remote".into()]),
    }
}

#[test]
fn header_preserves_remote_members_and_quotes_literal_label_delimiters() -> Result<()> {
    let mut edit = HeaderEdit::pull_request("PR_node");
    edit.set(
        "labels",
        r#""docs, examples", stale"#,
        r#""docs, examples", "say ""yes""", bug, Bug"#,
    )?;
    edit.set("assignees", "@ann, @ben", "@BEN @cy")?;
    let remote_fields = remote_header();
    let mut expected = HeaderEdit::pull_request("PR_node");
    expected.set(
        "labels",
        &remote_fields.labels,
        r#""docs, examples", remote, "say ""yes""", bug"#,
    )?;
    expected.set("assignees", &remote_fields.assignees, "ben, dee, cy")?;
    assert_eq!(edit.pending(&remote_fields)?, expected);
    Ok(())
}

#[test]
fn retargeting_a_pr_requires_the_captured_base_even_for_a_valid_rename() -> Result<()> {
    let mut edit = HeaderEdit::pull_request("PR_node");
    edit.set("title", "Fix documentation", "Fix manual")?;
    edit.set("base", "release", "develop")?;
    assert!(
        edit.pending(&remote_header())
            .unwrap_err()
            .to_string()
            .contains("Base")
    );
    Ok(())
}

#[tokio::test]
async fn unknown_header_recovers_exact_intent_without_resending_concurrent_changes() -> Result<()> {
    let (_directory, service, remote) = setup(false, false);
    let mut capture = request();
    let mut edit = HeaderEdit::pull_request("PR_node");
    edit.set("labels", "stale", r#""docs, examples""#)?;
    edit.set("assignees", "@ann", "@ben")?;
    capture.mutation = ReviewMutation::HeaderEdit { edit };
    let result = service
        .review_mutation(remote.clone(), capture.clone())
        .await?;
    assert!(matches!(result.state, RecoveryPhase::OutcomeUnknown { .. }));
    let journal = remote
        .store
        .inspect(&result.resource)?
        .context("missing pending header")?;
    let ReviewMutation::HeaderEdit { edit } = journal.capture.submitted.mutation else {
        panic!("lost header")
    };
    assert!(edit.pending(&remote_header())?.is_empty());
    assert!(
        service
            .review_mutation(remote.clone(), capture)
            .await
            .is_err()
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    Ok(())
}

#[tokio::test]
async fn second_step_uncertainty_retains_first_confirmation_and_never_replays() {
    let (_directory, service, remote) = setup(false, true);
    let mut capture = request();
    let mut edit = HeaderEdit::pull_request("PR_node");
    edit.set("status", "Closed", "Open").unwrap();
    edit.set("title", "Old title", "New title").unwrap();
    capture.mutation = ReviewMutation::HeaderEdit { edit };
    let result = service
        .review_mutation(remote.clone(), capture.clone())
        .await
        .unwrap();
    assert!(matches!(result.state, RecoveryPhase::OutcomeUnknown { .. }));
    assert_eq!(result.confirmed_steps.len(), 1);
    assert_eq!(
        result.confirmed_steps[0],
        ReviewReceipt::review(7, None, None)
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 2);
    assert!(
        service
            .review_mutation(remote.clone(), capture)
            .await
            .is_err()
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 2);
}

#[tokio::test]
async fn conversation_submission_captures_and_retires_the_known_write() -> Result<()> {
    let (_directory, service, remote) = setup(false, false);
    let intent = conversation();
    let resource = intent.resource.clone();
    let result = service.create_review_item::<Review>(remote.clone(), intent).await?;
    forge_test_support::protocol::assert_matches_recording("github-conversation-created.json", &result);
    let ReviewCreationResult::Submitted { record } = result else {
        panic!("expected a submitted comment");
    };
    assert!(matches!(record.state, RecoveryPhase::Confirmed { .. }));
    assert_eq!(record.capture.submitted.actor_node_id, "ACTOR");
    assert_eq!(record.capture.submitted.parent_node_id.as_deref(), Some("PR_node"));
    assert!(service.recovery_inspect(resource).await?.is_none());
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    Ok(())
}

#[tokio::test]
async fn changed_actor_rejects_the_captured_creation_before_dispatch() -> Result<()> {
    let (_directory, service, mut remote) = setup(false, false);
    Arc::get_mut(&mut remote).unwrap().actor_change_after = 1;
    let intent = creation("First form");
    let resource = intent.resource.clone();
    let ReviewCreationResult::Submitted { record } =
        service.create_review_item::<Review>(remote.clone(), intent).await?
    else {
        panic!("expected a rejected form");
    };
    assert!(matches!(record.state, RecoveryPhase::Rejected { .. }));
    assert!(service.review_draft::<Review>(resource.clone()).await?.is_some());
    assert!(service.recovery_inspect(resource).await?.is_none());
    assert_eq!(remote.calls.load(Ordering::SeqCst), 0);
    Ok(())
}

#[tokio::test]
async fn recovery_preserves_a_newer_form_without_replaying_the_prior_creation() -> Result<()> {
    let (_directory, service, remote) = setup(false, true);
    let first = creation("First form");
    let resource = first.resource.clone();
    let ReviewCreationResult::Submitted { record } =
        service.create_review_item::<Review>(remote.clone(), first).await?
    else {
        panic!("expected a submitted form");
    };
    assert!(matches!(record.state, RecoveryPhase::OutcomeUnknown { .. }));
    let second = creation("Newer form");
    let ReviewCreationResult::RecoveryRequired { record: retained } =
        service.create_review_item::<Review>(remote.clone(), second).await?
    else {
        panic!("expected recovery instead of another write");
    };
    assert_eq!(retained, record);
    let saved = service.review_draft::<Review>(resource.clone()).await?;
    let resolved = service.recover_review_creation::<Review>(
        remote.clone(), resource.clone(), record.capture.operation_id,
        Some(RecoveryResolution::CloseUnknown),
    ).await?;
    assert!(matches!(resolved.state, RecoveryPhase::UserClosedUnknown { .. }));
    assert_eq!(service.review_draft::<Review>(resource.clone()).await?, saved);
    assert!(service.recovery_inspect(resource).await?.is_none());
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    Ok(())
}

#[tokio::test]
async fn settlement_retry_cannot_release_an_uncertain_conversation() -> Result<()> {
    let (_directory, service, remote) = setup(false, true);
    let ReviewCreationResult::Submitted { record } =
        service.create_review_item::<Review>(remote.clone(), conversation()).await?
    else {
        panic!("expected a submitted comment");
    };
    assert!(service.recover_review_creation::<Review>(
        remote.clone(), record.resource.clone(), record.capture.operation_id.clone(), None,
    ).await.is_err());
    assert_eq!(service.recovery_inspect(record.resource.clone()).await?, Some(record));
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    Ok(())
}

fn conversation() -> ReviewCreationRequest {
    let capture = request();
    ReviewCreationRequest {
        resource: capture.resource,
        parent_node_id: Some("PR_node".into()),
        mutation: capture.mutation,
    }
}

fn creation(title: &str) -> ReviewCreationRequest {
    ReviewCreationRequest {
        resource: RecoveryResource {
            repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
            kind: RecoveryResourceKind::Repository,
            number: 0,
        },
        parent_node_id: None,
        mutation: ReviewMutation::PullRequestCreate {
            repository_node_id: "repository".into(),
            title: title.into(),
            body: "Changes".into(),
            base: "main".into(),
            head: "feature".into(),
            head_commit: "a".repeat(40),
            draft: true,
        },
    }
}

fn request() -> ReviewMutationRequest {
    ReviewMutationRequest {
        parent_node_id: None,
        resource: RecoveryResource {
            repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
            kind: RecoveryResourceKind::PullRequest,
            number: 1,
        },
        operation_id: "operation-1".into(),
        actor_node_id: "ACTOR".into(),
        edit_sequence: Some(42),
        draft_target: Some("local-comment-1".into()),
        mutation: ReviewMutation::ConversationCreate {
            body: "exact\r\nbody".into(),
        },
    }
}

fn setup(wrong_actor: bool, uncertain: bool) -> (tempfile::TempDir, GithubService, Arc<Remote>) {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path().join("forge/recovery/github/v1");
    let service = GithubService::default();
    service.configure_recovery(root.clone()).unwrap();
    let remote = Arc::new(Remote {
        store: forge_github::recovery::RecoveryStore::new(root).unwrap(),
        calls: AtomicUsize::new(0),
        changes: Mutex::new(Vec::new()),
        actor_change_after: if wrong_actor { 0 } else { usize::MAX },
        actor_reads: AtomicUsize::new(0),
        uncertain,
    });
    (directory, service, remote)
}

#[tokio::test]
async fn issue_conversation_requires_an_issue_identity_and_retains_the_confirmed_reply()
-> Result<()> {
    let (_directory, service, remote) = setup(false, false);
    let mut capture = request();
    capture.resource.kind = RecoveryResourceKind::Issue;
    assert!(
        service
            .review_mutation(remote.clone(), capture.clone())
            .await
            .is_err()
    );
    capture.parent_node_id = Some("ISSUE".into());
    for mutation in [
        ReviewMutation::ConversationCreate { body: " \n".into() },
        ReviewMutation::ConversationDelete { comment_id: 7 },
    ] {
        let invalid = ReviewMutationRequest {
            mutation,
            ..capture.clone()
        };
        assert!(
            service
                .review_mutation(remote.clone(), invalid)
                .await
                .is_err()
        );
    }
    assert_eq!(remote.calls.load(Ordering::SeqCst), 0);
    service
        .review_mutation(remote.clone(), capture.clone())
        .await?;
    let record = remote
        .store
        .inspect(&capture.resource)?
        .context("missing issue reply")?;
    assert_eq!(
        record.capture.operation,
        RecoveryOperation::ConversationCreate
    );
    assert_eq!(record.capture.submitted, capture);
    let comment = record.state.confirmed_comment()?;
    assert_eq!(comment.id, 7);
    assert_eq!(comment.body, "exact\r\nbody");
    assert!(remote.store.inspect(&request().resource)?.is_none());
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    Ok(())
}

#[tokio::test]
async fn preflight_rejection_returns_durable_capture_without_dispatch() -> Result<()> {
    let (_directory, service, remote) = setup(true, false);
    let request = request();
    let resource = request.resource.clone();
    let result = service.review_mutation(remote.clone(), request).await?;
    assert!(matches!(
        result.state,
        RecoveryPhase::Rejected { ref diagnostic }
            if diagnostic == "authenticated actor changed after mutation capture"
    ));
    assert_eq!(remote.calls.load(Ordering::SeqCst), 0);
    let saved = remote
        .store
        .inspect(&resource)?
        .context("saved preflight rejection")?;
    assert_eq!(saved, result);
    Ok(())
}

#[tokio::test]
async fn durable_dispatch_precedes_one_attempt_and_confirmation_requires_exact_ack() {
    let (_directory, service, remote) = setup(false, false);
    let result = service
        .review_mutation(remote.clone(), request())
        .await
        .unwrap();
    assert!(matches!(result.state, RecoveryPhase::Confirmed { .. }));
    assert_eq!(result.capture.edit_sequence, Some(42));
    assert!(
        service
            .review_mutation(remote.clone(), request())
            .await
            .is_err()
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    assert!(
        service
            .recovery_acknowledge(result.resource.clone(), "wrong-id".into())
            .await
            .is_err()
    );
    let mut draft = forge_github::draft::DraftFields::<Review>::new("owner/repo".into(), 1);
    draft.review.note = Some("newer unsent text".into());
    service
        .recovery_settle_draft(result.resource.clone(), result.capture.operation_id, draft)
        .await
        .unwrap();
    let saved = service
        .review_draft::<Review>(result.resource)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(saved.review.note.unwrap(), "newer unsent text");
    assert!(remote.store.inspect(&request().resource).unwrap().is_none());
}

#[tokio::test]
async fn restart_never_reposts_unknown_creation_and_explicit_resolution_preserves_text() {
    let (_directory, service, remote) = setup(false, true);
    let result = service
        .review_mutation(remote.clone(), request())
        .await
        .unwrap();
    assert!(matches!(result.state, RecoveryPhase::OutcomeUnknown { .. }));
    let restarted = GithubService::default();
    restarted
        .configure_recovery(remote.store.directory().into())
        .unwrap();
    assert!(
        restarted
            .review_mutation(remote.clone(), request())
            .await
            .is_err()
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    assert!(
        restarted
            .recovery_resolve(
                remote.clone(),
                result.resource.clone(),
                result.capture.operation_id.clone(),
                RecoveryResolution::NotDispatched
            )
            .await
            .is_err()
    );
    let resolved = restarted
        .recovery_resolve(
            remote,
            result.resource,
            result.capture.operation_id,
            RecoveryResolution::CloseUnknown,
        )
        .await
        .unwrap();
    assert!(matches!(
        resolved.state,
        RecoveryPhase::UserClosedUnknown { .. }
    ));
    assert!(
        matches!(resolved.capture.submitted.mutation,ReviewMutation::ConversationCreate {body} if body=="exact\r\nbody")
    );
}
