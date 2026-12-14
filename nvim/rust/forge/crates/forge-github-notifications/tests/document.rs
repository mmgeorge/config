use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    width::WidthProfile,
};
use forge_github::{
    metadata::RepositoryUsers,
    model::{GithubRepositoryId, IssueDetail},
    notification::{
        GithubNotificationRemote, NotificationDetail, NotificationDetailRequest, NotificationPage,
        NotificationReadRequest, NotificationRecord,
    },
    pull_request::{
        PullRequestMutation, PullRequestMutationOutcome, PullRequestState, PullRequestTarget,
    },
    recovery::RecoveryPhase,
    remote::{
        GithubRemote, IssueDetailRequest, IssuePage, IssuePageRequest, RemoteActor, RemoteFailure,
        RemoteFailureKind,
    },
    review_mutation::{
        GithubReviewWriteRemote, ReviewMutation, ReviewMutationOutcome, ReviewMutationRequest,
    },
    service::GithubService,
};
use forge_github_notifications::notification::NotificationDocumentService;
use std::{
    pin::Pin,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};

type Response<'a, T> = Pin<Box<dyn Future<Output = T> + Send + 'a>>;

#[derive(Default)]
struct Remote {
    writes: AtomicUsize,
}

impl GithubNotificationRemote for Remote {
    fn notification_page(
        &self,
        request: NotificationReadRequest,
    ) -> Response<'_, Result<NotificationPage, RemoteFailure>> {
        Box::pin(async move {
            assert_eq!(request.hostname, "github.com");
            assert_eq!(request.cursor, None);
            Ok(NotificationPage {
                record: vec![NotificationRecord {
                    id: "9007199254740993".into(),
                    repository: GithubRepositoryId::new(&request.hostname, "owner", "repo")
                        .unwrap(),
                    title: "Review this change".into(),
                    kind: "Issue".into(),
                    unread: true,
                    reason: "mention".into(),
                    updated_at: "2026-09-07T00:00:00Z".into(),
                    subject_endpoint: Some("repos/owner/repo/issues/7".into()),
                    comment_endpoint: None,
                    number: Some(7),
                    browser_url: Some("https://github.com/owner/repo/issues/7".into()),
                }],
                next_cursor: None,
                complete: true,
            })
        })
    }

    fn notification_detail(
        &self,
        request: NotificationDetailRequest,
    ) -> Response<'_, Result<NotificationDetail, RemoteFailure>> {
        Box::pin(async move {
            assert_eq!(request.endpoint().unwrap(), "repos/owner/repo/issues/7");
            Ok(NotificationDetail {
                body: "Issue description".into(),
                author: None,
                comments: Some(2),
                comment: request.is_comment(),
            })
        })
    }
}

impl GithubReviewWriteRemote for Remote {
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Response<'_, Result<(), RemoteFailure>> {
        Box::pin(async move {
            request.validate().unwrap();
            Ok(())
        })
    }

    fn mutate_review(&self, request: ReviewMutationRequest) -> Response<'_, ReviewMutationOutcome> {
        Box::pin(async move {
            assert_eq!(request.resource.number, 9_007_199_254_740_993);
            assert!(matches!(request.mutation, ReviewMutation::NotificationRead));
            self.writes.fetch_add(1, Ordering::SeqCst);
            ReviewMutationOutcome::OutcomeUnknown(RemoteFailure {
                source: None,
                kind: RemoteFailureKind::Transport,
                message: "connection lost after dispatch".into(),
            })
        })
    }

    fn read_review_write_result(
        &self,
        _: ReviewMutationRequest,
        _: u64,
    ) -> Response<'_, Result<forge_github::remote::ReviewReceipt, RemoteFailure>> {
        unreachable!()
    }
}

impl GithubRemote for Remote {
    fn read_actor(
        &self,
        _: GithubRepositoryId,
    ) -> Response<'_, Result<RemoteActor, RemoteFailure>> {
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
    ) -> Response<'_, Result<PullRequestState, RemoteFailure>> {
        unreachable!()
    }

    fn mutate_pull_request(
        &self,
        _: PullRequestTarget,
        _: PullRequestMutation,
    ) -> Response<'_, PullRequestMutationOutcome> {
        unreachable!()
    }

    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Response<'_, Result<RepositoryUsers, RemoteFailure>> {
        unreachable!()
    }

    fn read_issues(&self, _: IssuePageRequest) -> Response<'_, Result<IssuePage, RemoteFailure>> {
        unreachable!()
    }

    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Response<'_, Result<IssueDetail, RemoteFailure>> {
        unreachable!()
    }
}

struct Inbox {
    _directory: tempfile::TempDir,
    service: NotificationDocumentService,
    remote: Arc<Remote>,
    input: DocumentInput,
}

async fn inbox() -> Inbox {
    let directory = tempfile::tempdir().unwrap();
    let github = GithubService::default();
    github
        .configure_recovery(directory.path().join("forge/recovery/github/v1"))
        .unwrap();
    let service = NotificationDocumentService::new(github);
    let remote = Arc::new(Remote::default());
    let document = DocumentId("notifications".into());
    let view = ViewId("inbox".into());
    let opened = service
        .open(
            document.clone(),
            directory.path().into(),
            "github.com".into(),
            remote.clone(),
        )
        .await
        .unwrap();
    assert!(!opened.more);
    opened.snapshot.validate().unwrap();
    service
        .view(&document, view.clone(), WidthProfile::default())
        .unwrap();
    let snapshot = service.snapshot(&document).unwrap();
    let header = snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "notification:9007199254740993")
        .unwrap();
    let target = &header.metadata.target[0];
    let input = DocumentInput {
        document: document.clone(),
        revision: snapshot.revision,
        view,
        sequence: InputSequence(1),
        action: "open".into(),
        block: header.id.clone(),
        position: target.range.start,
        target: Some(target.id.clone()),
    };
    Inbox {
        _directory: directory,
        service,
        remote,
        input,
    }
}

#[tokio::test]
async fn opening_a_notification_rejects_replayed_input() {
    let inbox = inbox().await;
    let service = &inbox.service;
    let input = inbox.input;
    let effect = service.act(input.clone()).await.unwrap().effect.unwrap();
    assert_eq!(effect.input, input);
    assert_eq!(effect.number, Some(7));
    assert!(service.act(input.clone()).await.is_err());
}

#[tokio::test]
async fn notification_actions_reject_stale_input_and_keep_uncertain_read_receipts() {
    let Inbox {
        _directory,
        service,
        remote,
        mut input,
    } = inbox().await;
    let document = input.document.clone();
    input.action = "expand".into();
    input.sequence = InputSequence(1);
    let expanded = service.act(input.clone()).await.unwrap().patch.unwrap();
    assert!(
        service
            .snapshot(&document)
            .unwrap()
            .block
            .iter()
            .any(|block| block.text.row(0) == Some("  Issue description"))
    );
    input.action = "save".into();
    input.sequence = InputSequence(2);
    assert!(service.act(input.clone()).await.is_err());
    assert_eq!(remote.writes.load(Ordering::SeqCst), 0);
    input.revision = expanded.next;
    let saved = service.act(input.clone()).await.unwrap();
    assert!(saved.patch.is_some());
    assert!(matches!(
        saved.recovery.as_ref().unwrap().state,
        RecoveryPhase::OutcomeUnknown { .. }
    ));
    #[derive(serde::Deserialize)]
    struct Delivery {
        recovery: Recovery,
    }
    #[derive(serde::Deserialize)]
    struct Recovery {
        resource: Resource,
    }
    #[derive(serde::Deserialize)]
    struct Resource {
        number: String,
    }
    let bytes = serde_json::to_vec(&saved).unwrap();
    let delivery: Delivery = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(delivery.recovery.resource.number, "9007199254740993");
    assert_eq!(remote.writes.load(Ordering::SeqCst), 1);
    assert!(service.close_collected(&document).await);
    assert!(service.snapshot(&document).is_err());
    assert!(service.act(input).await.is_err());
}
