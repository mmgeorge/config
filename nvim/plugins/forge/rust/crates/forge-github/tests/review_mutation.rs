use forge_github::error::{Context, Result};
use forge_github::header::{HeaderEdit, HeaderValues, labels_text};
use forge_github::metadata::RepositoryUsers;
use forge_github::model::{GithubRepositoryId, IssueDetail};
use forge_github::notification::{
    GithubNotificationRemote, NotificationAction, NotificationActionParams, NotificationPage,
    NotificationReadRequest,
};
use forge_github::pull_request::{
    PullRequestMutation, PullRequestMutationOutcome, PullRequestState, PullRequestTarget,
};
use forge_github::remote::ReviewReceipt;
use forge_github::remote::{
    IssueDetailRequest, IssuePage, IssuePageRequest, RemoteActor, RemoteFailureKind,
};
use forge_github::review_mutation::ReviewerSelection;
use forge_github::{
    recovery::{
        ConfirmedComment, RecoveryOperation, RecoveryPhase, RecoveryResource, RecoveryResourceKind,
    },
    remote::{GithubRemote, RemoteFailure},
    review_mutation::{
        GithubReviewWriteRemote, RecoveryResolution, ReviewMutation, ReviewMutationOutcome,
        ReviewMutationRequest,
    },
    service::GithubService,
};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::{future::Future, pin::Pin, sync::Arc};

#[derive(Default, serde::Serialize, serde::Deserialize)]
struct Review {
    batched_operation: Option<String>,
}

impl forge_github::draft::ReviewPartition for Review {
    fn merge(&mut self, incoming: Self) {
        if incoming.batched_operation.is_some() {
            self.batched_operation = incoming.batched_operation;
        }
    }
}

struct Remote {
    store: forge_github::recovery::RecoveryStore,
    calls: AtomicUsize,
    wrong_actor: bool,
    uncertain: bool,
}

impl GithubRemote for Remote {
    fn read_actor(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RemoteActor, RemoteFailure>> + Send + '_>> {
        Box::pin(async move {
            Ok(RemoteActor {
                login: "viewer".into(),
                node_id: if self.wrong_actor { "OTHER" } else { "ACTOR" }.into(),
            })
        })
    }
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
        _: bool,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteFailure>> + Send + '_>> {
        unreachable!()
    }
    fn mutate_pull_request(
        &self,
        _: PullRequestTarget,
        _: PullRequestMutation,
    ) -> Pin<Box<dyn Future<Output = PullRequestMutationOutcome> + Send + '_>> {
        unreachable!()
    }
    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteFailure>> + Send + '_>> {
        unreachable!()
    }
    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteFailure>> + Send + '_>> {
        unreachable!()
    }
    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteFailure>> + Send + '_>> {
        unreachable!()
    }
}

impl GithubNotificationRemote for Remote {
    fn notification_count(
        &self,
        _: GithubRepositoryId,
        number: std::num::NonZeroU64,
    ) -> Pin<Box<dyn Future<Output = Result<u64, RemoteFailure>> + Send + '_>> {
        assert_eq!(number.get(), 7);
        Box::pin(async { Ok(42) })
    }

    fn notification_page(
        &self,
        _: NotificationReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<NotificationPage, RemoteFailure>> + Send + '_>> {
        unreachable!()
    }
}

impl GithubReviewWriteRemote for Remote {
    fn plan_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<Vec<ReviewMutation>, RemoteFailure>> + Send + '_>> {
        Box::pin(async move {
            if let ReviewMutation::ReviewerChange { add, remove } = request.mutation {
                Ok(vec![
                    ReviewMutation::ReviewerRemove {
                        reviewer: remove.reviewer,
                        team: remove.team,
                    },
                    ReviewMutation::ReviewerAdd {
                        reviewer: add.reviewer,
                        team: add.team,
                    },
                ])
            } else if let ReviewMutation::MilestoneCreateAndAssign { title } = request.mutation {
                Ok(vec![
                    ReviewMutation::MilestoneCreate { title },
                    ReviewMutation::MilestoneAssignCreated,
                ])
            } else {
                Ok(vec![request.mutation])
            }
        })
    }
    fn read_review_write_result(
        &self,
        _: ReviewMutationRequest,
        id: u64,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewReceipt, RemoteFailure>> + Send + '_>> {
        Box::pin(async move { Ok(ReviewReceipt::review(id, None, None)) })
    }
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteFailure>> + Send + '_>> {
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
            if request.resource.kind == RecoveryResourceKind::Notification {
                assert_eq!(request.resource.number, 9_007_199_254_740_993);
                assert_eq!(request.mutation, captured);
                if self.uncertain {
                    return ReviewMutationOutcome::OutcomeUnknown(RemoteFailure {
                        source: None,
                        kind: RemoteFailureKind::Transport,
                        message: "unknown notification response".into(),
                    });
                }
                let expected = [
                    ReviewMutation::NotificationRead,
                    ReviewMutation::NotificationUnsubscribe,
                    ReviewMutation::NotificationDone,
                ];
                assert_eq!(request.mutation, expected[call]);
                return ReviewMutationOutcome::Confirmed(ReviewReceipt::Empty);
            }
            let grouped = matches!(captured, ReviewMutation::ReviewerChange { .. });
            let milestone = matches!(captured, ReviewMutation::MilestoneCreateAndAssign { .. });
            if milestone {
                assert_eq!(record.confirmed_steps.len(), call);
                if call == 1 {
                    assert!(
                        matches!(&record.confirmed_steps[0], ReviewReceipt::Issue(issue) if issue.number == 55)
                    );
                    assert!(matches!(
                        request.mutation,
                        ReviewMutation::MilestoneAssign {
                            milestone_number: Some(55)
                        }
                    ));
                }
            } else if matches!(captured, ReviewMutation::HeaderEdit { .. }) {
                return ReviewMutationOutcome::OutcomeUnknown(RemoteFailure {
                    source: None,
                    kind: RemoteFailureKind::Transport,
                    message: "lost header reply".into(),
                });
            } else if grouped {
                assert_eq!(record.confirmed_steps.len(), call);
                if call == 1 {
                    assert_eq!(
                        record.confirmed_steps[0],
                        ReviewReceipt::review(7, None, None)
                    );
                }
            } else {
                assert!(
                    matches!(captured,ReviewMutation::ConversationCreate {body} if body=="exact\r\nbody")
                );
            }
            if self.uncertain && ((!grouped && !milestone) || call == 1) {
                ReviewMutationOutcome::OutcomeUnknown(RemoteFailure {
                    source: None,
                    kind: RemoteFailureKind::Transport,
                    message: "connection lost".into(),
                })
            } else if milestone && call == 0 {
                ReviewMutationOutcome::Confirmed(ReviewReceipt::milestone(55, "Release".into()))
            } else if request.resource.kind == RecoveryResourceKind::Issue {
                ReviewMutationOutcome::Confirmed(ReviewReceipt::comment(
                    ConfirmedComment {
                        id: 7,
                        node_id: "COMMENT".into(),
                        body: "exact\r\nbody".into(),
                        html_url: "https://github.com/owner/repo/issues/1#issuecomment-7".into(),
                    },
                    request.actor_node_id,
                ))
            } else {
                ReviewMutationOutcome::Confirmed(ReviewReceipt::review(7, None, None))
            }
        })
    }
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
async fn notification_count_is_read_only_and_confirmed_actions_release_the_thread() -> Result<()> {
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
    assert_eq!(remote.calls.load(Ordering::SeqCst), 0);
    for action in [
        NotificationAction::Read,
        NotificationAction::Unsubscribe,
        NotificationAction::Done,
    ] {
        service
            .notification_action(remote.clone(), notification(action))
            .await?;
    }
    assert_eq!(remote.calls.load(Ordering::SeqCst), 3);
    Ok(())
}

#[tokio::test]
async fn notification_uncertainty_blocks_a_second_action_on_the_same_thread() -> Result<()> {
    let (_directory, service, remote) = setup(false, true);
    let request = notification(NotificationAction::Unsubscribe);
    let resource = RecoveryResource {
        repository: request.repository.clone(),
        kind: RecoveryResourceKind::Notification,
        number: 9_007_199_254_740_993,
    };
    let failure = service
        .notification_action(remote.clone(), request)
        .await
        .unwrap_err();
    assert!(
        failure
            .to_string()
            .contains("unknown notification response")
    );
    let record = service.recovery_inspect(resource).await?.unwrap();
    assert!(matches!(record.state, RecoveryPhase::OutcomeUnknown { .. }));
    assert_eq!(
        record.capture.submitted.mutation,
        ReviewMutation::NotificationUnsubscribe
    );
    assert!(
        service
            .notification_action(remote.clone(), notification(NotificationAction::Done))
            .await
            .is_err()
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    Ok(())
}

fn observed_header() -> HeaderValues {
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
    let observed = observed_header();
    let mut expected = HeaderEdit::pull_request("PR_node");
    expected.set(
        "labels",
        &observed.labels,
        r#""docs, examples", remote, "say ""yes""", bug"#,
    )?;
    expected.set("assignees", &observed.assignees, "ben, dee, cy")?;
    assert_eq!(edit.pending(&observed)?, expected);
    Ok(())
}

#[test]
fn retargeting_a_pr_requires_the_captured_base_even_for_a_valid_rename() -> Result<()> {
    let mut edit = HeaderEdit::pull_request("PR_node");
    edit.set("title", "Fix documentation", "Fix manual")?;
    edit.set("base", "release", "develop")?;
    assert!(
        edit.pending(&observed_header())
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
    assert!(edit.pending(&observed_header())?.is_empty());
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
    capture.mutation = ReviewMutation::ReviewerChange {
        add: ReviewerSelection {
            reviewer: vec!["new".into()],
            team: vec![],
        },
        remove: ReviewerSelection {
            reviewer: vec!["old".into()],
            team: vec![],
        },
    };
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
        wrong_actor,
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
        ReviewMutation::ReplyCreate {
            body: "inline".into(),
            parent_comment_id: 1,
        },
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
async fn uncertain_issue_reply_survives_restart_without_reposting_on_save() -> Result<()> {
    let (_directory, service, remote) = setup(false, true);
    let mut capture = request();
    capture.resource.kind = RecoveryResourceKind::Issue;
    capture.parent_node_id = Some("ISSUE".into());
    let record = service
        .review_mutation(remote.clone(), capture.clone())
        .await?;
    assert!(matches!(record.state, RecoveryPhase::OutcomeUnknown { .. }));
    drop(service);
    let restarted = GithubService::default();
    restarted.configure_recovery(remote.store.directory().into())?;
    capture.operation_id = "operation-2".into();
    assert!(
        restarted
            .review_mutation(remote.clone(), capture.clone())
            .await
            .is_err()
    );
    assert_eq!(remote.calls.load(Ordering::SeqCst), 1);
    assert_eq!(remote.store.inspect(&capture.resource)?, Some(record));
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
    draft.review_comments = Some(Vec::new());
    draft.review_comment_text = Some("newer unsent text".into());
    service
        .recovery_settle_draft(result.resource.clone(), result.capture.operation_id, draft)
        .await
        .unwrap();
    let saved = service
        .review_draft::<Review>(result.resource)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(saved.review_comment_text.unwrap(), "newer unsent text");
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
