use std::{
    collections::VecDeque,
    future::Future,
    pin::Pin,
    sync::{Arc, Mutex},
};

use forge_github::error::Result;
use forge_github::{
    comment::*,
    metadata::RepositoryUsers,
    model::{GithubRepositoryId, IssueDetail},
    pull_request::{PullRequestState, PullRequestTarget},
    remote::{GithubRemote, IssueDetailRequest, IssuePage, IssuePageRequest, RemoteError},
    service::GithubService,
};

struct Remote {
    read: Mutex<VecDeque<Option<CommentState>>>,
}

impl GithubRemote for Remote {
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>> {
        panic!("unexpected PR state read")
    }

    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteError>> + Send + '_>> {
        panic!("unexpected metadata read")
    }

    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>> {
        panic!("unexpected issue read")
    }

    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>> {
        panic!("unexpected detail read")
    }

    fn read_comment(
        &self,
        _: CommentTarget,
    ) -> Pin<Box<dyn Future<Output = Result<Option<CommentState>, RemoteError>> + Send + '_>> {
        Box::pin(async {
            Ok(self
                .read
                .lock()
                .unwrap()
                .pop_front()
                .expect("unexpected read"))
        })
    }
}

fn target() -> CommentTarget {
    CommentTarget {
        pull_request: PullRequestTarget {
            repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
            number: 7,
            node_id: "PR_test".into(),
        },
        node_id: "COMMENT_test".into(),
        database_id: 123,
    }
}

fn state(body: &str) -> CommentState {
    CommentState {
        id: "COMMENT_test".into(),
        database_id: 123,
        body: body.into(),
        url: "https://github.com/owner/repo/pull/7#issuecomment-123".into(),
        viewer_did_author: true,
    }
}

#[tokio::test]
async fn reconciliation_rejects_foreign_comments_and_reports_missing_ones() {
    let service = GithubService::default();
    let mut foreign = state("old");
    foreign.url = "https://github.com/owner/repo/pull/8#issuecomment-123".into();
    let remote = Arc::new(Remote {
        read: Mutex::new(vec![Some(foreign), Some(state("remote body")), None].into()),
    });
    let mut invalid = target();
    invalid.database_id = 0;
    assert!(
        service
            .reconcile_comment(remote.clone(), invalid)
            .await
            .is_err()
    );
    assert!(
        service
            .reconcile_comment(remote.clone(), target())
            .await
            .is_err()
    );
    let observed = service
        .reconcile_comment(remote.clone(), target())
        .await
        .unwrap();
    assert!(
        matches!(observed, CommentResult::Reconciled { state: Some(state) } if state.body == "remote body")
    );
    let missing = service.reconcile_comment(remote, target()).await.unwrap();
    assert!(matches!(missing, CommentResult::Reconciled { state: None }));
}
