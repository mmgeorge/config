use forge_github::pull_request::{PullRequestState, PullRequestTarget};
use std::collections::VecDeque;
use std::future::Future;
use std::pin::Pin;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use forge_github::error::Result;
use forge_github::issue_store::IssueStore;
use forge_github::lease::RepositoryLease;
use forge_github::model::{ClosedIssue, GithubRepositoryId, IssueDetail, IssueRecord, SyncScope};
use forge_github::remote::{
    GithubRemote, IssueDetailRequest, IssuePage, IssuePageRequest, RemoteError, RemoteFailureKind,
};
use forge_github::service::{GithubService, IssueOperation};
use forge_github::sync::SyncRequest;

#[derive(Default)]
struct RemoteFixture {
    page: Mutex<VecDeque<Result<IssuePage, RemoteError>>>,
    request: Mutex<Vec<IssuePageRequest>>,
    store: Option<IssueStore>,
    row_counts: Mutex<Vec<usize>>,
}

impl GithubRemote for RemoteFixture {
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>> {
        panic!("unexpected PR state read")
    }

    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::metadata::RepositoryUsers, RemoteError>>
                + Send
                + '_,
        >,
    > {
        panic!("issue sync must not read repository users")
    }

    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>> {
        panic!("issue sync must not fetch details")
    }

    fn read_issues(
        &self,
        request: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>> {
        self.request.lock().unwrap().push(request);
        if let Some(store) = &self.store {
            let count = store.open_issues().unwrap().len();
            self.row_counts.lock().unwrap().push(count);
        }
        let result = self
            .page
            .lock()
            .unwrap()
            .pop_front()
            .expect("unexpected remote request");
        Box::pin(async move { result })
    }
}

struct BlockedRemote {
    started: tokio::sync::Notify,
    release: tokio::sync::Notify,
}

impl GithubRemote for BlockedRemote {
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>> {
        panic!("unexpected PR state read")
    }

    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::metadata::RepositoryUsers, RemoteError>>
                + Send
                + '_,
        >,
    > {
        panic!("issue sync must not read repository users")
    }

    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>> {
        panic!("issue sync must not fetch details")
    }

    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            self.started.notify_one();
            self.release.notified().await;
            Ok(page(1, "2026-09-07T00:00:00Z", None))
        })
    }
}

fn request(root: &std::path::Path) -> Result<(IssueStore, SyncRequest)> {
    let directory = root.join("repo/issues");
    Ok((
        IssueStore::new(
            directory.join("issues.sqlite"),
            "owner/repo",
            Duration::ZERO,
        )?,
        SyncRequest {
            repository: GithubRepositoryId::new("github.com", "Owner", "Repo").unwrap(),
            scope: SyncScope::Open,
            manual: true,
        },
    ))
}

fn page(number: u64, updated: &str, cursor: Option<&str>) -> IssuePage {
    IssuePage {
        closed: Vec::new(),
        next_closed_cursor: None,
        issues: vec![IssueRecord {
            repo: "owner/repo".into(),
            number,
            title: format!("Issue {number}"),
            state: "OPEN".into(),
            url: format!("https://github.com/owner/repo/issues/{number}"),
            created_at: None,
            updated_at: Some(updated.into()),
            body: Some("Issue description".into()),
            metadata: None,
            labels: vec![],
        }],
        next_cursor: cursor.map(str::to_owned),
        total_count: Some(2),
        rate_remaining: Some(100),
    }
}

async fn assert_drained(service: &GithubService) {
    assert_eq!(
        service
            .shutdown(Duration::from_secs(2))
            .await
            .unfinished_jobs,
        0
    );
}

#[tokio::test]
async fn history_commits_each_page_and_incremental_refresh_stops_at_high_water() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (store, request) = request(root.path())?;
    let remote = Arc::new(RemoteFixture {
        page: Mutex::new(VecDeque::from([
            Ok(page(2, "2026-09-07T02:00:00Z", Some("second"))),
            Ok(page(1, "2026-09-07T01:00:00Z", None)),
        ])),
        store: Some(store.clone()),
        ..Default::default()
    });
    let service = GithubService::default();
    let outcome = service
        .sync(remote.clone(), store.clone(), request.clone(), None)
        .await?;
    assert_eq!((outcome.pages, outcome.fetched), (2, 2));
    assert_eq!(*remote.row_counts.lock().unwrap(), vec![0, 1]);
    {
        let history = remote.request.lock().unwrap();
        assert!(!history[0].incremental && history[0].cursor.is_none());
        assert_eq!(history[1].cursor.as_deref(), Some("second"));
    }
    assert_eq!(
        store.read_state()?.open_high_water.as_deref(),
        Some("2026-09-07T02:00:00Z")
    );
    let mut closed = page(2, "2026-09-07T03:00:00Z", None);
    closed.issues.clear();
    closed.closed = vec![
        ClosedIssue {
            number: 2,
            updated_at: "2026-09-07T03:00:00Z".into(),
        },
        ClosedIssue {
            number: 37,
            updated_at: "2026-09-07T02:30:00Z".into(),
        },
    ];
    remote.page.lock().unwrap().push_back(Ok(closed));
    assert_eq!(
        service
            .sync(remote.clone(), store.clone(), request.clone(), None)
            .await?
            .pages,
        1
    );
    assert!(remote.request.lock().unwrap()[2].incremental);
    assert!(remote.request.lock().unwrap()[2].cursor.is_none());
    assert_eq!(store.open_issues()?.len(), 1);
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the closed issue persisted outside the open issue list"
    )]
    let database = rusqlite::Connection::open(root.path().join("repo/issues/issues.sqlite"))?;
    let closed: String =
        database.query_row("SELECT title FROM issues WHERE state='CLOSED'", [], |row| {
            row.get(0)
        })?;
    assert_eq!(closed, "Issue 2");
    assert_drained(&service).await;
    Ok(())
}

#[tokio::test]
async fn interrupted_refresh_retries_past_equal_timestamps_to_find_closures() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (store, mut request) = request(root.path())?;
    let remote = Arc::new(RemoteFixture::default());
    let service = GithubService::default();
    let original = "2026-09-07T02:00:00Z";
    let mut closed = page(1, original, None);
    closed.issues.clear();
    closed.closed.push(ClosedIssue {
        number: 1,
        updated_at: original.into(),
    });
    let mut changes = page(2, "2026-09-07T03:00:00Z", None);
    changes.closed.push(ClosedIssue {
        number: 9,
        updated_at: original.into(),
    });
    changes.next_closed_cursor = Some("older".into());
    remote.page.lock().unwrap().extend([
        Ok(page(1, original, None)),
        Ok(changes.clone()),
        Err(RemoteError {
            source: None,
            kind: RemoteFailureKind::Transport,
            message: "offline".into(),
        }),
        Ok(changes),
        Ok(closed),
    ]);
    service
        .sync(remote.clone(), store.clone(), request.clone(), None)
        .await?;
    assert!(
        service
            .sync(remote.clone(), store.clone(), request.clone(), None)
            .await
            .is_err()
    );
    assert_eq!(
        store.read_state()?.open_high_water.as_deref(),
        Some(original)
    );
    request.manual = false;
    service
        .sync(remote.clone(), store.clone(), request, None)
        .await?;
    {
        let history = remote.request.lock().unwrap();
        assert!(history[1].include_open && history[1].include_closed);
        assert_eq!(history[4].since.as_deref(), Some(original));
        assert!(!history[4].include_open && history[4].include_closed);
        assert_eq!(history[4].closed_cursor.as_deref(), Some("older"));
    }
    assert!(store.open_issues()?.iter().all(|row| row.number != 1));
    assert_drained(&service).await;
    Ok(())
}

#[tokio::test]
async fn automatic_refresh_skips_recently_checked_issues_without_network_access() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (store, mut request) = request(root.path())?;
    let remote = Arc::new(RemoteFixture::default());
    remote
        .page
        .lock()
        .unwrap()
        .push_back(Ok(page(1, "2026-09-07T01:00:00Z", None)));
    let service = GithubService::default();
    service
        .sync(remote.clone(), store.clone(), request.clone(), None)
        .await?;
    request.manual = false;
    let outcome = service
        .sync(remote.clone(), store.clone(), request, None)
        .await?;
    assert!(!outcome.refreshed);
    assert_eq!(remote.request.lock().unwrap().len(), 1);
    assert_eq!(store.open_issues()?.len(), 1);
    assert_drained(&service).await;
    Ok(())
}

#[tokio::test]
async fn failed_history_resumes_committed_cursor_and_repeated_cursor_does_not_commit() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let (store, request) = request(root.path())?;
    let remote = Arc::new(RemoteFixture::default());
    remote.page.lock().unwrap().extend([
        Ok(page(2, "2026-09-07T02:00:00Z", Some("resume"))),
        Err(RemoteError {
            source: None,
            kind: RemoteFailureKind::Transport,
            message: "offline".into(),
        }),
    ]);
    let service = GithubService::default();
    assert!(
        service
            .sync(remote.clone(), store.clone(), request.clone(), None)
            .await
            .is_err()
    );
    assert_eq!(store.read_state()?.open_cursor.as_deref(), Some("resume"));
    remote
        .page
        .lock()
        .unwrap()
        .push_back(Ok(page(1, "2026-09-07T01:00:00Z", Some("resume"))));
    assert!(
        service
            .sync(remote.clone(), store.clone(), request.clone(), None)
            .await
            .unwrap_err()
            .to_string()
            .contains("repeated")
    );
    let committed = store.open_issues()?;
    assert_eq!(committed.len(), 1);
    assert_eq!(committed[0].number, 2);
    remote
        .page
        .lock()
        .unwrap()
        .push_back(Ok(page(1, "2026-09-07T01:00:00Z", None)));
    let (progress, updates) = tokio::sync::watch::channel(Default::default());
    let restarted = GithubService::default();
    restarted
        .sync(remote.clone(), store.clone(), request, Some(progress))
        .await?;
    assert_eq!(updates.borrow().fetched, 2);
    assert_drained(&restarted).await;
    assert_eq!(
        remote
            .request
            .lock()
            .unwrap()
            .last()
            .unwrap()
            .cursor
            .as_deref(),
        Some("resume")
    );
    assert!(store.read_state()?.open_historical_complete);
    assert_drained(&service).await;
    Ok(())
}

#[tokio::test]
async fn remote_wait_and_abandoned_caller_retain_deletion_and_sync_exclusion() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (store, request) = request(root.path())?;
    let remote = Arc::new(BlockedRemote {
        started: Default::default(),
        release: Default::default(),
    });
    let service = GithubService::default();
    let caller = {
        let service = service.clone();
        let store = store.clone();
        let request = request.clone();
        let remote = remote.clone();
        tokio::spawn(async move { service.sync(remote, store, request, None).await })
    };
    remote.started.notified().await;
    caller.abort();
    assert!(caller.await.unwrap_err().is_cancelled());
    let directory = root.path().join("repo");
    assert!(RepositoryLease::deletion(&directory).is_err());
    assert!(RepositoryLease::sync(&directory).is_err());
    assert!(
        service
            .execute(store.clone(), IssueOperation::DeleteCache {})
            .await
            .is_err()
    );
    assert!(
        service
            .execute(
                store.clone(),
                IssueOperation::Search {
                    search: Box::default()
                }
            )
            .await
            .is_ok()
    );
    let independent = GithubService::default();
    assert!(
        independent
            .execute(store, IssueOperation::DeleteCache {})
            .await
            .is_err()
    );
    service.close();
    assert_drained(&service).await;
    assert!(RepositoryLease::deletion(&directory).is_ok());
    assert_drained(&independent).await;
    Ok(())
}

#[test]
fn remote_identity_normalizes_components_and_rejects_path_or_url_injection() {
    let first = GithubRepositoryId::new("GITHUB.COM.", "Owner", "Repo").unwrap();
    assert_eq!(first.repository_name(), "owner/repo");
    assert_eq!(first.hostname(), "github.com");
    assert_ne!(
        first,
        GithubRepositoryId::new("enterprise.example", "owner", "repo").unwrap()
    );
    for (host, owner, name) in [
        ("https://github.com", "owner", "repo"),
        ("github.com", "../owner", "repo"),
        ("github.com", "owner", ".."),
        ("github.com", "owner", "repo/child"),
    ] {
        assert!(GithubRepositoryId::new(host, owner, name).is_err());
    }
    #[derive(serde::Serialize)]
    struct InvalidIdentity {
        hostname: &'static str,
        owner: &'static str,
        name: &'static str,
    }
    let input = serde_json::to_vec(&InvalidIdentity {
        hostname: "github.com",
        owner: "owner",
        name: "../repo",
    })
    .unwrap();
    assert!(serde_json::from_slice::<GithubRepositoryId>(&input).is_err());
}
