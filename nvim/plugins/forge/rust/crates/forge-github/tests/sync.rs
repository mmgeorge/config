use forge_github::pull_request::{
    PullRequestMutation, PullRequestMutationOutcome, PullRequestState, PullRequestTarget,
};
use std::collections::VecDeque;
use std::future::Future;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use forge_github::error::Result;
use forge_github::issue_store::IssueStore;
use forge_github::lease::RepositoryLease;
use forge_github::model::{ClosedIssue, GithubRepositoryId, IssueDetail, IssueRecord, SnapshotState, SyncScope};
use forge_github::remote::{
    GithubRemote, IssueDetailRequest, IssuePage, IssuePageRequest, RemoteFailure, RemoteFailureKind,
};
use forge_github::service::{GithubService, IssueOperation};
use forge_github::sync::SyncRequest;

#[derive(serde::Deserialize)]
struct PublishedSnapshot {
    issue_count: usize,
    revision: u64,
}

#[derive(Default)]
struct RemoteFixture {
    page: Mutex<VecDeque<Result<IssuePage, RemoteFailure>>>,
    request: Mutex<Vec<IssuePageRequest>>,
    snapshot: Option<PathBuf>,
    observed_count: Mutex<Vec<usize>>,
}

impl GithubRemote for RemoteFixture {
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
        _: bool,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteFailure>> + Send + '_>> {
        panic!("unexpected PR state read")
    }
    fn mutate_pull_request(
        &self,
        _: PullRequestTarget,
        _: PullRequestMutation,
    ) -> Pin<Box<dyn Future<Output = PullRequestMutationOutcome> + Send + '_>> {
        panic!("unexpected PR state mutation")
    }

    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::metadata::RepositoryUsers, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        panic!("issue sync must not read repository users")
    }

    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteFailure>> + Send + '_>> {
        panic!("issue sync must not fetch details")
    }

    fn read_issues(
        &self,
        request: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteFailure>> + Send + '_>> {
        self.request.lock().unwrap().push(request);
        if let Some(path) = &self.snapshot {
            let count = std::fs::read(path)
                .ok()
                .map(|bytes| {
                    serde_json::from_slice::<PublishedSnapshot>(&bytes)
                        .unwrap()
                        .issue_count
                })
                .unwrap_or(0);
            self.observed_count.lock().unwrap().push(count);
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
        _: bool,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteFailure>> + Send + '_>> {
        panic!("unexpected PR state read")
    }
    fn mutate_pull_request(
        &self,
        _: PullRequestTarget,
        _: PullRequestMutation,
    ) -> Pin<Box<dyn Future<Output = PullRequestMutationOutcome> + Send + '_>> {
        panic!("unexpected PR state mutation")
    }

    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::metadata::RepositoryUsers, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        panic!("issue sync must not read repository users")
    }

    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteFailure>> + Send + '_>> {
        panic!("issue sync must not fetch details")
    }

    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteFailure>> + Send + '_>> {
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
        IssueStore::new(directory.join("issues.sqlite"), "owner/repo", Duration::ZERO)?,
        SyncRequest {
            repository: GithubRepositoryId::new("github.com", "Owner", "Repo").unwrap(),
            scope: SyncScope::Open,
            manual: true,
            snapshot: directory.join("open-snapshot.json"),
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
            body: Some("Excluded from completion".into()),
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
async fn history_publishes_each_page_and_incremental_refresh_stops_at_high_water() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (store, request) = request(root.path())?;
    let remote = Arc::new(RemoteFixture {
        page: Mutex::new(VecDeque::from([
            Ok(page(2, "2026-09-07T02:00:00Z", Some("second"))),
            Ok(page(1, "2026-09-07T01:00:00Z", None)),
        ])),
        snapshot: Some(request.snapshot.clone()),
        ..Default::default()
    });
    let service = GithubService::default();
    let outcome = service
        .sync(remote.clone(), store.clone(), request.clone(), None)
        .await?;
    assert_eq!((outcome.pages, outcome.fetched), (2, 2));
    assert_eq!(*remote.observed_count.lock().unwrap(), vec![0, 1]);
    {
        let history = remote.request.lock().unwrap();
        assert!(!history[0].incremental && history[0].cursor.is_none());
        assert_eq!(history[1].cursor.as_deref(), Some("second"));
    }
    assert_eq!(
        store.read_state()?.open_high_water.as_deref(),
        Some("2026-09-07T02:00:00Z")
    );
    let snapshot = std::fs::read_to_string(&request.snapshot)?;
    assert!(!snapshot.contains("Excluded from completion"));
    let mut closed = page(2, "2026-09-07T03:00:00Z", None);
    closed.issues.clear();
    closed.closed = vec![
        ClosedIssue { number: 2, updated_at: "2026-09-07T03:00:00Z".into() },
        ClosedIssue { number: 37, updated_at: "2026-09-07T02:30:00Z".into() },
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
    assert_eq!(store.snapshot(SnapshotState::Open)?.issue_count, 1);
    let all = store.snapshot(SnapshotState::All)?;
    assert_eq!(all.issue_count, 2);
    assert_eq!(all.issues[0].title, "Issue 2");
    assert_eq!(all.issues[0].state, "CLOSED");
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
    closed.closed.push(ClosedIssue { number: 1, updated_at: original.into() });
    let mut changes = page(2, "2026-09-07T03:00:00Z", None);
    changes.closed.push(ClosedIssue { number: 9, updated_at: original.into() });
    changes.next_closed_cursor = Some("older".into());
    remote.page.lock().unwrap().extend([
        Ok(page(1, original, None)),
        Ok(changes.clone()),
        Err(RemoteFailure { source: None, kind: RemoteFailureKind::Transport, message: "offline".into() }),
        Ok(changes),
        Ok(closed),
    ]);
    service.sync(remote.clone(), store.clone(), request.clone(), None).await?;
    assert!(service.sync(remote.clone(), store.clone(), request.clone(), None).await.is_err());
    assert_eq!(store.read_state()?.open_high_water.as_deref(), Some(original));
    request.manual = false;
    service.sync(remote.clone(), store.clone(), request, None).await?;
    {
        let history = remote.request.lock().unwrap();
        assert!(history[1].include_open && history[1].include_closed);
        assert_eq!(history[4].since.as_deref(), Some(original));
        assert!(!history[4].include_open && history[4].include_closed);
        assert_eq!(history[4].closed_cursor.as_deref(), Some("older"));
    }
    assert!(store.snapshot(SnapshotState::Open)?.issues.iter().all(|row| row.number != 1));
    assert_drained(&service).await;
    Ok(())
}

#[tokio::test]
async fn automatic_refresh_restores_missing_snapshot_without_network_access() -> Result<()> {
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
    for missing in [false, true] {
        if missing {
            std::fs::remove_file(&request.snapshot)?;
        }
        let outcome = service
            .sync(remote.clone(), store.clone(), request.clone(), None)
            .await?;
        assert!(!outcome.refreshed);
        assert_eq!(remote.request.lock().unwrap().len(), 1);
    }
    let published: PublishedSnapshot = serde_json::from_slice(&std::fs::read(&request.snapshot)?)?;
    assert_eq!(published.revision, store.read_state()?.revision);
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
        Err(RemoteFailure {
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
    let snapshot = std::fs::read(&request.snapshot)?;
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
    assert_eq!(std::fs::read(&request.snapshot)?, snapshot);
    assert_eq!(store.read_state()?.issue_count, 1);
    remote
        .page
        .lock()
        .unwrap()
        .push_back(Ok(page(1, "2026-09-07T01:00:00Z", None)));
    let (progress, observed) = tokio::sync::watch::channel(Default::default());
    let restarted = GithubService::default();
    restarted
        .sync(remote.clone(), store.clone(), request, Some(progress))
        .await?;
    assert_eq!(observed.borrow().fetched, 2);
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
            .execute(store.clone(), IssueOperation::State {})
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
