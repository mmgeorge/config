use std::collections::HashSet;
use std::fs;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::thread;
use std::time::{Duration, Instant};

use crate::error::{Context, GithubError, Result};
use redb::{Database, ReadableTable, TableDefinition};

use crate::completion::snapshot_matches;
use crate::lease::RepositoryLease;
use crate::model::*;
use crate::publication::publish_json;

const ISSUES_TABLE: TableDefinition<&str, &str> = TableDefinition::new("issues");
const TERMS_TABLE: TableDefinition<&str, u64> = TableDefinition::new("issue_terms");
const LABELS_TABLE: TableDefinition<&str, u64> = TableDefinition::new("issue_labels");
const SYNC_TABLE: TableDefinition<&str, &str> = TableDefinition::new("sync_state");
const DB_LOCK_RETRY_MS: u64 = 100;
const MAX_ISSUE_REVISION: u64 = 9_007_199_254_740_991;

/// Repository issue storage with no database handle retained between operations.
///
/// Methods block during disk access and lock contention. Async callers must use an owned blocking
/// worker. Each operation opens and closes redb, preserving access between independent processes.
/// Opening failures and database panics return errors without replacing the database.
#[derive(Clone, Debug)]
pub struct IssueStore {
    database_path: PathBuf,
    repo: String,
    lock_timeout: Duration,
}

impl IssueStore {
    /// Validates the repository name without opening a database or creating directories.
    ///
    /// `repo` accepts the existing owner/name and github.com URL forms. `lock_timeout` bounds retry
    /// waits for redb contention, excluding time spent inside native database calls.
    pub fn new(database_path: PathBuf, repo: &str, lock_timeout: Duration) -> Result<Self> {
        Ok(Self {
            database_path,
            repo: normalize_repo(repo)?,
            lock_timeout,
        })
    }

    /// Commits one page, replacing issue indexes and updating sync state in one redb transaction.
    /// Serialization failures precede commit. Callers must reload after a database commit error
    /// before assuming the page was rolled back.
    pub fn upsert_page(&self, scope: SyncScope, page: PageInput) -> Result<UpsertOutput> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        upsert_page(&database, &self.repo, Some(scope), page)
    }

    /// Reads persisted synchronization state, initializing an empty database when absent.
    pub fn read_state(&self) -> Result<RepoSyncState> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        read_state(&database, &self.repo)
    }

    /// Reads one detail record, preserving an explicit `found: false` result for cache misses.
    /// Database and stored-JSON failures return errors instead of cache misses.
    pub fn read_detail(&self, number: u64) -> Result<DetailOutput> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        Ok(detail_output(
            &self.repo,
            number,
            read_detail(&database, &self.repo, number)?,
        ))
    }

    /// Reads details in request order within one transaction, including misses and repeated IDs.
    pub fn read_details(&self, number: &[u64]) -> Result<DetailsOutput> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        Ok(DetailsOutput {
            repo: self.repo.clone(),
            details: read_details(&database, &self.repo, number)?,
        })
    }

    /// Update the issue index without persisting conversation content or advancing sync cursors.
    pub fn upsert_detail(&self, number: u64, mut detail: DetailRecord) -> Result<DetailRecord> {
        let _lease = self.operation_lease()?;
        detail.repo = self.repo.clone();
        detail.number = number;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        upsert_detail(&database, &self.repo, number, &detail)?;
        Ok(detail)
    }

    /// Reads completion metadata ordered by descending update time and then ascending issue number.
    /// Issue bodies are excluded. Database and stored-JSON failures return errors.
    pub fn snapshot(&self, state: SnapshotState) -> Result<SnapshotOutput> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        snapshot(&database, &self.repo, state)
    }

    /// Atomically replaces a JSON completion snapshot while retaining database publication ownership.
    ///
    /// Serialization, write, sync, and replacement failures preserve the previous snapshot. The
    /// output must differ from the database path. Success returns the published issue count.
    /// File sync precedes replacement, but directory-entry durability across power loss is not proven.
    pub fn publish_snapshot(&self, state: SnapshotState, output: &Path) -> Result<usize> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        self.validate_snapshot_output(output)?;
        let snapshot = snapshot(&database, &self.repo, state)?;
        publish_json(output, &snapshot)?;
        Ok(snapshot.issue_count)
    }

    /// Repairs missing, legacy, or mismatched completion files before a caller adopts their state.
    /// A database without a committed issue page does not create a successful empty snapshot.
    pub fn reconcile_snapshot(
        &self,
        filter: SnapshotState,
        output: &Path,
    ) -> Result<SnapshotRecovery> {
        let _lease = self.operation_lease()?;
        let database = open_database_with_timeout(&self.database_path, self.lock_timeout)?;
        self.validate_snapshot_output(output)?;
        let state = read_state(&database, &self.repo)?;
        let ready = state.revision > 0
            || state.issue_count > 0
            || state.open_historical_complete
            || state.all_historical_complete;
        let republished = ready && !snapshot_matches(output, &self.repo, filter, state.revision)?;
        if republished {
            publish_json(output, &snapshot(&database, &self.repo, filter)?)?;
        }
        Ok(SnapshotRecovery {
            state,
            ready,
            republished,
        })
    }

    fn validate_snapshot_output(&self, output: &Path) -> Result<()> {
        if output.exists() && fs::canonicalize(output)? == fs::canonicalize(&self.database_path)? {
            return Err(GithubError::Invalid(
                "issue snapshot output must not replace its database".to_string(),
            ));
        }
        Ok(())
    }

    /// Removes the repository cache under exclusive ownership after closing its database.
    ///
    /// Only the current `repository/issues/issues.redb` layout permits repository deletion.
    /// Contention and database failures preserve the directory. Filesystem removal errors can leave
    /// a partially removed directory and are reported without an automatic retry.
    pub fn delete_repository_cache(&self) -> Result<bool> {
        crate::error::ensure!(
            self.database_path.file_name() == Some(std::ffi::OsStr::new("issues.redb"))
                && self.database_path.parent().and_then(Path::file_name)
                    == Some(std::ffi::OsStr::new("issues")),
            "repository deletion requires the current issues/issues.redb layout"
        );
        let directory = self.repository_directory()?;
        let _lease = RepositoryLease::deletion(&directory)?;
        let directory = match fs::canonicalize(&directory) {
            Ok(directory) => directory,
            Err(failure) if failure.kind() == std::io::ErrorKind::NotFound => return Ok(false),
            Err(failure) => return Err(failure).context("resolve repository cache for deletion"),
        };
        let issue_directory = directory.join("issues");
        crate::error::ensure!(
            !issue_directory.join("sync.lock").try_exists()?,
            "Busy: repository issue sync owns its cache"
        );
        if issue_directory.exists() {
            crate::error::ensure!(
                fs::canonicalize(&issue_directory)? == issue_directory,
                "repository issue directory must not redirect deletion ownership"
            );
        }
        if self.database_path.exists() {
            let resolved = fs::canonicalize(&self.database_path)?;
            crate::error::ensure!(
                resolved == issue_directory.join("issues.redb"),
                "repository database must remain inside its cache directory"
            );
            drop(
                open_database_with_timeout(&resolved, Duration::ZERO).context(
                    "Busy or unavailable: repository database cannot be closed for deletion",
                )?,
            );
        }
        fs::remove_dir_all(&directory)
            .with_context(|| format!("remove repository cache {}", directory.display()))?;
        Ok(true)
    }

    fn operation_lease(&self) -> Result<RepositoryLease> {
        RepositoryLease::operation(&self.repository_directory()?)
    }

    pub(crate) fn repository_directory(&self) -> Result<PathBuf> {
        let database = std::path::absolute(&self.database_path)?;
        let parent = database
            .parent()
            .context("issue database needs a parent directory")?;
        if parent.file_name() == Some(std::ffi::OsStr::new("issues")) {
            Ok(parent
                .parent()
                .context("issue cache needs a repository directory")?
                .to_owned())
        } else {
            Ok(parent.to_owned())
        }
    }

    pub(crate) fn validate_repository(&self, repository: &GithubRepositoryId) -> Result<()> {
        crate::error::ensure!(
            self.repo == repository.repository_name(),
            "sync identity differs from its issue store"
        );
        Ok(())
    }
}

#[derive(Debug)]
enum OpenDatabaseError {
    Database(redb::DatabaseError),
    Other(GithubError),
    Panic(String),
}

fn open_database_with_timeout(path: &Path, timeout: Duration) -> Result<Database> {
    open_database_observing_lock_waits(path, timeout, || {})
}

/// Calls `on_lock_wait` before each contended retry, which lets tests release a held lock only
/// after the opener has observed it.
fn open_database_observing_lock_waits(
    path: &Path,
    timeout: Duration,
    mut on_lock_wait: impl FnMut(),
) -> Result<Database> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).with_context(|| format!("create {}", parent.display()))?;
    }
    let started = Instant::now();
    loop {
        match try_open_database(path) {
            Ok(database) => return Ok(database),
            Err(OpenDatabaseError::Database(error))
                if is_database_lock_error(&error)
                    && Instant::now().duration_since(started) < timeout =>
            {
                on_lock_wait();
                #[expect(
                    clippy::disallowed_methods,
                    reason = "the issue store opens on a dedicated blocking thread and has no \
                              signal for another process releasing the database lock"
                )]
                thread::sleep(
                    Duration::from_millis(DB_LOCK_RETRY_MS)
                        .min(timeout.saturating_sub(started.elapsed())),
                );
            }
            Err(OpenDatabaseError::Database(error)) => {
                let waited_ms = Instant::now().duration_since(started).as_millis();
                return Err(GithubError::from(error)).with_context(|| {
                    format!(
                        "open {} after waiting {}ms for database lock",
                        path.display(),
                        waited_ms
                    )
                });
            }
            Err(OpenDatabaseError::Panic(message)) => {
                return Err(GithubError::Invalid(format!(
                    "redb panicked while opening {}, database retained for exclusive recovery: {}",
                    path.display(),
                    message
                )));
            }
            Err(OpenDatabaseError::Other(error)) => return Err(error),
        }
    }
}

fn try_open_database(path: &Path) -> std::result::Result<Database, OpenDatabaseError> {
    catch_unwind(AssertUnwindSafe(|| {
        let database = Database::create(path).map_err(OpenDatabaseError::Database)?;
        initialize_tables(&database).map_err(OpenDatabaseError::Other)?;
        Ok(database)
    }))
    .map_err(|payload| OpenDatabaseError::Panic(panic_payload_message(payload)))?
}

fn panic_payload_message(payload: Box<dyn std::any::Any + Send>) -> String {
    match payload.downcast::<String>() {
        Ok(message) => *message,
        Err(payload) => match payload.downcast::<&'static str>() {
            Ok(message) => (*message).to_owned(),
            Err(_) => "unknown panic payload".to_owned(),
        },
    }
}

fn is_database_lock_error(error: &redb::DatabaseError) -> bool {
    let message = error.to_string();
    message.contains("Database already open") || message.contains("Cannot acquire lock")
}

fn initialize_tables(database: &Database) -> Result<()> {
    let transaction = database.begin_write()?;
    {
        transaction.open_table(ISSUES_TABLE)?;
        if transaction.delete_table(TableDefinition::<&str, &str>::new("issue_details"))? {
            // Restart history once so unchanged issues also acquire descriptions.
            let mut sync = transaction.open_table(SYNC_TABLE)?;
            let mut rows = Vec::new();
            for entry in sync.iter()? {
                let (key, value) = entry?;
                let old: RepoSyncState = serde_json::from_str(value.value())?;
                let state = RepoSyncState {
                    revision: old.revision.checked_add(1).context("issue revision exhausted")?,
                    repo: old.repo,
                    issue_count: old.issue_count,
                    ..RepoSyncState::default()
                };
                rows.push((key.value().to_owned(), serde_json::to_string(&state)?));
            }
            for (key, value) in rows {
                sync.insert(key.as_str(), value.as_str())?;
            }
        }
        transaction.open_table(TERMS_TABLE)?;
        transaction.open_table(LABELS_TABLE)?;
        transaction.open_table(SYNC_TABLE)?;
    }
    transaction.commit()?;
    Ok(())
}

fn normalize_repo(repo: &str) -> Result<String> {
    let trimmed = repo
        .trim()
        .trim_start_matches("https://github.com/")
        .trim_end_matches(".git");
    let mut parts = trimmed.split('/');
    let owner = parts.next().unwrap_or("").trim();
    let name = parts.next().unwrap_or("").trim();
    if owner.is_empty() || name.is_empty() || parts.next().is_some() {
        return Err(GithubError::Invalid(format!("invalid GitHub repo: {repo}")));
    }
    Ok(format!("{}/{}", owner.to_lowercase(), name.to_lowercase()))
}

fn issue_key(repo: &str, number: u64) -> String {
    format!("{}\0{:020}", repo, number)
}

fn index_key(repo: &str, value: &str, number: u64) -> String {
    format!("{}\0{}\0{:020}", repo, value, number)
}

fn repo_prefix(repo: &str) -> String {
    format!("{}\0", repo)
}

fn sync_key(repo: &str) -> String {
    repo.to_owned()
}

fn upsert_page(
    database: &Database,
    repo: &str,
    scope: Option<SyncScope>,
    mut page: PageInput,
) -> Result<UpsertOutput> {
    for issue in &mut page.issues {
        issue.repo = repo.to_owned();
    }

    let transaction = database.begin_write()?;
    let received = page.issues.len();
    let mut previous_issues = Vec::new();
    {
        let issues = transaction.open_table(ISSUES_TABLE)?;
        let mut retained = Vec::with_capacity(page.issues.len());
        for mut issue in page.issues {
            let key = issue_key(repo, issue.number);
            if let Some(previous) = issues.get(key.as_str())? {
                let decoded: IssueRecord = serde_json::from_str(previous.value())
                    .with_context(|| format!("decode cached issue #{}", issue.number))?;
                if decoded.updated_at > issue.updated_at {
                    continue;
                } else if scope.is_none() {
                    if let (Some(old), Some(new)) = (&decoded.metadata, &mut issue.metadata) {
                        new.issue_type.clone_from(&old.issue_type);
                        new.projects.clone_from(&old.projects);
                        new.state_reason.clone_from(&old.state_reason);
                        new.parent = old.parent;
                        new.sub_issues_count = old.sub_issues_count;
                    }
                    for label in &mut issue.labels {
                        if let Some(old) = decoded.labels.iter().find(|old| old.name == label.name) {
                            label.clone_from(old);
                        }
                    }
                }
                previous_issues.push(decoded);
            }
            retained.push(issue);
        }
        page.issues = retained;
    }
    {
        let mut terms = transaction.open_table(TERMS_TABLE)?;
        let mut labels = transaction.open_table(LABELS_TABLE)?;
        for issue in &previous_issues {
            remove_issue_indexes(repo, issue, &mut terms, &mut labels)?;
        }
        for issue in &page.issues {
            write_issue_indexes(repo, issue, &mut terms, &mut labels)?;
        }
    }
    {
        let mut issues = transaction.open_table(ISSUES_TABLE)?;
        for issue in &page.issues {
            let key = issue_key(repo, issue.number);
            let encoded = serde_json::to_string(issue)?;
            issues.insert(key.as_str(), encoded.as_str())?;
        }
        for closed in &page.closed {
            let key = issue_key(repo, closed.number);
            let Some(previous) = issues.get(key.as_str())? else {
                continue;
            };
            let mut issue: IssueRecord = serde_json::from_str(previous.value())?;
            drop(previous);
            if issue.updated_at.as_ref().is_some_and(|time| time > &closed.updated_at) {
                continue;
            }
            issue.state = "CLOSED".into();
            issue.updated_at = Some(closed.updated_at.clone());
            let encoded = serde_json::to_string(&issue)?;
            issues.insert(key.as_str(), encoded.as_str())?;
        }
    }

    let state = {
        let mut sync = transaction.open_table(SYNC_TABLE)?;
        let mut state = state_from_table(repo, &sync)?;
        crate::error::ensure!(
            state.revision < MAX_ISSUE_REVISION,
            "issue revision exhausted its exact wire integer range"
        );
        state.revision += 1;
        if let Some(scope) = scope {
            let (complete, cursor, count) = match scope {
                SyncScope::Open => (state.open_historical_complete, &state.open_cursor, &mut state.open_fetched),
                SyncScope::All => (state.all_historical_complete, &state.all_cursor, &mut state.all_fetched),
            };
            *count = if complete || !page.has_next_page || page.completed {
                None
            } else if cursor.is_none() {
                Some(received)
            } else {
                count.map(|prior| prior.checked_add(received).context("issue progress overflow"))
                    .transpose()?
            };
            apply_page_state(&mut state, scope, &page);
        }
        state.issue_count = count_repo_issues_in_transaction(repo, &transaction)?;
        let encoded = serde_json::to_string(&state)?;
        let key = sync_key(repo);
        sync.insert(key.as_str(), encoded.as_str())?;
        state
    };
    transaction.commit()?;

    Ok(UpsertOutput {
        repo: repo.to_owned(),
        upserted: page.issues.len(),
        state,
    })
}

fn read_state(database: &Database, repo: &str) -> Result<RepoSyncState> {
    let transaction = database.begin_read()?;
    let sync = transaction.open_table(SYNC_TABLE)?;
    state_from_table(repo, &sync)
}

fn read_detail(database: &Database, repo: &str, number: u64) -> Result<Option<DetailRecord>> {
    let transaction = database.begin_read()?;
    indexed_detail(&transaction.open_table(ISSUES_TABLE)?, repo, number)
}

fn indexed_detail(
    issues: &impl ReadableTable<&'static str, &'static str>,
    repo: &str,
    number: u64,
) -> Result<Option<DetailRecord>> {
    let key = issue_key(repo, number);
    let Some(encoded) = issues.get(key.as_str())? else { return Ok(None) };
    let row: IssueRecord = serde_json::from_str(encoded.value())?;
    let (Some(fields), Some(body)) = (row.metadata, row.body) else { return Ok(None) };
    let item = IssueDetail {
        kind: "issue".into(),
        repo: repo.to_owned(),
        number,
        node_id: fields.node_id,
        title: row.title,
        state: row.state,
        body,
        body_edited: fields.body_edited,
        url: row.url,
        author: fields.author,
        created_at: row.created_at.unwrap_or_default(),
        updated_at: row.updated_at.unwrap_or_default(),
        labels: row.labels.into_iter().map(|label| label.name).collect(),
        assignees: fields.assignees,
        milestone: fields.milestone,
        projects: fields.project_titles,
        comments_count: fields.comments_count,
        comments: Vec::new(),
        subscription: String::new(),
        is_draft: false,
    };
    Ok(Some(DetailRecord { repo: repo.to_owned(), number, fetched_at: 0, item }))
}

fn detail_output(repo: &str, number: u64, detail: Option<DetailRecord>) -> DetailOutput {
    match detail {
        Some(detail) => DetailOutput {
            repo: repo.to_owned(),
            number,
            found: true,
            fetched_at: None,
            item: Some(detail.item),
        },
        None => DetailOutput {
            repo: repo.to_owned(),
            number,
            found: false,
            fetched_at: None,
            item: None,
        },
    }
}

fn read_details(database: &Database, repo: &str, numbers: &[u64]) -> Result<Vec<DetailOutput>> {
    let transaction = database.begin_read()?;
    let issues = transaction.open_table(ISSUES_TABLE)?;
    let mut output = Vec::with_capacity(numbers.len());
    for number in numbers {
        let detail = indexed_detail(&issues, repo, *number)?;
        output.push(detail_output(repo, *number, detail));
    }
    Ok(output)
}

fn upsert_detail(
    database: &Database,
    repo: &str,
    number: u64,
    detail: &DetailRecord,
) -> Result<()> {
    let item = &detail.item;
    let row = IssueRecord {
        repo: repo.to_owned(),
        number,
        title: item.title.clone(),
        state: item.state.clone(),
        url: item.url.clone(),
        created_at: Some(item.created_at.clone()),
        updated_at: Some(item.updated_at.clone()),
        labels: item.labels.iter().map(|name| LabelRecord {
            name: name.clone(), color: None, description: None,
        }).collect(),
        body: Some(item.body.clone()),
        metadata: Some(IssueMetadata {
            node_id: item.node_id.clone(),
            author: item.author.clone(),
            milestone: item.milestone.clone(),
            project_titles: item.projects.clone(),
            assignees: item.assignees.clone(),
            body_edited: item.body_edited,
            comments_count: item.comments_count,
            ..IssueMetadata::default()
        }),
    };
    upsert_page(database, repo, None, PageInput { issues: vec![row], ..PageInput::default() })?;
    Ok(())
}

fn state_from_table(
    repo: &str,
    sync: &impl ReadableTable<&'static str, &'static str>,
) -> Result<RepoSyncState> {
    let key = sync_key(repo);
    if let Some(encoded) = sync.get(key.as_str())? {
        let mut state: RepoSyncState = serde_json::from_str(encoded.value())?;
        crate::error::ensure!(
            state.revision <= MAX_ISSUE_REVISION,
            "issue revision exceeds its exact wire integer range"
        );
        state.repo = repo.to_owned();
        return Ok(state);
    }
    Ok(RepoSyncState {
        repo: repo.to_owned(),
        ..RepoSyncState::default()
    })
}

fn apply_page_state(state: &mut RepoSyncState, scope: SyncScope, page: &PageInput) {
    // A partial incremental scan restarts from the last completed timestamp.
    if page.has_next_page {
        match scope {
            SyncScope::Open if state.open_historical_complete => {
                state.last_open_checked_at = None;
                return;
            }
            SyncScope::All if state.all_historical_complete => {
                state.last_all_checked_at = None;
                return;
            }
            _ => {}
        }
    }
    let high_water = page.high_water.clone().or_else(|| {
        page.issues
            .iter()
            .filter_map(|issue| issue.updated_at.clone())
            .max()
    });
    match scope {
        SyncScope::Open => {
            state.open_cursor = if page.has_next_page {
                page.cursor.clone()
            } else {
                None
            };
            state.open_total_count = page.total_count;
            if let Some(high_water) = high_water {
                state.open_high_water = max_string(state.open_high_water.take(), high_water);
            }
            if let Some(checked_at) = page.checked_at {
                state.last_open_checked_at = Some(checked_at);
            }
            if page.completed || !page.has_next_page {
                state.open_historical_complete = true;
                state.open_cursor = None;
            }
        }
        SyncScope::All => {
            state.all_cursor = if page.has_next_page {
                page.cursor.clone()
            } else {
                None
            };
            state.all_total_count = page.total_count;
            if let Some(high_water) = high_water {
                state.all_high_water = max_string(state.all_high_water.take(), high_water);
            }
            if let Some(checked_at) = page.checked_at {
                state.last_all_checked_at = Some(checked_at);
            }
            if page.completed || !page.has_next_page {
                state.all_historical_complete = true;
                state.all_cursor = None;
            }
        }
    }
}

fn max_string(current: Option<String>, next: String) -> Option<String> {
    match current {
        Some(current) if current >= next => Some(current),
        _ => Some(next),
    }
}

fn count_repo_issues_in_transaction(
    repo: &str,
    transaction: &redb::WriteTransaction,
) -> Result<u64> {
    let issues = transaction.open_table(ISSUES_TABLE)?;
    let prefix = repo_prefix(repo);
    let mut count = 0;
    for item in issues.range(prefix.as_str()..)? {
        let (key, _) = item?;
        if !key.value().starts_with(&prefix) {
            break;
        }
        count += 1;
    }
    Ok(count)
}

fn snapshot(
    database: &Database,
    repo: &str,
    state_filter: SnapshotState,
) -> Result<SnapshotOutput> {
    let transaction = database.begin_read()?;
    let issues = transaction.open_table(ISSUES_TABLE)?;
    let state = state_from_table(repo, &transaction.open_table(SYNC_TABLE)?)?;
    let prefix = repo_prefix(repo);
    let mut records = Vec::new();
    for item in issues.range(prefix.as_str()..)? {
        let (key, value) = item?;
        if !key.value().starts_with(&prefix) {
            break;
        }
        let issue: IssueRecord = serde_json::from_str(value.value())?;
        if matches!(state_filter, SnapshotState::Open) && !issue.state.eq_ignore_ascii_case("open")
        {
            continue;
        }
        records.push(SnapshotIssueRecord::from(issue));
    }
    records.sort_by(|left, right| {
        right
            .updated_at
            .cmp(&left.updated_at)
            .then_with(|| left.number.cmp(&right.number))
    });
    Ok(SnapshotOutput {
        repo: repo.to_owned(),
        revision: state.revision,
        state: match state_filter {
            SnapshotState::Open => "open",
            SnapshotState::All => "all",
        }
        .to_owned(),
        issue_count: records.len(),
        issues: records,
    })
}

fn remove_issue_indexes(
    repo: &str,
    issue: &IssueRecord,
    terms: &mut redb::Table<'_, &str, u64>,
    labels: &mut redb::Table<'_, &str, u64>,
) -> Result<()> {
    for term in issue_terms(issue) {
        let key = index_key(repo, &term, issue.number);
        terms.remove(key.as_str())?;
    }
    for label in issue_labels(issue) {
        let key = index_key(repo, &label, issue.number);
        labels.remove(key.as_str())?;
    }
    Ok(())
}

fn write_issue_indexes(
    repo: &str,
    issue: &IssueRecord,
    terms: &mut redb::Table<'_, &str, u64>,
    labels: &mut redb::Table<'_, &str, u64>,
) -> Result<()> {
    for term in issue_terms(issue) {
        let key = index_key(repo, &term, issue.number);
        terms.insert(key.as_str(), issue.number)?;
    }
    for label in issue_labels(issue) {
        let key = index_key(repo, &label, issue.number);
        labels.insert(key.as_str(), issue.number)?;
    }
    Ok(())
}

fn issue_terms(issue: &IssueRecord) -> HashSet<String> {
    let mut terms = HashSet::new();
    terms.insert(issue.number.to_string());
    collect_terms(&issue.title, &mut terms);
    if let Some(body) = &issue.body {
        collect_terms(body, &mut terms);
    }
    for label in &issue.labels {
        collect_terms(&label.name, &mut terms);
    }
    terms
}

fn issue_labels(issue: &IssueRecord) -> HashSet<String> {
    issue
        .labels
        .iter()
        .map(|label| label.name.trim().to_lowercase())
        .filter(|label| !label.is_empty())
        .collect()
}

fn collect_terms(text: &str, terms: &mut HashSet<String>) {
    let mut current = String::new();
    for character in text.chars() {
        if character.is_alphanumeric() || character == '_' || character == '-' {
            current.extend(character.to_lowercase());
        } else if !current.is_empty() {
            terms.insert(std::mem::take(&mut current));
        }
    }
    if !current.is_empty() {
        terms.insert(current);
    }
}
