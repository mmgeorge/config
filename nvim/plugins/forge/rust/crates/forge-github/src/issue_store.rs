use std::fs;
use std::path::{Path, PathBuf};
use std::time::Duration;

use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::issue_snapshot::snapshot_matches;
use crate::error::{Context, Result, ensure};
use crate::lease::RepositoryLease;
use crate::model::*;
use crate::publication::publish_json;

mod search;
pub use search::{IssueFilter, IssueSearch, SearchOutput};

const MAX_ISSUE_REVISION: u64 = 9_007_199_254_740_991;

/// Keep one SQLite cache per repository. Open connections only on blocking workers.
#[derive(Clone, Debug)]
pub struct IssueStore {
    database_path: PathBuf,
    repo: String,
    lock_timeout: Duration,
}

impl IssueStore {
    /// Validate the repository without creating the cache.
    pub fn new(database_path: PathBuf, repo: &str, lock_timeout: Duration) -> Result<Self> {
        let repo = repo.trim().trim_start_matches("https://github.com/").trim_end_matches(".git");
        let (owner, name) = repo.split_once('/').context("missing repository owner")?;
        ensure!(!owner.is_empty() && !name.is_empty() && !name.contains('/'), "invalid GitHub repo: {repo}");
        Ok(Self { database_path, repo: repo.to_lowercase(), lock_timeout })
    }

    fn connect(&self) -> Result<Connection> {
        if let Some(parent) = self.database_path.parent() {
            fs::create_dir_all(parent)?;
        }
        let db = Connection::open(&self.database_path)?;
        db.busy_timeout(self.lock_timeout)?;
        db.execute_batch("PRAGMA foreign_keys = ON")?;
        if !db.query_row("SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name='issues')", [], |r| r.get::<_, bool>(0))? {
            let tx = db.unchecked_transaction()?;
            tx.execute_batch(include_str!("issue_store/schema.sql"))?;
            tx.commit()?;
        }
        Ok(db)
    }

    fn read<T>(&self, operation: impl FnOnce(&Connection) -> Result<T>) -> Result<T> {
        let _lease = RepositoryLease::operation(&self.repository_directory()?)?;
        let db = self.connect()?;
        let tx = db.unchecked_transaction()?;
        let result = operation(&tx)?;
        tx.commit()?;
        Ok(result)
    }

    /// Commit issue rows, relationships, search entries and progress together.
    pub fn upsert_page(&self, scope: SyncScope, page: PageInput) -> Result<UpsertOutput> {
        self.write(Some(scope), page)
    }

    fn write(&self, scope: Option<SyncScope>, page: PageInput) -> Result<UpsertOutput> {
        let _lease = RepositoryLease::operation(&self.repository_directory()?)?;
        let mut db = self.connect()?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut upserted = 0;
        for issue in &page.issues {
            if write_issue(&tx, issue, scope.is_some())? {
                upserted += 1;
            }
        }
        for closed in &page.closed {
            tx.execute(
                "UPDATE issues SET state='CLOSED',updated_at=unixepoch(?2)
                 WHERE number=?1 AND (updated_at IS NULL OR updated_at<=unixepoch(?2))",
                params![closed.number, closed.updated_at],
            )?;
        }
        if let Some(scope) = scope {
            update_progress(&tx, scope, &page)?;
        }
        tx.execute("UPDATE sync_state SET revision=revision+1", [])?;
        let state = read_state(&tx, &self.repo)?;
        tx.commit()?;
        Ok(UpsertOutput { repo: self.repo.clone(), upserted, state })
    }

    /// Search open issues in a consistent read transaction, returning one ranked page.
    pub fn search(&self, request: IssueSearch) -> Result<SearchOutput> {
        self.read(|db| search::run(db, &self.repo, request))
    }

    /// Read committed progress for both independent imports.
    pub fn read_state(&self) -> Result<RepoSyncState> {
        self.read(|db| read_state(db, &self.repo))
    }

    /// Read indexed content without comments.
    pub fn read_detail(&self, number: u64) -> Result<DetailOutput> {
        self.read(|db| detail(db, &self.repo, number))
    }

    /// Read indexed issues in request order, including misses and repeated IDs.
    pub fn read_details(&self, numbers: &[u64]) -> Result<DetailsOutput> {
        self.read(|db| Ok(DetailsOutput {
            repo: self.repo.clone(),
            details: numbers.iter().map(|&number| detail(db, &self.repo, number)).collect::<Result<_>>()?,
        }))
    }

    /// Update the index without storing comments or advancing a sync cursor.
    pub fn upsert_detail(&self, number: u64, mut detail: DetailRecord) -> Result<DetailRecord> {
        let item = &detail.item;
        ensure!(item.repo.eq_ignore_ascii_case(&self.repo) && item.number == number, "issue identity mismatch");
        let issue = IssueRecord {
            repo: self.repo.clone(), number, title: item.title.clone(), body: Some(item.body.clone()),
            state: item.state.clone(), url: item.url.clone(),
            created_at: Some(item.created_at.clone()), updated_at: Some(item.updated_at.clone()),
            labels: item.labels.iter().map(|name| LabelRecord {
                name: name.clone(), color: None, description: None,
            }).collect(),
            metadata: Some(IssueMetadata {
                node_id: item.node_id.clone(), author: item.author.clone(),
                assignees: item.assignees.clone(), milestone: item.milestone.clone(),
                body_edited: item.body_edited, comments_count: item.comments_count,
                ..IssueMetadata::default()
            }),
        };
        self.write(None, PageInput { issues: vec![issue], ..PageInput::default() })?;
        detail.repo.clone_from(&self.repo);
        detail.number = number;
        Ok(detail)
    }

    /// Read the issue snapshot without loading descriptions.
    pub fn snapshot(&self, state: SnapshotState) -> Result<SnapshotOutput> {
        self.read(|db| snapshot(db, &self.repo, state))
    }

    /// Publish an issue snapshot for one committed SQLite revision.
    pub fn publish_snapshot(&self, state: SnapshotState, output: &Path) -> Result<usize> {
        self.read(|db| {
            self.validate_output(output)?;
            let snapshot = snapshot(db, &self.repo, state)?;
            publish_json(output, &snapshot)?;
            Ok(snapshot.issue_count)
        })
    }

    /// Repair the issue snapshot if a previous publication was interrupted.
    pub fn reconcile_snapshot(&self, filter: SnapshotState, output: &Path) -> Result<SnapshotRecovery> {
        self.read(|db| {
            self.validate_output(output)?;
            let state = read_state(db, &self.repo)?;
            let ready = state.revision > 0;
            let republished = ready && !snapshot_matches(output, &self.repo, filter, state.revision)?;
            if republished {
                publish_json(output, &snapshot(db, &self.repo, filter)?)?;
            }
            Ok(SnapshotRecovery { state, ready, republished })
        })
    }

    fn validate_output(&self, output: &Path) -> Result<()> {
        ensure!(
            !output.exists() || fs::canonicalize(output)? != fs::canonicalize(&self.database_path)?,
            "issue snapshot output must not replace its database"
        );
        Ok(())
    }

    /// Delete only a repository cache under exclusive ownership.
    pub fn delete_repository_cache(&self) -> Result<bool> {
        ensure!(self.database_path.ends_with("issues/issues.sqlite"),
            "repository deletion requires the current issues/issues.sqlite layout");
        let root = self.repository_directory()?;
        let _lease = RepositoryLease::deletion(&root)?;
        if !root.try_exists()? { return Ok(false) }
        let directory = fs::canonicalize(root)?;
        let issues = directory.join("issues");
        ensure!(!issues.join("sync.lock").try_exists()?, "Busy: repository issue sync owns its cache");
        ensure!(!issues.try_exists()? || fs::canonicalize(&issues)? == issues,
            "repository issue directory must not redirect deletion ownership");
        if self.database_path.try_exists()? {
            let path = fs::canonicalize(&self.database_path)?;
            ensure!(path == issues.join("issues.sqlite"), "database outside repository cache");
            let db = Connection::open(path)?;
            db.busy_timeout(Duration::ZERO)?;
            db.execute_batch("BEGIN EXCLUSIVE; ROLLBACK").context("Busy or unavailable issue database")?;
        }
        fs::remove_dir_all(directory)?;
        Ok(true)
    }

    pub(crate) fn repository_directory(&self) -> Result<PathBuf> {
        let database = std::path::absolute(&self.database_path)?;
        let parent = database.parent().context("issue database needs a parent directory")?;
        if parent.file_name() == Some(std::ffi::OsStr::new("issues")) {
            return Ok(parent.parent().context("missing repository directory")?.to_owned());
        }
        Ok(parent.to_owned())
    }

    pub(crate) fn validate_repository(&self, repository: &GithubRepositoryId) -> Result<()> {
        ensure!(self.repo == repository.repository_name(), "sync identity differs from its issue store");
        Ok(())
    }
}

fn read_state(db: &Connection, repo: &str) -> Result<RepoSyncState> {
    let mut state = RepoSyncState { repo: repo.into(), ..RepoSyncState::default() };
    let mut statement = db.prepare(
        "SELECT scope,cursor,fetched,total,complete,strftime('%Y-%m-%dT%H:%M:%SZ',high_water,'unixepoch'),
         last_checked_at,revision FROM sync_state"
    )?;
    let mut rows = statement.query([])?;
    while let Some(row) = rows.next()? {
        state.revision = row.get(7)?;
        ensure!(state.revision <= MAX_ISSUE_REVISION, "issue revision exceeds its exact wire integer range");
        let scope: String = row.get(0)?;
        let cursor: Option<String> = row.get(1)?;
        let fetched = cursor.as_ref().map(|_| row.get(2)).transpose()?;
        match scope.as_str() {
            "open" => {
                state.open_cursor = cursor;
                state.open_fetched = fetched;
                state.open_total_count = row.get(3)?;
                state.open_historical_complete = row.get(4)?;
                state.open_high_water = row.get(5)?;
                state.last_open_checked_at = row.get(6)?;
            }
            "all" => {
                state.all_cursor = cursor;
                state.all_fetched = fetched;
                state.all_total_count = row.get(3)?;
                state.all_historical_complete = row.get(4)?;
                state.all_high_water = row.get(5)?;
                state.last_all_checked_at = row.get(6)?;
            }
            _ => return Err("invalid sync scope".into()),
        }
    }
    state.issue_count = db.query_row("SELECT count(*) FROM issues", [], |r| r.get(0))?;
    Ok(state)
}

fn update_progress(db: &Connection, scope: SyncScope, page: &PageInput) -> Result<()> {
    let scope = match scope { SyncScope::Open => "open", SyncScope::All => "all" };
    let high = page.high_water.as_ref().or_else(|| page.issues.iter().filter_map(|i| i.updated_at.as_ref()).max());
    // Only an initial import can resume a page cursor. Incremental scans must
    // finish both connections before advancing the common checkpoint.
    db.execute(
        "UPDATE sync_state SET
         cursor=CASE WHEN NOT complete AND ?2 THEN ?3 END,
         fetched=CASE WHEN NOT complete AND ?2 THEN fetched+?4 ELSE 0 END,
         total=CASE WHEN NOT complete THEN ?5 ELSE total END,
         high_water=CASE WHEN complete AND ?2 THEN high_water
                         WHEN high_water IS NULL OR high_water<unixepoch(?6) THEN unixepoch(?6)
                         ELSE high_water END,
         last_checked_at=CASE WHEN NOT ?2 THEN ?7 END,
         complete=complete OR NOT ?2 WHERE scope=?1",
        params![scope, page.has_next_page && !page.completed, page.cursor, page.issues.len(),
            page.total_count, high, page.checked_at],
    )?;
    Ok(())
}

fn resolved_type(name: &str, labels: &[LabelRecord]) -> Option<&'static str> {
    match name.to_ascii_lowercase().as_str() {
        "feature" | "feat" => Some("feat"),
        "bug" => Some("bug"),
        "" => ["feat", "bug"].into_iter().find(|kind| {
            labels.iter().any(|label| label.name.to_ascii_lowercase().contains(*kind))
        }),
        _ => None,
    }
}

fn write_issue(db: &Connection, issue: &IssueRecord, from_page: bool) -> Result<bool> {
    let number = issue.number;
    let empty = IssueMetadata::default();
    let fields = issue.metadata.as_ref().unwrap_or(&empty);
    let mut issue_type = fields.issue_type.clone();
    if !from_page {
        issue_type = db.query_row("SELECT issue_type FROM issues WHERE number=?1", [number],
            |r| r.get(0)).optional()?.unwrap_or_default();
    }
    let changed = db.prepare_cached(
        "INSERT INTO issues(number,node_id,title,body,state,state_reason,url,author,issue_type,
            resolved_type,milestone,comments_count,parent_number,sub_issues_count,created_at,updated_at,body_edited)
         VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,unixepoch(?15),unixepoch(?16),?17)
         ON CONFLICT(number) DO UPDATE SET node_id=excluded.node_id,title=excluded.title,body=excluded.body,
            state=excluded.state,url=excluded.url,author=excluded.author,issue_type=excluded.issue_type,
            resolved_type=excluded.resolved_type,milestone=excluded.milestone,comments_count=excluded.comments_count,
            created_at=excluded.created_at,updated_at=excluded.updated_at,body_edited=excluded.body_edited,
            state_reason=CASE WHEN ?18 THEN excluded.state_reason ELSE state_reason END,
            parent_number=CASE WHEN ?18 THEN excluded.parent_number ELSE parent_number END,
            sub_issues_count=CASE WHEN ?18 THEN excluded.sub_issues_count ELSE sub_issues_count END
         WHERE issues.updated_at IS NULL OR excluded.updated_at>=issues.updated_at"
    )?.execute(params![number, fields.node_id, issue.title, issue.body.as_deref().unwrap_or_default(),
        issue.state.to_ascii_uppercase(), fields.state_reason, issue.url, fields.author, issue_type,
        resolved_type(&issue_type, &issue.labels), fields.milestone, fields.comments_count, fields.parent,
        fields.sub_issues_count, issue.created_at, issue.updated_at, fields.body_edited, from_page])?;
    if changed == 0 { return Ok(false) }
    db.prepare_cached("DELETE FROM issue_assignees WHERE issue_number=?")?.execute([number])?;
    for login in &fields.assignees {
        db.prepare_cached("INSERT INTO issue_assignees VALUES(?,?)")?.execute(params![number, login])?;
    }
    let names: Vec<_> = issue.labels.iter().map(|label| &label.name).collect();
    db.prepare_cached("DELETE FROM issue_labels WHERE issue_number=? AND name NOT IN (SELECT value FROM json_each(?))")?
        .execute(params![number, serde_json::to_string(&names)?])?;
    for label in &issue.labels {
        db.prepare_cached("INSERT INTO issue_labels VALUES(?,?,?,?) ON CONFLICT(issue_number,name)
            DO UPDATE SET color=excluded.color,description=excluded.description WHERE ?")?
            .execute(params![number, label.name, label.color, label.description, from_page])?;
    }
    if from_page {
        db.prepare_cached("DELETE FROM issue_projects WHERE issue_number=?")?.execute([number])?;
        for project in &fields.memberships {
            write_project(db, number, project)?;
        }
    }
    let labels = issue.labels.iter().map(|label| label.name.as_str()).collect::<Vec<_>>().join(" ");
    db.prepare_cached("INSERT OR REPLACE INTO issue_search(rowid,title,labels,body) VALUES(?,?,?,?)")?
        .execute(params![number, issue.title, labels, issue.body])?;
    Ok(true)
}

fn write_project(db: &Connection, number: u64, project: &IssueProject) -> Result<()> {
    db.prepare_cached("INSERT INTO issue_projects VALUES(?,?,?,?,?,?)")?.execute(params![
        project.item_id, number, project.project_id, project.owner, project.number, project.title
    ])?;
    for (position, field) in project.fields.iter().enumerate() {
        use ProjectValueKind::*;
        let (kind, id, text, numeric, date) = match &field.kind {
            Text(value) => ("text", None, Some(value), None, None),
            Date(value) => ("date", None, None, None, Some(value)),
            Number(value) => ("number", None, None, Some(value), None),
            SingleSelect { id, name } => ("single_select", Some(id), Some(name), None, None),
            MultiSelect { id, name } => ("multi_select", Some(id), Some(name), None, None),
            Iteration { id, name } => ("iteration", Some(id), Some(name), None, None),
        };
        db.prepare_cached("INSERT INTO issue_project_fields VALUES(?,?,?,?,?,?,?,?,?)")?.execute(params![
            project.item_id, field.id, field.name, kind, id, text, numeric, date, position
        ])?;
    }
    Ok(())
}

const SUMMARY: &str = "i.number,i.title,i.state,i.url,
    strftime('%Y-%m-%dT%H:%M:%SZ',i.created_at,'unixepoch'),
    strftime('%Y-%m-%dT%H:%M:%SZ',i.updated_at,'unixepoch'),
    i.node_id,i.author,i.milestone,i.issue_type,i.comments_count,i.body_edited,i.state_reason,
    i.parent_number,i.sub_issues_count";

fn summary(db: &Connection, repo: &str, row: &rusqlite::Row<'_>) -> Result<SnapshotIssueRecord> {
    let number: u64 = row.get(0)?;
    let labels = db.prepare_cached("SELECT name,color,description FROM issue_labels WHERE issue_number=? ORDER BY rowid")?
        .query_map([number], |r| Ok(LabelRecord { name: r.get(0)?, color: r.get(1)?, description: r.get(2)? }))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    let mut metadata = IssueMetadata {
        node_id: row.get(6)?, author: row.get(7)?, milestone: row.get(8)?, issue_type: row.get(9)?,
        comments_count: row.get(10)?, body_edited: row.get(11)?, state_reason: row.get(12)?,
        parent: row.get(13)?, sub_issues_count: row.get(14)?,
        ..IssueMetadata::default()
    };
    metadata.assignees = db.prepare_cached("SELECT login FROM issue_assignees WHERE issue_number=? ORDER BY rowid")?
        .query_map([number], |r| r.get(0))?.collect::<rusqlite::Result<_>>()?;
    let mut projects = db.prepare_cached(
        "SELECT p.owner||'/'||p.number,p.title,f.value_text FROM issue_projects p
         LEFT JOIN issue_project_fields f ON f.item_id=p.item_id AND f.name='Status'
         WHERE p.issue_number=? ORDER BY p.rowid"
    )?;
    let mut results = projects.query([number])?;
    while let Some(project) = results.next()? {
        metadata.projects.push(project.get(0)?);
        let mut title: String = project.get(1)?;
        if let Some(status) = project.get::<_, Option<String>>(2)? {
            title.push_str(&format!(" ({status})"));
        }
        metadata.project_titles.push(title);
    }
    Ok(SnapshotIssueRecord {
        repo: repo.into(), number, title: row.get(1)?, state: row.get(2)?, url: row.get(3)?,
        created_at: row.get(4)?, updated_at: row.get(5)?, labels, metadata: Some(metadata),
    })
}

fn detail(db: &Connection, repo: &str, number: u64) -> Result<DetailOutput> {
    let mut statement = db.prepare_cached(&format!(
        "SELECT {SUMMARY},i.body FROM issues i WHERE i.number=? AND i.node_id<>''"
    ))?;
    let mut rows = statement.query([number])?;
    let item = if let Some(row) = rows.next()? {
        let issue = summary(db, repo, row)?;
        let fields = issue.metadata.context("missing issue metadata")?;
        Some(IssueDetail {
            kind: "issue".into(), repo: repo.into(), number, node_id: fields.node_id,
            title: issue.title, state: issue.state, body: row.get(15)?, body_edited: fields.body_edited,
            url: issue.url, author: fields.author, created_at: issue.created_at.unwrap_or_default(),
            updated_at: issue.updated_at.unwrap_or_default(),
            labels: issue.labels.into_iter().map(|label| label.name).collect(),
            assignees: fields.assignees, milestone: fields.milestone, projects: fields.project_titles,
            comments_count: fields.comments_count, comments: Vec::new(), subscription: String::new(),
            is_draft: false,
        })
    } else { None };
    Ok(DetailOutput { repo: repo.into(), number, found: item.is_some(), fetched_at: None, item })
}

fn snapshot(db: &Connection, repo: &str, filter: SnapshotState) -> Result<SnapshotOutput> {
    let state = match filter { SnapshotState::Open => "open", SnapshotState::All => "all" };
    let mut statement = db.prepare(&format!(
        "SELECT {SUMMARY} FROM issues i WHERE ?='all' OR i.state='OPEN' ORDER BY i.updated_at DESC,i.number"
    ))?;
    let mut rows = statement.query([state])?;
    let mut issues = Vec::new();
    while let Some(row) = rows.next()? {
        issues.push(summary(db, repo, row)?);
    }
    Ok(SnapshotOutput {
        repo: repo.into(), revision: read_state(db, repo)?.revision,
        state: state.into(), issue_count: issues.len(), issues,
    })
}
