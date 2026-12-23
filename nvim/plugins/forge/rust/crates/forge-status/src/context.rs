use std::fs::File;
use std::io::{BufRead, BufReader, ErrorKind, Read};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use forge_buffer::block::TextChunk;
use forge_buffer::identity::TargetId;
use forge_buffer::width::WidthProfile;
use forge_diff_view::presentation::{CommitRole, CommitSummary};
use forge_git::read_pool::ReadCancellation;
use forge_git::store::RepositoryStore;
use serde::{Deserialize, Serialize};

fn read_issues(source: Option<&[u8]>) -> Result<Vec<u64>> {
    let document = std::str::from_utf8(source.unwrap_or_default())?
        .parse::<toml_edit::DocumentMut>()
        .context("invalid .forge/config.toml")?;
    let Some(item) = document.get("issues") else {
        return Ok(Vec::new());
    };
    let values = item.as_array().context("issues must be an array")?;
    let mut issues = Vec::with_capacity(values.len());
    for value in values {
        let number = value
            .as_integer()
            .context("issue numbers must be integers")?;
        let number = u64::try_from(number)?;
        ensure!(
            number > 0 && number <= forge_buffer::MAX_COUNTER,
            "issue number outside the editor range"
        );
        issues.push(number);
    }
    issues.sort_unstable();
    issues.dedup();
    Ok(issues)
}

pub struct StatusContextService {
    repository: Arc<RepositoryStore>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ContextCommit {
    pub oid: String,
    pub reference: String,
    pub subject: String,
}

/// Status reference with its complete navigation target and aligned display text.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct StatusReference {
    /// Full object identity for commit actions.
    pub oid: String,
    /// Highlighted summary shared with pull request headers.
    pub summary: Vec<TextChunk>,
}

/// Worktree-local merge state for the Status About preview.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct MergeContext {
    /// Private worktree message file used to seed a local draft without running Git.
    pub message_path: PathBuf,
    /// First non-comment message line, absent when Git has no draft subject.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub subject: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct StatusContext {
    pub workspace: PathBuf,
    /// Pending merge in this worktree, independent of unresolved index entries.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub merge: Option<MergeContext>,
    pub head: Option<StatusReference>,
    pub branch: Option<String>,
    pub upstream: Option<StatusReference>,
    pub push: Option<StatusReference>,
    pub recent: Vec<ContextCommit>,
    pub issues: Vec<u64>,
    #[serde(skip)]
    pub config_source: Option<Vec<u8>>,
}

#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ContextAction {
    Commit { oid: String },
    PullRequest,
    About,
    Issues { text: String },
}

impl StatusContextService {
    pub fn new(repository: Arc<RepositoryStore>) -> Self {
        Self { repository }
    }

    pub async fn collect(&self, workspace: PathBuf) -> Result<StatusContext> {
        let repository = self
            .repository
            .open(workspace)
            .await?
            .context("Status requires a Git worktree")?;
        self.collect_repository(repository).await
    }

    pub async fn collect_repository(
        &self,
        repository: Arc<forge_git::repository::RepositoryState>,
    ) -> Result<StatusContext> {
        let workspace = repository
            .identity
            .worktree_root
            .clone()
            .context("Status requires a worktree root")?;
        let generation = repository.generation();
        let bytes = workspace.as_os_str().as_encoded_bytes().len();
        let result = self
            .repository
            .read(
                Arc::clone(&repository),
                bytes,
                move |local, cancellation| Ok(collect_native(&local, &workspace, &cancellation)),
            )
            .await?
            .value?;
        ensure!(
            repository.generation() == generation,
            "Status context was superseded by a repository change"
        );
        Ok(result)
    }

    pub async fn commit_message(&self, workspace: PathBuf, oid: String) -> Result<String> {
        ensure!(
            (oid.len() == 40 || oid.len() == 64)
                && oid.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "commit message requires an exact object identity"
        );
        let repository = self
            .repository
            .open(workspace)
            .await?
            .context("commit message requires a Git repository")?;
        let bytes = oid.len();
        self.repository
            .read(repository, bytes, move |local, cancellation| {
                cancellation.check()?;
                let oid = gix::ObjectId::from_hex(oid.as_bytes())?;
                let commit = local.find_object(oid)?.try_into_commit()?;
                cancellation.check()?;
                Ok(String::from_utf8_lossy(commit.message_raw()?.as_ref())
                    .trim_end_matches(['\r', '\n'])
                    .to_owned())
            })
            .await
            .map(|result| result.value)
            .map_err(Into::into)
    }
}

impl StatusContext {
    pub fn issues_replacement(&self, text: &str) -> Result<Vec<u8>> {
        let mut numbers = Vec::new();
        for token in text
            .split(|character: char| !character.is_ascii_digit())
            .filter(|token| !token.is_empty())
        {
            let number: u64 = token
                .parse()
                .context("issue number exceeds integer capacity")?;
            ensure!(
                number <= forge_buffer::MAX_COUNTER,
                "issue number exceeds exact editor integer range"
            );
            if number > 0 {
                numbers.push(number);
            }
        }
        numbers.sort_unstable();
        numbers.dedup();
        // Edit the syntax tree so unrelated values retain their original spelling.
        let source = std::str::from_utf8(self.config_source.as_deref().unwrap_or_default())?;
        let mut document = source.parse::<toml_edit::DocumentMut>()?;
        let issues = document
            .entry("issues")
            .or_insert_with(|| toml_edit::value(toml_edit::Array::new()))
            .as_array_mut()
            .context("issues must be an array")?;
        issues.clear();
        for number in numbers {
            issues.push(i64::try_from(number)?);
        }
        Ok(document.to_string().into_bytes())
    }

    pub fn action(&self, target: &TargetId) -> Option<ContextAction> {
        match target.0.as_str() {
            "status:context:head" => self.head.as_ref().map(|commit| ContextAction::Commit {
                oid: commit.oid.clone(),
            }),
            "status:context:upstream" => {
                self.upstream.as_ref().map(|commit| ContextAction::Commit {
                    oid: commit.oid.clone(),
                })
            }
            "status:context:push" => self.push.as_ref().map(|commit| ContextAction::Commit {
                oid: commit.oid.clone(),
            }),
            "status:context:pr" => Some(ContextAction::PullRequest),
            "status:context:about" => Some(ContextAction::About),
            "status:context:issues" => Some(ContextAction::Issues {
                text: self
                    .issues
                    .iter()
                    .map(|number| format!("#{number}"))
                    .collect::<Vec<_>>()
                    .join(" "),
            }),
            _ => target
                .0
                .strip_prefix("status:context:recent:")
                .and_then(|oid| self.recent.iter().find(|commit| commit.oid == oid))
                .map(|commit| ContextAction::Commit {
                    oid: commit.oid.clone(),
                }),
        }
    }
}

fn collect_native(
    repository: &gix::Repository,
    workspace: &Path,
    cancellation: &ReadCancellation,
) -> Result<StatusContext> {
    cancellation.check()?;
    let head = repository.head().context("read Status context HEAD")?;
    let branch = head.referent_name().map(|name| {
        String::from_utf8_lossy(
            name.as_bstr()
                .strip_prefix(b"refs/heads/")
                .unwrap_or(name.as_bstr()),
        )
        .into_owned()
    });
    let upstream = tracking_commit(
        repository,
        head.referent_name(),
        gix::remote::Direction::Fetch,
    )?;
    let push = tracking_commit(
        repository,
        head.referent_name(),
        gix::remote::Direction::Push,
    )?;
    let head_id = head.id().map(|id| id.detach());
    let head = head_id
        .map(|id| context_commit(repository, id, branch.as_deref().unwrap_or("(detached)")))
        .transpose()?;
    let width = WidthProfile::default();
    let mut reference_width = 0;
    for commit in [&head, &upstream, &push].into_iter().flatten() {
        reference_width = reference_width.max(width.cells(&commit.reference, 0)?);
    }
    let render = |commit: ContextCommit, role| -> Result<StatusReference> {
        let padding = reference_width - width.cells(&commit.reference, 0)?;
        let summary = CommitSummary {
            oid: &commit.oid,
            reference: &commit.reference,
            subject: &commit.subject,
            role,
        }
        .chunks(padding);
        Ok(StatusReference {
            oid: commit.oid,
            summary,
        })
    };
    let head = head
        .map(|commit| render(commit, CommitRole::Head))
        .transpose()?;
    let upstream = upstream
        .map(|commit| render(commit, CommitRole::Remote))
        .transpose()?;
    let push = push
        .map(|commit| render(commit, CommitRole::Remote))
        .transpose()?;
    let mut recent = Vec::new();
    let mut next = head_id;
    while let Some(id) = next.filter(|_| recent.len() < 5) {
        cancellation.check()?;
        let commit = repository.find_object(id)?.try_into_commit()?;
        recent.push(ContextCommit {
            oid: id.to_string(),
            subject: subject(&commit)?,
            reference: relative_time(commit.time()?.seconds),
        });
        next = commit.parent_ids().next().map(|parent| parent.detach());
    }
    cancellation.check()?;
    let config_source = read_config(workspace)?;
    let issues = read_issues(config_source.as_deref())?;
    Ok(StatusContext {
        workspace: workspace.to_owned(),
        merge: merge_context(repository, cancellation)?,
        head,
        branch,
        upstream,
        push,
        recent,
        issues,
        config_source,
    })
}

/// Read the preview from this worktree's private Git directory, not the common directory.
fn merge_context(
    repository: &gix::Repository,
    cancellation: &ReadCancellation,
) -> Result<Option<MergeContext>> {
    let git_directory = repository.git_dir();
    if !git_directory
        .join("MERGE_HEAD")
        .try_exists()
        .context("inspect MERGE_HEAD")?
    {
        return Ok(None);
    }
    let path = git_directory.join("MERGE_MSG");
    match std::fs::symlink_metadata(&path) {
        Ok(metadata) => ensure!(metadata.is_file(), "MERGE_MSG must be a regular file"),
        Err(error) if error.kind() == ErrorKind::NotFound => {
            return Ok(Some(MergeContext {
                message_path: path,
                subject: None,
            }));
        }
        Err(error) => return Err(error).context("inspect MERGE_MSG"),
    }
    let mut reader = BufReader::new(File::open(&path).context("open MERGE_MSG")?);
    let config = repository.config_snapshot();
    let prefix = config
        .string("core.commentString")
        .or_else(|| config.string("core.commentChar"));
    let prefix: &[u8] = prefix
        .as_deref()
        .map(|value| value.as_ref())
        .filter(|value: &&[u8]| !value.is_empty() && *value != b"auto")
        .unwrap_or(b"#");
    let mut line = Vec::new();
    loop {
        cancellation.check()?;
        line.clear();
        if reader
            .read_until(b'\n', &mut line)
            .context("read MERGE_MSG subject")?
            == 0
        {
            return Ok(Some(MergeContext {
                message_path: path,
                subject: None,
            }));
        }
        if line.starts_with(prefix) || line.iter().all(u8::is_ascii_whitespace) {
            continue;
        }
        let subject = String::from_utf8_lossy(&line)
            .trim()
            .replace(['\r', '\0'], " ");
        return Ok(Some(MergeContext {
            message_path: path,
            subject: Some(subject),
        }));
    }
}

fn tracking_commit(
    repository: &gix::Repository,
    branch: Option<&gix::refs::FullNameRef>,
    direction: gix::remote::Direction,
) -> Result<Option<ContextCommit>> {
    let Some(branch) = branch else {
        return Ok(None);
    };
    let Some(name) = repository
        .branch_remote_tracking_ref_name(branch, direction)
        .transpose()?
    else {
        return Ok(None);
    };
    let Some(reference) = repository.try_find_reference(name.as_ref())? else {
        return Ok(None);
    };
    let Some(oid) = reference.try_id().map(|id| id.detach()) else {
        return Ok(None);
    };
    let full_name = name.as_bstr();
    let label = String::from_utf8_lossy(
        full_name
            .strip_prefix(b"refs/remotes/")
            .unwrap_or(full_name),
    );
    context_commit(repository, oid, &label).map(Some)
}

fn context_commit(
    repository: &gix::Repository,
    oid: gix::ObjectId,
    reference: &str,
) -> Result<ContextCommit> {
    let commit = repository.find_object(oid)?.try_into_commit()?;
    Ok(ContextCommit {
        oid: oid.to_string(),
        reference: reference.to_owned(),
        subject: subject(&commit)?,
    })
}

fn subject(commit: &gix::Commit<'_>) -> Result<String> {
    Ok(String::from_utf8_lossy(commit.message_raw()?.as_ref())
        .lines()
        .next()
        .unwrap_or_default()
        .to_owned())
}

fn relative_time(seconds: i64) -> String {
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |time| time.as_secs() as i64);
    let elapsed = now.saturating_sub(seconds).max(0);
    if elapsed < 60 {
        format!("{elapsed} seconds ago")
    } else if elapsed < 3600 {
        format!("{} minutes ago", elapsed / 60)
    } else if elapsed < 86_400 {
        format!("{} hours ago", elapsed / 3600)
    } else {
        format!("{} days ago", elapsed / 86_400)
    }
}

fn read_config(workspace: &Path) -> Result<Option<Vec<u8>>> {
    let path = workspace.join(".forge/config.toml");
    let metadata = match std::fs::symlink_metadata(&path) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error).context("inspect .forge/config.toml"),
    };
    ensure!(
        metadata.is_file() && !metadata.file_type().is_symlink(),
        ".forge/config.toml must be a regular file"
    );
    let mut bytes = Vec::new();
    File::open(path)?.read_to_end(&mut bytes)?;
    Ok(Some(bytes))
}
