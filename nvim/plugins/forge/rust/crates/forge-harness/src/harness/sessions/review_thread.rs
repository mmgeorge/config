use crate::error::{Context, Result, ensure};
use crate::history::HistoryReader;
use crate::protocol::review_thread::{
    ListReviewThreads, ReviewThread, ReviewThreadAction, ReviewThreadScope, UpdateReviewThread,
};
use crate::protocol::thread::{SourceAnchor, SourceScope};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::fs::{self, OpenOptions};
use std::io::ErrorKind;
use std::path::{Path, PathBuf};

const SCHEMA_VERSION: u32 = 1;

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct ThreadFile {
    schema_version: u32,
    threads: Vec<ReviewThread>,
}

/// Read the review's current thread list without modifying the store.
pub(super) fn list(root: &Path, request: ListReviewThreads) -> Result<Vec<ReviewThread>> {
    Ok(read(&path(root, &request.scope)?)?
        .threads
        .into_iter()
        .filter(|thread| !thread.archived)
        .collect())
}

/// Commit a thread update without changing the state of a Harness session.
pub(super) fn update(root: &Path, request: UpdateReviewThread) -> Result<ReviewThread> {
    ensure!(!request.thread_id.is_empty(), "missing review thread ID");
    let path = path(root, &request.scope)?;
    let directory = path.parent().context("missing review thread directory")?;
    fs::create_dir_all(directory)?;
    let lock = OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(path.with_extension("lock"))?;
    lock.lock()?;
    let mut file = read(&path)?;
    let existing = file
        .threads
        .iter()
        .position(|thread| thread.thread_id == request.thread_id);
    let (index, changed) = match request.action {
        ReviewThreadAction::Append {
            source_scope,
            anchor,
            entry,
        } => {
            validate_anchor(&request.scope, &source_scope, &anchor)?;
            ensure!(
                !entry.session_id.is_empty() && !entry.input_id.is_empty(),
                "missing prompt identity"
            );
            if let Some(exchange) = &entry.exchange_id {
                verify_exchange(root, &entry.session_id, &entry.input_id, exchange)?;
            }
            if let Some(index) = existing {
                let thread = &mut file.threads[index];
                if let Some(prior) = thread.entries.iter().find(|prior| {
                    prior.session_id == entry.session_id && prior.input_id == entry.input_id
                }) {
                    ensure!(
                        prior.prompt == entry.prompt
                            && (entry.exchange_id.is_none()
                                || prior.exchange_id == entry.exchange_id),
                        "review thread input already has different contents"
                    );
                    (index, false)
                } else {
                    ensure!(!thread.archived, "review thread is archived");
                    thread.entries.push(entry);
                    (index, true)
                }
            } else {
                let index = file.threads.len();
                file.threads.push(ReviewThread {
                    thread_id: request.thread_id,
                    source_scope,
                    anchor: *anchor,
                    entries: vec![entry],
                    archived: false,
                });
                (index, true)
            }
        }
        ReviewThreadAction::Archive {} => {
            let index = existing.context("review thread does not exist")?;
            let changed = !file.threads[index].archived;
            file.threads[index].archived = true;
            (index, changed)
        }
        ReviewThreadAction::LinkExchange {
            session_id,
            input_id,
            exchange_id,
        } => {
            let index = existing.context("review thread does not exist")?;
            let entry = file.threads[index]
                .entries
                .iter_mut()
                .find(|entry| entry.session_id == session_id && entry.input_id == input_id)
                .context("review thread does not contain this session input")?;
            let changed = entry.exchange_id.is_none();
            if changed {
                verify_exchange(root, &session_id, &input_id, &exchange_id)?;
                entry.exchange_id = Some(exchange_id);
            } else {
                ensure!(
                    entry.exchange_id.as_deref() == Some(exchange_id.as_str()),
                    "review thread input already links a different exchange"
                );
            }
            (index, changed)
        }
    };
    if changed {
        let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
        serde_json::to_writer(temporary.as_file_mut(), &file)?;
        temporary.as_file().sync_all()?;
        temporary.persist(&path).map_err(|failure| failure.error)?;
    }
    Ok(file.threads.swap_remove(index))
}

fn read(path: &Path) -> Result<ThreadFile> {
    let metadata = match fs::symlink_metadata(path) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == ErrorKind::NotFound => {
            return Ok(ThreadFile {
                schema_version: SCHEMA_VERSION,
                threads: Vec::new(),
            });
        }
        Err(error) => return Err(error.into()),
    };
    ensure!(
        metadata.is_file(),
        "review thread store is not a regular file"
    );
    let file: ThreadFile =
        serde_json::from_slice(&fs::read(path)?).context("decode review thread store")?;
    ensure!(
        file.schema_version == SCHEMA_VERSION,
        "unsupported review thread schema"
    );
    Ok(file)
}

fn verify_exchange(root: &Path, session: &str, input: &str, exchange: &str) -> Result<()> {
    let saved = HistoryReader::current(root)?
        .load_input_exchange(session, input)?
        .context("no admitted exchange for review thread input")?;
    ensure!(
        saved.id == exchange,
        "exchange does not belong to this review thread input"
    );
    Ok(())
}

fn validate_anchor(
    scope: &ReviewThreadScope,
    source: &SourceScope,
    anchor: &SourceAnchor,
) -> Result<()> {
    let matches = match (scope, source, anchor) {
        (
            ReviewThreadScope::Worktree {
                workspace,
                head,
                checkout,
            },
            SourceScope::Status {
                workspace: w,
                base,
                checkout: c,
            },
            SourceAnchor::Status { .. },
        ) => workspace == w && head == base && (c.is_none() || checkout == c),
        (
            ReviewThreadScope::Branch {
                workspace,
                checkout,
                ..
            },
            SourceScope::Status {
                workspace: w,
                checkout: c,
                ..
            },
            SourceAnchor::Status { .. },
        ) => workspace == w && c.as_ref() == Some(checkout),
        (
            ReviewThreadScope::BranchCommit {
                workspace,
                checkout,
                commit,
            },
            SourceScope::Status {
                workspace: w,
                base,
                checkout: c,
            },
            SourceAnchor::Status { .. },
        ) => workspace == w && commit == base && c.as_ref() == Some(checkout),
        (
            ReviewThreadScope::Commit { workspace, .. },
            SourceScope::Status { workspace: w, .. },
            SourceAnchor::Status { .. },
        ) => workspace == w,
        (
            ReviewThreadScope::PullRequest {
                host,
                repository,
                number,
            },
            SourceScope::PullRequest {
                host: h,
                repository: r,
                number: n,
                ..
            },
            SourceAnchor::PullRequest { .. },
        ) => host == h && repository == r && number == n,
        (
            ReviewThreadScope::PlanReview { plan, revision, .. },
            SourceScope::PlanReview {
                plan: p,
                revision: r,
            },
            SourceAnchor::PlanReview { .. },
        ) => plan == p && revision == r,
        _ => false,
    };
    ensure!(matches, "source anchor does not belong to this review");
    Ok(())
}

fn path(root: &Path, scope: &ReviewThreadScope) -> Result<PathBuf> {
    let store = root.join("review-threads");
    let directory = match scope {
        ReviewThreadScope::Worktree {
            workspace,
            head,
            checkout,
        } => store
            .join("worktree")
            .join(workspace_key(workspace, false)?)
            .join(scope_key(&[head, checkout.as_deref().unwrap_or("")])),
        ReviewThreadScope::Branch {
            workspace,
            checkout,
            reference,
        } => store
            .join("branch")
            .join(workspace_key(workspace, false)?)
            .join(scope_key(&[checkout, reference])),
        ReviewThreadScope::BranchCommit {
            workspace,
            checkout,
            commit,
        } => store
            .join("branch-commit")
            .join(workspace_key(workspace, false)?)
            .join(scope_key(&[checkout, commit])),
        ReviewThreadScope::Commit { workspace, commit } => store
            .join("commit")
            .join(workspace_key(workspace, true)?)
            .join(component(commit)?),
        ReviewThreadScope::PullRequest {
            host,
            repository,
            number,
        } => {
            let (owner, name) = repository
                .split_once('/')
                .context("missing pull request repository owner")?;
            ensure!(*number > 0, "missing pull request number");
            root.parent()
                .context("missing Forge data directory")?
                .join("github")
                .join(component(host)?)
                .join("repos")
                .join(component(owner)?)
                .join(component(name)?)
                .join("reviews")
                .join(number.to_string())
        }
        ReviewThreadScope::PlanReview {
            session_id,
            plan,
            revision,
        } => {
            return Ok(crate::history::state::directory(root)
                .join("plans")
                .join(component(session_id)?)
                .join(component(plan)?)
                .join(format!("threads-{}.json", component(revision)?)));
        }
    };
    Ok(directory.join("threads.json"))
}

fn workspace_key(workspace: &str, shared: bool) -> Result<String> {
    let path = Path::new(workspace);
    ensure!(path.is_absolute(), "review workspace must be absolute");
    let canonical = match forge_git::identity::discover_identity(path)? {
        Some(identity) if shared => identity.common_directory,
        Some(identity) => identity.git_directory,
        None => dunce::canonicalize(path)?,
    };
    Ok(hex::encode(Sha256::digest(
        canonical.as_os_str().as_encoded_bytes(),
    )))
}

fn scope_key(fields: &[&str]) -> String {
    let mut digest = Sha256::new();
    for field in fields {
        digest.update(field.len().to_string());
        digest.update(b":");
        digest.update(field);
    }
    hex::encode(digest.finalize())
}

fn component(value: &str) -> Result<&str> {
    ensure!(
        !value.is_empty()
            && !value.starts_with('.')
            && !value.ends_with('.')
            && value
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.')),
        "invalid review storage path component"
    );
    Ok(value)
}
