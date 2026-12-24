//! Durable remote outcomes remain separate from deletable repository caches and executable retries.

use std::fs::{self, File, TryLockError};
use std::io::BufReader;
use std::path::{Path, PathBuf};

use crate::error::{Context, Result, bail, ensure};
use serde::{Deserialize, Serialize};

use crate::model::GithubRepositoryId;
use crate::publication::publish_json;
use crate::remote::ReviewReceipt;

pub const MAX_RECOVERY_RECORDS: usize = 64;

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum RecoveryResourceKind {
    Repository,
    PullRequest,
    Issue,
    Notification,
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct RecoveryResource {
    pub repository: GithubRepositoryId,
    pub kind: RecoveryResourceKind,
    pub number: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum RecoveryOperation {
    PullRequestCreate,
    ConversationCreate,
    InlineCreate,
    ReplyCreate,
    PendingReviewCreate,
    ReviewSubmit,
    CommentEdit,
    CommentDelete,
    PullRequestEdit,
    PullRequestTransition,
    ReviewerSet,
    MilestoneSet,
    IssueEdit,
    NotificationRead,
    NotificationDone,
    /// Remove a thread subscription independently of its inbox state.
    NotificationUnsubscribe,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(deny_unknown_fields)]
pub struct RecoveryCapture {
    pub operation_id: String,
    pub actor: String,
    pub operation: RecoveryOperation,
    pub edit_sequence: Option<u64>,
    pub submitted: crate::review_mutation::ReviewMutationRequest,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(tag = "phase", rename_all = "snake_case", deny_unknown_fields)]
pub enum RecoveryPhase {
    Prepared,
    DispatchPossible,
    Confirmed {
        result: ReviewReceipt,
    },
    Rejected {
        diagnostic: String,
    },
    OutcomeUnknown {
        diagnostic: String,
    },
    UserLinked {
        result: ReviewReceipt,
        diagnostic: String,
    },
    UserClosedUnknown {
        diagnostic: String,
    },
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(deny_unknown_fields)]
pub struct RecoveryRecord {
    pub version: u32,
    pub resource: RecoveryResource,
    pub capture: RecoveryCapture,
    pub reserved_bytes: usize,
    pub state: RecoveryPhase,
    pub confirmed_steps: Vec<ReviewReceipt>,
}

#[derive(Clone, Debug)]
pub struct RecoveryStore {
    directory: PathBuf,
}

pub struct RecoveryLease {
    store: RecoveryStore,
    path: PathBuf,
    record: RecoveryRecord,
    _ownership: File,
}

impl RecoveryStore {
    /// Records an absolute recovery root without filesystem IO or accepting repository cache roots.
    pub fn new(directory: PathBuf) -> Result<Self> {
        ensure!(
            directory.is_absolute(),
            "GitHub recovery directory must be absolute"
        );
        ensure!(
            directory.ends_with(Path::new("forge/recovery/github/v1")),
            "GitHub recovery directory must be forge/recovery/github/v1 outside repository caches"
        );
        ensure!(
            !directory
                .components()
                .any(|component| matches!(component, std::path::Component::ParentDir)),
            "GitHub recovery directory cannot traverse parents"
        );
        let part: Vec<_> = directory
            .components()
            .map(|component| component.as_os_str().to_string_lossy().to_ascii_lowercase())
            .collect();
        ensure!(
            !part
                .windows(4)
                .any(|part| part[0] == "forge" && part[1] == "github" && part[3] == "repos"),
            "GitHub recovery directory cannot be nested inside a deletable repository cache"
        );
        Ok(Self { directory })
    }

    pub fn directory(&self) -> &Path {
        &self.directory
    }

    /// Persists a captured intent before write admission and retains resource ownership until drop.
    ///
    /// Preserve unsettled records independently of host lifetime and submitted text size.
    pub fn prepare(
        &self,
        resource: RecoveryResource,
        capture: RecoveryCapture,
    ) -> Result<RecoveryLease> {
        resource.validate()?;
        capture.validate()?;
        let path = self.path(&resource);
        fs::create_dir_all(&self.directory)?;
        ensure!(
            !fs::symlink_metadata(&self.directory)?
                .file_type()
                .is_symlink(),
            "recovery directory cannot be a symlink"
        );
        let ownership = acquire(&self.lease_path(&resource))?;
        ensure!(
            !path.try_exists()?,
            "OutcomeUnknown: resource has an unsettled durable operation"
        );
        let _admission = acquire(&self.directory.join(".admission.lock"))?;
        let mut record = RecoveryRecord {
            version: 1,
            resource,
            capture,
            reserved_bytes: 0,
            state: RecoveryPhase::Prepared,
            confirmed_steps: Vec::new(),
        };
        record.reserved_bytes = serde_json::to_vec(&record)?.len();
        let count = self.usage()?;
        ensure!(
            count < MAX_RECOVERY_RECORDS,
            "recovery admission has 64 unsettled resources"
        );
        self.create_parent(&path)?;
        publish_json(&path, &record)?;
        Ok(RecoveryLease {
            store: self.clone(),
            path,
            record,
            _ownership: ownership,
        })
    }

    /// Reads the current record without dispatching, rewriting, or treating uncertain work as retryable.
    pub fn inspect(&self, resource: &RecoveryResource) -> Result<Option<RecoveryRecord>> {
        resource.validate()?;
        let path = self.path(resource);
        if !path.try_exists()? {
            return Ok(None);
        }
        let record = read_record(&path)?;
        ensure!(
            record.resource == *resource,
            "recovery resource does not match its path"
        );
        Ok(Some(record))
    }

    /// Acquires an existing attempt for verified read-only resolution or settlement acknowledgement.
    pub fn resume(&self, resource: &RecoveryResource, operation_id: &str) -> Result<RecoveryLease> {
        resource.validate()?;
        let path = self.path(resource);
        let ownership = acquire(&self.lease_path(resource))?;
        let record = read_record(&path)?;
        ensure!(
            record.resource == *resource && record.capture.operation_id == operation_id,
            "stale recovery operation identity"
        );
        Ok(RecoveryLease {
            store: self.clone(),
            path,
            record,
            _ownership: ownership,
        })
    }

    /// Hold the matching operation while checking or writing its draft, then retire its record.
    pub(crate) fn acknowledge(
        &self,
        resource: &RecoveryResource,
        operation_id: &str,
        settle_draft: impl FnOnce(&RecoveryRecord) -> Result<()>,
    ) -> Result<()> {
        let lease = self.resume(resource, operation_id)?;
        settle_draft(lease.record())?;
        lease.acknowledge(operation_id)
    }

    fn path(&self, resource: &RecoveryResource) -> PathBuf {
        let kind = resource.kind.label();
        self.directory
            .join(component(resource.repository.hostname()))
            .join(component(resource.repository.owner()))
            .join(component(resource.repository.name()))
            .join(format!("{kind}-{}.json", resource.number))
    }

    fn lease_path(&self, resource: &RecoveryResource) -> PathBuf {
        let identity = format!(
            "{}:{}:{}:{}",
            resource.repository.hostname(),
            resource.repository.repository_name(),
            resource.kind.label(),
            resource.number
        );
        let stripe = identity.bytes().fold(0xcbf29ce484222325u64, |hash, byte| {
            (hash ^ u64::from(byte)).wrapping_mul(0x100000001b3)
        }) % 64;
        self.directory.join(format!(".resource-{stripe:02}.lock"))
    }

    fn create_parent(&self, path: &Path) -> Result<()> {
        let relative = path
            .parent()
            .context("recovery path needs parent")?
            .strip_prefix(&self.directory)?;
        fs::create_dir_all(&self.directory)?;
        ensure!(
            !fs::symlink_metadata(&self.directory)?
                .file_type()
                .is_symlink(),
            "recovery directory cannot be a symlink"
        );
        let mut parent = self.directory.clone();
        for part in relative.components() {
            parent.push(part);
            match fs::create_dir(&parent) {
                Ok(()) => {}
                Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {}
                Err(error) => return Err(error.into()),
            }
            let metadata = fs::symlink_metadata(&parent)?;
            ensure!(
                metadata.is_dir() && !metadata.file_type().is_symlink(),
                "recovery parent must be an owned directory"
            );
        }
        Ok(())
    }

    fn usage(&self) -> Result<usize> {
        let mut pending = vec![(self.directory.clone(), 0)];
        let mut count = 0;
        while let Some((directory, depth)) = pending.pop() {
            for entry in fs::read_dir(directory)? {
                let entry = entry?;
                let metadata = entry.file_type()?;
                ensure!(
                    !metadata.is_symlink(),
                    "recovery inventory contains a symlink"
                );
                if metadata.is_dir() {
                    ensure!(depth < 3, "unexpected recovery directory depth");
                    pending.push((entry.path(), depth + 1));
                } else if entry
                    .path()
                    .extension()
                    .is_some_and(|extension| extension == "json")
                {
                    count += 1;
                    ensure!(
                        count <= MAX_RECOVERY_RECORDS,
                        "recovery inventory exceeds 64 records"
                    );
                }
            }
        }
        Ok(count)
    }
}

impl RecoveryLease {
    pub(crate) fn confirmed_step(&mut self, result: ReviewReceipt) -> Result<()> {
        ensure!(
            matches!(self.record.state, RecoveryPhase::DispatchPossible)
                && self.record.confirmed_steps.len() < 4,
            "operation cannot record another confirmed step"
        );
        let mut record = self.record.clone();
        record.confirmed_steps.push(result);
        record.reserved_bytes = serde_json::to_vec(&record)?.len();
        publish_json(&self.path, &record)?;
        self.record = record;
        Ok(())
    }

    pub fn record(&self) -> &RecoveryRecord {
        &self.record
    }

    /// Release the lease and transfer the record without changing its saved copy.
    pub(crate) fn into_record(self) -> RecoveryRecord {
        self.record
    }

    /// Persists possible dispatch before the caller invokes the remote mutation.
    pub fn dispatch_possible(&mut self) -> Result<()> {
        ensure!(
            matches!(self.record.state, RecoveryPhase::Prepared),
            "durable operation has already entered dispatch"
        );
        self.publish(RecoveryPhase::DispatchPossible)
    }

    /// Persists a validated remote settlement while preserving captured text and operation identity.
    pub fn settle(&mut self, outcome: RecoveryPhase) -> Result<()> {
        ensure!(
            matches!(
                outcome,
                RecoveryPhase::Confirmed { .. }
                    | RecoveryPhase::Rejected { .. }
                    | RecoveryPhase::OutcomeUnknown { .. }
            ),
            "invalid API settlement phase"
        );
        ensure!(
            matches!(self.record.state, RecoveryPhase::DispatchPossible)
                || (matches!(self.record.state, RecoveryPhase::Prepared)
                    && matches!(outcome, RecoveryPhase::Rejected { .. })),
            "operation is not awaiting API settlement"
        );
        self.publish(outcome)
    }

    /// Records explicit user attribution after the remote owner verifies an exact result identity.
    pub(crate) fn user_linked(&mut self, result: ReviewReceipt) -> Result<()> {
        let diagnostic = self.unresolved_diagnostic()?;
        self.publish(RecoveryPhase::UserLinked { result, diagnostic })
    }

    /// Retires executable intent only after explicit acknowledgement of an unproven remote outcome.
    pub(crate) fn user_closed_unknown(&mut self) -> Result<()> {
        let diagnostic = self.unresolved_diagnostic()?;
        self.publish(RecoveryPhase::UserClosedUnknown { diagnostic })
    }

    /// Removes only a terminal record whose matching draft settlement has been durably acknowledged.
    pub fn acknowledge(self, operation_id: &str) -> Result<()> {
        ensure!(
            self.record.capture.operation_id == operation_id,
            "stale recovery acknowledgement"
        );
        ensure!(
            self.record.state.is_terminal(),
            "uncertain remote outcome cannot be acknowledged as saved"
        );
        let _admission = acquire(&self.store.directory.join(".admission.lock"))?;
        fs::remove_file(&self.path)?;
        let mut parent = self.path.parent();
        while let Some(directory) = parent.filter(|directory| *directory != self.store.directory) {
            ensure!(
                directory.starts_with(&self.store.directory),
                "recovery cleanup escaped its root"
            );
            match fs::remove_dir(directory) {
                Ok(()) => parent = directory.parent(),
                Err(error)
                    if matches!(
                        error.kind(),
                        std::io::ErrorKind::DirectoryNotEmpty | std::io::ErrorKind::NotFound
                    ) =>
                {
                    break;
                }
                Err(error) => return Err(error.into()),
            }
        }
        Ok(())
    }

    fn unresolved_diagnostic(&self) -> Result<String> {
        match &self.record.state {
            RecoveryPhase::DispatchPossible => {
                Ok("host ended after dispatch became possible".into())
            }
            RecoveryPhase::OutcomeUnknown { diagnostic } => Ok(diagnostic.clone()),
            _ => bail!("operation does not have an uncertain outcome"),
        }
    }

    fn publish(&mut self, phase: RecoveryPhase) -> Result<()> {
        let mut record = self.record.clone();
        record.state = phase;
        record.reserved_bytes = serde_json::to_vec(&record)?.len();
        publish_json(&self.path, &record)?;
        self.record = record;
        Ok(())
    }
}

impl RecoveryResource {
    pub fn validate(&self) -> Result<()> {
        ensure!(
            if self.kind == RecoveryResourceKind::Repository {
                self.number == 0
            } else {
                self.number > 0
            },
            "invalid recovery resource number"
        );
        Ok(())
    }
}

impl RecoveryResourceKind {
    fn label(self) -> &'static str {
        match self {
            Self::Repository => "repository",
            Self::PullRequest => "pull_request",
            Self::Issue => "issue",
            Self::Notification => "notification",
        }
    }
}

impl RecoveryCapture {
    fn validate(&self) -> Result<()> {
        ensure!(
            !self.operation_id.is_empty()
                && self.operation_id.len() <= 256
                && self
                    .operation_id
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric()
                        || matches!(byte, b'-' | b'_' | b'.' | b':')),
            "invalid recovery operation identity"
        );
        ensure!(
            !self.actor.trim().is_empty()
                && self.actor.len() <= 256
                && !self.actor.contains(['\n', '\r', '\0']),
            "invalid captured GitHub actor"
        );
        Ok(())
    }
}

pub(crate) fn component(value: &str) -> String {
    let trailing = value.len() - value.trim_end_matches('.').len();
    format!(
        "r-{}{}",
        &value[..value.len() - trailing],
        "~2e".repeat(trailing)
    )
}

fn acquire(path: &Path) -> Result<File> {
    if let Ok(metadata) = fs::symlink_metadata(path) {
        ensure!(
            !metadata.file_type().is_symlink(),
            "recovery lease cannot be a symlink"
        );
    }
    let file = File::options()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path)?;
    match file.try_lock() {
        Ok(()) => Ok(file),
        Err(TryLockError::WouldBlock) => bail!("Busy: another process owns the remote resource"),
        Err(TryLockError::Error(error)) => Err(error).context("acquire recovery lease"),
    }
}

fn read_record(path: &Path) -> Result<RecoveryRecord> {
    ensure!(
        !fs::symlink_metadata(path)?.file_type().is_symlink(),
        "recovery record cannot be a symlink"
    );
    let record: RecoveryRecord = serde_json::from_reader(BufReader::new(File::open(path)?))
        .context("malformed recovery record, preserved without replay")?;
    ensure!(
        record.version == 1,
        "unsupported recovery record version, preserved without replay"
    );
    record.resource.validate()?;
    record.capture.validate()?;
    Ok(record)
}

/// Fields required to restore an authored comment after a confirmed GitHub write.
#[derive(Deserialize)]
pub struct ConfirmedComment {
    pub node_id: String,
    pub id: u64,
    pub body: String,
    pub html_url: String,
}

impl RecoveryPhase {
    /// Report whether a resolved operation can be acknowledged.
    pub fn is_terminal(&self) -> bool {
        matches!(
            self,
            Self::Confirmed { .. }
                | Self::Rejected { .. }
                | Self::UserLinked { .. }
                | Self::UserClosedUnknown { .. }
        )
    }

    /// Interpret the retained remote body only for operations that return a comment.
    pub fn confirmed_comment(&self) -> Result<ConfirmedComment> {
        match self {
            Self::Confirmed { result } | Self::UserLinked { result, .. } => result
                .confirmed_comment()
                .context("invalid confirmed GitHub comment"),
            _ => bail!("comment write is not confirmed"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::review_mutation::{ReviewMutation, ReviewMutationRequest};

    fn store(directory: &tempfile::TempDir) -> RecoveryStore {
        RecoveryStore::new(directory.path().join("forge/recovery/github/v1")).unwrap()
    }

    fn resource(number: u64) -> RecoveryResource {
        RecoveryResource {
            repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
            kind: RecoveryResourceKind::PullRequest,
            number,
        }
    }

    fn capture(number: u64, id: &str) -> RecoveryCapture {
        RecoveryCapture {
            operation_id: id.into(),
            actor: "viewer".into(),
            operation: RecoveryOperation::ConversationCreate,
            edit_sequence: Some(42),
            submitted: ReviewMutationRequest {
                parent_node_id: Some("PR_1".into()),
                resource: resource(number),
                operation_id: id.into(),
                actor_node_id: "viewer".into(),
                edit_sequence: Some(42),
                draft_target: Some("native-comment:1".into()),
                mutation: ReviewMutation::ConversationCreate {
                    body: "captured raw text\r\n".into(),
                },
            },
        }
    }

    #[test]
    fn prepared_and_possible_dispatch_survive_owner_drop_and_block_new_attempts() {
        let directory = tempfile::tempdir().unwrap();
        let store = store(&directory);
        let mut lease = store
            .prepare(resource(1), capture(1, "operation-1"))
            .unwrap();
        assert!(matches!(
            store.inspect(&resource(1)).unwrap().unwrap().state,
            RecoveryPhase::Prepared
        ));
        assert!(
            store
                .prepare(resource(1), capture(1, "operation-2"))
                .is_err()
        );
        lease.dispatch_possible().unwrap();
        drop(lease);
        let restarted = RecoveryStore::new(store.directory.clone()).unwrap();
        assert!(matches!(
            restarted.inspect(&resource(1)).unwrap().unwrap().state,
            RecoveryPhase::DispatchPossible
        ));
        assert!(
            restarted
                .prepare(resource(1), capture(1, "operation-2"))
                .is_err()
        );
        assert!(
            restarted
                .resume(&resource(1), "operation-1")
                .unwrap()
                .acknowledge("operation-1")
                .is_err()
        );
    }

    #[test]
    fn malformed_and_future_version_records_are_preserved_and_block_resource_writes() {
        let directory = tempfile::tempdir().unwrap();
        let store = store(&directory);
        drop(
            store
                .prepare(resource(1), capture(1, "operation-1"))
                .unwrap(),
        );
        let path = store.path(&resource(1));
        fs::write(&path, b"{broken").unwrap();
        assert!(store.inspect(&resource(1)).is_err());
        assert!(
            store
                .prepare(resource(1), capture(1, "operation-2"))
                .is_err()
        );
        assert_eq!(fs::read(&path).unwrap(), b"{broken");
        let mut future = store
            .prepare(resource(2), capture(2, "operation-2"))
            .unwrap()
            .record()
            .clone();
        future.version = 2;
        let future_bytes = serde_json::to_vec(&future).unwrap();
        let future_path = store.path(&resource(2));
        fs::write(&future_path, &future_bytes).unwrap();
        assert!(store.inspect(&resource(2)).is_err());
        assert!(
            store
                .prepare(resource(2), capture(2, "operation-3"))
                .is_err()
        );
        assert_eq!(fs::read(&future_path).unwrap(), future_bytes);
    }
}
