use std::{
    fs::{self, File, OpenOptions},
    io::Read,
    path::PathBuf,
};

use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

use crate::recovery::{
    RecoveryPhase, RecoveryRecord, RecoveryResource, RecoveryResourceKind, RecoveryStore,
};
use crate::service::GithubService;

pub(crate) struct DraftStore {
    repository: PathBuf,
    path: PathBuf,
}

/// Owners merge their typed fields while the store holds the draft lock.
pub trait ReviewPartition:
    Default + Serialize + serde::de::DeserializeOwned + Send + 'static
{
    fn merge(&mut self, incoming: Self);
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IssueDraft {
    pub version: u32,
    #[serde(default)]
    pub fresh_required: bool,
    pub node_id: String,
    pub operation_id: Option<String>,
    pub field: std::collections::BTreeMap<String, IssueDraftField>,
}
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IssueDraftField {
    pub text: String,
    pub baseline: String,
    pub revision: u64,
    pub sequence: u64,
    pub remote: Option<String>,
    pub uncertain: bool,
    pub pending: Option<IssueDraftSave>,
}
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IssueDraftSave {
    pub revision: u64,
    pub sequence: u64,
    pub text: String,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct LegacyComment {
    pub body: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub remote_id: Option<u64>,
}

/// Issues and pull requests share one file per repository and number. Every
/// editor supplies the full review schema so its writes retain the other fields.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub struct DraftFields<Review> {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub repo: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub number: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    creation: Option<CreationDraft>,
    #[serde(skip_serializing_if = "Option::is_none")]
    creation_receipt: Option<RecoveryRecord>,
    #[serde(skip_serializing_if = "Option::is_none")]
    retired_operation: Option<BTreeMap<String, RecoveryRecord>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub issue_document: Option<IssueDraft>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub review_comment_text: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub review_comments: Option<Vec<LegacyComment>>,
    #[serde(flatten)]
    pub review: Review,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
struct CreationDraft {
    sequence: u64,
    mutation: crate::review_mutation::ReviewMutation,
}

impl<Review: ReviewPartition> DraftFields<Review> {
    /// Start a patch for an issue, pull request or repository.
    pub fn new(repo: String, number: u64) -> Self {
        Self {
            repo: Some(repo),
            number: Some(number),
            ..Self::default()
        }
    }

    /// Prepare an issue-only update without replacing any pull request fields.
    pub fn for_issue(
        repository: &crate::model::GithubRepositoryId,
        number: u64,
        issue: IssueDraft,
    ) -> Self {
        let mut fields = Self::new(repository.repository_name(), number);
        fields.issue_document = Some(issue);
        fields
    }

    /// Apply an owner patch without replacing other owners' data.
    pub fn merge(&mut self, patch: Self) -> Result<()> {
        if let Some(creation) = patch.creation {
            ensure!(
                creation.sequence > 0 && creation.sequence < (1u64 << 53),
                "creation draft sequence is invalid"
            );
            if let Some(previous) = &self.creation {
                ensure!(
                    previous.sequence != creation.sequence || previous == &creation,
                    "creation draft sequence was reused for different text"
                );
            }
            if self
                .creation
                .as_ref()
                .is_none_or(|previous| previous.sequence <= creation.sequence)
            {
                self.creation = Some(creation);
            }
        }
        if let Some(records) = patch.retired_operation {
            let retained = self.retired_operation.get_or_insert_default();
            for (id, record) in records {
                ensure!(
                    retained.get(&id).is_none_or(|existing| existing == &record),
                    "retired operation receipt cannot be replaced"
                );
                retained.insert(id, record);
            }
        }
        self.repo = patch.repo.or(self.repo.take());
        self.number = patch.number.or(self.number);
        self.creation_receipt = patch.creation_receipt.or(self.creation_receipt.take());
        if patch.issue_document.is_some() {
            self.issue_document = patch.issue_document;
        }
        if patch.review_comment_text.is_some() {
            self.review_comment_text = patch.review_comment_text;
        }
        if patch.review_comments.is_some() {
            self.review_comments = patch.review_comments;
        }
        self.review.merge(patch.review);
        Ok(())
    }
}

impl DraftStore {
    pub(crate) fn new(recovery: &RecoveryStore, resource: &RecoveryResource) -> Result<Self> {
        resource.validate()?;
        if resource.kind == crate::recovery::RecoveryResourceKind::Repository {
            let repository_name = resource.repository.repository_name();
            let (owner, name) = repository_name
                .split_once('/')
                .context("creation repository identity is missing")?;
            let repository = recovery
                .directory()
                .parent()
                .context("recovery parent is missing")?
                .join("creation-drafts")
                .join(crate::recovery::component(resource.repository.hostname()))
                .join(crate::recovery::component(owner))
                .join(crate::recovery::component(name));
            let path = repository.join("creation.json");
            return Ok(Self { repository, path });
        }
        let data = recovery
            .directory()
            .ancestors()
            .nth(4)
            .context("recovery root has no data directory")?;
        let repository = data
            .join("forge/github")
            .join(resource.repository.hostname())
            .join("repos")
            .join(resource.repository.repository_name());
        let path = repository
            .join("reviews")
            .join(resource.number.to_string())
            .join("review.json");
        Ok(Self { repository, path })
    }

    pub(crate) fn read<Review: ReviewPartition>(&self) -> Result<Option<DraftFields<Review>>> {
        let _repository = crate::lease::RepositoryLease::operation(&self.repository)?;
        self.read_owned()
    }

    fn read_owned<Review: ReviewPartition>(&self) -> Result<Option<DraftFields<Review>>> {
        if !self.path.try_exists()? {
            return Ok(None);
        }
        let mut bytes = Vec::new();
        File::open(&self.path)?.read_to_end(&mut bytes)?;
        let value = serde_json::from_slice(&bytes).map_err(|error| {
            GithubError::Invalid(format!("review draft is malformed and was preserved: {error}"))
        })?;
        Ok(Some(value))
    }

    /// Merge top-level keys into the stored draft.
    /// Callers that own only part of a key use `update` instead.
    pub(crate) fn merge<Review: ReviewPartition>(&self, patch: DraftFields<Review>) -> Result<()> {
        self.update(|fields| fields.merge(patch))
    }

    /// Commit terminal receipts under the same file lock as their owner's changes.
    pub(crate) fn settle<Review: ReviewPartition>(
        &self,
        record: &RecoveryRecord,
        apply: impl FnOnce(&mut DraftFields<Review>, &RecoveryRecord) -> Result<()>,
    ) -> Result<()> {
        self.update(|fields| {
            apply(fields, record)?;
            if record.resource.kind == RecoveryResourceKind::Repository {
                fields.creation_receipt = Some(record.clone());
            }
            if matches!(record.state, RecoveryPhase::UserClosedUnknown { .. }) {
                let retained = fields.retired_operation.get_or_insert_default();
                let id = &record.capture.operation_id;
                ensure!(
                    retained.get(id).is_none_or(|previous| previous == record),
                    "retired operation receipt cannot be replaced"
                );
                retained.insert(id.clone(), record.clone());
            }
            Ok(())
        })
    }

    /// Read the stored draft, let `apply` change its fields, and publish the result atomically.
    /// The repository lease and the draft-file lock are held for the whole read-validate-write, so
    /// a concurrent writer in this or another process cannot interleave. When `apply` fails, nothing
    /// is written and the file keeps its last durable content.
    pub(crate) fn update<Review: ReviewPartition, T>(
        &self,
        apply: impl FnOnce(&mut DraftFields<Review>) -> Result<T>,
    ) -> Result<T> {
        let _repository = crate::lease::RepositoryLease::operation(&self.repository)?;
        fs::create_dir_all(&self.repository)?;
        let ownership = OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(self.repository.join(".forge-review-draft.lock"))?;
        ownership
            .try_lock()
            .context("review draft publication is busy")?;
        let mut current = self.read_owned()?.unwrap_or_default();
        let result = apply(&mut current)?;
        crate::publication::publish_json(&self.path, &current)?;
        Ok(result)
    }
}

/// Merge a submitted draft while reserving the current operation's receipt for the journal.
pub(crate) fn merge_settlement<Review: ReviewPartition>(
    mut patch: DraftFields<Review>,
) -> impl FnOnce(&mut DraftFields<Review>, &RecoveryRecord) -> Result<()> {
    move |fields, record| {
        if matches!(record.state, RecoveryPhase::UserClosedUnknown { .. }) {
            patch.retired_operation = None;
        }
        fields.merge(patch)
    }
}

pub(crate) fn validate_patch<Review: ReviewPartition>(
    resource: &RecoveryResource,
    draft: &DraftFields<Review>,
) -> Result<()> {
    ensure!(
        draft.repo.as_deref() == Some(resource.repository.repository_name().as_str())
            && draft.number == Some(resource.number),
        "review draft has a different resource identity"
    );
    Ok(())
}

impl GithubService {
    pub async fn review_draft<Review: ReviewPartition>(
        &self,
        resource: RecoveryResource,
    ) -> Result<Option<DraftFields<Review>>> {
        let store = DraftStore::new(&self.recovery_store()?, &resource)?;
        self.submit(move || store.read())?
            .await
            .context("review draft read ended without collection")?
    }

    pub async fn review_draft_write<Review: ReviewPartition>(
        &self,
        resource: RecoveryResource,
        draft: DraftFields<Review>,
    ) -> Result<()> {
        validate_patch(&resource, &draft)?;
        let store = DraftStore::new(&self.recovery_store()?, &resource)?;
        self.submit(move || store.merge(draft))?
            .await
            .context("review draft publication ended without collection")?
    }

    /// Run one owner-scoped read-validate-write of a review draft on the bounded storage pool.
    /// `apply` sees the stored fields under the draft-file lock and changes only the fields its caller owns.
    pub async fn review_draft_update<Review: ReviewPartition, T: Send + 'static>(
        &self,
        resource: RecoveryResource,
        apply: impl FnOnce(&mut DraftFields<Review>) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        resource.validate()?;
        let store = DraftStore::new(&self.recovery_store()?, &resource)?;
        self.submit(move || store.update(apply))?
            .await
            .context("review draft update ended without collection")?
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
    struct Review {
        summary: Option<String>,
    }

    impl ReviewPartition for Review {
        fn merge(&mut self, incoming: Self) {
            if incoming.summary.is_some() {
                self.summary = incoming.summary;
            }
        }
    }

    fn store_in(directory: &std::path::Path) -> DraftStore {
        let repository = directory.to_path_buf();
        let path = repository.join("review.json");
        DraftStore { repository, path }
    }

    #[test]
    fn updates_preserve_unrelated_fields_and_roll_back_on_failure() {
        let directory = tempfile::tempdir().unwrap();
        let store = store_in(directory.path());
        let mut expected: DraftFields<Review> = DraftFields::new("owner/repo".into(), 7);
        expected.review_comments = Some(vec![LegacyComment {
            body: "unrelated".into(),
            remote_id: Some(3),
        }]);
        expected.review.summary = Some("summary".into());
        store.merge(expected.clone()).unwrap();
        store
            .update(|fields: &mut DraftFields<Review>| {
                fields.review.summary = Some("new summary".into());
                Ok(())
            })
            .unwrap();
        expected.review.summary = Some("new summary".into());
        assert_eq!(store.read().unwrap().unwrap(), expected);
        let error = store
            .update(|fields: &mut DraftFields<Review>| -> Result<()> {
                fields.review.summary = Some("discarded".into());
                crate::error::bail!("closure rejected the change")
            })
            .unwrap_err();
        assert!(error.to_string().contains("closure rejected the change"));
        assert_eq!(store.read().unwrap().unwrap(), expected);
    }

    #[test]
    fn malformed_stored_draft_rejects_update_without_overwriting() {
        let directory = tempfile::tempdir().unwrap();
        let store = store_in(directory.path());
        fs::write(&store.path, b"{not json").unwrap();
        let error = store
            .update(|_: &mut DraftFields<Review>| Ok(()))
            .unwrap_err();
        assert!(error.to_string().contains("malformed and was preserved"));
        assert_eq!(fs::read(&store.path).unwrap(), b"{not json");
    }
}
