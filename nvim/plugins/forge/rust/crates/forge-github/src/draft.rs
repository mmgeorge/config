use std::{
    fs::{self, File, OpenOptions},
    io::Read,
    path::PathBuf,
};

use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

use crate::recovery::{RecoveryResource, RecoveryResourceKind, RecoveryStore};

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
    pub issue_document: Option<IssueDraft>,
    #[serde(flatten)]
    pub review: Review,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
struct CreationDraft {
    sequence: u64,
    mutation: crate::review_mutation::ReviewMutation,
}

impl<Review: ReviewPartition> DraftFields<Review> {
    /// Save a creation form under the draft lock and capture its assigned sequence.
    pub(crate) fn save_creation(
        &mut self,
        repository: &crate::model::GithubRepositoryId,
        mutation: crate::review_mutation::ReviewMutation,
    ) -> Result<u64> {
        let sequence = self.creation.as_ref().map_or(0, |draft| draft.sequence);
        ensure!(sequence < (1u64 << 53) - 1, "creation draft sequence is invalid");
        let mut patch = Self::new(repository.repository_name(), 0);
        patch.creation = Some(CreationDraft { sequence: sequence + 1, mutation });
        self.merge(patch)?;
        Ok(sequence + 1)
    }

    /// Restore the captured form on settlement unless a newer form has already been saved.
    pub(crate) fn settle_creation(
        &mut self,
        request: crate::review_mutation::ReviewMutationRequest,
    ) -> Result<()> {
        let sequence = request.edit_sequence.context("creation draft sequence is missing")?;
        let mut patch = Self::new(request.resource.repository.repository_name(), 0);
        patch.creation = Some(CreationDraft { sequence, mutation: request.mutation });
        self.merge(patch)
    }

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
        self.repo = patch.repo.or(self.repo.take());
        self.number = patch.number.or(self.number);
        if patch.issue_document.is_some() {
            self.issue_document = patch.issue_document;
        }
        self.review.merge(patch.review);
        Ok(())
    }
}

impl DraftStore {
    pub(crate) fn new(recovery: &RecoveryStore, resource: &RecoveryResource) -> Result<Self> {
        resource.validate()?;
        if resource.kind == RecoveryResourceKind::Repository {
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
        let value = serde_json::from_slice(&bytes)
            .context("review draft is malformed and was preserved")?;
        Ok(Some(value))
    }

    /// Merge top-level keys into the stored draft.
    /// Callers that own only part of a key use `update` instead.
    pub(crate) fn merge<Review: ReviewPartition>(&self, patch: DraftFields<Review>) -> Result<()> {
        self.update(|fields| fields.merge(patch))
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
        crate::json_file::write_json(&self.path, &current)?;
        Ok(result)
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

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
    struct Review {
        summary: Option<String>,
        unrelated: Option<String>,
    }

    impl ReviewPartition for Review {
        fn merge(&mut self, incoming: Self) {
            if incoming.summary.is_some() {
                self.summary = incoming.summary;
            }
            if incoming.unrelated.is_some() {
                self.unrelated = incoming.unrelated;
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
        expected.review.unrelated = Some("unrelated".into());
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
}
