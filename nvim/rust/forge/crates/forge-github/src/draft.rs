use std::{
    fs::{self, File, OpenOptions},
    io::Read,
    path::PathBuf,
};

use anyhow::{Context, Result, ensure};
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

/// One shared draft file. Independent editor features own the remaining top-level
/// fields, which must survive writes from clients that do not understand them.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub struct DraftFields {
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
    #[serde(flatten)]
    owner: serde_json::Map<String, serde_json::Value>,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
struct CreationDraft {
    sequence: u64,
    // The creation editor owns the exact submitted mutation and any unsent text.
    #[serde(flatten)]
    content: serde_json::Map<String, serde_json::Value>,
}

impl DraftFields {
    /// Start a patch for an issue, pull request or repository.
    pub fn new(repo: String, number: u64) -> Self {
        Self {
            repo: Some(repo),
            number: Some(number),
            ..Self::default()
        }
    }

    /// Decode a feature's projection without cloning the shared document.
    pub fn project<'a, T: Deserialize<'a>>(&'a self) -> Result<T> {
        let entries = self
            .owner
            .iter()
            .map(|(name, value)| (name.as_str(), value));
        Ok(T::deserialize(serde::de::value::MapDeserializer::<
            _,
            serde_json::Error,
        >::new(entries))?)
    }

    /// Merge the fields emitted by a typed owner patch. Omitted fields survive
    /// and an explicit null clears a previously saved value.
    pub fn apply(&mut self, patch: impl Serialize) -> Result<()> {
        let serde_json::Value::Object(fields) = serde_json::to_value(patch)? else {
            anyhow::bail!("draft patch must be an object");
        };
        ensure!(
            fields.keys().all(|key| !matches!(
                key.as_str(),
                "repo" | "number" | "creation" | "creation_receipt" | "retired_operation"
            )),
            "owner patch cannot change draft identity or recovery records"
        );
        self.owner.extend(fields);
        Ok(())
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
        self.owner.extend(patch.owner);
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

    pub(crate) fn read(&self) -> Result<Option<DraftFields>> {
        let _repository = crate::lease::RepositoryLease::operation(&self.repository)?;
        self.read_owned()
    }

    fn read_owned(&self) -> Result<Option<DraftFields>> {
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
    pub(crate) fn merge(&self, patch: DraftFields) -> Result<()> {
        self.update(|fields| fields.merge(patch))
    }

    /// Commit terminal receipts under the same file lock as their owner's changes.
    pub(crate) fn settle(
        &self,
        record: &RecoveryRecord,
        apply: impl FnOnce(&mut DraftFields, &RecoveryRecord) -> Result<()>,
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
    pub(crate) fn update<T>(&self, apply: impl FnOnce(&mut DraftFields) -> Result<T>) -> Result<T> {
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
pub(crate) fn merge_settlement(
    mut patch: DraftFields,
) -> impl FnOnce(&mut DraftFields, &RecoveryRecord) -> Result<()> {
    move |fields, record| {
        if matches!(record.state, RecoveryPhase::UserClosedUnknown { .. }) {
            patch.retired_operation = None;
        }
        fields.merge(patch)
    }
}

pub(crate) fn validate_patch(resource: &RecoveryResource, draft: &DraftFields) -> Result<()> {
    ensure!(
        draft.repo.as_deref() == Some(resource.repository.repository_name().as_str())
            && draft.number == Some(resource.number),
        "review draft has a different resource identity"
    );
    Ok(())
}

impl GithubService {
    pub async fn review_draft(&self, resource: RecoveryResource) -> Result<Option<DraftFields>> {
        let store = DraftStore::new(&self.recovery_store()?, &resource)?;
        self.submit(move || store.read())?
            .await
            .context("review draft read ended without collection")?
    }

    pub async fn review_draft_write(
        &self,
        resource: RecoveryResource,
        draft: DraftFields,
    ) -> Result<()> {
        validate_patch(&resource, &draft)?;
        let store = DraftStore::new(&self.recovery_store()?, &resource)?;
        self.submit(move || store.merge(draft))?
            .await
            .context("review draft publication ended without collection")?
    }

    /// Run one owner-scoped read-validate-write of a review draft on the bounded storage pool.
    /// `apply` sees the stored fields under the draft-file lock and changes only the fields its caller owns.
    pub async fn review_draft_update<T: Send + 'static>(
        &self,
        resource: RecoveryResource,
        apply: impl FnOnce(&mut DraftFields) -> Result<T> + Send + 'static,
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

    fn store_in(directory: &std::path::Path) -> DraftStore {
        let repository = directory.to_path_buf();
        let path = repository.join("review.json");
        DraftStore { repository, path }
    }

    #[test]
    fn updates_preserve_unrelated_fields_and_roll_back_on_failure() {
        #[derive(Serialize)]
        struct Walkthrough {
            revision: u64,
        }
        #[derive(Serialize)]
        struct Progress {
            walkthrough: Walkthrough,
        }
        #[derive(Serialize)]
        struct Summary {
            batched: &'static str,
        }
        let directory = tempfile::tempdir().unwrap();
        let store = store_in(directory.path());
        let mut expected = DraftFields::new("owner/repo".into(), 7);
        expected
            .apply(Progress {
                walkthrough: Walkthrough { revision: 3 },
            })
            .unwrap();
        expected.apply(Summary { batched: "summary" }).unwrap();
        store.merge(expected.clone()).unwrap();
        store
            .update(|fields| {
                fields.apply(Summary {
                    batched: "new summary",
                })
            })
            .unwrap();
        expected
            .apply(Summary {
                batched: "new summary",
            })
            .unwrap();
        assert_eq!(store.read().unwrap().unwrap(), expected);
        let error = store
            .update(|fields| -> Result<()> {
                fields.apply(Summary {
                    batched: "discarded",
                })?;
                anyhow::bail!("closure rejected the change")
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
        let error = store.update(|_| Ok(())).unwrap_err();
        assert!(error.to_string().contains("malformed and was preserved"));
        assert_eq!(fs::read(&store.path).unwrap(), b"{not json");
    }
}
