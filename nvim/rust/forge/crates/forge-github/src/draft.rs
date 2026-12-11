use std::{
    fs::{self, File, OpenOptions},
    io::Read,
    path::PathBuf,
};

use anyhow::{Context, Result, ensure};
use serde_json::Value;

use crate::recovery::{RecoveryResource, RecoveryStore};
use crate::service::GithubService;

pub(crate) struct DraftStore {
    repository: PathBuf,
    path: PathBuf,
}

/// Top-level draft fields, read under the draft-file lock. An absent file starts as an empty object.
pub type DraftFields = serde_json::Map<String, Value>;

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

    pub(crate) fn read(&self) -> Result<Option<Value>> {
        let _repository = crate::lease::RepositoryLease::operation(&self.repository)?;
        self.read_owned()
    }

    fn read_owned(&self) -> Result<Option<Value>> {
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
    pub(crate) fn merge(&self, patch: Value) -> Result<()> {
        ensure!(patch.is_object(), "review draft patch is not an object");
        self.update(merge_patch_fields(patch))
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
        let mut current = self.read_owned()?.unwrap_or_else(|| serde_json::json!({}));
        let fields = current
            .as_object_mut()
            .context("existing review draft is not an object")?;
        let result = apply(fields)?;
        crate::publication::publish_json(&self.path, &current)?;
        Ok(result)
    }
}

/// Apply one merge patch to stored fields, enforcing the creation sequence and retired-operation rules.
fn merge_patch_fields(patch: Value) -> impl FnOnce(&mut DraftFields) -> Result<()> {
    move |fields| merge_patch_into(fields, &patch)
}

/// Merge body shared by `merge_patch_fields`.
fn merge_patch_into(fields: &mut DraftFields, patch: &Value) -> Result<()> {
    for (key, value) in patch
        .as_object()
        .context("review draft patch is not an object")?
    {
        if key == "creation" {
            let incoming = value
                .get("sequence")
                .and_then(Value::as_u64)
                .context("creation draft sequence is missing")?;
            ensure!(
                incoming > 0 && incoming < (1u64 << 53),
                "creation draft sequence is invalid"
            );
            if let Some(existing) = fields.get(key) {
                let previous = existing
                    .get("sequence")
                    .and_then(Value::as_u64)
                    .context("stored creation draft sequence is missing")?;
                if previous > incoming {
                    continue;
                }
                ensure!(
                    previous != incoming || existing == value,
                    "creation draft sequence was reused for different text"
                );
            }
        }
        if key == "retired_operation" {
            let retained = fields
                .entry(key.clone())
                .or_insert_with(|| serde_json::json!({}))
                .as_object_mut()
                .context("retired operation store is malformed")?;
            for (operation_id, record) in value
                .as_object()
                .context("retired operations must preserve their captured records")?
            {
                ensure!(
                    retained
                        .get(operation_id)
                        .is_none_or(|existing| existing == record),
                    "retired operation receipt cannot be replaced"
                );
                retained.insert(operation_id.clone(), record.clone());
            }
            continue;
        }
        fields.insert(key.clone(), value.clone());
    }
    Ok(())
}

pub(crate) fn validate_patch(resource: &RecoveryResource, draft: &Value) -> Result<()> {
    ensure!(
        draft.get("repo").and_then(Value::as_str)
            == Some(resource.repository.repository_name().as_str())
            && draft.get("number").and_then(Value::as_u64) == Some(resource.number),
        "review draft has a different resource identity"
    );
    Ok(())
}

impl GithubService {
    pub async fn review_draft(&self, resource: RecoveryResource) -> Result<Option<Value>> {
        let store = DraftStore::new(&self.recovery_store()?, &resource)?;
        self.submit(move || store.read())?
            .await
            .context("review draft read ended without collection")?
    }

    pub async fn review_draft_write(&self, resource: RecoveryResource, draft: Value) -> Result<()> {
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

    fn seeded(store: &DraftStore) -> Value {
        let seed = serde_json::json!({
            "native_comments": {"published": [{"id": 1}]},
            "walkthrough": {"revision": 3},
            "review_progress_v2": {"files": ["a.rs"]},
            "batched": "summary"
        });
        store.merge(seed.clone()).unwrap();
        seed
    }

    #[test]
    fn update_replaces_only_the_fields_the_closure_changes() {
        let directory = tempfile::tempdir().unwrap();
        let store = store_in(directory.path());
        let before = seeded(&store);
        store
            .update(|fields| {
                fields.insert("batched".to_owned(), serde_json::json!("new summary"));
                Ok(())
            })
            .unwrap();
        let after = store.read().unwrap().unwrap();
        assert_eq!(after["batched"], "new summary");
        for key in ["native_comments", "walkthrough", "review_progress_v2"] {
            assert_eq!(after[key], before[key], "{key} changed");
        }
    }

    #[test]
    fn failed_update_leaves_the_stored_draft_unchanged() {
        let directory = tempfile::tempdir().unwrap();
        let store = store_in(directory.path());
        let before = seeded(&store);
        let error = store
            .update(|fields| -> Result<()> {
                fields.insert("batched".to_owned(), serde_json::json!("discarded"));
                anyhow::bail!("closure rejected the change")
            })
            .unwrap_err();
        assert!(error.to_string().contains("closure rejected the change"));
        assert_eq!(store.read().unwrap().unwrap(), before);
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
