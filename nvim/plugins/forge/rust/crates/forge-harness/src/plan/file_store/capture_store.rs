//! Per-source capture evidence. Only whole-draft consumers enumerate these records.

use super::{DeclarationFile, PlanFileStore, authoring::checked_destination, codec};
use crate::error::{Context, Result, ensure};
use forge_checkpoint::ObjectStore;
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

#[derive(Serialize, Deserialize)]
pub(super) struct CaptureRecord {
    pub(crate) path: String,
    pub(crate) source_digest: String,
    declaration_object_id: String,
}

impl CaptureRecord {
    fn read(
        &self,
        objects: &ObjectStore,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<DeclarationFile> {
        let id = &self.declaration_object_id;
        let load = || Ok(String::from_utf8(objects.get(id)?)?);
        let text = match cache {
            Some(cache) => cache.object(id, load)?,
            None => load()?,
        };
        Ok(DeclarationFile {
            text,
            source_digest: self.source_digest.clone(),
        })
    }

    fn visit(&self, mark: &mut impl FnMut(&str) -> Result<()>) -> Result<()> {
        mark(&self.declaration_object_id)
    }
}

pub(super) struct CaptureStore<'a> {
    directory: PathBuf,
    objects: &'a ObjectStore,
}

impl PlanFileStore {
    pub(super) fn captures(&self, session: &str, plan: &str) -> CaptureStore<'_> {
        CaptureStore {
            directory: self.plan_dir(session, plan),
            objects: &self.objects,
        }
    }
}

impl CaptureStore<'_> {
    fn path(&self, path: &str) -> Result<PathBuf> {
        super::design::validate_path(path)?;
        checked_destination(&self.directory.join("captures"), &format!("{path}.json"))
    }

    pub(crate) fn get(&self, path: &str) -> Result<Option<CaptureRecord>> {
        let Some(record) = read::<CaptureRecord>(&self.path(path)?)? else {
            return Ok(None);
        };
        ensure!(record.path == path, "capture path mismatch for {path}");
        Ok(Some(record))
    }

    pub(super) fn record(&self, path: &str, file: &DeclarationFile) -> Result<CaptureRecord> {
        Ok(CaptureRecord {
            path: path.into(),
            source_digest: file.source_digest.clone(),
            declaration_object_id: self.objects.put(file.text.as_bytes())?,
        })
    }

    pub(crate) fn baseline(
        &self,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<BTreeMap<String, DeclarationFile>> {
        let mut files = BTreeMap::new();
        visit_records(
            &self.directory,
            &mut || {
                super::resolution_deadline::ResolutionDeadline::check()
                    .map_err(crate::HarnessError::from)
            },
            |record, path| {
                // The walker already rejected links at each level. Check the relative
                // name without resolving all ancestors again for every sibling.
                super::design::validate_path(&record.path)?;
                ensure!(
                    path == self
                        .directory
                        .join("captures")
                        .join(format!("{}.json", record.path)),
                    "misplaced capture for {}",
                    record.path
                );
                let file = record.read(self.objects, cache)?;
                files.insert(record.path, file);
                Ok(())
            },
        )?;
        Ok(files)
    }

    pub(super) fn seed(&self, files: &BTreeMap<String, DeclarationFile>) -> Result<()> {
        fs::create_dir_all(self.directory.join("captures"))?;
        for (path, file) in files {
            self.publish(&self.record(path, file)?, &file.text)?;
        }
        Ok(())
    }

    /// Write the readable baseline copy, then the record that commits it.
    pub(crate) fn publish(&self, record: &CaptureRecord, text: &str) -> Result<()> {
        let copy = checked_destination(&self.directory.join("baseline"), &record.path)?;
        fs::create_dir_all(copy.parent().context("missing baseline parent")?)?;
        super::write_text_atomically(&copy, text)?;
        let path = self.path(&record.path)?;
        fs::create_dir_all(path.parent().context("missing capture parent")?)?;
        super::write_json_atomically(&path, record)
    }

    /// Replace captured baselines, or remove those whose source is gone.
    ///
    /// Each record changes after the copy it describes. A failure keeps the files already
    /// refreshed, and the next submission refreshes the rest.
    pub(crate) fn refresh(
        &self,
        changes: &BTreeMap<String, Option<DeclarationFile>>,
    ) -> Result<()> {
        super::resolution_deadline::ResolutionDeadline::check()?;
        for (path, file) in changes {
            match file {
                Some(file) => self.publish(&self.record(path, file)?, &file.text)?,
                None => self.remove(path)?,
            }
        }
        Ok(())
    }

    fn remove(&self, path: &str) -> Result<()> {
        for file in [
            checked_destination(&self.directory.join("baseline"), path)?,
            self.path(path)?,
        ] {
            if file.try_exists()? {
                fs::remove_file(file)?;
            }
        }
        Ok(())
    }
}

fn read<T: serde::de::DeserializeOwned>(path: &Path) -> Result<Option<T>> {
    match fs::read(path) {
        Ok(bytes) => codec::from_slice(&bytes)
            .map(Some)
            .with_context(|| format!("decode {}", path.display())),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error).with_context(|| format!("read {}", path.display())),
    }
}

fn visit_records(
    directory: &Path,
    check: &mut dyn FnMut() -> Result<()>,
    mut visit: impl FnMut(CaptureRecord, &Path) -> Result<()>,
) -> Result<()> {
    let mut pending = vec![directory.join("captures")];
    while let Some(root) = pending.pop() {
        ensure!(
            fs::symlink_metadata(&root)?.is_dir(),
            "invalid capture directory"
        );
        for entry in fs::read_dir(root)? {
            check()?;
            let entry = entry?;
            let kind = entry.file_type()?;
            let path = entry.path();
            if kind.is_dir() {
                pending.push(path);
            } else {
                ensure!(kind.is_file(), "invalid capture entry");
                if path.extension().is_some_and(|ext| ext == "json") {
                    visit(read(&path)?.context("capture disappeared")?, &path)?;
                }
            }
        }
    }
    Ok(())
}

/// Mark objects referenced by drafts, forks and amendments.
/// The idle collector already owns the exclusive lease, so this never opens an object store.
pub(crate) fn visit_objects(
    state: &Path,
    check: &mut dyn FnMut() -> Result<()>,
    mut mark: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    let plans = state.join("plans");
    if !plans.try_exists()? {
        return Ok(());
    }
    let mut pending = vec![(plans, 0)];
    while let Some((root, depth)) = pending.pop() {
        check()?;
        ensure!(
            fs::symlink_metadata(&root)?.is_dir(),
            "invalid plan directory"
        );
        if depth == 4 || (depth == 2 && !root.ends_with("amendments")) {
            if root.join("captures").try_exists()? {
                visit_records(&root, check, |record, _| record.visit(&mut mark))?;
            }
            continue;
        }
        for entry in fs::read_dir(root)? {
            check()?;
            let entry = entry?;
            let kind = entry.file_type()?;
            ensure!(!kind.is_symlink(), "symbolic link in plans");
            if kind.is_dir() {
                pending.push((entry.path(), depth + 1));
            }
        }
    }
    Ok(())
}
