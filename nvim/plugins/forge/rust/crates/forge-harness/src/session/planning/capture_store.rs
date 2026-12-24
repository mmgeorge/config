//! Per-source capture evidence. Only whole-draft consumers enumerate these records.

use super::{DeclarationFile, PlanFileStore, authoring::checked_destination, codec};
use crate::error::{Context, Result, ensure};
use crate::history::objects::ObjectStore;
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

const REFRESH: &str = "refresh-recovery.json";
pub(super) const CAPTURE: &str = "capture-recovery.json";

#[derive(Serialize, Deserialize, PartialEq, Eq)]
pub(super) struct CaptureRecord {
    pub path: String,
    pub source_digest: String,
    declaration_object_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    editable_object_id: Option<String>,
}

type RefreshUndo = BTreeMap<String, Option<CaptureRecord>>;

impl CaptureRecord {
    pub fn load(&self, objects: &ObjectStore) -> Result<DeclarationFile> {
        self.read(objects, None)
    }

    fn read(
        &self,
        objects: &ObjectStore,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<DeclarationFile> {
        let read = |id: &str| -> Result<String> {
            let load = || Ok(String::from_utf8(objects.get(id)?)?);
            match cache {
                Some(cache) => cache.object(id, load),
                None => load(),
            }
        };
        let text = read(&self.declaration_object_id)?;
        let editable_text = match &self.editable_object_id {
            Some(id) => read(id)?,
            None => text.clone(),
        };
        Ok(DeclarationFile {
            text,
            editable_text,
            source_digest: self.source_digest.clone(),
        })
    }

    fn visit(&self, mark: &mut impl FnMut(&str) -> Result<()>) -> Result<()> {
        mark(&self.declaration_object_id)?;
        if let Some(id) = &self.editable_object_id {
            mark(id)?;
        }
        Ok(())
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

    pub fn get(&self, path: &str) -> Result<Option<CaptureRecord>> {
        let Some(record) = read::<CaptureRecord>(&self.path(path)?)? else {
            return Ok(None);
        };
        ensure!(record.path == path, "capture path mismatch for {path}");
        Ok(Some(record))
    }

    pub fn record(&self, path: &str, file: &DeclarationFile) -> Result<CaptureRecord> {
        Ok(CaptureRecord {
            path: path.into(),
            source_digest: file.source_digest.clone(),
            declaration_object_id: self.objects.put(file.text.as_bytes())?,
            editable_object_id: (file.text != file.editable_text)
                .then(|| self.objects.put(file.editable_text.as_bytes()))
                .transpose()?,
        })
    }

    pub fn all(&self) -> Result<BTreeMap<String, DeclarationFile>> {
        self.baseline(None)
    }

    pub fn baseline(
        &self,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<BTreeMap<String, DeclarationFile>> {
        ensure!(
            !self.directory.join(REFRESH).try_exists()?,
            "interrupted baseline refresh"
        );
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

    pub fn seed(&self, files: &BTreeMap<String, DeclarationFile>) -> Result<()> {
        fs::create_dir_all(self.directory.join("captures"))?;
        for (path, file) in files {
            self.publish(&self.record(path, file)?, &file.editable_text)?;
        }
        Ok(())
    }

    pub fn copy(&self, path: &str, text: &str) -> Result<()> {
        let destination = checked_destination(&self.directory.join("baseline"), path)?;
        fs::create_dir_all(destination.parent().context("missing baseline parent")?)?;
        super::write_text_atomically(&destination, text)
    }

    pub fn publish(&self, record: &CaptureRecord, editable: &str) -> Result<()> {
        let path = self.path(&record.path)?;
        fs::create_dir_all(path.parent().context("missing capture parent")?)?;
        self.copy(&record.path, editable)?;
        super::write_json_atomically(&path, record)
    }

    fn replace(&self, path: &str, record: Option<&CaptureRecord>) -> Result<()> {
        if let Some(record) = record {
            ensure!(record.path == path, "invalid recovery path");
            self.publish(record, &record.load(self.objects)?.editable_text)
        } else {
            for file in [
                self.path(path)?,
                checked_destination(&self.directory.join("baseline"), path)?,
            ] {
                if file.try_exists()? {
                    fs::remove_file(file)?;
                }
            }
            Ok(())
        }
    }

    /// Removing the undo file commits all changed records and readable copies together.
    pub fn refresh(&self, changes: &BTreeMap<String, Option<DeclarationFile>>) -> Result<()> {
        let undo = changes
            .keys()
            .map(|path| Ok((path.clone(), self.get(path)?)))
            .collect::<Result<RefreshUndo>>()?;
        let undo_path = self.directory.join(REFRESH);
        super::write_json_atomically(&undo_path, &undo)?;
        let apply = || -> Result<()> {
            for (path, file) in changes {
                super::resolution_deadline::ResolutionDeadline::check()?;
                if let Some(file) = file {
                    self.publish(&self.record(path, file)?, &file.editable_text)?;
                } else {
                    self.replace(path, None)?;
                }
            }
            super::resolution_deadline::ResolutionDeadline::check()?;
            Ok(fs::remove_file(&undo_path)?)
        };
        if let Err(error) = apply() {
            self.recover_refresh()
                .with_context(|| format!("rollback after {error:#}"))?;
            return Err(error);
        }
        Ok(())
    }

    pub fn recover_refresh(&self) -> Result<()> {
        let undo_path = self.directory.join(REFRESH);
        if let Some(undo) = read::<RefreshUndo>(&undo_path)? {
            for (path, record) in undo {
                self.replace(&path, record.as_ref())?;
            }
            fs::remove_file(undo_path)?;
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

/// Mark objects referenced by drafts, forks, amendments and capture recovery records.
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
            if let Some(record) = read::<CaptureRecord>(&root.join(CAPTURE))? {
                record.visit(&mut mark)?;
            }
            if let Some(undo) = read::<RefreshUndo>(&root.join(REFRESH))? {
                for record in undo.values().flatten() {
                    check()?;
                    record.visit(&mut mark)?;
                }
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
