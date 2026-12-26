//! Replace a plan's files inside the task commit that records them.

use super::{read_optional_review_file, write_bytes_atomically};
use crate::error::{Context, HarnessError, Result, WorkingDocumentChangedError};
use crate::plan::{PlanDocument, RenderedPlan};
use std::fs;
use std::path::PathBuf;
use std::sync::{Arc, Mutex, MutexGuard};

/// A plan revision and the file contents that publish it.
pub(crate) struct PlanRevisionWrite {
    pub(crate) document: PlanDocument,
    pub(crate) rendered: RenderedPlan,
    pub(crate) digest: String,
    pub(crate) files: PlanFileWrite,
}

/// New contents for one plan's files, held in memory until the plan record commits.
#[derive(Clone)]
pub(crate) struct PlanFileWrite {
    gate: Arc<Mutex<()>>,
    files: Vec<FileReplacement>,
}

/// One file's contents before and after a write.
#[derive(Clone)]
pub(super) struct FileReplacement {
    pub(super) path: PathBuf,
    /// Contents found while preparing the write, or `None` for a new file.
    pub(super) prior: Option<Vec<u8>>,
    pub(super) target: Vec<u8>,
}

impl PlanFileWrite {
    /// Hold replacements for the plan guarded by `gate`.
    pub(super) fn new(gate: Arc<Mutex<()>>, files: Vec<FileReplacement>) -> Self {
        Self { gate, files }
    }

    /// Add a file that must change together with this revision.
    pub(super) fn push(&mut self, file: FileReplacement) {
        self.files.push(file);
    }

    /// Get the working document this write installs.
    pub(super) fn working_document(&self) -> Result<&FileReplacement> {
        self.files
            .iter()
            .find(|file| file.path.ends_with("working.json"))
            .context("plan write has no working document")
    }

    /// Exclude other writers of these files until the guard drops.
    ///
    /// Acquire it before opening the database transaction, as every other plan writer does.
    pub(crate) fn lock(&self) -> Result<MutexGuard<'_, ()>> {
        self.gate
            .lock()
            .map_err(|_| HarnessError::Poisoned("plan mutation gate poisoned"))
    }

    /// Replace every file, or none when a file changed after the write was prepared.
    ///
    /// The caller holds [`Self::lock`]. A failed replacement restores the files already written.
    pub(crate) fn write(&self) -> Result<()> {
        for file in &self.files {
            if read_optional_review_file(&file.path)? != file.prior {
                return Err(WorkingDocumentChangedError.into());
            }
        }
        for file in self.changed() {
            if let Err(error) = file.install() {
                return Err(error.after_cleanup(self.restore()));
            }
        }
        Ok(())
    }

    /// Put back the contents found before the write. Continue past a file that fails.
    pub(crate) fn restore(&self) -> Result<()> {
        HarnessError::collect_failures(self.changed().map(FileReplacement::restore))
    }

    fn changed(&self) -> impl Iterator<Item = &FileReplacement> {
        self.files
            .iter()
            .filter(|file| file.prior.as_ref() != Some(&file.target))
    }
}

impl FileReplacement {
    /// Pair new contents with what the file holds now.
    pub(super) fn read(path: PathBuf, target: Vec<u8>) -> Result<Self> {
        Ok(Self {
            prior: read_optional_review_file(&path)?,
            path,
            target,
        })
    }

    fn install(&self) -> Result<()> {
        fs::create_dir_all(self.path.parent().context("plan file has no parent")?)?;
        write_bytes_atomically(&self.path, &self.target)
    }

    fn restore(&self) -> Result<()> {
        match &self.prior {
            Some(prior) => write_bytes_atomically(&self.path, prior),
            None => match fs::remove_file(&self.path) {
                Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
                    Err(error).with_context(|| format!("remove {}", self.path.display()))
                }
                _ => Ok(()),
            },
        }
    }
}
