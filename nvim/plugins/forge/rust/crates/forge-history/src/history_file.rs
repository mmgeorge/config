//! Remember selections independently of session rows and explicit configuration.

use crate::{Context, Result, StorageError, state};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{collections::BTreeMap, fs, io::Write, path::Path};

#[derive(Default, Serialize, Deserialize)]
#[serde(default)]
pub struct History {
    pub provider: Option<String>,
    pub providers: BTreeMap<String, Value>,
    pub selections: BTreeMap<String, Value>,
    pub pins: BTreeMap<String, std::collections::BTreeSet<String>>,
    pub applied: std::collections::BTreeSet<String>,
}

impl History {
    /// Load remembered choices without creating a file on a fresh installation.
    pub fn load(root: &Path) -> Result<Self> {
        let path = state::directory(root).join("history.toml");
        match fs::read_to_string(&path) {
            Ok(source) => toml_edit::de::from_str(&source).map_err(|error| {
                StorageError::InvalidState(format!("{}: {error}", path.display()))
            }),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(Self::default()),
            Err(error) => Err(error).with_context(|| format!("read {}", path.display())),
        }
    }

    /// Serialize concurrent edits and publish the complete replacement by rename.
    pub fn update<T>(root: &Path, edit: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        let _lease = state::StateLease::open(root)?;
        let directory = state::directory(root);
        let _writer = state::exclusive_file_lock(&directory.join("history.lock"), "history")?;
        let mut history = Self::load(root)?;
        let result = edit(&mut history)?;
        let source = toml_edit::ser::to_string_pretty(&history)
            .map_err(|error| StorageError::InvalidState(error.to_string()))?;
        let mut temporary = tempfile::NamedTempFile::new_in(&directory)?;
        temporary.write_all(source.as_bytes())?;
        temporary.persist(directory.join("history.toml"))?;
        Ok(result)
    }
}
