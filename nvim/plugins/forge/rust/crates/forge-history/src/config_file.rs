//! Shared TOML editing for configuration and permission documents.

use crate::{Context, Result, StorageError};
use std::{
    fs,
    io::Write,
    path::{Path, PathBuf},
};
use toml_edit::{DocumentMut, Item, Table};

pub fn read(path: &Path) -> Result<DocumentMut> {
    match fs::read_to_string(path) {
        Ok(source) => source
            .parse()
            .map_err(|error| StorageError::InvalidState(format!("{}: {error}", path.display()))),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(DocumentMut::new()),
        Err(error) => Err(error).with_context(|| format!("read {}", path.display())),
    }
}

/// Preserve unrelated keys, comments and formatting during a targeted edit.
pub fn update(path: &Path, key: &str, value: &impl serde::Serialize) -> Result<()> {
    let replacement = toml_edit::ser::to_document(value)
        .map_err(|error| StorageError::InvalidState(error.to_string()))?;
    update_section(path, key, replacement)
}

/// Publish a prepared section while preserving unrelated document content.
pub fn update_section(path: &Path, key: &str, replacement: DocumentMut) -> Result<()> {
    let parent = path
        .parent()
        .context("configuration path requires a directory")?;
    fs::create_dir_all(parent)?;
    let _lock =
        crate::state::exclusive_file_lock(&path.with_added_extension("lock"), "configuration")?;
    let mut document = read(path)?;
    if replacement.is_empty() {
        document.remove(key);
    } else if let Some(table) = document.get_mut(key).and_then(Item::as_table_mut) {
        reconcile(table, replacement.as_table());
    } else {
        document[key] = Item::Table(replacement.into_table());
    }
    publish(path, document.to_string().as_bytes())
}

pub fn reconcile(current: &mut Table, replacement: &Table) {
    current.retain(|key, _| replacement.contains_key(key));
    for (key, next) in replacement {
        match (current.get_mut(key), next) {
            (Some(Item::Table(table)), Item::Table(new)) => reconcile(table, new),
            (Some(Item::Value(old)), Item::Value(value)) => {
                let same = match (&*old, value) {
                    (toml_edit::Value::String(a), toml_edit::Value::String(b)) => {
                        a.value() == b.value()
                    }
                    (toml_edit::Value::Boolean(a), toml_edit::Value::Boolean(b)) => {
                        a.value() == b.value()
                    }
                    (toml_edit::Value::Integer(a), toml_edit::Value::Integer(b)) => {
                        a.value() == b.value()
                    }
                    _ => old.to_string().trim() == value.to_string().trim(),
                };
                if !same {
                    let decor = old.decor().clone();
                    *old = value.clone();
                    *old.decor_mut() = decor;
                }
            }
            _ => current[key] = next.clone(),
        }
    }
}

pub fn publish(path: &Path, bytes: &[u8]) -> Result<()> {
    let directory = path.parent().context("missing configuration directory")?;
    let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
    temporary.write_all(bytes)?;
    temporary.persist(path)?;
    Ok(())
}

pub fn section<T: serde::de::DeserializeOwned + Default>(path: &Path, key: &str) -> Result<T> {
    let document = read(path)?;
    let Some(item) = document.get(key) else {
        return Ok(T::default());
    };
    let mut selected = DocumentMut::new();
    selected[key] = item.clone();
    toml_edit::de::from_str::<std::collections::BTreeMap<String, T>>(&selected.to_string())
        .map_err(|error| StorageError::InvalidState(format!("{}: {error}", path.display())))?
        .remove(key)
        .context("missing configuration section")
}

#[derive(serde::Serialize, serde::Deserialize)]
pub struct Paths {
    pub global: PathBuf,
    pub user: PathBuf,
}

impl Paths {
    pub fn load(root: &Path) -> Result<Self> {
        match fs::read(root.join("config-paths.json")) {
            Ok(bytes) => Ok(serde_json::from_slice(&bytes)?),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(Self {
                global: root.join("config.toml"),
                user: root.join("user/config.toml"),
            }),
            Err(error) => Err(error.into()),
        }
    }

    pub fn register(root: &Path, global: &Path, user: &Path) -> Result<()> {
        let paths = Self {
            global: global.join("config.toml"),
            user: user.join(".forge/config.toml"),
        };
        let current = Self::load(root)?;
        if current.global != paths.global || current.user != paths.user {
            publish(
                &root.join("config-paths.json"),
                &serde_json::to_vec(&paths)?,
            )?;
        }
        Ok(())
    }

    pub fn workspace(workspace: &str) -> PathBuf {
        Path::new(workspace).join(".forge/config.toml")
    }
}
