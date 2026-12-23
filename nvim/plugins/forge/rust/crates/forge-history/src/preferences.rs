use crate::history_file::History;
use crate::{Context, Result};
use std::collections::BTreeMap;
use std::collections::BTreeSet;
use std::path::Path;
use std::path::PathBuf;

/// Pick the session identities saved for one picker preference.
#[derive(Clone, Copy)]
pub enum SessionListPreference {
    Pinned,
    Archived,
}

impl SessionListPreference {
    fn key(self) -> &'static str {
        match self {
            Self::Pinned => "session-pins",
            Self::Archived => "session-archives",
        }
    }

    /// Load this picker's saved session identities.
    pub fn load(self, root: &Path) -> Result<BTreeSet<String>> {
        Ok(History::load(root)?
            .selections
            .remove(self.key())
            .map(serde_json::from_value)
            .transpose()?
            .unwrap_or_default())
    }

    /// Update one identity without losing another editor's changes.
    pub fn set(self, root: &Path, session_id: &str, included: bool) -> Result<()> {
        History::update(root, |history| {
            let mut selection: BTreeSet<String> = history
                .selections
                .remove(self.key())
                .map(serde_json::from_value)
                .transpose()?
                .unwrap_or_default();
            if included {
                selection.insert(session_id.to_owned());
            } else {
                selection.remove(session_id);
            }
            history
                .selections
                .insert(self.key().into(), serde_json::to_value(selection)?);
            Ok(())
        })
    }
}

/// Workspace resource whose exclusions belong to the user rather than the project file.
#[derive(Clone, Copy)]
pub enum WorkspaceExclusion {
    Check,
    CopilotInstruction,
}

impl WorkspaceExclusion {
    /// Get the settings record key without conflating linked worktrees.
    pub fn key(self, workspace: &Path) -> String {
        let scope = match self {
            Self::Check => "checks",
            Self::CopilotInstruction => "copilot-instructions",
        };
        let workspace = dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
        format!("workspace-exclusions:{scope}:{}", workspace.display())
    }

    /// Read saved identities, defaulting to an empty selection for existing workspaces.
    pub fn load(self, root: &Path, workspace: &Path) -> Result<BTreeSet<String>> {
        Ok(host_get(root, &self.key(workspace))?.unwrap_or_default())
    }

    /// Update one identity without losing concurrent edits from another editor.
    pub fn set(
        self,
        root: &Path,
        workspace: &Path,
        id: &str,
        excluded: bool,
    ) -> Result<BTreeSet<String>> {
        let key = self.key(workspace);
        let mut transaction = Records::edit(root)?;
        let mut selection: BTreeSet<String> = transaction.get(&key)?.unwrap_or_default();
        if excluded {
            selection.insert(id.to_owned());
        } else {
            selection.remove(id);
        }
        transaction.set(&key, &selection)?;
        transaction.commit()?;
        Ok(selection)
    }
}

/// Private resource identities and recovery receipts. Never load these from a checkout.
#[derive(Default, serde::Serialize, serde::Deserialize)]
pub struct Records {
    pub revision: u64,
    pub catalog: Option<PathBuf>,
    pub operations: BTreeMap<String, (String, String)>,
    pub resources: BTreeMap<String, (String, String, String)>,
    pub host: BTreeMap<String, serde_json::Value>,
}

pub struct Editor {
    pub records: Records,
    path: PathBuf,
    _writer: std::fs::File,
}

impl Records {
    pub fn load(root: &Path) -> Result<Self> {
        match std::fs::read(root.join("resources.json")) {
            Ok(bytes) => Ok(serde_json::from_slice(&bytes)?),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(Self::default()),
            Err(error) => Err(error.into()),
        }
    }

    pub fn edit(root: &Path) -> Result<Editor> {
        super::layout::prepare(root)?;
        let writer = crate::state::exclusive_file_lock(&root.join("resources.lock"), "resources")?;
        Ok(Editor {
            records: Self::load(root)?,
            path: root.join("resources.json"),
            _writer: writer,
        })
    }

    pub fn get<T: serde::de::DeserializeOwned>(&self, key: &str) -> Result<Option<T>> {
        Ok(self
            .host
            .get(key)
            .cloned()
            .map(serde_json::from_value)
            .transpose()?)
    }
}

impl Editor {
    pub fn get<T: serde::de::DeserializeOwned>(&self, key: &str) -> Result<Option<T>> {
        self.records.get(key)
    }

    pub fn set(&mut self, key: &str, value: &impl serde::Serialize) -> Result<()> {
        self.records
            .host
            .insert(key.into(), serde_json::to_value(value)?);
        Ok(())
    }

    pub fn commit(self) -> Result<()> {
        crate::config_file::publish(&self.path, &serde_json::to_vec(&self.records)?)
    }
}

pub fn host_get<T: serde::de::DeserializeOwned>(root: &Path, key: &str) -> Result<Option<T>> {
    Records::load(root)?.get(key)
}

pub fn host_set(root: &Path, key: &str, value: &impl serde::Serialize) -> Result<()> {
    let mut editor = Records::edit(root)?;
    editor.set(key, value)?;
    editor.commit()
}

pub fn host_remove(root: &Path, key: &str) -> Result<()> {
    let mut editor = Records::edit(root)?;
    editor.records.host.remove(key);
    editor.commit()
}

/// Load only model choices. Access policy and workflow belong to the session or config files.
pub fn load_preference<T: serde::de::DeserializeOwned>(
    root: &Path,
    _workspace: &str,
    provider: &str,
) -> Result<Option<T>> {
    Ok(History::load(root)?
        .providers
        .remove(provider)
        .map(serde_json::from_value)
        .transpose()?)
}

fn choice(preference: &impl serde::Serialize) -> Result<serde_json::Value> {
    let mut value = serde_json::to_value(preference)?;
    let fields = value
        .as_object_mut()
        .context("expected model preferences")?;
    fields.retain(|key, _| {
        matches!(
            key.as_str(),
            "model" | "effort" | "service_tier" | "model_setting"
        )
    });
    // TOML represents unset model controls by omitting the field.
    if let Some(models) = fields
        .get_mut("model_setting")
        .and_then(serde_json::Value::as_object_mut)
    {
        for model in models.values_mut() {
            model
                .as_object_mut()
                .context("expected model controls")?
                .retain(|_, control| !control.is_null());
        }
    }
    Ok(value)
}

pub fn seed_preference(
    root: &Path,
    _workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    History::update(root, |history| {
        history
            .providers
            .entry(provider.into())
            .or_insert(choice(preference)?);
        Ok(())
    })
}

pub fn save_preference(
    root: &Path,
    _workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    History::update(root, |history| {
        history
            .providers
            .insert(provider.into(), choice(preference)?);
        Ok(())
    })
}

pub fn apply_configuration(
    root: &Path,
    operation_id: &str,
    _workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    History::update(root, |history| {
        if history.applied.insert(operation_id.into()) {
            history
                .providers
                .insert(provider.into(), choice(preference)?);
        }
        Ok(())
    })
}
