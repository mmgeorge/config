use crate::Result;
use crate::ensure;
use crate::history_file::History;
use serde::{Deserialize, Serialize};
use std::{collections::HashSet, path::Path};

/// Identify a model, thinking level, speed, and optional context tier within a provider.
#[derive(Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct Entry {
    model: String,
    effort: String,
    #[serde(default)]
    service_tier: forge_provider_api::ServiceTier,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    context_window: Option<String>,
}

/// Replace the ordered list only if it still matches the picker's original rows.
#[derive(Deserialize)]
pub struct Replacement {
    expected: Vec<Entry>,
    entries: Vec<Entry>,
}

/// Store a provider's ordered shortcuts in canonical host preferences.
pub struct ModelJumplist<'a> {
    root: &'a Path,
    name: String,
}

impl<'a> ModelJumplist<'a> {
    /// Address the provider's preference independently of any session.
    pub fn new(root: &'a Path, provider: &str) -> Result<Self> {
        ensure!(
            !provider.trim().is_empty(),
            "model jumplist requires a provider"
        );
        Ok(Self {
            root,
            name: format!("model_jumplist/{provider}"),
        })
    }

    /// Read entries in navigation order, starting empty for a new provider.
    pub fn load(&self) -> Result<Vec<Entry>> {
        let entries: Vec<Entry> = History::load(self.root)?
            .selections
            .remove(&self.name)
            .map(serde_json::from_value)
            .transpose()?
            .unwrap_or_default();
        validate(&entries)?;
        Ok(entries)
    }

    /// Commit one editing operation without overwriting another editor's changes.
    pub fn replace(&self, change: Replacement) -> Result<Vec<Entry>> {
        validate(&change.entries)?;
        History::update(self.root, |history| {
            let current: Vec<Entry> = history
                .selections
                .remove(&self.name)
                .map(serde_json::from_value)
                .transpose()?
                .unwrap_or_default();
            ensure!(
                current == change.expected,
                "the model jumplist changed in another editor"
            );
            history
                .selections
                .insert(self.name.clone(), serde_json::to_value(&change.entries)?);
            Ok(change.entries)
        })
    }
}

fn validate(entries: &[Entry]) -> Result<()> {
    let mut seen = HashSet::new();
    for entry in entries {
        ensure!(
            !entry.model.trim().is_empty() && !entry.effort.trim().is_empty(),
            "jumplist entries require a model and thinking level"
        );
        ensure!(
            seen.insert(entry),
            "this model, thinking level, speed, and context already appear in the jumplist"
        );
    }
    Ok(())
}
