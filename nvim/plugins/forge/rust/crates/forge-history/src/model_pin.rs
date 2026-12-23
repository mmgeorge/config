use std::path::Path;

use crate::Result;
use crate::ensure;
use crate::history_file::History;

/// Persists provider-wide pins independently of session leases and format versions.
pub struct ModelPinStore {
    root: std::path::PathBuf,
}

impl ModelPinStore {
    /// Open persistent preferences without opening disposable history.
    pub fn open(data_root: &Path) -> Result<Self> {
        Ok(Self {
            root: data_root.to_owned(),
        })
    }

    /// Loads pin membership for one provider without requiring a model catalog.
    pub fn load(&self, provider: &str) -> Result<Vec<String>> {
        ensure!(
            !provider.trim().is_empty(),
            "model pin provider cannot be empty"
        );
        Ok(History::load(&self.root)?
            .pins
            .remove(provider)
            .unwrap_or_default()
            .into_iter()
            .collect())
    }

    /// Sets one pin idempotently without replacing other concurrent pin writes.
    pub fn set(&mut self, provider: &str, model: &str, pinned: bool) -> Result<Vec<String>> {
        ensure!(
            !provider.trim().is_empty(),
            "model pin provider cannot be empty"
        );
        ensure!(
            !model.trim().is_empty(),
            "model pin identifier cannot be empty"
        );
        History::update(&self.root, |history| {
            let pins = history.pins.entry(provider.to_owned()).or_default();
            if pinned {
                pins.insert(model.to_owned());
            } else {
                pins.remove(model);
            }
            Ok(pins.iter().cloned().collect())
        })
    }
}
