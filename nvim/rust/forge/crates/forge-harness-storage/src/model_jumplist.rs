use crate::{Context, Result};
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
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
        self.read(&super::preferences::open(self.root)?)
    }

    fn read(&self, connection: &Connection) -> Result<Vec<Entry>> {
        let payload: Option<String> = connection
            .query_row(
                "SELECT payload FROM host_preference WHERE name=?1",
                [&self.name],
                |row| row.get(0),
            )
            .optional()?;
        let Some(payload) = payload else {
            return Ok(Vec::new());
        };
        let entries =
            serde_json::from_str::<Vec<Entry>>(&payload).context("decode saved model jumplist")?;
        validate(&entries)?;
        Ok(entries)
    }

    /// Commit one editing operation without overwriting another editor's changes.
    pub fn replace(&self, change: Replacement) -> Result<Vec<Entry>> {
        validate(&change.entries)?;
        let mut connection = super::preferences::open(self.root)?;
        let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        ensure!(
            self.read(&transaction)? == change.expected,
            "the model jumplist changed in another editor"
        );
        transaction.execute(
            "INSERT INTO host_preference(name,payload) VALUES(?1,?2) ON CONFLICT(name) DO UPDATE SET payload=excluded.payload",
            params![self.name, serde_json::to_string(&change.entries)?],
        )?;
        transaction.commit()?;
        Ok(change.entries)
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
