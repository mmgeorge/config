use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};
use std::{collections::HashSet, path::Path};

/// Identify a model, thinking level, speed, and optional context tier within a provider.
#[derive(Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub(crate) struct Entry {
    model: String,
    effort: String,
    #[serde(default)]
    service_tier: crate::provider::ServiceTier,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    context_window: Option<String>,
}

/// Replace the ordered list only if it still matches the picker's original rows.
#[derive(Deserialize)]
pub(crate) struct Replacement {
    expected: Vec<Entry>,
    entries: Vec<Entry>,
}

/// Store a provider's ordered shortcuts in canonical host preferences.
pub(crate) struct ModelJumplist<'a> {
    root: &'a Path,
    name: String,
}

impl<'a> ModelJumplist<'a> {
    /// Address the provider's preference independently of any session.
    pub(crate) fn new(root: &'a Path, provider: &str) -> Result<Self> {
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
    pub(crate) fn load(&self) -> Result<Vec<Entry>> {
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
    pub(crate) fn replace(&self, change: Replacement) -> Result<Vec<Entry>> {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn model_jumplist_preserves_order_and_rejects_stale_edits() -> Result<()> {
        let root = tempfile::tempdir()?;
        let list = ModelJumplist::new(root.path(), "mock")?;
        let empty = list.load()?;
        assert!(empty.is_empty());
        let entries = [("sol", "low"), ("sol", "xhigh"), ("astra", "high")]
            .map(|(model, effort)| Entry {
                model: model.into(),
                effort: effort.into(),
                service_tier: if model == "astra" {
                    crate::provider::ServiceTier::Fast
                } else {
                    crate::provider::ServiceTier::Standard
                },
                context_window: (model == "astra").then(|| "large".into()),
            })
            .into();
        let saved = list.replace(Replacement {
            expected: empty,
            entries,
        })?;
        assert_eq!(saved, list.load()?);
        forge_recorded_fixtures::assert_matches_recording(
            "model-jumplist.json",
            &serde_json::to_value(&saved)?,
        );
        assert!(
            list.replace(Replacement {
                expected: Vec::new(),
                entries: Vec::new()
            })
            .is_err()
        );
        assert_eq!(list.load()?, saved);
        assert!(ModelJumplist::new(root.path(), "other")?.load()?.is_empty());
        assert!(
            list.replace(Replacement {
                expected: saved,
                entries: Vec::new()
            })?
            .is_empty()
        );
        Ok(())
    }

    #[test]
    fn model_jumplist_reads_legacy_rows_at_standard_speed() -> Result<()> {
        let root = tempfile::tempdir()?;
        let list = ModelJumplist::new(root.path(), "mock")?;
        let legacy = serde_json::json!([{ "model": "sol", "effort": "high" }]);
        super::super::preferences::host_set(root.path(), &list.name, &legacy)?;
        let original = list.load()?;
        assert_eq!(
            original[0].service_tier,
            crate::provider::ServiceTier::Standard
        );
        let mut entries = list.load()?;
        entries.push(Entry {
            model: "sol".into(),
            effort: "high".into(),
            service_tier: crate::provider::ServiceTier::Fast,
            context_window: None,
        });
        let saved = list.replace(Replacement {
            expected: original,
            entries,
        })?;
        assert_eq!(list.load()?, saved);
        Ok(())
    }
}
