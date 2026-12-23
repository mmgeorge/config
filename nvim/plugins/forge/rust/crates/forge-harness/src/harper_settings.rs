//! Global Harper linter overrides owned by Forge's configuration file.

use crate::error::{Context, Result, ensure};
use forge_history::config_file;
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::PathBuf};
use toml_edit::{Item, Table};

/// Read the override table or persist one disabled rule.
#[derive(Deserialize)]
pub struct Request {
    directory: PathBuf,
    disable: Option<String>,
}

impl Request {
    /// Read the global overrides or change one rule under the shared configuration lock.
    pub fn apply(self) -> Result<BTreeMap<String, bool>> {
        let path = self.directory.join("config.toml");
        let _guard = if self.disable.is_some() {
            fs::create_dir_all(&self.directory)?;
            Some(crate::history::exclusive_file_lock(
                &path.with_added_extension("lock"),
                "configuration",
            )?)
        } else {
            None
        };
        let mut document = config_file::read(&path)?;
        let existing = match document.get("harper") {
            Some(harper) => harper
                .as_table_like()
                .context("harper must be a table")?
                .get("linters"),
            None => None,
        };
        let mut linters = match existing {
            Some(table) => decode_linters(table)?,
            None => BTreeMap::new(),
        };
        if let Some(rule) = self.disable {
            ensure!(valid_rule(&rule), "invalid Harper linter name");
            linters.insert(rule, false);
            write_linters(document.as_table_mut(), &linters)?;
            config_file::publish(&path, document.to_string().as_bytes())?;
        }
        Ok(linters)
    }
}

fn decode_linters(item: &Item) -> Result<BTreeMap<String, bool>> {
    let table = item
        .as_table_like()
        .context("harper.linters must be a table")?;
    table
        .iter()
        .map(|(rule, value)| {
            ensure!(valid_rule(rule), "invalid Harper linter name: {rule}");
            Ok((
                rule.to_owned(),
                value
                    .as_bool()
                    .context("Harper linter values must be boolean")?,
            ))
        })
        .collect()
}

fn write_linters(document: &mut Table, linters: &BTreeMap<String, bool>) -> Result<()> {
    let harper = document.entry("harper").or_insert_with(|| {
        let mut table = Table::new();
        table.set_implicit(true);
        Item::Table(table)
    });
    let harper = harper
        .as_table_like_mut()
        .context("harper must be a table")?;
    if harper.get("linters").is_none() {
        harper.insert("linters", Item::Table(Table::new()));
    }
    let table = harper
        .get_mut("linters")
        .and_then(Item::as_table_like_mut)
        .context("harper.linters must be a table")?;
    for (rule, enabled) in linters {
        if let Some(item) = table.get_mut(rule) {
            if item.as_bool() != Some(*enabled) {
                let old = item
                    .as_value_mut()
                    .context("Harper linter values must be boolean")?;
                let decor = old.decor().clone();
                *old = toml_edit::Value::from(*enabled);
                *old.decor_mut() = decor;
            }
        } else {
            table.insert(rule, toml_edit::value(*enabled));
        }
    }
    Ok(())
}

fn valid_rule(rule: &str) -> bool {
    let mut bytes = rule.bytes();
    bytes
        .next()
        .is_some_and(|first| first.is_ascii_alphabetic())
        && bytes.all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
}
