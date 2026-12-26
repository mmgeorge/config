use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

/// Maximum number of structural records in one discovery or run.
pub const ITEM_LIMIT: usize = 100_000;

pub use crate::adapter::AdapterError;
pub use crate::adapter::PathSelection;
pub use crate::adapter::TestItemId;
pub use crate::adapter::TestSelection;
pub use crate::adapter::validate_path;

/// Describe one case or group in an adapter's test tree.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
pub struct TestItem {
    pub id: TestItemId,
    #[serde(default)]
    pub parent: Option<TestItemId>,
    pub label: String,
    #[serde(default)]
    pub case: bool,
    #[serde(default)]
    pub name: Option<String>,
    #[serde(default)]
    pub path: Option<String>,
    #[serde(default)]
    pub line: Option<u32>,
}

/// Preserve both successful exit and signal termination from an owned process.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RunExit {
    pub code: Option<i32>,
    pub success: bool,
}

/// Reject ambiguous IDs and invalid parent graphs without recursive traversal.
pub fn validate_tree(items: &[TestItem]) -> Result<(), AdapterError> {
    if items.len() > ITEM_LIMIT {
        return Err(AdapterError::Protocol(
            "test tree exceeds 100000 items".into(),
        ));
    }
    let mut indexed = BTreeMap::new();
    for item in items {
        if indexed.insert(&item.id, item).is_some() {
            return Err(AdapterError::Protocol(format!(
                "duplicate test item {}",
                item.id.as_str()
            )));
        }
        if let Some(path) = &item.path {
            validate_path(path)?;
        }
        if item.line == Some(0) || (item.line.is_some() && item.path.is_none()) {
            return Err(AdapterError::Protocol(format!(
                "invalid source location for {}",
                item.id.as_str()
            )));
        }
    }
    let mut visited = BTreeSet::new();
    for item in items {
        let mut chain = BTreeSet::new();
        let mut current = item;
        while !visited.contains(&current.id) {
            if !chain.insert(current.id.clone()) {
                return Err(AdapterError::Protocol(format!(
                    "cycle at test item {}",
                    current.id.as_str()
                )));
            }
            let Some(parent) = &current.parent else { break };
            current = indexed.get(parent).copied().ok_or_else(|| {
                AdapterError::Protocol(format!("missing parent {}", parent.as_str()))
            })?;
            if current.case {
                return Err(AdapterError::Protocol(format!(
                    "case {} is used as a parent",
                    current.id.as_str()
                )));
            }
        }
        visited.extend(chain);
    }
    Ok(())
}
