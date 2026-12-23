use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

/// Maximum number of structural records in one discovery or run.
pub const ITEM_LIMIT: usize = 100_000;

pub use crate::adapter::{AdapterError, PathSelection, TestItemId, TestSelection, validate_path};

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

/// Restrict the work allowed while discovering tests.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DiscoverMode {
    /// Discover without building or invoking test binaries.
    #[default]
    Static,
    /// Build and list tests when needed, without executing cases.
    Exact,
}

/// Store a complete, validated tree returned by discovery.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawDiscovery")]
pub struct Discovery {
    items: Vec<TestItem>,
    mode: DiscoverMode,
}

impl Discovery {
    /// Create discovery results after validating all tree and source references.
    pub fn new(items: Vec<TestItem>, mode: DiscoverMode) -> Result<Self, AdapterError> {
        validate_tree(&items)?;
        Ok(Self { items, mode })
    }

    /// Get the discovered cases and their ancestor metadata.
    pub fn items(&self) -> &[TestItem] {
        &self.items
    }

    /// Get result accuracy, independent of permission to run build tools.
    pub fn mode(&self) -> DiscoverMode {
        self.mode
    }

}

impl TryFrom<RawDiscovery> for Discovery {
    type Error = AdapterError;

    /// Validate discovery loaded from an external adapter.
    fn try_from(raw: RawDiscovery) -> Result<Self, Self::Error> {
        let RawDiscovery { items, mode } = raw;
        Self::new(items, mode)
    }
}

/// Preserve both successful exit and signal termination from an owned process.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RunExit {
    pub code: Option<i32>,
    pub success: bool,
}

#[derive(Deserialize)]
struct RawDiscovery {
    items: Vec<TestItem>,
    mode: DiscoverMode,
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
