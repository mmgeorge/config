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

/// Select intersecting subtrees and source files for discovery.
#[derive(Clone, Debug, Default, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DiscoverRequest {
    #[serde(default)]
    pub within: Vec<TestItemId>,
    #[serde(default)]
    pub files: Vec<String>,
    #[serde(default)]
    pub mode: DiscoverMode,
}

/// Request discovery from one configured test adapter.
#[derive(Clone, Debug, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct CheckDiscoverRequest {
    pub check: String,
    #[serde(default)]
    pub within: Vec<TestItemId>,
    #[serde(default)]
    pub files: Vec<String>,
    #[serde(default)]
    pub mode: DiscoverMode,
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

    /// Limit selectable items to the requested intersection, retaining their ancestor metadata.
    pub fn scoped(self, request: &DiscoverRequest) -> Result<Self, AdapterError> {
        if request.mode == DiscoverMode::Exact && self.mode != DiscoverMode::Exact {
            return Err(AdapterError::Protocol(
                "exact discovery returned a static result".into(),
            ));
        }
        for path in &request.files {
            validate_path(path)?;
        }
        let indexed: BTreeMap<_, _> = self.items.iter().map(|item| (&item.id, item)).collect();
        let mut children: BTreeMap<&TestItemId, Vec<&TestItemId>> = BTreeMap::new();
        for item in &self.items {
            if let Some(parent) = &item.parent {
                children.entry(parent).or_default().push(&item.id);
            }
        }
        let mut selected = BTreeSet::new();
        let mut pending = request.within.iter().collect::<Vec<_>>();
        for id in &pending {
            if !indexed.contains_key(id) {
                return Err(AdapterError::Protocol(format!(
                    "unknown discovery item {}",
                    id.as_str()
                )));
            }
        }
        if pending.is_empty() {
            pending.extend(self.items.iter().map(|item| &item.id));
        }
        while let Some(id) = pending.pop() {
            if selected.insert(id)
                && let Some(descendants) = children.get(id)
            {
                pending.extend(descendants);
            }
        }
        if !request.files.is_empty() {
            selected.retain(|id| {
                indexed[id]
                    .path
                    .as_ref()
                    .is_some_and(|path| request.files.contains(path))
            });
        }
        let mut included = BTreeSet::new();
        for id in selected {
            let mut current = id;
            while included.insert(current) {
                let Some(parent) = &indexed[current].parent else {
                    break;
                };
                current = parent;
            }
        }
        let ids: BTreeSet<_> = included.into_iter().cloned().collect();
        Ok(Self {
            items: self
                .items
                .into_iter()
                .filter(|item| ids.contains(&item.id))
                .collect(),
            mode: self.mode,
        })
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

#[cfg(test)]
mod tests {
    use super::*;

    /// Decode a tree through the production validation boundary.
    fn discovery(items: serde_json::Value) -> Result<Discovery, serde_json::Error> {
        serde_json::from_value(serde_json::json!({"mode":"static", "items": items}))
    }

    #[test]
    fn invalid_ids_are_rejected_during_deserialization() {
        for value in [String::new(), "a\nb".into(), "x".repeat(1025)] {
            assert!(serde_json::from_value::<TestItemId>(value.into()).is_err());
        }
    }

    #[test]
    fn discovery_rejects_invalid_graphs_and_locations() {
        for items in [
            serde_json::json!([{"id":"a","label":"a"},{"id":"a","label":"a"}]),
            serde_json::json!([{"id":"a","label":"a","parent":"missing"}]),
            serde_json::json!([{"id":"a","label":"a","parent":"b"},{"id":"b","label":"b","parent":"a"}]),
            serde_json::json!([{"id":"a","label":"a","case":true},{"id":"b","label":"b","parent":"a"}]),
            serde_json::json!([{"id":"a","label":"a","path":"../escape.rs"}]),
            serde_json::json!([{"id":"a","label":"a","line":1}]),
        ] {
            assert!(discovery(items).is_err());
        }
        assert!(discovery(serde_json::json!([
            {"id":"suite","label":"suite"},
            {"id":"case","label":"case","parent":"suite","case":true,"path":"src/lib.rs","line":1}
        ])).is_ok());
    }

    #[test]
    fn normalization_rejects_escape_paths_without_partial_mutation() {
        for path in ["../escape", "C:/escape", "/escape", "src\\escape", "a\nb"] {
            let mut selection = TestSelection {
                ids: vec![TestItemId::try_from("z".to_owned()).unwrap(); 2],
                affected: vec!["valid.rs".into(), path.into()],
            };
            let before = selection.clone();
            assert!(selection.normalize().is_err());
            assert_eq!(selection, before);
        }
    }

    #[test]
    fn discovery_intersects_subtrees_and_files_and_retains_ancestors() {
        let items = serde_json::json!([
            {"id":"root","label":"root"},
            {"id":"suite","label":"suite","parent":"root"},
            {"id":"first","label":"first","parent":"suite","case":true,"path":"a.lua"},
            {"id":"second","label":"second","parent":"suite","case":true,"path":"b.lua"},
            {"id":"other","label":"other","parent":"root","case":true,"path":"a.lua"}
        ]);
        let request = DiscoverRequest {
            within: vec![TestItemId::try_from("suite".to_owned()).unwrap()],
            files: vec!["a.lua".into()],
            mode: DiscoverMode::Static,
        };
        let scoped = discovery(items.clone()).unwrap().scoped(&request).unwrap();
        assert_eq!(
            scoped
                .items()
                .iter()
                .map(|item| item.id.as_str())
                .collect::<Vec<_>>(),
            ["root", "suite", "first"]
        );
        let missing = DiscoverRequest {
            within: vec![TestItemId::try_from("missing".to_owned()).unwrap()],
            ..request
        };
        assert!(discovery(items).unwrap().scoped(&missing).is_err());
    }

    #[test]
    fn exact_discovery_cannot_be_satisfied_by_static_results() {
        let request = DiscoverRequest {
            mode: DiscoverMode::Exact,
            ..DiscoverRequest::default()
        };
        assert!(
            discovery(serde_json::json!([]))
                .unwrap()
                .scoped(&request)
                .is_err()
        );
        assert!(
            Discovery::new(Vec::new(), DiscoverMode::Exact)
                .unwrap()
                .scoped(&request)
                .is_ok()
        );
    }
}
