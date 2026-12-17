//! Language adapters resolve direct calls against a pair of immutable source trees.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::PathBuf;
use std::sync::{Arc, OnceLock, Weak};

use serde::{Deserialize, Serialize};

pub trait CallAnalyzer: Send + Sync {
    fn supports(&self, path: &str) -> bool;

    fn metadata(&self, _path: &str) -> bool {
        false
    }

    /// Adapters with precomputed bindings can use only the file namespace.
    fn needs_source_text(&self) -> bool {
        true
    }

    /// Run on a blocking worker. Only return edges between changed paths.
    fn analyze(&self, comparison: &Comparison) -> Result<Analysis, String>;
}

pub type Sources = BTreeMap<String, Arc<str>>;

/// Nonblocking phase observer shared with the adapter's blocking worker.
pub type Progress = Arc<dyn Fn(&'static str, &'static str, usize) + Send + Sync>;

/// Tie a blocking analyzer's native cancellation handle to the requesting future.
#[derive(Default)]
pub struct AnalysisRequest {
    cancel: OnceLock<Box<dyn Fn() + Send + Sync>>,
}

impl Drop for AnalysisRequest {
    fn drop(&mut self) {
        if let Some(cancel) = self.cancel.take() {
            cancel();
        }
    }
}

#[derive(Default, Serialize)]
pub struct Comparison {
    #[serde(skip)]
    pub request: Option<Weak<AnalysisRequest>>,
    #[serde(skip)]
    pub progress: Option<Progress>,
    pub timing: bool,
    pub root: PathBuf,
    pub before: Sources,
    pub after: Sources,
    /// Repository-relative paths, including both names of a renamed file.
    pub changed: BTreeSet<String>,
    /// Original path to current path for each file rename.
    pub renames: BTreeMap<String, String>,
}

impl Comparison {
    /// Register a worker-local cancellation callback or reject a superseded request.
    pub fn on_cancel(&self, cancel: impl Fn() + Send + Sync + 'static) -> Result<(), String> {
        if let Some(request) = &self.request {
            let request = request.upgrade().ok_or("Call analysis cancelled")?;
            request.cancel.set(Box::new(cancel)).map_err(|_| "Duplicate cancellation handler")?;
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Default)]
pub struct Analysis {
    pub timing: Vec<SideTiming>,
    pub definitions: Vec<Definition>,
    pub calls: Vec<Call>,
    pub warnings: Vec<String>,
}

/// Aggregate measurements only. Neither names nor paths cross the logging boundary.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct SideTiming {
    pub side: Revision,
    pub workspace_us: f64,
    pub library_us: f64,
    pub indexing_us: f64,
    pub resolution_us: f64,
    pub traversal_us: f64,
    pub cached: bool,
    pub candidate_sites: usize,
    pub matched_references: usize,
    pub resolved_sites: usize,
    pub visited_definitions: usize,
    pub repeated_visits: usize,
    pub retained_calls: usize,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Revision {
    #[default]
    Before,
    After,
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub struct Site {
    pub caller: Location,
    /// The method is a possible implementation of a dispatch through a trait.
    pub possible: bool,
    /// Zero-based UTF-8 byte offset in the caller's file.
    pub site: usize,
    pub target: Location,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Deserialize, Serialize)]
pub struct Location {
    /// Repository-relative path using forward slashes.
    pub path: String,
    /// Zero-based UTF-8 byte offset of the declaration's name token.
    pub offset: usize,
}

/// An adapter supplies a file-local identity and a language-specific content hash.
pub struct Declaration {
    pub identity: String,
    pub name: String,
    pub location: Location,
    pub line: usize,
    pub column: usize,
    pub fingerprint: [u8; 32],
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Change {
    Added,
    Removed,
    Modified,
    Unchanged,
}

#[derive(Clone, Debug)]
pub struct Definition {
    /// Index in this comparison's definition list.
    pub id: usize,
    pub identity: String,
    pub name: String,
    pub before: Option<Location>,
    pub after: Option<Location>,
    /// One-based line and zero-based byte column for each name token.
    pub before_position: Option<(usize, usize)>,
    pub after_position: Option<(usize, usize)>,
    pub change: Change,
}

/// Keep the first byte offset on each side for ordering and edge classification.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Call {
    pub caller: usize,
    pub target: usize,
    pub possible: bool,
    pub before: Option<usize>,
    pub after: Option<usize>,
}

#[derive(Default)]
pub struct Declarations {
    pub definitions: Vec<Definition>,
}

impl Declarations {
    /// Ambiguous identities cannot be paired or safely used as call targets.
    pub fn pair(comparison: &Comparison, before: Vec<Declaration>, after: Vec<Declaration>) -> Self {
        let mut pairs = BTreeMap::<_, [Option<Declaration>; 2]>::new();
        let mut ambiguous = BTreeSet::new();
        for (side, entries) in [before, after].into_iter().enumerate() {
            for entry in entries {
                let path = &entry.location.path;
                let paired = if side == 0 { comparison.renames.get(path).unwrap_or(path) } else { path };
                let key = (paired.clone(), entry.identity.clone());
                if pairs.entry(key.clone()).or_default()[side].replace(entry).is_some() {
                    ambiguous.insert(key);
                }
            }
        }
        let mut definitions = Vec::new();
        for (key, [before, after]) in pairs {
            if ambiguous.contains(&key) {
                continue;
            }
            let change = match (&before, &after) {
                (Some(a), Some(b)) if a.fingerprint == b.fingerprint => Change::Unchanged,
                (Some(_), Some(_)) => Change::Modified,
                (Some(_), None) => Change::Removed,
                (None, Some(_)) => Change::Added,
                _ => unreachable!(),
            };
            let position = |item: &Declaration| (item.line, item.column);
            definitions.push(Definition {
                id: definitions.len(),
                identity: key.1,
                name: after.as_ref().or(before.as_ref()).unwrap().name.clone(),
                before_position: before.as_ref().map(position),
                after_position: after.as_ref().map(position),
                before: before.map(|item| item.location),
                after: after.map(|item| item.location),
                change,
            });
        }
        Self { definitions }
    }

    pub fn finish(self, before: Vec<Site>, after: Vec<Site>) -> Analysis {
        let mut calls = BTreeMap::new();
        for (side, sites) in [(Revision::Before, before), (Revision::After, after)] {
            let ids: HashMap<_, _> = self.definitions.iter().filter_map(|definition| {
                let location = match side {
                    Revision::Before => &definition.before,
                    Revision::After => &definition.after,
                };
                Some((location.as_ref()?, definition.id))
            }).collect();
            for site in sites {
                let (Some(&caller), Some(&target)) = (ids.get(&site.caller), ids.get(&site.target)) else {
                    continue;
                };
                let call = calls.entry((caller, target)).or_insert(Call {
                    caller, target, possible: site.possible, before: None, after: None,
                });
                call.possible &= site.possible;
                let offset = match side {
                    Revision::Before => &mut call.before,
                    Revision::After => &mut call.after,
                };
                *offset = Some(offset.map_or(site.site, |old| old.min(site.site)));
            }
        }
        Analysis {
            definitions: self.definitions,
            calls: calls.into_values().collect(),
            ..Analysis::default()
        }
    }
}
