//! Compare resolved calls from two immutable source namespaces.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::sync::Arc;

use forge_call_analysis::{Analysis, AnalysisRequest, CallAnalyzer, Change as Edit, Comparison, Location, Sources};
use forge_call_lua::LuaAnalyzer;
use forge_call_rust::RustAnalyzer;
use forge_call_typescript::TypeScriptAnalyzer;
use forge_git::revision::call_diff::Snapshot;
use forge_syntax::{
    syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage, call_graph::CallGraph},
    workers::WorkPriority,
};
use gix::ObjectId;
use super::timing::{self, AdapterTiming};

/// Describe the relationship relative to the caller that owns this row.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Change {
    Added,
    Removed,
    Context,
    Unchanged,
}

/// Identify a callable across snapshots, independent of its appearances in the tree.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub(super) struct Node {
    pub(super) path: String,
    pub(super) identity: String,
}

/// Identify the immutable source and exact name token to open.
#[derive(Clone, Debug)]
pub(super) struct Definition {
    pub(super) path: String,
    pub(super) blob: ObjectId,
    pub(super) line: usize,
    pub(super) column: usize,
}

/// Project one root or outgoing relationship into the review.
#[derive(Clone, Debug)]
pub(super) struct Row {
    pub(super) label: String,
    pub(super) change: Change,
    pub(super) node: Option<Node>,
    pub(super) definition: Option<Definition>,
}

/// Own cached comparisons for one captured base and index.
pub(super) struct Graph {
    /// Read or take diagnostics after each request. A new request resets this list.
    pub(super) diagnostics: Vec<String>,
    snapshot: Arc<Snapshot>,
    syntax: Arc<SourceAnalysis>,
    renames: BTreeMap<String, String>,
    origins: BTreeMap<String, String>,
    index: Option<Index>,
}

#[derive(Default)]
struct Index {
    declarations: BTreeMap<String, Vec<Row>>,
    outgoing: HashMap<Node, Vec<Edge>>,
    visible: HashSet<Node>,
    diagnostics: Vec<String>,
}

impl Graph {
    /// Bind source reads and resolution to the captured comparison.
    pub(super) fn new(
        snapshot: Arc<Snapshot>,
        syntax: Arc<SourceAnalysis>,
        mut renames: BTreeMap<String, String>,
    ) -> Self {
        renames.retain(|before, after| {
            let Some(source) = language(before) else { return false };
            language(after).is_some_and(|target| family(source) == family(target))
        });
        let origins = renames
            .iter()
            .map(|(before, after)| (after.clone(), before.clone()))
            .collect();
        Self {
            diagnostics: Vec::new(),
            snapshot,
            syntax,
            renames,
            origins,
            index: None,
        }
    }

    pub(super) fn dependency_warning(&self) -> bool {
        self.snapshot.base.keys().chain(self.snapshot.index.keys()).any(|path| {
            matches!(path.rsplit('/').next(), Some("Cargo.toml" | "Cargo.lock"))
                && self.snapshot.base.get(path) != self.snapshot.index.get(path)
        })
    }

    pub(super) async fn roots(&mut self, selected: Option<&str>) -> Vec<Row> {
        if self.index.is_none() {
            self.index = Some(self.build().await);
        } else {
            timing::record(timing::start(), |stats, _| stats.graph_cached = true);
        }
        let selecting = timing::start();
        timing::phase("roots", "all", 0);
        let index = self.index.as_ref().expect("initialized above");
        self.diagnostics.clone_from(&index.diagnostics);
        let selected = selected.map(|path| self.paired_path(path));
        let mut rows: Vec<_> = index.declarations.iter()
            .filter(|(path, _)| selected.is_none_or(|name| name == path.as_str()))
            .flat_map(|(_, rows)| rows.iter().cloned())
            .collect();
        rows.retain(|row| index.visible.contains(row.node.as_ref().expect("indexed definition")));
        let indices: HashMap<_, _> = rows.iter().enumerate()
            .map(|(index, row)| (row.node.as_ref().expect("indexed definition"), index))
            .collect();
        let mut adjacency = Vec::with_capacity(rows.len());
        let mut expandable = Vec::with_capacity(rows.len());
        for row in &rows {
            let mut edges = index.visible_edges(row.node.as_ref().expect("indexed definition")).peekable();
            expandable.push(edges.peek().is_some());
            adjacency.push(edges.filter_map(|edge| indices.get(&edge.node).copied()).collect());
        }
        let changed: Vec<_> = rows.iter().map(|row| row.change != Change::Unchanged).collect();
        let roots = entry_points(&adjacency, &changed);
        timing::record(selecting, |stats, elapsed| {
            stats.roots_us = elapsed;
            stats.root_count = roots.iter().filter(|&&root| root).count();
        });
        rows.into_iter().enumerate().filter_map(|(index, mut row)| {
            if !roots[index] {
                return None;
            }
            if !expandable[index] {
                row.node = None;
            }
            Some(row)
        }).collect()
    }


    fn paired_path<'a>(&'a self, path: &'a str) -> &'a str {
        self.renames.get(path).map_or(path, String::as_str)
    }

    pub(super) fn children(&mut self, node: &Node) -> Vec<Row> {
        timing::record(timing::start(), |stats, _| stats.graph_cached = true);
        self.diagnostics.clear();
        let index = self.index.as_ref().expect("published root");
        index.visible_edges(node).map(|edge| Row {
            label: edge.label.clone(),
            change: edge.change,
            node: index.visible_edges(&edge.node).next().map(|_| edge.node.clone()),
            definition: Some(edge.definition.clone()),
        }).collect()
    }

    async fn parse(&self, blob: Option<&ObjectId>, language: SyntaxLanguage) -> Result<Option<Arc<CallGraph>>, String> {
        let Some(&blob) = blob else { return Ok(None) };
        let source = self.snapshot.read(blob).await.map_err(|error| error.to_string())?;
        self.syntax.call_graph(ParseRequest {
            source, language, priority: WorkPriority::Visible, deadline: None,
        }).await.map(Some).map_err(|error| error.to_string())
    }

    async fn build(&self) -> Index {
        let declaring = timing::start();
        timing::phase("declarations", "all", 0);
        let mut index = Index::default();
        let mut lua = LuaAnalyzer { before: HashMap::new(), after: HashMap::new() };
        let mut changed = BTreeSet::new();
        let paths: BTreeSet<_> = self.snapshot.base.keys().map(|path| self.paired_path(path))
            .chain(self.snapshot.index.keys().map(String::as_str)).collect();
        for path in paths {
            let Some(kind) = language(path) else { continue };
            let origin = self.origins.get(path).map_or(path, String::as_str);
            let base = self.snapshot.base.get(origin);
            let head = self.snapshot.index.get(path);
            if base == head || test_file(path) {
                continue;
            }
            if kind == SyntaxLanguage::Lua {
                let old = self.parse(base, kind).await;
                let new = self.parse(head, kind).await;
                match (old, new) {
                    (Ok(old), Ok(new)) => {
                        if let Some(graph) = old {
                            lua.before.insert(origin.to_owned(), graph);
                        }
                        if let Some(graph) = new {
                            lua.after.insert(path.to_owned(), graph);
                        }
                    }
                    (Err(error), _) | (_, Err(error)) => {
                        index.diagnostics.push(format!("{path}: {error}"));
                        continue;
                    }
                }
            }
            changed.insert(origin.to_owned());
            changed.insert(path.to_owned());
        }

        timing::record(declaring, |stats, elapsed| {
            stats.declaration_us = elapsed;
        });
        let adapters: [(&str, Box<dyn CallAnalyzer>); 3] = [
            ("lua", Box::new(lua)),
            ("rust", Box::new(RustAnalyzer)),
            ("typescript", Box::new(TypeScriptAnalyzer)),
        ];
        for (language, adapter) in adapters {
            let paths: BTreeSet<_> = changed.iter().filter(|path| adapter.supports(path)).cloned().collect();
            if paths.is_empty() {
                continue;
            }
            let mut sources = HashMap::new();
            timing::phase("sources", language, paths.len());
            let loading = timing::start();
            let mut comparison = Comparison {
                progress: timing::observer(),
                timing: loading.is_some(),
                root: self.snapshot.root().to_owned(),
                renames: self.renames.clone(),
                changed: paths,
                ..Comparison::default()
            };
            if comparison.changed.iter().any(|path| self.snapshot.base.contains_key(path)) {
                comparison.before = self.sources(
                    &*adapter, &self.snapshot.base, &mut sources, &mut index.diagnostics,
                ).await;
            }
            if comparison.changed.iter().any(|path| self.snapshot.index.contains_key(path)) {
                comparison.after = self.sources(
                    &*adapter, &self.snapshot.index, &mut sources, &mut index.diagnostics,
                ).await;
            }
            // Never report a false deletion or addition when one source failed to load.
            comparison.changed.retain(|path| {
                let origin = self.origins.get(path).unwrap_or(path);
                let current = self.paired_path(path);
                (!self.snapshot.base.contains_key(origin) || comparison.before.contains_key(origin))
                    && (!self.snapshot.index.contains_key(current) || comparison.after.contains_key(current))
            });
            let source_reads = sources.len();
            let source_hits = if adapter.needs_source_text() {
                comparison.before.len() + comparison.after.len() - source_reads
            } else {
                0
            };
            drop(sources);
            let source_us = loading.map(timing::microseconds).unwrap_or_default();
            let analyzing = timing::start();
            timing::phase("adapter", language, comparison.changed.len());
            let request = Arc::new(AnalysisRequest::default());
            comparison.request = Some(Arc::downgrade(&request));
            let result = tokio::task::spawn_blocking(move || adapter.analyze(&comparison))
                .await.map_err(|error| error.to_string()).and_then(|result| result);
            drop(request);
            timing::record(analyzing, |stats, adapter_us| {
                stats.adapters.push(AdapterTiming {
                    language, source_us, source_reads, source_hits, adapter_us,
                    failed: result.is_err(),
                    sides: result.as_ref().map(|output| output.timing.clone()).unwrap_or_default(),
                });
            });
            match result {
                Ok(analysis) => {
                    let merging = timing::start();
                    index.merge(analysis, &self.snapshot, &self.renames);
                    timing::record(merging, |stats, elapsed| stats.merge_us += elapsed);
                }
                Err(error) => index.diagnostics.push(error),
            }
        }
        let walking = timing::start();
        timing::phase("reachability", "all", index.visible.len());
        timing::record(walking, |stats, _| stats.changed_definitions = index.visible.len());
        index.mark_paths();
        timing::record(walking, |stats, elapsed| stats.reachability_us = elapsed);
        index
    }

    async fn sources(
        &self,
        adapter: &dyn CallAnalyzer,
        paths: &BTreeMap<String, ObjectId>,
        cache: &mut HashMap<ObjectId, Arc<str>>,
        diagnostics: &mut Vec<String>,
    ) -> Sources {
        let mut files = Sources::new();
        for (path, &blob) in paths {
            if !adapter.supports(path) && !adapter.metadata(path) {
                continue;
            }
            let text = if !adapter.needs_source_text() {
                Arc::from("")
            } else if let Some(source) = cache.get(&blob) {
                Arc::clone(source)
            } else {
                match self.snapshot.read(blob).await {
                    Ok(source) => {
                        let text: Arc<str> = Arc::from(source.text());
                        cache.insert(blob, Arc::clone(&text));
                        text
                    }
                    Err(error) => {
                        diagnostics.push(format!("{path}: {error}"));
                        continue;
                    }
                }
            };
            files.insert(path.clone(), text);
        }
        files
    }
}

fn navigation(
    location: Option<&Location>,
    position: Option<(usize, usize)>,
    blobs: &BTreeMap<String, ObjectId>,
) -> Option<Definition> {
    let path = &location?.path;
    let (line, column) = position?;
    Some(Definition { path: path.clone(), blob: *blobs.get(path)?, line, column })
}

impl Index {
    fn merge(&mut self, analysis: Analysis, snapshot: &Snapshot, renames: &BTreeMap<String, String>) {
        self.diagnostics.extend(analysis.warnings);
        let mut nodes = Vec::with_capacity(analysis.definitions.len());
        let mut ordered = Vec::new();
        for item in analysis.definitions {
            let before = navigation(item.before.as_ref(), item.before_position, &snapshot.base);
            let after = navigation(item.after.as_ref(), item.after_position, &snapshot.index);
            let definition = after.as_ref().or(before.as_ref()).expect("captured declaration");
            let path = if after.is_some() {
                &definition.path
            } else {
                renames.get(&definition.path).unwrap_or(&definition.path)
            };
            let node = Node { path: path.clone(), identity: item.identity };
            let change = match item.change {
                Edit::Added => Change::Added,
                Edit::Removed => Change::Removed,
                Edit::Modified => Change::Context,
                Edit::Unchanged => Change::Unchanged,
            };
            if change != Change::Unchanged {
                self.visible.insert(node.clone());
            }
            let label = display_name(&item.name);
            let row = Row {
                label: label.clone(),
                change,
                node: Some(node.clone()),
                definition: Some(definition.clone()),
            };
            ordered.push(((after.is_none(), definition.line, definition.column), path.clone(), row));
            nodes.push((node, label, before, after));
        }
        ordered.sort_by_key(|(position, _, _)| *position);
        for (_, path, row) in ordered {
            self.declarations.entry(path).or_default().push(row);
        }

        // Removed calls follow the preceding surviving call in the old source.
        let mut calls = analysis.calls;
        calls.sort_by_key(|call| (call.caller, call.before));
        let mut previous = None;
        let mut anchor = 0;
        for call in calls {
            let caller = &nodes[call.caller].0;
            let (target, label, before, after) = &nodes[call.target];
            if previous != Some(call.caller) {
                previous = Some(call.caller);
                anchor = 0;
            }
            let (change, definition, position) = match (call.before, call.after) {
                (Some(_), Some(site)) => {
                    anchor = site + 1;
                    let change = if self.visible.contains(target) { Change::Context } else { Change::Unchanged };
                    (change, after, anchor)
                }
                (None, Some(site)) => (Change::Added, after, site + 1),
                (Some(_), None) => (Change::Removed, before, anchor),
                (None, None) => continue,
            };
            if let Some(definition) = definition {
                self.outgoing.entry(caller.clone()).or_default().push(Edge {
                    node: target.clone(),
                    label: if call.possible { format!("? {label}") } else { label.clone() },
                    definition: definition.clone(),
                    change,
                    anchor: position,
                });
            }
        }
    }

    // Walk backward from edits once, including cycles and shared callers.
    fn mark_paths(&mut self) {
        let mut incoming = HashMap::<&Node, Vec<&Node>>::new();
        for (caller, edges) in &mut self.outgoing {
            edges.sort_by_key(|edge| edge.anchor);
            for edge in edges {
                incoming.entry(&edge.node).or_default().push(caller);
            }
        }
        let mut pending: Vec<_> = self.visible.iter().cloned().collect();
        while let Some(target) = pending.pop() {
            for caller in incoming.remove(&target).unwrap_or_default() {
                if self.visible.insert(caller.clone()) {
                    pending.push(caller.clone());
                }
            }
        }
    }

    fn visible_edges(&self, node: &Node) -> impl Iterator<Item = &Edge> {
        self.outgoing.get(node).into_iter().flatten()
            .filter(|edge| self.visible.contains(&edge.node))
    }
}

struct Edge {
    node: Node,
    label: String,
    definition: Definition,
    change: Change,
    anchor: usize,
}

/// Restrict Kosaraju's two passes to paths starting at an edit. An unchanged
/// caller above those paths must neither become a root nor suppress one.
fn entry_points(edges: &[Vec<usize>], changed: &[bool]) -> Vec<bool> {
    let mut incoming = vec![Vec::new(); edges.len()];
    let mut seen = vec![false; edges.len()];
    let mut finish = Vec::with_capacity(edges.len());
    let mut stack = Vec::new();
    for start in 0..edges.len() {
        if !changed[start] || seen[start] {
            continue;
        }
        seen[start] = true;
        stack.push((start, edges[start].iter()));
        while let Some((node, next)) = stack.last_mut() {
            if let Some(&child) = next.next() {
                incoming[child].push(*node);
                if !seen[child] {
                    seen[child] = true;
                    stack.push((child, edges[child].iter()));
                }
            } else {
                finish.push(*node);
                stack.pop();
            }
        }
    }
    let mut component = vec![None; edges.len()];
    let mut roots = vec![false; edges.len()];
    let mut pending = Vec::new();
    for start in finish.into_iter().rev() {
        if component[start].is_some() {
            continue;
        }
        let mut first = None;
        let mut root = true;
        pending.push(start);
        component[start] = Some(start);
        while let Some(node) = pending.pop() {
            if changed[node] {
                first = Some(first.unwrap_or(node).min(node));
            }
            for &parent in &incoming[node] {
                match component[parent] {
                    None => {
                        component[parent] = Some(start);
                        pending.push(parent);
                    }
                    Some(id) if id != start => root = false,
                    _ => {}
                }
            }
        }
        if let Some(first) = first {
            roots[first] = root;
        }
    }
    roots
}

fn language(path: &str) -> Option<SyntaxLanguage> {
    SyntaxLanguage::for_path(path)
        .filter(|language| forge_syntax::syntax::call_graph::supported(*language))
}

fn family(language: SyntaxLanguage) -> SyntaxLanguage {
    match language {
        SyntaxLanguage::Javascript | SyntaxLanguage::Tsx => SyntaxLanguage::Typescript,
        other => other,
    }
}

// A multiline callee expression still occupies one navigable buffer row.
fn display_name(name: &str) -> String {
    name.replace(['\r', '\n', '\0'], " ")
}

fn test_file(path: &str) -> bool {
    path.split('/').any(|part| matches!(part, "test" | "tests" | "__tests__"))
        || path.rsplit_once('.').is_some_and(|(stem, _)| {
            stem.ends_with(".test") || stem.ends_with(".spec")
                || stem.ends_with("_test") || stem.ends_with("_spec")
                || path.ends_with("/tests.rs") || path == "tests.rs"
        })
}
