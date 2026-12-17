//! Navigation-only call relationships for a pinned branch comparison.

mod graph;
mod timing;
pub use timing::CallTiming;
pub use forge_call_analysis::Progress;

use std::{
    collections::{BTreeMap, HashMap, HashSet},
    sync::{Arc, Mutex, Weak},
};

use forge_buffer::identity::{DocumentId, DocumentRevision};
use forge_git::{
    repository::RepositoryState,
    revision::{call_diff::Snapshot, comparison::ComparisonObservation},
    snapshot::{HeadState, IndexStamp},
    store::RepositoryStore,
};
use forge_syntax::syntax::SourceAnalysis;
use serde::Serialize;
use sha2::{Digest, Sha256};
use tokio::sync::{Mutex as AsyncMutex, OnceCell, watch};

use crate::{
    StatusService,
    error::{Context, Result, bail, ensure},
    service::FILE_QUERY_PAGE_LIMIT,
};
pub use graph::Change;
use graph::{Definition, Graph, Node, Row};

/// One page of roots or children, addressed independently of source hunks.
#[derive(Debug, Serialize)]
pub struct CallPage {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timing: Option<CallTiming>,
    pub document: DocumentId,
    pub revision: DocumentRevision,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub parent: Option<String>,
    pub offset: usize,
    pub rows: Vec<CallRow>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub next: Option<usize>,
    pub diagnostics: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub warning: Option<&'static str>,
}

/// A path-specific handle and the definition coordinates for its gutter.
#[derive(Debug, Serialize)]
pub struct CallRow {
    pub id: String,
    pub label: String,
    pub change: Change,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub line: Option<usize>,
    pub expandable: bool,
}

/// Exact Git source with a one-based line and zero-based byte column.
#[derive(Debug, Serialize)]
pub struct CallDefinition {
    pub document: DocumentId,
    pub revision: DocumentRevision,
    pub id: String,
    pub path: String,
    pub line: usize,
    pub column: usize,
    pub source: String,
    pub blob: String,
}

/// Share analysis while any document owns the same pair of snapshots.
#[derive(Default)]
pub(crate) struct Comparisons(Mutex<Vec<Weak<Comparison>>>);

/// Retain only comparison metadata until the first root request.
pub(crate) struct Review {
    pub(crate) index: IndexStamp,
    base: gix::ObjectId,
    checkout: String,
    renames: BTreeMap<String, String>,
    tree: Option<Arc<Tree>>,
    lifetime: watch::Sender<()>,
}

impl Review {
    /// Capture the same admission evidence as the ordinary file list.
    pub(crate) fn new(observation: &mut ComparisonObservation) -> Option<Self> {
        Some(Self {
            index: observation.index_stamp.take()?,
            base: observation.commit,
            checkout: observation.checkout.clone()?,
            renames: std::mem::take(&mut observation.renames),
            tree: None,
            lifetime: watch::channel(()).0,
        })
    }

    fn acquire(&mut self, service: &StatusService, repository: Arc<RepositoryState>) -> Arc<Tree> {
        if let Some(tree) = &self.tree {
            return Arc::clone(tree);
        }
        let mut live = service.calls.0.lock().expect("call comparison lock");
        live.retain(|entry| entry.strong_count() > 0);
        let comparison = live
            .iter()
            .filter_map(Weak::upgrade)
            .find(|entry| {
                entry.repository.identity == repository.identity
                    && matches!(&entry.source, Source::Branch { index, base, checkout }
                        if index == &self.index && *base == self.base && checkout == &self.checkout)
            })
            .unwrap_or_else(|| {
                let entry = Arc::new(Comparison {
                    repository,
                    store: Arc::clone(&service.store),
                    syntax: Arc::clone(&service.syntax),
                    source: Source::Branch {
                        index: self.index.clone(),
                        base: self.base,
                        checkout: self.checkout.clone(),
                    },
                    renames: std::mem::take(&mut self.renames),
                    analysis: OnceCell::new(),
                });
                live.push(Arc::downgrade(&entry));
                entry
            });
        let tree = Arc::new(Tree {
            comparison,
            projection: AsyncMutex::default(),
        });
        self.tree = Some(Arc::clone(&tree));
        tree
    }
}

enum Source {
    Branch {
        index: IndexStamp,
        base: gix::ObjectId,
        checkout: String,
    },
    Status(HeadState),
    Commits { base: gix::ObjectId, head: gix::ObjectId },
}

struct Comparison {
    repository: Arc<RepositoryState>,
    store: Arc<RepositoryStore>,
    syntax: Arc<SourceAnalysis>,
    source: Source,
    renames: BTreeMap<String, String>,
    analysis: OnceCell<Analysis>,
}

impl Comparison {
    async fn analysis(&self) -> Result<&Analysis> {
        let started = timing::start();
        let mut cached = true;
        let analysis = self.analysis
            .get_or_try_init(|| async {
                cached = false;
                timing::phase("snapshot", "all", 0);
                let store = Arc::clone(&self.store);
                let repository = Arc::clone(&self.repository);
                let snapshot = Arc::new(match &self.source {
                    Source::Branch { base, index, checkout } => {
                        Snapshot::capture(store, repository, *base, index.clone(), checkout.clone()).await?
                    }
                    Source::Status(head) => {
                        let snapshot = Snapshot::status(store, repository).await?;
                        ensure!(
                            snapshot.status_head() == Some(head),
                            "HEAD changed. Refresh Status to reload Call Diff."
                        );
                        snapshot
                    }
                    Source::Commits { base, head } => {
                        Snapshot::commits(store, repository, *base, *head).await?
                    }
                });
                let renames = match self.source {
                    Source::Branch { .. } => self.renames.clone(),
                    _ => snapshot.renames.clone(),
                };
                let graph = Graph::new(
                    Arc::clone(&snapshot),
                    Arc::clone(&self.syntax),
                    renames,
                );
                Ok(Analysis {
                    snapshot,
                    graph: AsyncMutex::new(graph),
                })
            })
            .await;
        timing::record(started, |stats, elapsed| {
            stats.snapshot_us = elapsed;
            stats.snapshot_cached = cached;
        });
        analysis
    }
}

struct Analysis {
    snapshot: Arc<Snapshot>,
    graph: AsyncMutex<Graph>,
}

struct Tree {
    comparison: Arc<Comparison>,
    projection: AsyncMutex<Projection>,
}

#[derive(Default)]
struct Projection {
    branches: HashMap<Option<String>, Branch>,
    targets: HashMap<String, Target>,
}

struct Branch {
    rows: Vec<Row>,
    diagnostics: Vec<String>,
    warning: Option<&'static str>,
    published: usize,
}

struct Target {
    parent: Option<String>,
    node: Option<Node>,
    definition: Option<Definition>,
    expandable: bool,
}

impl Projection {
    fn ancestors(&self, parent: Option<&str>) -> HashSet<&Node> {
        let mut ancestors = HashSet::new();
        let mut current = parent.and_then(|id| self.targets.get(id));
        while let Some(target) = current {
            if let Some(node) = &target.node {
                ancestors.insert(node);
            }
            current = target.parent.as_ref().and_then(|id| self.targets.get(id));
        }
        ancestors
    }

    async fn expand(
        &mut self,
        analysis: &Analysis,
        path: Option<&str>,
        parent: &Option<String>,
    ) -> Result<()> {
        if self.branches.contains_key(parent) {
            timing::record(timing::start(), |stats, _| stats.page_cached = true);
            return Ok(());
        }
        let waiting = timing::start();
        let mut graph = analysis.graph.lock().await;
        timing::record(waiting, |stats, elapsed| stats.wait_us += elapsed);
        let rows = if let Some(id) = parent {
            let target = self.targets.get(id).context("unknown Call Diff row")?;
            ensure!(target.expandable, "Call Diff row has no children");
            let node = target.node.as_ref().context("unresolved Call Diff row")?;
            graph.children(node)
        } else {
            graph.roots(path).await
        };
        let mut diagnostics = std::mem::take(&mut graph.diagnostics);
        if parent.is_none() {
            diagnostics.extend_from_slice(&analysis.snapshot.diagnostics);
        }
        diagnostics.sort();
        diagnostics.dedup();
        self.branches.insert(
            parent.clone(),
            Branch {
                rows,
                diagnostics,
                warning: (parent.is_none() && graph.dependency_warning())
                    .then_some("Dependencies changed. Some calls may resolve incorrectly."),
                published: 0,
            },
        );
        Ok(())
    }

    fn page(
        &mut self,
        document: &DocumentId,
        revision: DocumentRevision,
        parent: Option<String>,
        offset: usize,
    ) -> Result<CallPage> {
        let ancestors = self.ancestors(parent.as_deref());
        let branch = &self.branches[&parent];
        // Diagnostics can outnumber callers in a mixed-language repository.
        // Page both through one continuation, with navigable rows first.
        let count = branch.rows.len() + branch.diagnostics.len();
        ensure!(
            offset == 0
                || (offset.is_multiple_of(FILE_QUERY_PAGE_LIMIT)
                    && offset <= branch.published
                    && offset < count),
            "invalid Call Diff continuation"
        );
        let end = (offset + FILE_QUERY_PAGE_LIMIT).min(count);
        let visible = &branch.rows[offset.min(branch.rows.len())..end.min(branch.rows.len())];
        let mut rows = Vec::with_capacity(visible.len());
        for row in visible {
            let expandable = row.node.as_ref().is_some_and(|node| !ancestors.contains(node));
            rows.push(CallRow {
                id: occurrence_id(parent.as_deref(), row),
                label: row.label.clone(),
                change: row.change,
                path: row.definition.as_ref().map(|target| target.path.clone()),
                line: row.definition.as_ref().map(|target| target.line),
                expandable,
            });
        }
        let next = (end < count).then_some(end);
        let diagnostics = branch.diagnostics
            [offset.saturating_sub(branch.rows.len())..end.saturating_sub(branch.rows.len())]
            .to_vec();
        for (item, row) in rows.iter().zip(visible) {
            self.targets.entry(item.id.clone()).or_insert_with(|| Target {
                parent: parent.clone(),
                node: row.node.clone(),
                definition: row.definition.clone(),
                expandable: item.expandable,
            });
        }
        let published = branch.published.max(end);
        let warning = branch.warning;
        self.branches.get_mut(&parent).expect("expanded branch").published = published;
        Ok(CallPage {
            timing: None,
            document: document.clone(),
            revision,
            parent,
            offset,
            rows,
            next,
            diagnostics,
            warning,
        })
    }
}

/// A fold belongs to a particular edge path even when its callee is shared.
fn occurrence_id(parent: Option<&str>, row: &Row) -> String {
    let mut hash = Sha256::new();
    for value in [parent.unwrap_or_default(), &row.label] {
        hash.update((value.len() as u64).to_le_bytes());
        hash.update(value.as_bytes());
    }
    if let Some(node) = &row.node {
        hash.update(node.path.as_bytes());
        hash.update([0]);
        hash.update(node.identity.as_bytes());
    } else if let Some(definition) = &row.definition {
        hash.update(definition.path.as_bytes());
        hash.update((definition.line as u64).to_le_bytes());
        hash.update((definition.column as u64).to_le_bytes());
    }
    hash.update([row.change as u8]);
    format!("{:x}", hash.finalize())
}

impl Tree {
    fn new(
        store: Arc<RepositoryStore>,
        repository: Arc<RepositoryState>,
        syntax: Arc<SourceAnalysis>,
        source: Source,
    ) -> Self {
        Self {
            comparison: Arc::new(Comparison {
                repository,
                store,
                syntax,
                source,
                renames: BTreeMap::new(),
                analysis: OnceCell::new(),
            }),
            projection: AsyncMutex::default(),
        }
    }

    async fn page(
        &self,
        analysis: &Analysis,
        document: &DocumentId,
        revision: DocumentRevision,
        path: Option<&str>,
        parent: Option<String>,
        offset: usize,
    ) -> Result<CallPage> {
        let waiting = timing::start();
        let mut projection = self.projection.lock().await;
        timing::record(waiting, |stats, elapsed| stats.wait_us += elapsed);
        projection.expand(analysis, path, &parent).await?;
        let page = projection.page(document, revision, parent, offset)?;
        drop(projection);
        let verifying = timing::start();
        analysis.snapshot.verify().await?;
        timing::record(verifying, |stats, elapsed| stats.verify_us = elapsed);
        Ok(page)
    }

    async fn definition(
        &self,
        analysis: &Analysis,
        document: &DocumentId,
        revision: DocumentRevision,
        id: String,
    ) -> Result<CallDefinition> {
        let target = self
            .projection
            .lock()
            .await
            .targets
            .get(&id)
            .and_then(|row| row.definition.clone())
            .context("Call Diff definition unavailable")?;
        let source = analysis.snapshot.read(target.blob).await?;
        analysis.snapshot.verify().await?;
        Ok(CallDefinition {
            document: document.clone(),
            revision,
            id,
            path: target.path,
            line: target.line,
            column: target.column,
            source: source.text().to_owned(),
            blob: target.blob.to_string(),
        })
    }
}

/// Lazy analysis owned by one immutable pull request comparison.
#[derive(Clone)]
pub struct PinnedCalls(Arc<Tree>);

impl PinnedCalls {
    /// Retain the exact merge base and head used to present the review.
    pub fn new(
        store: Arc<RepositoryStore>,
        repository: Arc<RepositoryState>,
        syntax: Arc<SourceAnalysis>,
        base: gix::ObjectId,
        head: gix::ObjectId,
    ) -> Self {
        Self(Arc::new(Tree::new(
            store,
            repository,
            syntax,
            Source::Commits { base, head },
        )))
    }

    /// List roots or children of a previously published caller.
    pub async fn page(
        &self,
        document: &DocumentId,
        revision: DocumentRevision,
        parent: Option<String>,
        offset: usize,
    ) -> Result<CallPage> {
        let analysis = self.0.comparison.analysis().await?;
        self.0.page(analysis, document, revision, None, parent, offset).await
    }

    /// Open a definition at its captured commit.
    pub async fn definition(
        &self,
        document: &DocumentId,
        revision: DocumentRevision,
        id: String,
    ) -> Result<CallDefinition> {
        let analysis = self.0.comparison.analysis().await?;
        self.0.definition(analysis, document, revision, id).await
    }
}

pub(crate) struct WorkingCalls {
    revision: DocumentRevision,
    tree: Arc<Tree>,
    lifetime: watch::Sender<()>,
}

impl WorkingCalls {
    /// A display-only revision keeps the same captured working files.
    pub(crate) fn advance_view(&mut self, previous: DocumentRevision, next: DocumentRevision) {
        if self.revision == previous {
            self.revision = next;
        }
    }
}

impl StatusService {
    /// Read a page without holding the Status document across Git or syntax work.
    pub async fn call_diff(
        &self,
        document: &DocumentId,
        revision: DocumentRevision,
        parent: Option<String>,
        offset: usize,
    ) -> Result<CallPage> {
        let (tree, path, mut lifetime) = self.call_tree(document, revision).await?;
        let read = async {
            let analysis = tree.comparison.analysis().await?;
            let page = tree
                .page(analysis, document, revision, path.as_deref(), parent, offset)
                .await?;
            self.check_call_tree(document, revision, &tree).await?;
            Ok(page)
        };
        tokio::select! {
            result = read => result,
            _ = lifetime.changed() => bail!("Call Diff comparison closed"),
        }
    }

    /// Open only a definition advertised by this document and comparison.
    pub async fn call_definition(
        &self,
        document: &DocumentId,
        revision: DocumentRevision,
        id: String,
    ) -> Result<CallDefinition> {
        let (tree, _, mut lifetime) = self.call_tree(document, revision).await?;
        let read = async {
            let analysis = tree.comparison.analysis().await?;
            let result = tree.definition(analysis, document, revision, id).await?;
            self.check_call_tree(document, revision, &tree).await?;
            Ok(result)
        };
        tokio::select! {
            result = read => result,
            _ = lifetime.changed() => bail!("Call Diff comparison closed"),
        }
    }

    async fn call_tree(
        &self,
        id: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<(Arc<Tree>, Option<String>, watch::Receiver<()>)> {
        let owner = self.get(id)?;
        let mut document = owner.lock().await;
        document._admission.check()?;
        ensure!(document.revision == revision, "stale Call Diff revision");
        let path = document
            .comparison
            .as_ref()
            .and_then(|request| request.path.as_ref())
            .map(|path| std::str::from_utf8(path.raw()).map(str::to_owned))
            .transpose()?;
        let repository = Arc::clone(&document.repository);
        if document.comparison.is_none() && document.local_path.is_none() && document.stash.is_none() {
            if document.working_calls.as_ref().is_none_or(|current| current.revision != revision) {
                document.working_calls = Some(WorkingCalls {
                    revision,
                    tree: Arc::new(Tree::new(
                        Arc::clone(&self.store),
                        repository,
                        Arc::clone(&self.syntax),
                        Source::Status(document.observed_head.clone()),
                    )),
                    lifetime: watch::channel(()).0,
                });
            }
            let current = document.working_calls.as_ref().expect("initialized working comparison");
            return Ok((Arc::clone(&current.tree), None, current.lifetime.subscribe()));
        }
        let review = document
            .calls
            .as_mut()
            .context("Call Diff requires Status or a branch review")?;
        Ok((
            review.acquire(self, repository),
            path,
            review.lifetime.subscribe(),
        ))
    }

    async fn check_call_tree(
        &self,
        id: &DocumentId,
        revision: DocumentRevision,
        tree: &Arc<Tree>,
    ) -> Result<()> {
        let owner = self.get(id)?;
        let document = owner.lock().await;
        document._admission.check()?;
        ensure!(
            document.revision == revision
                && document
                    .calls
                    .as_ref()
                    .and_then(|review| review.tree.as_ref())
                    .or_else(|| document.working_calls.as_ref().map(|current| &current.tree))
                    .is_some_and(|current| Arc::ptr_eq(current, tree)),
            "Call Diff comparison was superseded"
        );
        Ok(())
    }
}
