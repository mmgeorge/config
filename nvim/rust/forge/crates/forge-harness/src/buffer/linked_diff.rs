//! Pin local Git revisions for response links and project their text hunks.

use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
    sync::Arc,
};

use crate::error::{Context, Result, ensure};
use forge_buffer::{identity::BlockId, width::WidthProfile};
use forge_diff::{
    display::RowKind,
    engine::{DiffEngine, DiffMatcher, DiffRequest},
    patch::UnifiedPatch,
};
use forge_git::{RepositoryPath, revision::pinned, store::RepositoryStore};
use forge_markdown::markdown::{LinkedDiffFence, MarkdownRenderer};
use forge_session_view::source_excerpt::LinkedDiffMap;
use forge_syntax::{
    source::{Representation, SourcePair, SourceVersion},
    workers::WorkPriority,
};

/// Resolve authored branch names before publishing the completed answer.
pub(crate) struct Capture {
    root: PathBuf,
    workspace: PathBuf,
    repositories: Arc<RepositoryStore>,
    exchange: String,
    block: String,
    references: Vec<String>,
}

impl Capture {
    /// Select revisions from the owning exchange's completed response.
    pub(crate) fn prepare(
        root: &Path,
        workspace: &Path,
        repositories: &Arc<RepositoryStore>,
        exchange: &crate::exchange::Exchange,
    ) -> Option<Self> {
        let (node, message) = exchange.response()?;
        if message.state() != crate::turn::MessageState::Completed
            || !message.text().contains("diff")
            || !message.text().contains('@')
        {
            return None;
        }
        let rendered = MarkdownRenderer::render_transcript(
            BlockId(node.id().to_owned()),
            message.text(),
            &WidthProfile::default(),
        )
        .ok()?;
        let references: BTreeSet<_> = rendered
            .linked_diff
            .into_iter()
            .flat_map(|fence| fence.base.into_iter().chain([fence.head]))
            .collect();
        if references.is_empty() {
            return None;
        }
        Some(Self {
            root: root.to_owned(),
            workspace: workspace.to_owned(),
            repositories: repositories.clone(),
            exchange: exchange.id.clone(),
            block: node.id().to_owned(),
            references: references.into_iter().collect(),
        })
    }

    /// Resolve references on the Git read pool and commit them through the history writer.
    pub(crate) async fn run(self) -> Result<()> {
        let repository = self
            .repositories
            .open(self.workspace)
            .await?
            .context("linked diff needs a Git repository")?;
        let revisions =
            pinned::resolve_commits(&self.repositories, repository, self.references).await?;
        tokio::task::spawn_blocking(move || {
            crate::storage::SqliteStore::save_diff_revisions(
                &self.root,
                &self.exchange,
                &self.block,
                revisions,
            )
        })
        .await?
    }
}

/// Acquire only the paths named by a response, using its saved commit identities.
pub(crate) struct Reader<'a> {
    pub root: &'a Path,
    pub workspace: &'a Path,
    pub repositories: &'a RepositoryStore,
    pub engine: &'a Arc<DiffEngine>,
}

impl Reader<'_> {
    /// Read a settled response's links outside the presentation lock.
    pub(crate) async fn resolve(
        &self,
        exchange: &str,
        block: &BlockId,
        fences: &[LinkedDiffFence],
    ) -> LinkedDiffMap {
        let resolved = self.resolve_source(exchange, block).await;
        let mut result = LinkedDiffMap::new();
        for fence in fences {
            let snippet = match &resolved {
                Ok((commits, repository)) => async {
                    let head = commits.get(&fence.head).with_context(|| {
                        format!("revision {} was unavailable at settlement", fence.head)
                    })?;
                    let base = fence
                        .base
                        .as_ref()
                        .map(|name| {
                            commits.get(name).cloned().with_context(|| {
                                format!("revision {name} was unavailable at settlement")
                            })
                        })
                        .transpose()?;
                    let path = RepositoryPath::new(fence.path.as_bytes().to_vec())?;
                    let [old, new] = pinned::path_comparison(
                        self.repositories,
                        repository.clone(),
                        base,
                        head.clone(),
                        path,
                    )
                    .await?;
                    let old_header = old
                        .as_ref()
                        .map_or_else(|| "/dev/null".into(), |_| format!("a/{}", fence.path));
                    let new_header = new
                        .as_ref()
                        .map_or_else(|| "/dev/null".into(), |_| format!("b/{}", fence.path));
                    let source = |blob: Option<pinned::PinnedBlob>| {
                        SourceVersion::new(
                            blob.map_or_else(Vec::new, |blob| blob.bytes),
                            Representation::GitCanonical,
                        )
                    };
                    let raw = self
                        .engine
                        .compare(DiffRequest {
                            source: SourcePair {
                                old: source(old)?,
                                new: source(new)?,
                            },
                            matcher: DiffMatcher::Lines,
                            priority: WorkPriority::Visible,
                        })
                        .await?;
                    let mut patch = Vec::new();
                    forge_diff::unified::write_unified(
                        &raw,
                        &old_header,
                        &new_header,
                        3,
                        &mut patch,
                    )?;
                    snippet(&UnifiedPatch::parse(std::str::from_utf8(&patch)?)?, fence)
                }
                .await
                .map_err(|error: crate::HarnessError| error.to_string()),
                Err(reason) => Err(reason.to_string()),
            };
            result.insert(fence.clone(), snippet);
        }
        result
    }

    async fn resolve_source(
        &self,
        exchange: &str,
        block: &BlockId,
    ) -> Result<(
        std::collections::BTreeMap<String, String>,
        Arc<forge_git::repository::RepositoryState>,
    )> {
        let root = self.root.to_owned();
        let exchange = exchange.to_owned();
        let block = block.0.clone();
        let commits = tokio::task::spawn_blocking(move || {
            crate::storage::HistoryReader::current(&root)?.diff_revisions(&exchange, &block)
        })
        .await??;
        let repository = self
            .repositories
            .open(self.workspace.to_owned())
            .await?
            .context("linked diff needs a Git repository")?;
        Ok((commits, repository))
    }
}

/// Select complete hunks overlapping the requested new-file lines, including
/// their original context. A deleted file has no new lines and needs a path-only link.
fn snippet(patch: &UnifiedPatch<'_>, fence: &LinkedDiffFence) -> Result<String> {
    let file = patch
        .file
        .first()
        .context("file has no changes between the selected commits")?;

    let mut snippet = String::new();
    for hunk in &file.hunk {
        if let Some(lines) = &fence.lines
            && (lines.is_empty()
                || hunk.new_lines.is_empty()
                || hunk.new_lines.end <= lines.start
                || lines.end <= hunk.new_lines.start)
        {
            continue;
        }
        if !snippet.is_empty() {
            snippet.push('\n');
        }
        snippet.push_str(&hunk.header);
        for row in &hunk.row {
            snippet.push('\n');
            snippet.push(match row.kind() {
                RowKind::Context => ' ',
                RowKind::Removed => '-',
                RowKind::Added => '+',
            });
            snippet.push_str(row.text.trim_end_matches('\r'));
            if row.no_newline {
                snippet.push_str("\n\\ No newline at end of file");
            }
        }
    }
    ensure!(!snippet.is_empty(), "no changed hunk overlaps these lines");
    Ok(snippet)
}
