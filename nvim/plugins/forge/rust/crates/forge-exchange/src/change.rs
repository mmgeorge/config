//! Preserve reported edits for attribution and count workspace effects separately.
pub mod replay;

use crate::{ConversationSection, Exchange, turn::ToolCall};
use forge_diff::patch::UnifiedPatch;
use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use std::collections::{BTreeSet, HashSet};

/// Name of the state directory that holds every session's plan authoring trees.
pub const AUTHORING_ROOT: &str = "plan-workspaces";

/// Get the normalized path segment that identifies the current plan authoring tree.
pub fn authoring_marker() -> &'static str {
    static MARKER: std::sync::LazyLock<String> =
        std::sync::LazyLock::new(|| format!("/state/v{}/{AUTHORING_ROOT}/", crate::state::VERSION));
    MARKER.as_str()
}

/// Locate a plan authoring path after the caller normalizes its separators.
pub fn authoring_suffix(path: &str) -> Option<&str> {
    path.split_once(authoring_marker())
        .map(|(_, suffix)| suffix)
}

/// Select reported operations that touch a plan authoring file.
pub fn authoring_change(change: &ProviderFileChange) -> bool {
    change_paths(change).any(|path| authoring_suffix(&path).is_some())
}

/// Omit plan authoring files from workspace totals and handoff summaries.
pub fn workspace_paths(paths: impl IntoIterator<Item = String>) -> impl Iterator<Item = String> {
    paths
        .into_iter()
        .filter(|path| authoring_suffix(&path.replace('\\', "/")).is_none())
}

/// Retain every reported path, including both sides of a move, for saved attribution.
pub fn reported_paths(changes: &ProviderChangeSet) -> BTreeSet<String> {
    changes.files().iter().flat_map(change_paths).collect()
}

/// Stores normalized paths from successful provider-owned file changes.
#[derive(Default)]
pub struct ProviderChangeIndex {
    path_set: BTreeSet<String>,
}

impl ProviderChangeIndex {
    /// Merge successful provider file changes from one interaction timeline.
    pub fn record(&mut self, interaction: &Exchange) {
        self.path_set
            .extend(reported_changes(interaction).flat_map(change_paths));
    }

    /// Count distinct workspace paths without parsing the text of any edits.
    pub fn workspace_file_count(exchange: &Exchange) -> usize {
        let mut changes = Self::default();
        changes.record(exchange);
        workspace_paths(changes.path_set).count()
    }

    /// Count reported workspace paths and the textual rows of their successful edits.
    pub fn workspace_stats(section: ConversationSection<'_>) -> forge_diff::patch::PatchStats {
        let mut paths = BTreeSet::new();
        let mut additions = 0;
        let mut deletions = 0;
        let record = |change: &ProviderFileChange| {
            let mut workspace = workspace_paths(change_paths(change)).peekable();
            if workspace.peek().is_none() {
                return;
            }
            paths.extend(workspace);
            for hunk in operation_hunk_list(change.kind, &change.diff) {
                for line in hunk.lines().skip(1) {
                    additions += usize::from(line.starts_with('+'));
                    deletions += usize::from(line.starts_with('-'));
                }
            }
        };
        reported_changes(section.exchange).for_each(record);
        forge_diff::patch::PatchStats {
            file_count: paths.len(),
            additions,
            deletions,
        }
    }

    /// Resolve normalized paths attributed to successful provider changes.
    pub fn paths(&self) -> &BTreeSet<String> {
        &self.path_set
    }

    /// Validate whether the provider attributed any path to this interaction.
    pub fn is_empty(&self) -> bool {
        self.path_set.is_empty()
    }
}

/// Count cumulative workspace lines in successful, attributed edit operations.
///
/// Return zero for no reported workspace edits, or no counts if an attributed
/// operation lacks a usable text diff. A committed host edit takes precedence
/// over its correlated native item.
pub fn workspace_line_counts(exchange: &Exchange) -> Option<(u64, u64)> {
    let host_items: HashSet<_> = exchange
        .host_file_changes
        .iter()
        .filter_map(|effect| {
            effect
                .native_item_id
                .as_ref()
                .map(|id| (&effect.scope, id.as_str()))
        })
        .collect();
    let native_changes = exchange.tools().filter_map(|(turn, tool)| {
        (successful_file_change(tool)
            && !host_items.contains(&(&turn.provider().scope, tool.id.as_str())))
        .then_some(&tool.change)
    });
    let host_changes = exchange
        .host_file_changes
        .iter()
        .map(|effect| &effect.changes);
    native_changes
        .chain(host_changes)
        .try_fold((0, 0), add_workspace_lines)
}

/// Whether the exchange owns a successful reported or committed host plan edit.
pub fn has_authoring_changes(exchange: &Exchange) -> bool {
    reported_changes(exchange).any(authoring_change)
}

fn reported_changes(interaction: &Exchange) -> impl Iterator<Item = &ProviderFileChange> {
    interaction
        .tools()
        .filter(|(_, tool)| successful_file_change(tool))
        .flat_map(|(_, tool)| tool.change.files())
        .chain(
            interaction
                .host_file_changes
                .iter()
                .flat_map(|effect| effect.changes.files()),
        )
}

fn change_paths(change: &ProviderFileChange) -> impl Iterator<Item = String> + '_ {
    std::iter::once(change.path.as_str())
        .chain(change.move_path.as_deref())
        .map(normalize_path)
}

fn add_workspace_lines(totals: (u64, u64), changes: &ProviderChangeSet) -> Option<(u64, u64)> {
    if changes.is_empty() {
        return None;
    }
    changes
        .files()
        .iter()
        .filter(|change| workspace_paths(change_paths(change)).next().is_some())
        .try_fold(totals, |(additions, deletions), change| {
            let (added, deleted) = operation_line_counts(change)?;
            Some((
                additions.checked_add(added)?,
                deletions.checked_add(deleted)?,
            ))
        })
}

fn operation_line_counts(change: &ProviderFileChange) -> Option<(u64, u64)> {
    let diff = change.diff.as_str();
    if diff.is_empty() {
        return None;
    }
    let framed;
    let source = if diff.starts_with("@@ ") {
        framed = format!("--- a/file\n+++ b/file\n{diff}");
        framed.as_str()
    } else if diff.starts_with("diff --git ") || diff.starts_with("--- ") {
        diff
    } else {
        let lines = u64::try_from(diff.lines().count()).ok()?;
        return match change.kind {
            ProviderChangeKind::Add => Some((lines, 0)),
            ProviderChangeKind::Delete => Some((0, lines)),
            ProviderChangeKind::Update | ProviderChangeKind::Move => None,
        };
    };
    let patch = UnifiedPatch::parse(source).ok()?;
    let [file] = patch.file.as_slice() else {
        return None;
    };
    if file.binary {
        return None;
    }
    let (added, deleted) = file.line_counts();
    Some((u64::try_from(added).ok()?, u64::try_from(deleted).ok()?))
}

#[derive(Default)]
struct FileProjection {
    old_path: Option<String>,
    new_path: Option<String>,
    hunk_list: Vec<String>,
}

#[derive(Default)]
/// Accumulates reported edit operations without claiming a net workspace comparison.
pub struct ProviderDiffBuilder {
    projection: Vec<FileProjection>,
}

impl ProviderDiffBuilder {
    /// Build a unified operation diff from successful provider file-change tools.
    pub fn build(tool_list: &[ToolCall]) -> Option<String> {
        let mut builder = Self::default();
        builder.record_tools(tool_list.iter());
        builder.finish()
    }

    /// Render actual committed host operations separately from native tool snapshots.
    pub fn build_changes(changes: &ProviderChangeSet) -> Option<String> {
        Self::from_changes(changes.files().iter())
    }

    /// Render the plan operations in this report using the standard provider diff format.
    pub fn build_authoring_changes(changes: &ProviderChangeSet) -> Option<String> {
        Self::from_changes(
            changes
                .files()
                .iter()
                .filter(|change| authoring_change(change)),
        )
    }

    /// Include successful edits from each provider turn in an exchange.
    pub fn record(&mut self, exchange: &Exchange) {
        for change in reported_changes(exchange) {
            merge_change(&mut self.projection, change);
        }
    }

    fn record_tools<'tool>(&mut self, tool_list: impl Iterator<Item = &'tool ToolCall>) {
        for tool in tool_list {
            if !successful_file_change(tool) {
                continue;
            }
            for change in tool.change.files() {
                merge_change(&mut self.projection, change);
            }
        }
    }

    /// Emit one file section per reported path, preserving successive edit hunks.
    pub fn finish(self) -> Option<String> {
        let mut output = String::new();
        for projection in self.projection {
            render_projection(&mut output, projection);
        }
        (!output.is_empty()).then_some(output)
    }

    fn from_changes<'change>(
        changes: impl Iterator<Item = &'change ProviderFileChange>,
    ) -> Option<String> {
        let mut builder = Self::default();
        for change in changes {
            merge_change(&mut builder.projection, change);
        }
        builder.finish()
    }
}

fn successful_file_change(tool: &ToolCall) -> bool {
    tool.kind == "file_change" && !tool.failed && tool.state() == crate::turn::ToolState::Completed
}

fn merge_change(projection_list: &mut Vec<FileProjection>, change: &ProviderFileChange) {
    let path = normalize_path(&change.path);
    let move_path = change.move_path.as_deref().map(normalize_path);
    let hunk_list = operation_hunk_list(change.kind, &change.diff);
    if let Some(projection) = projection_list.iter_mut().find(|projection| {
        projection.new_path.as_deref() == Some(path.as_str())
            || projection.old_path.as_deref() == Some(path.as_str())
    }) {
        projection.new_path = match change.kind {
            ProviderChangeKind::Delete => None,
            ProviderChangeKind::Move => move_path.or_else(|| Some(path.clone())),
            ProviderChangeKind::Add | ProviderChangeKind::Update => Some(path.clone()),
        };
        projection.hunk_list.extend(hunk_list);
    } else {
        let (old_path, new_path) = operation_path(change.kind, &path, move_path.as_deref());
        projection_list.push(FileProjection {
            old_path,
            new_path,
            hunk_list,
        });
    }
}

fn operation_path(
    kind: ProviderChangeKind,
    path: &str,
    move_path: Option<&str>,
) -> (Option<String>, Option<String>) {
    match kind {
        ProviderChangeKind::Add => (None, Some(path.to_owned())),
        ProviderChangeKind::Delete => (Some(path.to_owned()), None),
        ProviderChangeKind::Update => (Some(path.to_owned()), Some(path.to_owned())),
        ProviderChangeKind::Move => (
            Some(path.to_owned()),
            Some(move_path.unwrap_or(path).to_owned()),
        ),
    }
}

fn normalize_path(path: &str) -> String {
    path.replace('\\', "/")
        .trim_start_matches("a/")
        .trim_start_matches("b/")
        .to_owned()
}

fn extract_hunk_list(diff: &str) -> Vec<String> {
    let mut hunk_list = Vec::new();
    let mut current = Vec::new();
    for line in diff.split_terminator('\n') {
        if line.starts_with("@@ ") {
            if !current.is_empty() {
                hunk_list.push(current.join("\n"));
                current.clear();
            }
            current.push(line.to_owned());
        } else if !current.is_empty() && !line.starts_with("diff --git ") {
            current.push(line.to_owned());
        }
    }
    if !current.is_empty() {
        hunk_list.push(current.join("\n"));
    }
    hunk_list
}

fn operation_hunk_list(kind: ProviderChangeKind, diff: &str) -> Vec<String> {
    let hunk_list = extract_hunk_list(diff);
    // A metadata-only patch describes an empty file or a mode change.
    // Never synthesize source rows from its Git headers.
    if !hunk_list.is_empty() || diff.is_empty() || diff.starts_with("diff --git ") {
        return hunk_list;
    }
    let line_list: Vec<_> = diff.lines().collect();
    if line_list.is_empty() {
        return Vec::new();
    }
    let line_count = line_list.len();
    match kind {
        ProviderChangeKind::Add => Some(format!(
            "@@ -0,0 +1,{line_count} @@\n{}",
            line_list
                .iter()
                .map(|line| format!("+{line}"))
                .collect::<Vec<_>>()
                .join("\n")
        )),
        ProviderChangeKind::Delete => Some(format!(
            "@@ -1,{line_count} +0,0 @@\n{}",
            line_list
                .iter()
                .map(|line| format!("-{line}"))
                .collect::<Vec<_>>()
                .join("\n")
        )),
        ProviderChangeKind::Update | ProviderChangeKind::Move => None,
    }
    .into_iter()
    .collect()
}

fn render_projection(output: &mut String, projection: FileProjection) {
    let Some(label_path) = projection
        .new_path
        .as_deref()
        .or(projection.old_path.as_deref())
    else {
        return;
    };
    let old_path = projection.old_path.as_deref().unwrap_or("/dev/null");
    let new_path = projection.new_path.as_deref().unwrap_or("/dev/null");
    let git_old = projection.old_path.as_deref().unwrap_or(label_path);
    let git_new = projection.new_path.as_deref().unwrap_or(label_path);
    output.push_str(&format!("diff --git a/{git_old} b/{git_new}\n"));
    if old_path == "/dev/null" {
        output.push_str("--- /dev/null\n");
    } else {
        output.push_str(&format!("--- a/{old_path}\n"));
    }
    if new_path == "/dev/null" {
        output.push_str("+++ /dev/null\n");
    } else {
        output.push_str(&format!("+++ b/{new_path}\n"));
    }
    for hunk in projection.hunk_list {
        output.push_str(&hunk);
        output.push('\n');
    }
}

/// Resolved Git revisions staged in memory until the exchange settlement transaction commits.
#[derive(Clone, Debug)]
pub struct PinnedDiffRevisions {
    pub exchange_id: String,
    pub stream_id: String,
    pub revisions: std::collections::BTreeMap<String, String>,
}
