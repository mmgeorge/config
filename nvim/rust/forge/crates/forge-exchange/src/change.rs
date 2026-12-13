//! Preserve reported edits for attribution and count workspace effects separately.
use crate::{ConversationSection, Exchange, turn::ToolCall};
use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use std::collections::BTreeSet;

/// Name of the state directory that holds every session's plan authoring trees.
pub const AUTHORING_ROOT: &str = "plan-workspaces";

/// Locate a plan authoring path after the caller normalizes its separators.
pub fn authoring_suffix(path: &str) -> Option<&str> {
    let marker = format!("/state/v{}/{AUTHORING_ROOT}/", crate::state::VERSION);
    path.split_once(&marker).map(|(_, suffix)| suffix)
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
        let mut builder = Self::default();
        for change in changes.files() {
            merge_change(&mut builder.projection, change);
        }
        builder.finish()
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
    if !hunk_list.is_empty() || diff.is_empty() {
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{HostFileChange, test_support::running_exchange, turn::test_support::address};
    use forge_provider_api::control::ToolCallId;

    #[test]
    fn workspace_totals_keep_reported_plan_edits_and_both_sides_of_a_move() -> anyhow::Result<()> {
        let mut exchange = running_exchange("changes");
        let address = address(&exchange, "turn");
        exchange.start_turn(address.clone(), 11)?;
        let draft = format!(
            "D:/data/state/v{}/plan-workspaces/session/draft.md",
            crate::state::VERSION
        );
        let changes = ProviderChangeSet::from(vec![
            ProviderFileChange {
                path: draft.replace('/', "\\"),
                move_path: None,
                kind: ProviderChangeKind::Add,
                diff: "first draft\nsecond line".into(),
            },
            ProviderFileChange {
                path: "a/src/old.rs".into(),
                move_path: Some("b/src/new.rs".into()),
                kind: ProviderChangeKind::Move,
                diff: "@@ -1 +1 @@\n-old\n+new".into(),
            },
        ]);
        exchange.record_host_file_change(&HostFileChange {
            reservation: None,
            scope: address.scope,
            call_id: ToolCallId::new("edit")?,
            native_item_id: None,
            changes: changes.clone(),
        })?;
        let mut index = ProviderChangeIndex::default();
        index.record(&exchange);
        assert_eq!(index.paths(), &reported_paths(&changes));
        assert_eq!(
            index.paths(),
            &BTreeSet::from([draft.clone(), "src/old.rs".into(), "src/new.rs".into()])
        );
        assert_eq!(ProviderChangeIndex::workspace_file_count(&exchange), 2);
        let stats = ProviderChangeIndex::workspace_stats(ConversationSection::whole(&exchange));
        assert_eq!(
            (stats.file_count, stats.additions, stats.deletions),
            (2, 1, 1)
        );
        let patch = ProviderDiffBuilder::build_changes(&changes).unwrap();
        assert!(patch.contains(&draft));
        assert!(patch.contains("+first draft"));
        Ok(())
    }
}
