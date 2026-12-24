use forge_buffer::node::NodeKind;
use forge_exchange::checks::{facts::CheckRunFacts, model::CheckRun};

use crate::action::TranscriptAction;
use crate::error::{Context, Result};
use crate::rows::entry::Section;

use super::EntryRenderer;
use crate::checks::{
    CheckAction, CheckRows, rows,
    summary::{CheckLeaf, LeafResult},
};

impl CheckRows for EntryRenderer<'_> {
    type Group = Section;

    fn display_cells(&self, text: &str) -> usize {
        self.blocks.content_width()
            .cells(text, 0)
            .unwrap_or_else(|_| text.chars().count())
    }

    /// Renders one execution with compact status and lazily expanded diagnostics.
    fn check_leaf(
        &mut self,
        leaf: &CheckLeaf<'_>,
        label: &str,
    ) -> crate::error::Result<()> {
        let check = leaf.check;
        let call_id = match leaf.result {
            LeafResult::Case(case) => self.display.test_case(&check.id, &case.id),
            LeafResult::NotFound(id) => self.display.test_case(&check.id, id),
            LeafResult::Command => self.display.check(&check.id),
        };
        let expanded = self.expansion.get(&format!("{call_id}:tool")).copied() == Some(true);
        let width = self.blocks.content_width();
        let start = self.blocks.len();
        let (heading, output) = crate::checks::rows::check_output(
            width,
            leaf,
            label,
            call_id,
            self.now_ms,
            expanded,
        )?;
        self.push_tool_block(heading, call_id);
        let more = self.push_tool_output(call_id, &output, expanded)?;
        rows::details(self, call_id, leaf)?;
        self.blocks.fold(start, &format!("{call_id}:tool"), true, NodeKind::Tool)
            .more = more;
        self.tool.insert(call_id, output);
        Ok(())
    }

    fn item_key(check: &str, item: &str) -> serde_json::Result<String> {
        forge_plan::digest_serialized(&(check, item))
    }

    fn source_key(source: &[u8]) -> String {
        forge_plan::digest(source)
    }

    fn check_heading(
        &mut self,
        id: &str,
        heading: crate::heading::HeadingText,
    ) -> crate::error::Result<()> {
        let width = self.blocks.content_width();
        self.check_row(id, &heading.text, None)?;
        heading.decorate(
            self.blocks.last_mut().expect("check row has a heading"),
            width,
        );
        Ok(())
    }

    fn check_row(
        &mut self,
        id: &str,
        text: &str,
        action: Option<CheckAction>,
    ) -> crate::error::Result<()> {
        let action = action.map(|action| match action {
            CheckAction::File {
                mut path,
                line,
                column,
            } => {
                if let Some(root) = &self.check_source_root
                    && std::path::Path::new(&path).is_relative()
                {
                    path = root.join(path).to_string_lossy().into_owned();
                }
                TranscriptAction::File { path, line, column }
            }
        });
        self.literal(id, text, action)
    }

    fn begin_group(&mut self, indent: usize) -> Self::Group {
        self.blocks.begin_section(indent)
    }

    fn finish_group(&mut self, group: Self::Group, id: &str, closed: bool) {
        self.blocks.finish_section(group, id, closed);
    }
}

impl EntryRenderer<'_> {
    pub(super) fn checks(
        &mut self,
        run: &forge_exchange::checks::CheckRun,
        separate: bool,
        summary: Option<&str>,
    ) -> Result<()> {
        crate::error::ensure!(
            run.state != forge_checks::CheckState::Running,
            "active checks belong to session status"
        );
        if separate && self.leading_separator {
            self.literal(&format!("{}:separator", run.id), "", None)?;
        }
        let heading = summary.map_or_else(|| rows::heading(run), str::to_owned);
        self.literal(&format!("{}:checks", run.id), &heading, None)?;
        let checks = self.blocks.begin_section(2);
        if summary.is_none()
            && run
                .context
                .as_ref()
                .is_none_or(|context| context.trigger == "Plan execution")
        {
            self.literal(
                &format!("{}:declarations", run.id),
                &format!(
                    "Declarations · {}",
                    if run.progress.conforms() {
                        "match"
                    } else {
                        "differ"
                    }
                ),
                None,
            )?;
            let declarations = self.blocks.begin_section(2);
            for (index, finding) in run.progress.findings().iter().enumerate() {
                self.literal(&format!("{}:finding:{index}", run.id), finding, None)?;
            }
            for (index, change) in run.progress.declaration_changes.iter().enumerate() {
                self.diff(
                    &format!("{}:declaration:{index}", run.id),
                    &change.name,
                    &change.diff,
                    "",
                    Some((&change.path, &change.name)),
                    None,
                )?;
            }
            self.blocks.finish_section(declarations, &format!("{}:declarations", run.id), true);
        }
        let now_ms = self.now_ms;
        let root = std::path::Path::new(&run.workspace);
        self.check_source_root = root.is_absolute().then(|| root.to_owned());
        let categories = rows::categories(self, run, now_ms);
        self.check_source_root = None;
        categories?;
        self.blocks.finish_section(checks, &format!("{}:checks", run.id), true);
        Ok(())
    }
}

/// Combines attempts under one checks entry while preserving each command's output source.
pub(super) fn check_group<'run>(
    renderer: &mut EntryRenderer<'_>,
    identity: &str,
    runs: impl Iterator<Item = &'run CheckRun>,
) -> Result<()> {
    let mut runs: Vec<_> = runs
        .filter(|run| run.state != forge_checks::CheckState::Running)
        .collect();
    runs.sort_by(|left, right| {
        left.started_at_ms
            .cmp(&right.started_at_ms)
            .then_with(|| left.id.cmp(&right.id))
    });
    let groups = runs.chunk_by(|left, right| left.workspace == right.workspace);
    if groups.clone().count() > 1 {
        for group in groups {
            check_workspace_group(renderer, &format!("{identity}:{}", group[0].id), group)?;
        }
    } else if !runs.is_empty() {
        check_workspace_group(renderer, identity, &runs)?;
    }
    Ok(())
}

/// Combine attempts only when their diagnostic and artifact paths share a root.
fn check_workspace_group(
    renderer: &mut EntryRenderer<'_>,
    identity: &str,
    runs: &[&CheckRun],
) -> Result<()> {
    let Some(latest) = runs.last() else {
        return Ok(());
    };
    // The latest run carries the result title and its selected skips, which explain a
    // run that started no check; earlier runs contribute only commands that executed.
    let mut combined = (**latest).clone();
    combined.id = identity.to_owned();
    combined.commands = runs
        .iter()
        .flat_map(|run| {
            let latest = std::ptr::eq(*run, *latest);
            run.commands
                .iter()
                .filter(move |command| match command.state {
                    forge_checks::CheckState::Pending => false,
                    forge_checks::CheckState::Skipped => latest && command.selected,
                    _ => true,
                })
        })
        .map(|command| {
            let mut command = command.clone();
            command.id = format!("{}:command:{}", combined.id, command.id);
            command
        })
        .collect();
    let facts: Vec<_> = runs.iter().map(|run| CheckRunFacts::capture(run)).collect();
    let (heading, _) = crate::checks::summary::group(&facts)
        .context("check group lost its runs")?;
    renderer.checks(&combined, false, Some(&heading))
}
