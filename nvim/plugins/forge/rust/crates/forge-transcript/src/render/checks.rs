use forge_exchange::checks::{heading::CheckRunHeading, model::CheckRun};

use crate::error::{Context, Result};

use super::EntryRenderer;
use crate::checks::rows;

pub(super) fn render_run(
    renderer: &mut EntryRenderer<'_>,
    run: &CheckRun,
    separate: bool,
    summary: Option<&str>,
) -> Result<()> {
    crate::error::ensure!(
        run.state != forge_checks::CheckState::Running,
        "active checks belong to session status"
    );
    if separate && renderer.leading_separator {
        renderer.literal(&format!("{}:separator", run.id), "", None)?;
    }
    let heading = summary.map_or_else(|| rows::heading(run), str::to_owned);
    renderer.literal(&format!("{}:checks", run.id), &heading, None)?;
    let checks = renderer.blocks.begin_section(2);
    let now_ms = renderer.now_ms;
    let root = std::path::Path::new(&run.workspace);
    renderer.check_source_root = root.is_absolute().then(|| root.to_owned());
    let categories = rows::categories(renderer, run, now_ms);
    renderer.check_source_root = None;
    categories?;
    renderer.blocks
        .finish_section(checks, &format!("{}:checks", run.id), true);
    Ok(())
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
    // The latest run carries the result title and its skipped checks, which explain a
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
                    forge_checks::CheckState::Skipped => latest,
                    _ => true,
                })
        })
        .map(|command| {
            let mut command = command.clone();
            command.id = format!("{}:command:{}", combined.id, command.id);
            command
        })
        .collect();
    let headings: Vec<_> = runs
        .iter()
        .map(|run| CheckRunHeading::capture(run))
        .collect();
    let (heading, _) =
        crate::checks::summary::group(&headings).context("check group lost its runs")?;
    render_run(renderer, &combined, false, Some(&heading))
}
