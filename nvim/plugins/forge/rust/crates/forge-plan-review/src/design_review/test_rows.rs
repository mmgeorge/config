use std::collections::HashMap;

use forge_buffer::block::{BlockMetadata, BufferBlock, TextChunk, TextPosition};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_diff_view::file_header::FileChange;
use forge_diff_view::presentation::FoldPolicy;

use crate::error::{Context, Result};
use crate::{PlanNavigationAnchor, PlanReviewTarget, RenderedPlan};

use super::{FILE_FOLD, fold};

/// Locate the saved test section rows, excluding its separator.
pub(crate) fn test_source_range(rendered: &RenderedPlan) -> Result<(usize, usize)> {
    let mut lines = rendered
        .navigation
        .anchor
        .iter()
        .filter(|anchor| {
            matches!(
                anchor.target,
                PlanReviewTarget::TestCase { .. }
                    | PlanReviewTarget::Section {
                        section: crate::PlanSection::Tests
                    }
            )
        })
        .map(|anchor| anchor.line as usize);
    let first = lines.next().context("saved plan has no test section")?;
    let (mut start, mut end) = (first, first);
    for line in lines {
        start = start.min(line);
        end = end.max(line);
    }
    // The test section has a blank row after its heading, even without cases.
    Ok((start - 1, end.max(start + 1)))
}

/// Render planned test files and their saved navigation targets.
pub(crate) fn test_inventory(
    design: &crate::DeclarationDesign,
    inspection: bool,
    files_loaded: Option<&crate::review_files::ReviewFiles>,
    skipped: &mut HashMap<BlockId, i64>,
    only_file: Option<&str>,
) -> Result<(Vec<BufferBlock>, Vec<PlanNavigationAnchor>)> {
    let files = &design.document.tests;
    let parsed = design.parsed()?;
    let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
    let (mut block, mut anchors) = match only_file {
        Some(_) => (Vec::new(), Vec::new()),
        None => test_section_heading(design, inspection)?,
    };
    for (file_index, file) in files.iter().enumerate() {
        if only_file.is_some_and(|path| path != file.file) {
            continue;
        }
        let start = block.len();
        let id = format!("plan:tests:file:{}", crate::digest(file.file.as_bytes()));
        let change = test_file_change(
            design.baseline.contains_key(&file.file),
            parsed.proposed.contains_key(&file.file),
            &file.cases,
        );
        let counts = file.cases.iter().fold((0, 0), |(added, removed), case| {
            (
                added + u64::from(case.change == crate::PlanTestChange::New),
                removed + u64::from(case.change == crate::PlanTestChange::Removed),
            )
        });
        block.push(presenter.file(BlockId(id.clone()), change, &file.file, Some(counts))?);
        anchors.push(PlanNavigationAnchor {
            columns: None,
            line: block.len() as u32,
            target: PlanReviewTarget::Section {
                section: crate::PlanSection::Tests,
            },
            json_path: format!("/design/document/tests/{file_index}"),
            path: Some(file.file.clone()),
            label: file.file.clone(),
        });
        if file.cases.is_empty() {
            continue;
        }
        if only_file.is_none()
            && files_loaded.is_some_and(|inventory| !inventory.loaded.contains(&id))
        {
            let rows: usize = file
                .cases
                .iter()
                .map(|case| 1 + case.description.lines().count())
                .sum();
            let deferred = BlockId(format!("{id}:hunk:deferred"));
            skipped.insert(deferred.clone(), rows as i64 - 1);
            block.push(BufferBlock {
                id: deferred,
                text: BufferText::from_rows([""])?,
                metadata: Default::default(),
            });
            fold(&mut block, start, &id, FILE_FOLD)?;
            continue;
        }
        let original_path = design
            .moved
            .iter()
            .find(|(_, destination)| *destination == &file.file)
            .map_or(&file.file, |(original, _)| original);
        let declarations =
            |text: Option<&str>| -> Result<std::sync::Arc<forge_syntax::syntax::Callables>> {
                if forge_syntax::syntax::DeclarationOverview::language(&file.file).is_none() {
                    return Ok(Default::default());
                }
                text.map(|text| crate::analysis::callables(&file.file, text))
                    .transpose()
                    .map(Option::unwrap_or_default)
                    .map_err(Into::into)
            };
        let before = declarations(
            design
                .baseline
                .get(original_path)
                .map(|file| file.text.as_str()),
        )?;
        let after = declarations(parsed.proposed.get(&file.file).map(String::as_str))?;
        let line_width = before
            .iter()
            .chain(after.iter())
            .map(|function| function.line)
            .max()
            .unwrap_or(0)
            .to_string()
            .len()
            .max(3);
        for (case_index, case) in file.cases.iter().enumerate() {
            let case_start = block.len();
            let case_id = format!("{id}:{}", crate::digest(case.name.as_bytes()));
            let change = match case.change {
                crate::PlanTestChange::New => forge_diff_view::presentation::RowChange::Added,
                crate::PlanTestChange::Modified => {
                    forge_diff_view::presentation::RowChange::Modified
                }
                crate::PlanTestChange::Removed => forge_diff_view::presentation::RowChange::Removed,
                crate::PlanTestChange::Reused => forge_diff_view::presentation::RowChange::Context,
            };
            let name = if file.file.ends_with(".rs") {
                case.name.rsplit("::").next().unwrap()
            } else {
                &case.name
            };
            let lines = [
                (case.change != crate::PlanTestChange::New)
                    .then(|| crate::test_selection::declaration_line(before.ordered(), &case.name))
                    .flatten(),
                (case.change != crate::PlanTestChange::Removed)
                    .then(|| crate::test_selection::declaration_line(after.ordered(), &case.name))
                    .flatten(),
            ];
            let mut heading =
                presenter.summary(BlockId(case_id.clone()), name, change, lines, line_width)?;
            heading
                .metadata
                .visible_decoration
                .push(forge_buffer::block::Decoration {
                    range: forge_buffer::block::TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: 0,
                            column: name.len(),
                        },
                    },
                    capture: "@function".into(),
                    priority: 100,
                });
            block.push(heading);
            for (line_index, line) in case.description.lines().enumerate() {
                let mut description = presenter.summary(
                    BlockId(format!("{case_id}:description:{line_index}")),
                    &format!("  {line}"),
                    change,
                    [None, None],
                    line_width,
                )?;
                description
                    .metadata
                    .visible_decoration
                    .push(forge_buffer::block::Decoration {
                        range: forge_buffer::block::TextRange {
                            start: TextPosition { row: 0, column: 0 },
                            end: TextPosition {
                                row: 0,
                                column: description.text.row(0).unwrap().len(),
                            },
                        },
                        capture: "ForgeMuted".into(),
                        priority: 100,
                    });
                block.push(description);
            }
            for line in case_start + 1..=block.len() {
                anchors.push(PlanNavigationAnchor {
                    columns: None,
                    line: line as u32,
                    target: PlanReviewTarget::TestCase {
                        path: file.file.clone(),
                        name: case.name.clone(),
                    },
                    json_path: format!("/design/document/tests/{file_index}/cases/{case_index}"),
                    path: Some(file.file.clone()),
                    label: format!("{}: {}", file.file, case.name),
                });
            }
        }
        fold(&mut block, start, &id, FILE_FOLD)?;
    }
    if only_file.is_none() {
        fold(&mut block, 0, "plan:section:tests", FoldPolicy::default())?;
    }
    Ok((block, anchors))
}

/// Classify a planned test file for its review heading.
///
/// A file with no baseline is new even when the plan describes its tests without proposing
/// its source, because nothing exists for the plan to modify.
fn test_file_change(
    has_baseline: bool,
    has_proposal: bool,
    cases: &[crate::test_selection::PlanTestCase],
) -> FileChange {
    if !has_baseline {
        FileChange::Added
    } else if !has_proposal {
        FileChange::Deleted
    } else if cases
        .iter()
        .all(|case| case.change == crate::PlanTestChange::Reused)
    {
        FileChange::Unchanged
    } else {
        FileChange::Modified
    }
}

fn test_section_heading(
    design: &crate::DeclarationDesign,
    inspection: bool,
) -> Result<(Vec<BufferBlock>, Vec<PlanNavigationAnchor>)> {
    let mut heading = vec![
        TextChunk {
            text: " Tests ".into(),
            capture: "ForgeMarkdownH1".into(),
        },
        TextChunk {
            text: "· ".into(),
            capture: "ForgeMuted".into(),
        },
    ];
    heading.extend(crate::test_summary::summary(&design.document.tests));
    heading.push(TextChunk {
        text: " ".into(),
        capture: "ForgeText".into(),
    });
    let mut block = vec![forge_diff_view::blocks::header(
        BlockId("plan:section:tests".into()),
        heading,
        0,
    )?];
    let mut anchors = vec![PlanNavigationAnchor {
        columns: None,
        line: 1,
        target: PlanReviewTarget::Section {
            section: crate::PlanSection::Tests,
        },
        json_path: "/design/document/tests".into(),
        path: None,
        label: "Tests".into(),
    }];
    block.push(BufferBlock {
        id: BlockId("plan:section:tests:spacing".into()),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    });
    if let Some(report) = &design.submission_warnings
        && !report.warnings().is_empty()
    {
        let warning_start = block.len();
        let matches = report.matches_plan(design)?;
        block.push(BufferBlock {
            id: BlockId("plan:tests:warnings:status".into()),
            // Decisions compare the canonical Markdown with its saved artifact.
            // The editor can label the observations without changing those bytes.
            text: BufferText::from_rows([match (inspection, matches) {
                (true, true) => "Warnings recorded at plan submission",
                (true, false) => "Warnings from a previous submission",
                (false, true) => "Submission warnings — captured observations; live inputs not revalidated",
                (false, false) => "Stale submission warnings — authored tests or reviewer choices changed; resubmit to replace them",
            }])?,
            metadata: BlockMetadata::default(),
        });
        for (index, warning) in report.warnings().iter().enumerate() {
            let location = if matches {
                format!("docs/tests.md:{}", warning.line)
            } else {
                "previous submission".into()
            };
            block.push(BufferBlock {
                id: BlockId(format!("plan:tests:warnings:{index}")),
                text: BufferText::from_rows([format!(
                    "{location}: warning: {}",
                    warning
                        .message
                        .lines()
                        .collect::<Vec<_>>()
                        .join(" ")
                        .replace('\0', "�")
                )])?,
                metadata: BlockMetadata::default(),
            });
        }
        for line in warning_start + 1..=block.len() {
            anchors.push(PlanNavigationAnchor {
                columns: None,
                line: u32::try_from(line)?,
                target: PlanReviewTarget::Section {
                    section: crate::PlanSection::Tests,
                },
                json_path: "/design/submission_warnings".into(),
                path: None,
                label: "Submission warning".into(),
            });
        }
    }
    Ok((block, anchors))
}

#[cfg(test)]
mod tests;
