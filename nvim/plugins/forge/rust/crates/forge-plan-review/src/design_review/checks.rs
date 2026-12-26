use forge_buffer::block::{BlockMetadata, BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::check_display::{FILE_LABEL, file_bullet, file_bullet_width, path_text};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_checks::{
    ConfigSnapshot,
    explicit::{CaseAddress, Definition, Invocation, Selector},
};
use forge_diff_view::presentation::FoldPolicy;

use crate::error::{Context, Result};
use crate::{PlanNavigationAnchor, PlanReviewTarget};

use super::{fold, section_header};

/// Append Harness's automated check summary after the planned tests.
pub(super) fn append_checks(
    overview: &mut Vec<BufferBlock>,
    section_anchor: &mut Vec<PlanNavigationAnchor>,
    design: &crate::DeclarationDesign,
) -> Result<()> {
    let start = overview.len();
    overview.push(section_header(
        BlockId("plan:section:checks".into()),
        "Checks",
    )?);
    overview.push(BufferBlock {
        id: BlockId("plan:section:checks:spacing".into()),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    });
    let lines = saved_checks(design)?;
    let check_ids = design
        .check_preview
        .iter()
        .map(|preview| &preview.id)
        .collect::<Vec<_>>();
    for (index, row) in lines.into_iter().enumerate() {
        overview.push(row);
        if design.check_preview_current()?
            && let Some(id) = index.checked_sub(2).and_then(|index| check_ids.get(index))
        {
            section_anchor.push(PlanNavigationAnchor {
                line: overview.len() as u32,
                target: PlanReviewTarget::Check { id: (*id).clone() },
                json_path: "/design/document/checks".into(),
                path: None,
                label: format!("Check: {id}"),
            });
        }
    }
    fold(
        overview,
        start,
        "plan:section:checks",
        FoldPolicy::default(),
    )?;
    overview.push(BufferBlock {
        id: BlockId("plan:section:checks:separator".into()),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    });
    Ok(())
}

/// Render the check selection table at the current review width.
pub(super) fn review_checks(
    design: &crate::DeclarationDesign,
    width: &WidthProfile,
) -> Result<Vec<BufferBlock>> {
    let snapshot = design.check_configuration.as_ref();
    let mut table = vec![CheckSummaryRow {
        stage: "Stage",
        name: "Name",
        selection: "Select".into(),
        files: &[],
    }];
    if design.check_preview_current()? {
        for (index, preview) in design.check_preview.iter().enumerate() {
            let invocation = design
                .document
                .check_invocations
                .get(index)
                .filter(|invocation| invocation.check == preview.id)
                .context("planned check preview has no matching invocation")?;
            let (selection, files) = match &invocation.select {
                Selector::All => ("All".into(), &[][..]),
                Selector::File(files) => (FILE_LABEL.into(), files.values()),
                Selector::Package { package } => (format!("Package · {package}"), &[][..]),
                Selector::Filter(filters) => {
                    (format!("Filter · {}", filters.values().join(", ")), &[][..])
                }
                Selector::Case(CaseAddress::Ids { ids }) => {
                    (format!("Case · {}", ids.join(", ")), &[][..])
                }
                Selector::Case(CaseAddress::InFile { path, name }) => {
                    (format!("Case · {name}"), std::slice::from_ref(path))
                }
            };
            table.push(CheckSummaryRow {
                stage: stage_label(preview.category),
                name: &preview.id,
                selection,
                files,
            });
        }
    } else if let Some(snapshot) = snapshot.filter(|snapshot| !snapshot.definitions.is_empty()) {
        for check in in_stage_order(snapshot) {
            table.push(CheckSummaryRow {
                stage: stage_label(check.category()),
                name: check.name(),
                selection: "All".into(),
                files: &[],
            });
        }
    } else {
        return saved_checks(design);
    }
    render_check_summary(&table, width)
}

/// List configured checks by stage, then by name.
fn in_stage_order(snapshot: &ConfigSnapshot) -> Vec<&Definition> {
    let mut checks = snapshot.definitions.iter().collect::<Vec<_>>();
    checks.sort_by_key(|check| (check.category().priority(), check.name()));
    checks
}

fn stage_label(category: forge_checks::CheckCategory) -> &'static str {
    use forge_checks::CheckCategory::*;
    match category {
        Format => "Format",
        Lint => "Lint",
        TypeCheck => "Typecheck",
        Test => "Test",
        Build => "Build",
        Custom => "Custom",
    }
}

struct CheckSummaryRow<'a> {
    stage: &'static str,
    name: &'a str,
    selection: String,
    files: &'a [String],
}

impl CheckSummaryRow<'_> {
    fn cells(&self) -> impl Iterator<Item = (usize, &str)> {
        [self.stage, self.name, &self.selection]
            .into_iter()
            .enumerate()
    }
}

fn render_check_summary(
    table: &[CheckSummaryRow<'_>],
    width: &WidthProfile,
) -> Result<Vec<BufferBlock>> {
    let layout = LayoutWidth::from(width);
    let separator = " │ ";
    let separators = 2 * layout.cells(separator, 0)?;
    let mut widths = [0; 3];
    for row in table {
        for (column, text) in row.cells() {
            widths[column] = widths[column].max(layout.cells(&path_text(text), 0)?);
        }
        for path in row.files {
            widths[2] = widths[2].max(file_bullet_width(layout, path)?);
        }
    }
    let min_name = layout.cells("Name", 0)?;
    let min_select = layout.cells("Select", 0)?;
    let available = width
        .columns
        .saturating_sub(widths[0] + separators)
        .max(min_name + min_select);
    let name_budget = (available / 2)
        .max(available.saturating_sub(widths[2]))
        .clamp(min_name, available - min_select);
    widths[1] = widths[1].min(name_budget);
    widths[2] = widths[2].min(available - widths[1]);
    let profile = widths.map(|columns| WidthProfile {
        columns,
        ..width.clone()
    });

    let mut blocks = Vec::new();
    for (index, row) in table.iter().enumerate() {
        let mut cells = Vec::new();
        for (column, text) in row.cells() {
            let cell_layout = LayoutWidth::from(&profile[column]);
            let mut rows = cell_layout.wrap_plain(&path_text(text), 0)?;
            if column == 2 {
                for path in row.files {
                    rows.push(file_bullet(cell_layout, path)?);
                }
            }
            cells.push(rows);
        }
        let height = cells.iter().map(Vec::len).max().unwrap_or_default();
        let mut lines = Vec::new();
        let mut metadata = BlockMetadata::default();
        for line_index in 0..height {
            let mut line = String::new();
            for (column, rows) in cells.iter().enumerate() {
                if column != 0 {
                    line.push_str(separator);
                }
                let text = rows.get(line_index).map(String::as_str).unwrap_or_default();
                let emphasis = if index == 0 || column == 1 {
                    text
                } else if column == 2 && line_index >= rows.len() - row.files.len() {
                    text.rsplit('/')
                        .next()
                        .unwrap_or(text)
                        .trim_start_matches("  • ")
                } else {
                    ""
                };
                if !emphasis.trim().is_empty() {
                    let start = line.len() + text.len() - emphasis.len();
                    metadata.decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row: line_index,
                                column: start,
                            },
                            end: TextPosition {
                                row: line_index,
                                column: start + emphasis.trim_end().len(),
                            },
                        },
                        capture: "ForgeStatusHeader".into(),
                        priority: 100,
                    });
                }
                line.push_str(text);
                line.push_str(&" ".repeat(widths[column].saturating_sub(layout.cells(text, 0)?)));
            }
            lines.push(line.trim_end().to_owned());
        }
        blocks.push(BufferBlock {
            id: BlockId(format!("plan:configured-checks:{}", blocks.len())),
            text: BufferText::from_rows(lines)?,
            metadata,
        });
        if index == 0 {
            blocks.push(BufferBlock {
                id: BlockId("plan:configured-checks:1".into()),
                text: BufferText::from_rows([widths.map(|width| "─".repeat(width)).join("─┼─")])?,
                metadata: BlockMetadata::default(),
            });
        }
    }
    Ok(blocks)
}

/// Keep saved plan text and line indexes reproducible across editor presentation changes.
fn saved_checks(design: &crate::DeclarationDesign) -> Result<Vec<BufferBlock>> {
    let mut table = vec![["Stage", "Command", "Select"].map(str::to_owned)];
    if design.check_preview_current()? {
        for preview in &design.check_preview {
            table.push([
                stage_label(preview.category).into(),
                preview.command.clone(),
                preview.reason.clone(),
            ]);
        }
        return render_saved_check_table(table);
    }
    let message = match design.check_configuration.as_ref() {
        None => "Unconfigured · enable /checks edit on and request configuration in chat.",
        Some(snapshot) if snapshot.definitions.is_empty() => "No automated checks configured.",
        Some(snapshot) => {
            for check in in_stage_order(snapshot) {
                table.push([
                    stage_label(check.category()).into(),
                    check.template(&Invocation {
                        check: check.name().into(),
                        operation: check.default_operation(),
                        select: Selector::All,
                    })?,
                    "All".into(),
                ]);
            }
            return render_saved_check_table(table);
        }
    };
    Ok(vec![BufferBlock {
        id: BlockId("plan:configured-checks:0".into()),
        text: BufferText::from_rows([message])?,
        metadata: BlockMetadata::default(),
    }])
}

fn render_saved_check_table(table: Vec<[String; 3]>) -> Result<Vec<BufferBlock>> {
    let profile = WidthProfile::default();
    let mut widths = [0; 3];
    for row in &table {
        for (column, cell) in row.iter().enumerate() {
            for line in cell.split('\n') {
                widths[column] = widths[column].max(profile.cells(line, 0)?);
            }
        }
    }
    let mut lines = Vec::new();
    for (index, row) in table.iter().enumerate() {
        let wrapped = row
            .iter()
            .enumerate()
            .map(|(column, cell)| {
                let mut cell_profile = profile.clone();
                cell_profile.columns = widths[column];
                cell_profile.wrap_plain(cell, 0)
            })
            .collect::<Result<Vec<_>, _>>()?;
        let height = wrapped.iter().map(Vec::len).max().unwrap_or(1);
        let mut rendered = Vec::new();
        for row_index in 0..height {
            let mut line = String::new();
            for (column, rows) in wrapped.iter().enumerate() {
                if column > 0 {
                    line.push_str(" │ ");
                }
                let cell = rows.get(row_index).map(String::as_str).unwrap_or_default();
                line.push_str(cell);
                line.push_str(&" ".repeat(widths[column].saturating_sub(profile.cells(cell, 0)?)));
            }
            rendered.push(line.trim_end().to_owned());
        }
        lines.push(BufferBlock {
            id: BlockId(format!("plan:configured-checks:{}", lines.len())),
            text: BufferText::from_rows(rendered)?,
            metadata: BlockMetadata::default(),
        });
        if index == 0 {
            lines.push(BufferBlock {
                id: BlockId(format!("plan:configured-checks:{}", lines.len())),
                text: BufferText::from_rows([widths
                    .iter()
                    .map(|width| "─".repeat(*width))
                    .collect::<Vec<_>>()
                    .join("─┼─")])?,
                metadata: BlockMetadata::default(),
            });
        }
    }
    Ok(lines)
}
