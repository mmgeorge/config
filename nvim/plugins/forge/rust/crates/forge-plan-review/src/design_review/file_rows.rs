use std::collections::{HashMap, HashSet};

use forge_buffer::block::{
    BlockMetadata, BufferBlock, Decoration, TextChunk, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_diff::{DisplayRow, DisplaySource, RowCoordinates, RowKind};
use forge_diff_view::file_header::FileChange;
use forge_diff_view::presentation::{FoldPolicy, RowChange};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{
    AlgorithmDiffLineKind, DeclarationFilter, DeclarationVisibility, classify_algorithm_diff_line,
};

use crate::error::{Context, Result};
use crate::{DeclarationDesign, PlanNavigationAnchor, PlanReviewTarget};

use super::walkthrough::{WalkthroughPositions, walkthrough_positions, walkthrough_rows};
use super::{DesignReviewRows, FILE_FOLD, ReviewSelection, fold};

/// Render file headings and declaration rows in review order.
///
/// A width selects the interactive view. Without a width, keep canonical saved rows.
pub(super) fn render(
    design: &DeclarationDesign,
    width: Option<&WidthProfile>,
    syntax: &crate::review_source::ReviewSyntaxCache,
    files: Option<&crate::review_files::ReviewFiles>,
    selection: ReviewSelection<'_>,
    report: bool,
    rows: &mut DesignReviewRows,
) -> Result<()> {
    let inspection = width.is_some();
    let ReviewSelection {
        filter,
        revealed,
        body,
    } = selection;
    let DesignReviewRows {
        block,
        navigation,
        hidden,
        contextual: contextual_block,
        skipped,
        saved_line,
        walkthrough,
    } = rows;
    let parsed = design.parsed()?;
    let mut display_row = HashMap::<(String, String, usize), usize>::new();
    let mut contextual_path = HashSet::new();
    let mut visibility = HashMap::<(String, String), DeclarationVisibility>::new();
    let mut presentation =
        HashMap::<(String, String), std::sync::Arc<crate::calls::CallPresentation>>::new();
    let included: HashSet<_> = revealed.iter().map(|(path, _, _)| path.clone()).collect();
    let ordered_files =
        if let Some(body) = body {
            let heading = files.and_then(|files| files.for_path(body.path));
            vec![crate::review_file_layout::ReviewFile {
                baseline: heading
                    .map_or(body.path, |heading| &heading.before)
                    .to_owned(),
                proposed: heading
                    .map_or(body.path, |heading| &heading.after)
                    .to_owned(),
            }]
        } else if let Some(inventory) = files {
            let mut ordered: Vec<_> = inventory
                .files
                .iter()
                .map(|file| crate::review_file_layout::ReviewFile {
                    baseline: file.before.clone(),
                    proposed: file.after.clone(),
                })
                .collect();
            // A jump may introduce unchanged context. Its lines have no canonical source offset.
            let mut contextual: Vec<_> = included
                .iter()
                .filter(|path| inventory.for_path(path).is_none())
                .collect();
            contextual.sort();
            ordered.extend(contextual.into_iter().map(|path| {
                crate::review_file_layout::ReviewFile {
                    baseline: path.clone(),
                    proposed: path.clone(),
                }
            }));
            ordered
        } else {
            crate::review_file_layout::order(design, &included)?
        };
    let mut steps_by_path = HashMap::<_, Vec<_>>::new();
    for (index, step) in design.document.walkthrough.iter().enumerate() {
        steps_by_path
            .entry(step.path.as_str())
            .or_default()
            .push((index, step));
    }
    for file in ordered_files {
        let path = file.baseline;
        let destination = file.proposed;
        let steps = steps_by_path
            .get(destination.as_str())
            .map(Vec::as_slice)
            .unwrap_or_default();
        if let Some((inventory, heading)) =
            files.and_then(|inventory| Some((inventory, inventory.for_path(&destination)?)))
            && body.is_none()
            && (!inventory.loaded.contains(&heading.id)
                || (steps.is_empty() && !heading.visibility.visible(filter)))
            && !revealed
                .iter()
                .any(|(file, _, _)| file == &path || file == &destination)
        {
            let start = block.len();
            let change = if path != destination {
                FileChange::Renamed
            } else if !design.baseline.contains_key(&path) {
                FileChange::Added
            } else if !parsed.proposed.contains_key(&destination) {
                FileChange::Deleted
            } else {
                FileChange::Modified
            };
            let label = if path != destination {
                format!("{path} → {destination}")
            } else {
                destination.clone()
            };
            block.push(file_heading(
                &forge_diff_view::presentation::DiffPresenter::new(Default::default()),
                BlockId(heading.id.clone()),
                change,
                &label,
                heading.delta,
                width,
            )?);
            block.last_mut().unwrap().metadata.change_scope =
                Some(forge_buffer::change::ChangeScope {
                    file: heading.id.clone(),
                    target: forge_buffer::change::ChangeTarget::File { total: None },
                });
            navigation.anchor.push(PlanNavigationAnchor {
                columns: None,
                line: block.len() as u32,
                target: PlanReviewTarget::File {
                    path: destination.clone(),
                },
                json_path: format!("/design/proposed/{}", pointer(&destination)),
                path: Some(destination),
                label,
            });
            let deferred = BlockId(format!("{}:hunk:deferred", heading.id));
            if steps.is_empty() && !heading.visibility.visible(filter) {
                hidden.insert(BlockId(heading.id.clone()));
                hidden.insert(deferred.clone());
            }
            skipped.insert(deferred.clone(), i64::from(heading.rows) - 2);
            block.push(BufferBlock {
                id: deferred,
                text: BufferText::from_rows([""])?,
                metadata: Default::default(),
            });
            fold(block, start, &heading.id, FILE_FOLD)?;
            continue;
        }
        let loaded = files.and_then(|files| files.for_path(&destination).map(|file| (files, file)));
        let authored;
        let comparison = if let Some((files, file)) = loaded {
            files.comparison(design, file)?
        } else {
            authored = crate::review_input::FileComparison::authored(design, &path, &destination)?;
            &authored
        };
        let sides = comparison.sides.clone();
        let (walkthrough_side, walkthrough_source) = sides
            .after
            .as_deref()
            .map_or((SourceSide::Old, sides.before.as_deref()), |source| {
                (SourceSide::New, Some(source))
            });
        let (walkthrough_anchors, walkthrough_visible) = match walkthrough_source {
            Some(source) if !report => walkthrough_rows(&destination, source, steps)?,
            _ => Default::default(),
        };
        let mut walkthrough_context: Vec<_> = walkthrough_anchors
            .iter()
            .map(|anchor| (walkthrough_side, anchor.heading))
            .collect();
        walkthrough_context.sort_unstable_by_key(|&(_, row)| row);
        walkthrough_context.dedup();
        let explicitly_revealed = revealed
            .iter()
            .any(|(file, side, _)| file == &path && side == "baseline")
            || revealed
                .iter()
                .any(|(file, side, _)| file == &destination && side == "proposed");
        let reference_context = revealed
            .iter()
            .filter_map(|(file, side, line)| {
                if file == &path && side == "baseline" {
                    Some((forge_syntax::source::SourceSide::Old, *line))
                } else if file == &destination && side == "proposed" {
                    Some((forge_syntax::source::SourceSide::New, *line))
                } else {
                    None
                }
            })
            .filter_map(|(side, row)| comparison.position((side, row as usize)))
            .map(|(side, row)| (side, row as u32))
            .collect::<Vec<_>>();
        let mut diff = crate::review_diff::FileDiff::new(
            &path,
            &destination,
            comparison,
            loaded.map(|_| filter),
            &walkthrough_context,
            &reference_context,
        )?;
        let mut locations = match walkthrough_source.filter(|_| inspection) {
            Some(source) => {
                walkthrough_positions(&mut diff, walkthrough_side, source, walkthrough_anchors)
            }
            None => WalkthroughPositions::default(),
        };
        if diff.hunk.is_empty()
            && sides.before.is_some()
            && sides.after.is_some()
            && path == destination
            && steps.is_empty()
        {
            continue;
        }
        let file_visibility = match files.and_then(|inventory| inventory.for_path(&destination)) {
            Some(heading) => heading.visibility,
            None => diff.visibility(&sides)?,
        };
        if !inspection {
            navigation
                .file_visibility
                .insert(destination.clone(), file_visibility);
        }
        let hide_file = inspection
            && steps.is_empty()
            && !explicitly_revealed
            && !file_visibility.visible(filter);
        let expanded = if inspection && let Some(files) = files {
            diff.expand_context(&sides, files, filter)?
        } else {
            Default::default()
        };
        if let Some((files, heading)) = loaded {
            diff.pin(&sides, &files.pinned_positions(heading, comparison));
        }
        let crate::review_diff::ReviewSides { before, after } = sides;
        let signature_replacements = if inspection {
            crate::review_alignment::signature_replacements(comparison, &diff)?
        } else {
            HashMap::new()
        };
        if before.as_ref().map(|source| &source.declaration.text)
            == after.as_ref().map(|source| &source.declaration.text)
            && path == destination
            && explicitly_revealed
        {
            contextual_path.insert(path.clone());
        }
        if let Some(before) = before {
            if inspection {
                visibility.insert(
                    (path.clone(), "baseline".into()),
                    crate::calls::visibility(
                        &path,
                        &before,
                        if revealed
                            .iter()
                            .any(|(file, side, _)| file == &path && side == "baseline")
                        {
                            DeclarationFilter::ALL
                        } else {
                            filter
                        },
                    )?
                    .clone(),
                );
            }
            presentation.insert((path.clone(), "baseline".into()), before);
        }
        if let Some(after) = after {
            if inspection {
                visibility.insert(
                    (destination.clone(), "proposed".into()),
                    crate::calls::visibility(
                        &destination,
                        &after,
                        if revealed
                            .iter()
                            .any(|(file, side, _)| file == &destination && side == "proposed")
                        {
                            DeclarationFilter::ALL
                        } else {
                            filter
                        },
                    )?
                    .clone(),
                );
            }
            presentation.insert((destination, "proposed".into()), after);
        }
        let file = &diff;
        let hunks = &file.hunk;
        let mut declaration_rows = Vec::new();
        let mut walkthrough_targets = Vec::new();
        let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
        let start = block.len();
        let path = file
            .new_path
            .as_ref()
            .or(file.old_path.as_ref())
            .context("diff file has no path")?;
        let status = if file.old_path.is_none() {
            FileChange::Added
        } else if file.new_path.is_none() {
            FileChange::Deleted
        } else if file.old_path != file.new_path {
            FileChange::Renamed
        } else {
            FileChange::Modified
        };
        let display = if matches!(status, FileChange::Renamed) {
            format!("{} → {path}", file.old_path.as_deref().unwrap())
        } else {
            path.clone()
        };
        let identity = file.old_path.as_deref().unwrap_or(path);
        let id = format!("plan:design:file:{}", crate::digest(identity.as_bytes()));
        let delta = match files.and_then(|inventory| inventory.for_path(path)) {
            Some(heading) => heading.delta,
            None => parsed.review_delta(design, identity, path),
        };
        block.push(file_heading(
            &presenter,
            BlockId(id.clone()),
            status,
            &display,
            delta,
            width,
        )?);
        let scope = |target| {
            Some(forge_buffer::change::ChangeScope {
                file: id.clone(),
                target,
            })
        };
        block[start].metadata.change_scope = scope(diff.changes.file());
        // A file-level explanation also covers removed declarations and configuration changes.
        if inspection && report && !steps.is_empty() {
            walkthrough.after.insert(
                block[start].id.clone(),
                steps.iter().map(|(index, _)| *index).collect(),
            );
        }
        navigation.anchor.push(PlanNavigationAnchor {
            columns: None,
            line: block.len() as u32,
            target: PlanReviewTarget::File { path: path.clone() },
            json_path: format!("/design/proposed/{}", pointer(path)),
            path: Some(path.clone()),
            label: display,
        });
        for (hunk_index, hunk) in hunks.iter().enumerate() {
            let hunk_start = block.len();
            let hunk_id = format!("{id}:hunk:{hunk_index}");
            let counts = forge_diff_view::presentation::counts(&hunk.row);
            block.push(presenter.hunk(BlockId(hunk_id.clone()), counts)?);
            block[hunk_start].metadata.change_scope =
                scope(diff.changes.group(&hunk.group.raw_ids));
            let mut canonical = 0;
            for (position, row) in hunk.row.iter().enumerate() {
                let key = (hunk_index, position);
                let row_index = if let Some(suffix) = expanded.extra.get(&key) {
                    contextual_block.insert(BlockId(format!("{hunk_id}:row:{suffix}")));
                    suffix.clone()
                } else {
                    canonical += 1;
                    (canonical - 1).to_string()
                };
                let id = BlockId(format!("{hunk_id}:row:{row_index}"));
                if let Some(control) = expanded.control.get(&key) {
                    if control.remaining == 0 {
                        // Keep the original marker's saved line slot without publishing it.
                        hidden.insert(id.clone());
                    } else {
                        block.push(forge_diff_view::blocks::gap_block(
                            id,
                            control.clone(),
                            forge_diff_view::blocks::number_width(&hunk.group),
                        )?);
                        continue;
                    }
                }
                let Some(coordinate) = row.new_coordinate().or_else(|| row.old_coordinate()) else {
                    block.push(presenter.rows(
                        id,
                        std::slice::from_ref(row),
                        &hunk.group,
                        None,
                        None,
                    )?);
                    continue;
                };
                let (side, source_path) = match coordinate.side {
                    forge_syntax::source::SourceSide::Old => (
                        "baseline",
                        file.old_path
                            .as_ref()
                            .context("baseline source path is missing")?,
                    ),
                    forge_syntax::source::SourceSide::New => ("proposed", path),
                };
                let line = coordinate.line;
                let walkthrough_target = coordinate.side == walkthrough_side;
                let walkthrough_reveal = walkthrough_target && walkthrough_visible.contains(&line);
                if inspection
                    && walkthrough_target
                    && let Some(steps) = locations.steps.remove(&line)
                {
                    walkthrough
                        .after
                        .entry(id.clone())
                        .or_default()
                        .extend(steps);
                    walkthrough_targets.push(block.len());
                }
                let source = &presentation[&(source_path.clone(), side.into())];
                let syntax_row = source
                    .plain_row
                    .get(line)
                    .copied()
                    .filter(|original| source.declaration_row.get(original) == Some(&line));
                let origin = comparison.origin((coordinate.side, line));
                let (authored, authored_path, authored_side) = match origin.row.0 {
                    SourceSide::Old => (
                        comparison.authored.before.as_deref(),
                        file.old_path.as_ref(),
                        "baseline",
                    ),
                    SourceSide::New => (
                        comparison.authored.after.as_deref(),
                        file.new_path.as_ref(),
                        "proposed",
                    ),
                };
                let authored = authored.context("missing authored presentation")?;
                let authored_path = authored_path.context("missing authored path")?;
                let behavior = authored.behavior_row.get(&origin.row.1);
                if let Some((files, _)) = loaded
                    && (behavior.is_some() || !row.text.trim().is_empty())
                {
                    let address =
                        source_address(authored, origin.row.0, authored_path, origin.row.1)
                            .and_then(|key| files.saved.get(&key).copied());
                    if let Some(address) = address
                        && (syntax_row.is_some() || behavior.is_some())
                    {
                        saved_line.insert(id.clone(), address);
                    }
                    if syntax_row.is_some()
                        && row.kind() == RowKind::Context
                        && let Some(old) = row.old_coordinate()
                        && let Some(old_path) = &file.old_path
                        && let Some(before) = &comparison.authored.before
                    {
                        let original = comparison.origin((SourceSide::Old, old.line));
                        if let Some(position) = before.declaration.source[original.row.1] {
                            let text = inspection_row(row, source, line);
                            let anchor = declaration_anchor(
                                block.len() as u32 + 1,
                                old_path,
                                "baseline",
                                position,
                                &text.text,
                            );
                            if let Some(&saved) = files.saved.get(&anchor.json_path)
                                && Some(saved) != address
                            {
                                let prior = BlockId(format!("{}:baseline", id.0));
                                saved_line.insert(prior.clone(), saved);
                                let mut placeholder =
                                    presenter.row(prior, &text, &hunk.group, RowChange::Context)?;
                                conceal_line(&mut placeholder.metadata);
                                block.push(placeholder);
                                navigation.anchor.push(anchor);
                            }
                        }
                    }
                }
                if inspection && syntax_row.is_some() {
                    declaration_rows.push(block.len());
                }
                let change_line = source
                    .behavior_row
                    .get(&line)
                    .filter(|_| inspection)
                    .and_then(|behavior| behavior.change_line(&row.text))
                    .map(classify_algorithm_diff_line);
                let prefix_width = change_line.map_or(origin.prefix, |line| line.prefix_width);
                let mut display = if inspection {
                    inspection_row(row, source, line)
                } else {
                    std::borrow::Cow::Borrowed(row)
                };
                if let Some(behavior) =
                    behavior.filter(|_| change_line.is_some() && prefix_width > 0)
                {
                    display.to_mut().comparison = Default::default();
                    let (prefix, rest) = display.text.split_at(behavior.column);
                    display.to_mut().text = [prefix, &rest[prefix_width..]].concat().into();
                }
                let baseline = signature_replacements.get(&(coordinate.side, line));
                let change = if let Some(old) = baseline.filter(|_| side == "proposed") {
                    let old_path = file
                        .old_path
                        .as_ref()
                        .context("signature pair lacks baseline path")?;
                    let old_source = &presentation[&(old_path.clone(), "baseline".into())];
                    let old_line = old
                        .old_coordinate()
                        .context("signature pair lacks baseline row")?
                        .line;
                    let old = inspection_row(old, old_source, old_line);
                    let change = if old.text == display.text {
                        RowChange::Context
                    } else {
                        RowChange::Modified
                    };
                    display = std::borrow::Cow::Owned(
                        paired_signature_row(&old, display)
                            .context("signature pair lacks coordinates")?,
                    );
                    Some(change)
                } else if inspection
                    && behavior.is_some_and(|body| body.category == "Change")
                    && change_line.is_none()
                {
                    // Keep both sides of a replacement visible with the engine's token spans.
                    Some(RowChange::from(row.kind()))
                } else if let Some(change_line) = change_line {
                    Some(match (row.kind(), change_line.kind) {
                        (RowKind::Removed, _) | (_, AlgorithmDiffLineKind::Removed) => {
                            RowChange::Removed
                        }
                        (_, AlgorithmDiffLineKind::Added) => RowChange::Added,
                        (RowKind::Added, AlgorithmDiffLineKind::Invalid) => RowChange::Modified,
                        (
                            _,
                            AlgorithmDiffLineKind::Context
                            | AlgorithmDiffLineKind::Separator
                            | AlgorithmDiffLineKind::Comment
                            | AlgorithmDiffLineKind::Blank
                            | AlgorithmDiffLineKind::Invalid,
                        ) => RowChange::Context,
                    })
                } else {
                    None
                };
                if let Some(replacement) = visibility
                    .get(&(source_path.clone(), side.into()))
                    .filter(|_| !walkthrough_reveal)
                    .and_then(|visibility| visibility.replacement.get(&line))
                    .filter(|replacement| **replacement != display.text.as_str())
                {
                    apply_visibility_replacement(display.to_mut(), replacement);
                }
                let mut rendered = if let Some(change) = change {
                    presenter.row(id, &display, &hunk.group, change)?
                } else {
                    presenter.rows(id, std::slice::from_ref(&display), &hunk.group, None, None)?
                };
                let metadata = &mut rendered.metadata;
                // Preserve saved comment positions on rows omitted from the inspection view.
                let scaffold = inspection
                    && syntax_row.is_none()
                    && behavior.is_none_or(|behavior| behavior.offset == 0);
                if scaffold
                    || (row.kind() == RowKind::Removed
                        && baseline
                            .and_then(|row| row.new_coordinate())
                            .is_some_and(|proposed| {
                                visibility
                                    .get(&(path.clone(), "proposed".into()))
                                    .is_some_and(|visible| visible.rows[proposed.line])
                            }))
                {
                    conceal_line(metadata);
                }
                let row_text = display.text.as_str();
                metadata.change_scope = scope(diff.changes.row(row));
                metadata.source_anchor = Some(forge_buffer::block::SourceAnchor {
                    scope: if matches!(status, FileChange::Renamed) {
                        format!("{identity} -> {path}")
                    } else {
                        path.clone()
                    },
                    before: display
                        .old_coordinate()
                        .map(|source| source.line..source.line + 1),
                    after: display
                        .new_coordinate()
                        .map(|source| source.line..source.line + 1),
                });
                if let Some(source_row) = syntax_row
                    && let Some(handle) = syntax.declarations(coordinate.side).get(source_path)
                {
                    forge_diff_view::blocks::append_syntax_row(
                        metadata,
                        &handle.declaration,
                        source_row,
                        0,
                        row_text,
                    )?;
                }
                if let Some(behavior) = behavior.filter(|behavior| behavior.offset > 0)
                    && let Some(handle) = syntax.declarations(origin.row.0).get(authored_path)
                        .and_then(|syntax| syntax.algorithm.as_ref())
                {
                    let algorithm_start = metadata.visible_decoration.len();
                    forge_diff_view::blocks::append_syntax_fragment(
                        metadata,
                        handle,
                        forge_syntax::syntax::SyntaxPoint {
                            row: origin.row.1,
                            // Syntax uses a space-masked prefix in the authored byte positions.
                            column: prefix_width,
                        },
                        0,
                        row_text,
                    )?;
                    // Abstract operations and repository calls share identifier coloring.
                    let mut index = 0;
                    metadata.visible_decoration.retain(|decoration| {
                        index += 1;
                        index <= algorithm_start
                            || decoration.capture != "@function.call.algorithm"
                                && (behavior.category != "Change"
                                    || decoration.capture != "@error.algorithm")
                    });
                }
                if let Some(behavior) = behavior
                    && behavior.category == "Change"
                    && let Some(elision) = row_text.get(behavior.column..).map(str::trim_start)
                    && elision.starts_with("...")
                {
                    metadata.visible_decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row: 0,
                                column: row_text.len() - elision.len(),
                            },
                            end: TextPosition {
                                row: 0,
                                column: row_text.len(),
                            },
                        },
                        capture: "ForgeMuted".into(),
                        priority: 100,
                    });
                }
                if inspection
                    && !walkthrough_reveal
                    && !visibility
                        .get(&(source_path.clone(), side.into()))
                        .and_then(|visibility| visibility.rows.get(line))
                        .copied()
                        .unwrap_or(false)
                {
                    hidden.insert(BlockId(format!("{hunk_id}:row:{row_index}")));
                }
                if row.kind() == RowKind::Context
                    && let Some(old_line) = row.old_coordinate().map(|coordinate| coordinate.line)
                {
                    display_row.insert(
                        (
                            file.old_path
                                .as_ref()
                                .context("context row has no baseline file")?
                                .clone(),
                            "baseline".into(),
                            old_line,
                        ),
                        block.len(),
                    );
                }
                display_row.insert((source_path.clone(), side.into(), line), block.len());
                block.push(rendered);
                if (!inspection || syntax_row.is_some())
                    && row.kind() == RowKind::Context
                    && row
                        .old_coordinate()
                        .map(|coordinate| coordinate.line)
                        .is_some()
                {
                    let baseline_path = file
                        .old_path
                        .as_ref()
                        .context("context row has no baseline file")?;
                    if let Some(position) = presentation
                        .get(&(baseline_path.clone(), "baseline".into()))
                        .and_then(|file| {
                            row.old_coordinate()
                                .map(|coordinate| coordinate.line)
                                .and_then(|line| file.declaration.source.get(line))
                        })
                        .copied()
                        .flatten()
                    {
                        navigation.anchor.push(declaration_anchor(
                            block.len() as u32,
                            baseline_path,
                            "baseline",
                            position,
                            row_text,
                        ));
                    }
                }
                let position = presentation
                    .get(&(source_path.clone(), side.into()))
                    .and_then(|file| file.declaration.source.get(line))
                    .copied()
                    .flatten();
                if let Some(position) = position
                    && (!inspection || syntax_row.is_some())
                {
                    navigation.anchor.push(declaration_anchor(
                        block.len() as u32,
                        source_path,
                        side,
                        position,
                        row_text,
                    ));
                }
                if let Some(behavior) = behavior {
                    let side = authored_side;
                    let source_path = authored_path;
                    let (owner, offset, category) =
                        (&behavior.owner, behavior.offset, behavior.category);
                    navigation.anchor.push(PlanNavigationAnchor {
                        columns: None,
                        line: block.len() as u32,
                        target: PlanReviewTarget::Behavior {
                            path: source_path.clone(),
                            side: side.into(),
                            owner: owner.clone(),
                            offset,
                        },
                        json_path: format!(
                            "/design/{side}_calls/{}/{}/behavior/{offset}",
                            pointer(source_path),
                            pointer(owner)
                        ),
                        path: Some(source_path.clone()),
                        label: format!("{source_path}: {owner}: {category}"),
                    });
                }
            }
            fold(block, hunk_start, &hunk_id, FoldPolicy::default())?;
            if file.hunk[hunk_index].contextual {
                contextual_block.extend(block[hunk_start..].iter().map(|row| row.id.clone()));
            }
        }
        if inspection {
            crate::error::ensure!(
                locations.steps.is_empty(),
                "walkthrough declaration rows are unavailable in {path}"
            );
            declaration_folds(
                block,
                [file.old_path.as_ref(), file.new_path.as_ref()],
                &presentation,
                &display_row,
                &walkthrough_targets,
            )?;
            behavior_folds(
                block,
                [file.old_path.as_ref(), file.new_path.as_ref()],
                &presentation,
                &display_row,
                &declaration_rows,
            )?;
            let side = match walkthrough_side {
                SourceSide::Old => "baseline",
                SourceSide::New => "proposed",
            };
            let block_for = |row| -> Result<BlockId> {
                let index = display_row
                    .get(&(path.clone(), side.into(), row))
                    .context("walkthrough documentation has no displayed declaration")?;
                Ok(block[*index].id.clone())
            };
            for (doc, signature) in locations.documentation {
                walkthrough
                    .documentation
                    .entry(block_for(signature)?)
                    .or_default()
                    .push(block_for(doc)?);
            }
        }
        fold(block, start, &id, FILE_FOLD)?;
        if hide_file {
            hidden.extend(block[start..].iter().map(|row| row.id.clone()));
        }
        if let Some((_, heading)) = loaded
            && block.len() > start + 1
        {
            contextual_block.extend(block[start + 1..].iter().map(|row| row.id.clone()));
            skipped.insert(
                block.last().unwrap().id.clone(),
                i64::from(heading.rows) - 1,
            );
        }
        if contextual_path.contains(path) {
            contextual_block.extend(block[start..].iter().map(|row| row.id.clone()));
        }
    }
    Ok(())
}

fn conceal_line(metadata: &mut BlockMetadata) {
    metadata.conceal.push(forge_buffer::block::Conceal {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition { row: 1, column: 0 },
        },
        replacement: String::new(),
        line: true,
        priority: 100,
    });
}

/// Restore the original signature while retaining engine emphasis for body rows.
fn inspection_row<'row>(
    row: &'row DisplayRow,
    source: &crate::calls::CallPresentation,
    line: usize,
) -> std::borrow::Cow<'row, DisplayRow> {
    let body = source.body.get(&line);
    if body.is_none() {
        return std::borrow::Cow::Borrowed(row);
    }
    std::borrow::Cow::Owned(DisplayRow {
        group_index: row.group_index,
        text: body.map_or_else(|| row.text.clone(), |body| body.declaration.as_str().into()),
        source: row.source,
        raw_id: row.raw_id,
        comparison: Default::default(),
    })
}

fn apply_visibility_replacement(display: &mut DisplayRow, replacement: &str) {
    // Collapsed declarations keep the opening text and move the closing brace.
    // Only an identical source prefix keeps its original byte coordinates.
    let prefix = display.text.trim_end();
    let retained = if replacement.starts_with(prefix) {
        prefix.len()
    } else {
        0
    };
    display.comparison.spans.retain_mut(|span| {
        span.end = span.end.min(retained);
        span.start < span.end
    });
    if retained == 0 {
        display.comparison.inline = None;
    } else if let Some(inline) = &mut display.comparison.inline {
        inline.retain(|removed| removed.column <= retained);
    }
    display.text = replacement.into();
}

/// Paint the proposed signature with both gutters and its own changed byte ranges.
fn paired_signature_row(
    baseline: &DisplayRow,
    proposed: std::borrow::Cow<'_, DisplayRow>,
) -> Option<DisplayRow> {
    let old_line = baseline.old_coordinate()?.line;
    let new_line = proposed.new_coordinate()?.line;
    let (emphasis, emphasis_fallback) =
        match forge_diff::engine::DiffEngine::paired_emphasis(&baseline.text, &proposed.text) {
            Ok(spans) => (spans, None),
            Err(reason) => (Vec::new(), Some(reason)),
        };
    let group_index = proposed.group_index;
    let raw_id = proposed.raw_id;
    let text = match proposed {
        std::borrow::Cow::Borrowed(row) => row.text.clone(),
        std::borrow::Cow::Owned(row) => row.text,
    };
    Some(DisplayRow {
        group_index,
        text,
        source: DisplaySource::Diff(RowCoordinates::Context { old_line, new_line }),
        raw_id,
        comparison: forge_diff::LineComparison {
            whole_line_change: false,
            structural: None,
            inline: None,
            spans: emphasis,
            fallback: emphasis_fallback,
            counterpart: Some(old_line),
        },
    })
}

fn file_heading(
    presenter: &forge_diff_view::presentation::DiffPresenter,
    id: BlockId,
    change: FileChange,
    label: &str,
    delta: Option<crate::design::DeclarationDelta>,
    width: Option<&WidthProfile>,
) -> Result<BufferBlock> {
    let mut suffix = Vec::new();
    if let Some(delta) = delta {
        for (count, marker, capture) in [
            (delta.added, '+', "ForgeAddRange"),
            (delta.modified, '~', "ForgeModifyRange"),
            (delta.removed, '-', "ForgeDeleteRange"),
        ] {
            if count > 0 {
                suffix.push(TextChunk {
                    text: format!(" {marker}{count}"),
                    capture: capture.into(),
                });
            }
        }
    }
    let chunks = if let Some(width) = width {
        change.fitted_header(LayoutWidth::from(width), label, suffix)?
    } else {
        let mut chunks = change.header(label, forge_diff_view::file_header::FileSummary::None);
        chunks.extend(suffix);
        chunks
    };
    Ok(presenter.heading(id, chunks)?)
}

fn declaration_folds(
    block: &mut [BufferBlock],
    paths: [Option<&String>; 2],
    presentation: &HashMap<(String, String), std::sync::Arc<crate::calls::CallPresentation>>,
    display_row: &HashMap<(String, String, usize), usize>,
    walkthrough_targets: &[usize],
) -> Result<()> {
    let mut candidates = Vec::new();
    for (source_path, side) in [(paths[0], "baseline"), (paths[1], "proposed")] {
        let Some(source_path) = source_path else {
            continue;
        };
        let Some(source) = presentation.get(&(source_path.clone(), side.into())) else {
            continue;
        };
        for declaration in source.folds(source_path)? {
            let mapped = |line| {
                source.declaration_row.get(&line).and_then(|row| {
                    display_row
                        .get(&(source_path.clone(), side.into(), *row))
                        .copied()
                })
            };
            let (Some(opening), Some(closing)) =
                (mapped(declaration.start), mapped(declaration.end))
            else {
                continue;
            };
            if opening >= closing || !block[opening].text.wire_rows()[0].trim_end().ends_with('{') {
                continue;
            }
            candidates.push((
                opening,
                closing,
                mapped(declaration.heading)
                    .filter(|heading| *heading <= opening)
                    .unwrap_or(opening),
                declaration.collapsed_suffix.clone(),
                declaration.closed,
            ));
        }
    }
    candidates.sort_by_key(|(opening, closing, _, _, _)| (std::cmp::Reverse(*opening), *closing));
    let mut installed = Vec::new();
    for (opening, closing, heading, suffix, closed) in candidates {
        if installed.iter().any(|&(start, end)| {
            end == closing
                || (opening < start && start <= closing && closing < end)
                || (start < opening && opening <= end && end < closing)
        }) {
            continue;
        }
        let fold_id = FoldId(format!("{}:declaration", block[opening].id.0));
        forge_diff_view::presentation::DiffPresenter::declaration_fold(
            block,
            forge_diff_view::presentation::DeclarationFoldLayout {
                id: fold_id,
                heading,
                opening,
                closing,
                closed,
                summary: suffix,
            },
        )?;
        // Retain annotated declarations in the native fold model so jumps can open ancestors.
        if walkthrough_targets
            .iter()
            .any(|&target| opening <= target && target <= closing)
        {
            block[opening]
                .metadata
                .fold
                .last_mut()
                .unwrap()
                .collapsed_suffix = None;
        }
        installed.push((opening, closing));
    }
    Ok(())
}

/// Attach an open fold to the signature of each rendered behavior body.
fn behavior_folds(
    block: &mut [BufferBlock],
    paths: [Option<&String>; 2],
    presentation: &HashMap<(String, String), std::sync::Arc<crate::calls::CallPresentation>>,
    display_row: &HashMap<(String, String, usize), usize>,
    declaration_rows: &[usize],
) -> Result<()> {
    let mut folds = std::collections::BTreeMap::<usize, (usize, usize, FoldId)>::new();
    for (path, side) in [(paths[1], "proposed"), (paths[0], "baseline")] {
        let Some(path) = path else { continue };
        let Some(source) = presentation.get(&(path.clone(), side.into())) else {
            continue;
        };
        let mapped = |line| display_row.get(&(path.clone(), side.into(), line)).copied();
        for (&signature, body) in &source.body {
            let (Some(opening), Some(behavior)) =
                (mapped(signature), source.behavior_row.get(&(signature + 1)))
            else {
                continue;
            };
            // A revision can interleave old pseudocode with lines of the proposed signature.
            let next = declaration_rows.partition_point(|row| *row <= opening);
            let boundary = declaration_rows.get(next).copied().unwrap_or(block.len());
            let Some(closing) = (signature + 2..body.end)
                .rev()
                .filter_map(mapped)
                .find(|row| opening < *row && *row < boundary)
            else {
                continue;
            };
            folds
                .entry(opening)
                .and_modify(|(_, last, _)| *last = (*last).max(closing))
                .or_insert_with(|| {
                    let id = FoldId(format!(
                        "plan:calls:{}:{side}:{}",
                        crate::digest(path.as_bytes()),
                        crate::digest(behavior.owner.as_bytes())
                    ));
                    (
                        mapped(body.heading)
                            .filter(|heading| *heading <= opening)
                            .unwrap_or(opening),
                        closing,
                        id,
                    )
                });
        }
    }
    for (opening, (heading, closing, id)) in folds {
        forge_diff_view::presentation::DiffPresenter::declaration_fold(
            block,
            forge_diff_view::presentation::DeclarationFoldLayout {
                id,
                heading,
                opening,
                closing,
                closed: false,
                summary: String::new(),
            },
        )?;
    }
    Ok(())
}

/// Find the saved document address for a rendered source or behavior row.
pub(crate) fn source_address(
    source: &crate::calls::CallPresentation,
    side: SourceSide,
    path: &str,
    line: usize,
) -> Option<String> {
    let side = if side == SourceSide::New {
        "proposed"
    } else {
        "baseline"
    };
    if let Some(body) = source.behavior_row.get(&line) {
        return Some(format!(
            "/design/{side}_calls/{}/{}/behavior/{}",
            pointer(path),
            pointer(&body.owner),
            body.offset
        ));
    }
    let position = source.declaration.source.get(line).copied().flatten()?;
    Some(declaration_address(path, side, position))
}

fn declaration_anchor(
    display_line: u32,
    path: &str,
    side: &str,
    position: forge_syntax::syntax::DeclarationPosition,
    text: &str,
) -> PlanNavigationAnchor {
    PlanNavigationAnchor {
        columns: None,
        line: display_line,
        target: PlanReviewTarget::Declaration {
            path: path.into(),
            side: side.into(),
            line: position.line,
            column: Some(position.column),
        },
        json_path: declaration_address(path, side, position),
        path: Some(path.into()),
        label: format!(
            "{path} {side}:{}:{}: {text}",
            position.line, position.column
        ),
    }
}

fn declaration_address(
    path: &str,
    side: &str,
    position: forge_syntax::syntax::DeclarationPosition,
) -> String {
    format!(
        "/design/{side}/{}/lines/{}/columns/{}",
        pointer(path),
        position.line - 1,
        position.column
    )
}

fn pointer(path: &str) -> String {
    path.replace('~', "~0").replace('/', "~1")
}

#[cfg(test)]
mod tests;
