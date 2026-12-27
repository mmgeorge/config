use std::collections::HashMap;

use forge_buffer::block::{BlockAnchor, TextPosition};
use forge_buffer::identity::TargetId;
use forge_syntax::source::SourceSide;

use crate::PlanNavigationAnchor;
use crate::error::{Context, Result, ensure};

use super::source_rows;
use super::{
    ReadOnlyPlanReview, ReferenceJump, ReferenceList, ReviewAction, ReviewPatch, ReviewResponse,
    SymbolChoice,
};

/// List references to the selected symbol in the saved review.
pub(super) fn references(
    review: &mut ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<ReviewResponse> {
    let baseline = matches!(&anchor.target, crate::PlanReviewTarget::Declaration { side, .. } if side == "baseline");
    let index = crate::reference_index::cached(
        &mut review.reference,
        &review.source.document,
        &review.source.workspace,
        baseline,
    )?;
    let mut selected_anchor = anchor.clone();
    let saved_column = if let crate::PlanReviewTarget::Declaration {
        path,
        side,
        line,
        column: saved,
    } = &anchor.target
    {
        let design = &review.source.document.design;
        let text = if side == "baseline" {
            design.baseline.get(path).map(|file| &file.text)
        } else {
            design.parsed()?.proposed.get(path)
        }
        .context("declaration file is unavailable")?;
        let position = forge_syntax::syntax::DeclarationOverview::token_position(
            path,
            text,
            forge_syntax::syntax::DeclarationPosition {
                line: *line,
                column: saved.unwrap_or(0),
            },
            row,
            column,
        )?;
        if let crate::PlanReviewTarget::Declaration { line, .. } = &mut selected_anchor.target {
            *line = position.line;
        }
        position.column
    } else {
        column as u32
    };
    let Some(symbol) = index.selected(&selected_anchor, saved_column) else {
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Message("The selected symbol has no resolved plan identity.".into()),
        )));
    };
    let occurrences = index
        .occurrence
        .iter()
        .filter(|reference| {
            reference.symbol == symbol
                && !(reference.kind == "import" && reference.path.ends_with(".rs"))
        })
        .collect::<Vec<_>>();
    if occurrences.is_empty() {
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Message("No references in this plan snapshot.".into()),
        )));
    }
    let side = if baseline { SourceSide::Old } else { SourceSide::New };
    let entries = crate::reference_context::ReferenceEntry::collect(&review.source, side, occurrences)?;
    Ok(ReviewResponse::ReferenceList(Box::new(ReferenceList {
        references: entries,
        revision: review.document.revision(),
    })))
}

/// Reveal and jump to a reference already indexed for the review.
pub(super) fn reveal_reference(
    review: &mut ReadOnlyPlanReview,
    id: &str,
) -> Result<ReviewResponse> {
    let reference = review
        .reference
        .values()
        .flat_map(|index| &index.occurrence)
        .find(|reference| reference.id == id)
        .context("plan reference selection is unavailable")?
        .clone();
    let design = &review.source.document.design;
    let side = if reference.side == "baseline" {
        SourceSide::Old
    } else {
        SourceSide::New
    };
    let file = review
        .source
        .analysis
        .clone()
        .run(|| crate::reference_context::ReferenceFile::new(design, &reference.path, side))?;
    let display = file.position(&reference)?;
    let presentation = &file.presentation;
    let selected_row = *presentation.declaration_row
        .get(&(display.line as usize - 1))
        .context("reference has no declaration row")?;
    let saved = presentation.declaration.source[selected_row]
        .context("reference has no saved coordinate")?;
    let locate = |blocks: &[forge_buffer::block::BufferBlock],
                  targets: &HashMap<TargetId, PlanNavigationAnchor>| {
        blocks.iter().enumerate().find_map(|(index, block)| {
            block.metadata.target.iter().find_map(|range| {
                let anchor = targets.get(&range.id)?;
                let selected = matches!(
                    &anchor.target,
                    crate::PlanReviewTarget::Declaration { path, side, line, column }
                        if path == &reference.path
                            && side == &reference.side
                            && *line == saved.line
                            && *column == Some(saved.column)
                );
                let row = range.range.start.row;
                let text = block.text.row(row)?;
                (selected && text.get(display.column as usize..).is_some_and(|tail| !tail.is_empty())).then(|| {
                    (
                        index,
                        forge_buffer::block::BlockAnchor {
                            block: block.id.clone(),
                            position: TextPosition {
                                row,
                                column: display.column as usize,
                            },
                        },
                    )
                })
            })
        })
    };
    if let Some((_, jump)) = locate(&review.document.snapshot().block, &review.target) {
        return Ok(ReviewResponse::ReviewAction(Box::new(ReviewAction::Jump(
            jump,
        ))));
    }
    reveal_target(
        review,
        &reference.path,
        &reference.side,
        selected_row,
        locate,
    )
}

fn reveal_target(
    review: &mut ReadOnlyPlanReview,
    path: &str,
    side: &str,
    selected_row: usize,
    locate: impl Fn(
        &[forge_buffer::block::BufferBlock],
        &HashMap<TargetId, PlanNavigationAnchor>,
    ) -> Option<(usize, forge_buffer::block::BlockAnchor)>,
) -> Result<ReviewResponse> {
    let previous_revealed = review.source.revealed.clone();
    let previous_collapse = review.source.collapse.clone();
    review
        .source
        .revealed
        .retain(|(revealed_path, _, _)| revealed_path != path);
    review
        .source
        .revealed
        .insert((path.to_owned(), side.to_owned(), selected_row as u32));
    let redraw = (|| -> Result<_> {
        let (mut blocks, mut targets) = review.source.analysis.clone().run(|| {
            crate::design_review::render_blocks(
                &review.source.document,
                &review.width,
                &review.source.syntax,
                review.source.files.as_ref(),
                crate::design_review::ReviewSelection {
                    filter: review.source.filter,
                    revealed: &review.source.revealed,
                    body: None,
                },
            )
        })?;
        let (selected, jump) =
            locate(&blocks, &targets).context("reference no longer has a display occurrence")?;
        let endpoint: HashMap<_, _> = blocks
            .iter()
            .enumerate()
            .map(|(index, block)| (block.id.clone(), index))
            .collect();
        for (index, block) in blocks.iter_mut().enumerate() {
            for fold in &mut block.metadata.fold {
                let end = endpoint[&fold.end.block] + usize::from(fold.end.position.row > 0);
                if index <= selected && selected < end {
                    review.source.collapse.insert(fold.id.clone(), false);
                    fold.closed = false;
                }
            }
        }
        let mut blocks = forge_buffer::collapse::apply(blocks, &review.source.collapse)?;
        crate::review_blocks::group_changes(&mut blocks, &targets, &review.source.viewed_files)?;
        let visible: std::collections::HashSet<_> = blocks
            .iter()
            .flat_map(|block| &block.metadata.target)
            .map(|range| range.id.clone())
            .collect();
        targets.retain(|id, _| visible.contains(id));
        ensure!(
            blocks.iter().any(|block| block.id == jump.block),
            "reference destination remains collapsed"
        );
        let patch = review
            .document
            .splice(0..review.document.block_count(), blocks)?;
        Ok((patch, targets, jump))
    })();
    if redraw.is_err() {
        review.source.revealed = previous_revealed;
        review.source.collapse = previous_collapse;
    }
    let (patch, targets, jump) = redraw?;
    review.target = targets;
    let source_edit = source_rows::changes(review);
    let demand_file = crate::review_blocks::change_file(&jump.block)
        .filter(|file| {
            review
                .source
                .files
                .as_ref()
                .is_some_and(|inventory| !inventory.loaded.contains(*file))
        })
        .map(str::to_owned);
    Ok(ReviewResponse::ReferenceJump(Box::new(ReferenceJump {
        change: ReviewPatch {
            patch,
            source_edit,
            annotation: review.annotation.annotation().to_vec(),
            jump: Some(jump),
        },
        demand_file,
    })))
}

/// Describe the selected entity or resolve the requested navigation action.
pub(super) fn describe(
    review: &mut ReadOnlyPlanReview,
    anchor: PlanNavigationAnchor,
    action: &str,
    row: &str,
    column: usize,
) -> Result<ReviewResponse> {
    use crate::PlanReviewTarget;
    if let PlanReviewTarget::MarkdownLink { destination } = &anchor.target {
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::MarkdownLink(destination.to_owned()),
        )));
    }
    if let PlanReviewTarget::InlineSymbol { name } = &anchor.target {
        let design = &review.source.document.design;
        let symbols =
            crate::review_symbols::NarrativeSymbols::new(design, &review.source.workspace)?;
        let matching = symbols.matching(name);
        if action == "jump_entity" || action == "open" || action.starts_with("jump_symbol:") {
            if matching.len() == 1 {
                return declaration_destination(
                    review,
                    "proposed",
                    matching[0].destination.clone(),
                );
            }
            if let Some(index) = action.strip_prefix("jump_symbol:") {
                let index = index.parse::<usize>().context("invalid symbol selection")?;
                let symbol = matching
                    .get(index)
                    .context("symbol selection is no longer available")?;
                return declaration_destination(review, "proposed", symbol.destination.clone());
            }
            if !matching.is_empty() {
                let choices = matching
                    .iter()
                    .enumerate()
                    .map(|(index, symbol)| SymbolChoice {
                        index,
                        label: format!(
                            "{}:{} — {}",
                            symbol.destination.path,
                            symbol.destination.line,
                            symbol.destination.name
                        ),
                    })
                    .collect();

                return Ok(ReviewResponse::ReviewAction(Box::new(
                    ReviewAction::SymbolChoices(choices),
                )));
            }
            if symbols.removed(name) {
                return Ok(ReviewResponse::ReviewAction(Box::new(
                    ReviewAction::Message(format!("{name} is removed by this plan")),
                )));
            }
            let excluded = design
                .baseline
                .keys()
                .chain(design.parsed()?.proposed.keys())
                .map(|path| review.source.workspace.join(path))
                .collect::<Vec<_>>();
            return Ok(ReviewResponse::ReviewAction(Box::new(
                ReviewAction::WorkspaceSymbol {
                    name: name.to_owned(),
                    workspace: review.source.workspace.clone(),
                    excluded,
                },
            )));
        }
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Message("Use go to definition on this inline reference".into()),
        )));
    }
    let design = &review.source.document.design;
    ensure!(
        matches!(action, "jump_entity" | "open"),
        "this design action is unavailable"
    );
    if let PlanReviewTarget::File { path } = &anchor.target {
        let source = review.source.workspace.join(path);
        if design.baseline.contains_key(path) && !source.is_file() {
            return Ok(ReviewResponse::ReviewAction(Box::new(
                ReviewAction::Message(format!("Workspace file is no longer available: {path}")),
            )));
        }
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Source {
                path: source.to_path_buf(),
                line: 1,
                column: 0,
            },
        )));
    }
    jump_declaration(review, &anchor, row, column)
}

/// Locate a saved declaration in matching workspace source.
pub(super) fn workspace_definition(
    review: &ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<Option<crate::WorkspaceDefinition>> {
    use forge_syntax::syntax::{DeclarationOverview, DeclarationPosition};
    let design = &review.source.document.design;
    let crate::PlanReviewTarget::Declaration {
        path,
        side,
        line,
        column: saved_column,
    } = &anchor.target
    else {
        return Ok(None);
    };
    let Some(baseline) = design.baseline.get(path) else {
        return Ok(None);
    };
    let Some(source) = review
        .source
        .storage
        .workspace_source(&review.source.workspace, path)?
    else {
        return Ok(None);
    };
    if crate::digest(source.as_bytes()) != baseline.source_digest {
        return Ok(None);
    }
    let saved = if side == "baseline" {
        &baseline.text
    } else {
        let Some(saved) = design.parsed()?.proposed.get(path) else {
            return Ok(None);
        };
        saved
    };
    let position = DeclarationOverview::token_position(
        path,
        saved,
        DeclarationPosition {
            line: *line,
            column: saved_column.unwrap_or(0),
        },
        row,
        column,
    )?;
    if crate::workspace_definition::map_position(path, saved, &baseline.text, position)?.is_none() {
        return Ok(None);
    }
    let position = crate::workspace_definition::map_position(path, saved, &source, position)?;
    Ok(position.map(|position| crate::WorkspaceDefinition {
        path: review
            .source
            .workspace
            .join(path)
            .to_string_lossy()
            .into_owned(),
        digest: baseline.source_digest.clone(),
        line: position.line,
        column: position.column,
        language: DeclarationOverview::language_id(path).into(),
    }))
}

fn jump_declaration(
    review: &mut ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<ReviewResponse> {
    use crate::PlanReviewTarget;
    use crate::declaration::DeclarationResolution;

    let (side, resolution) = match &anchor.target {
        PlanReviewTarget::Behavior {
            path,
            side,
            owner,
            offset,
        } => (
            side,
            resolve_behavior(review, path, side, owner, *offset, row, column)?,
        ),
        PlanReviewTarget::Declaration {
            path,
            side,
            line,
            column: saved_column,
        } => {
            if let Some(source) = workspace_definition(review, anchor, row, column)? {
                return Ok(ReviewResponse::ReviewAction(Box::new(
                    ReviewAction::WorkspaceDefinition(source),
                )));
            }
            let saved = forge_syntax::syntax::DeclarationPosition {
                line: *line,
                column: saved_column.unwrap_or(0),
            };
            (
                side,
                resolve_declaration(review, path, side, saved, row, column)?,
            )
        }
        _ => crate::error::bail!("select a declaration type or import"),
    };
    let message = match resolution {
        DeclarationResolution::Resolved { destination } => {
            return declaration_destination(review, side, destination);
        }
        DeclarationResolution::Intrinsic => {
            "This is a language intrinsic with no source declaration.".into()
        }
        DeclarationResolution::Invalid { reason }
        | DeclarationResolution::Ambiguous { reason }
        | DeclarationResolution::Unverified { reason } => reason,
    };
    Ok(ReviewResponse::ReviewAction(Box::new(
        ReviewAction::Message(message),
    )))
}

/// Resolve the identifier selected in a pseudocode row, including rows a Change removes.
fn resolve_behavior(
    review: &ReadOnlyPlanReview,
    path: &str,
    side: &str,
    owner: &str,
    offset: u32,
    row: &str,
    column: usize,
) -> Result<crate::declaration::DeclarationResolution> {
    use crate::calls::AlgorithmTarget;
    use crate::declaration::{DeclarationDestination, DeclarationResolution};

    let parsed = review.source.document.design.parsed()?;
    let declarations = parsed
        .proposed
        .get(path)
        .context("Behavior declarations are unavailable")?;
    let body = parsed
        .proposed_calls
        .get(path)
        .into_iter()
        .flatten()
        .find(|body| body.owner == owner)
        .context("Behavior callable is unavailable")?;
    let target = crate::calls::algorithm_reference(path, declarations, body, offset, row, column);
    Ok(match target {
        Ok(Some(AlgorithmTarget::Binding { name, position })) => DeclarationResolution::Resolved {
            destination: DeclarationDestination {
                path: review
                    .source
                    .workspace
                    .join(path)
                    .to_string_lossy()
                    .into_owned(),
                line: position.line,
                column: position.column,
                proposed: true,
                name,
                module_file: false,
            },
        },
        Ok(Some(AlgorithmTarget::Reference { name, kind })) => {
            declaration_resolver(review, side)?.behavior_reference(path, owner, &name, kind)
        }
        Ok(None) => DeclarationResolution::Unverified {
            reason: "Select a parsed identifier in the behavior block.".into(),
        },
        Err(error) => DeclarationResolution::Unverified {
            reason: error.to_string(),
        },
    })
}

/// Resolve the token selected in a displayed declaration row.
fn resolve_declaration(
    review: &ReadOnlyPlanReview,
    path: &str,
    side: &str,
    saved: forge_syntax::syntax::DeclarationPosition,
    row: &str,
    column: usize,
) -> Result<crate::declaration::DeclarationResolution> {
    let design = &review.source.document.design;
    let text = if side == "baseline" {
        design.baseline.get(path).map(|file| &file.text)
    } else {
        design.parsed()?.proposed.get(path)
    }
    .context("declaration snapshot is unavailable")?;
    let position =
        forge_syntax::syntax::DeclarationOverview::token_position(path, text, saved, row, column)?;
    Ok(declaration_resolver(review, side)?.at(path, position.line, position.column))
}

/// Build a resolver for one saved side. The analysis cache shares it between jumps.
fn declaration_resolver(
    review: &ReadOnlyPlanReview,
    side: &str,
) -> Result<crate::declaration::DeclarationResolver> {
    let source = &review.source;
    Ok(source.analysis.clone().run(|| {
        crate::declaration::DeclarationResolver::planned(
            &source.workspace,
            &source.document.design,
            side == "baseline",
        )
    })?)
}

/// Reveal a declaration from the saved plan or jump to a workspace source location.
pub(super) fn declaration_destination(
    review: &mut ReadOnlyPlanReview,
    side: &str,
    destination: crate::declaration::DeclarationDestination,
) -> Result<ReviewResponse> {
    let design = &review.source.document.design;
    if destination.module_file {
        let relative = std::path::Path::new(&destination.path)
            .strip_prefix(&review.source.workspace)
            .ok()
            .map(|path| path.to_string_lossy().replace('\\', "/"));
        if let Some(relative) = &relative {
            for block in review
                .document
                .blocks(review.document.revision(), 0..review.document.block_count())?
            {
                if block.metadata.target.iter().any(|target| review.target.get(&target.id).is_some_and(|anchor| matches!(&anchor.target, crate::PlanReviewTarget::File { path } if path == relative))) {
                    return Ok(ReviewResponse::ReviewAction(Box::new(ReviewAction::Jump(
                        BlockAnchor {
                            block: block.id.clone(),
                            position: TextPosition { row: 0, column: 0 },
                        },
                    ))));
                }
            }
            let captured = if side == "baseline" {
                design.baseline.contains_key(relative)
            } else {
                design.parsed()?.proposed.contains_key(relative)
            };
            if captured {
                return reveal_target(review, relative, side, 0, |blocks, targets| {
                    blocks.iter().enumerate().find_map(|(index, block)| {
                        block.metadata.target.iter().any(|range| targets.get(&range.id).is_some_and(|anchor|
                            matches!(&anchor.target, crate::PlanReviewTarget::File { path } if path == relative)))
                            .then(|| (index, forge_buffer::block::BlockAnchor {
                                block: block.id.clone(), position: TextPosition { row: 0, column: 0 },
                            }))
                    })
                });
            }
        }
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Source {
                path: std::path::PathBuf::from(&destination.path),
                line: 1,
                column: 0,
            },
        )));
    }
    if !destination.proposed && side != "baseline" {
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Source {
                path: std::path::PathBuf::from(&destination.path),
                line: destination.line,
                column: destination.column,
            },
        )));
    }
    let relative = std::path::Path::new(&destination.path)
        .strip_prefix(&review.source.workspace)
        .ok()
        .map(|path| path.to_string_lossy().replace('\\', "/"));
    if let Some(relative) = relative {
        let text = if side == "baseline" {
            design.baseline.get(&relative).map(|file| &file.text)
        } else {
            design.parsed()?.proposed.get(&relative)
        };
        let Some(text) = text else {
            crate::error::ensure!(
                !destination.proposed,
                "resolved declaration snapshot is unavailable"
            );
            return Ok(ReviewResponse::ReviewAction(Box::new(
                ReviewAction::Source {
                    path: std::path::PathBuf::from(&destination.path),
                    line: destination.line,
                    column: destination.column,
                },
            )));
        };
        let presentation = forge_syntax::syntax::DeclarationOverview::present(&relative, text)?;
        let display_position = forge_syntax::syntax::DeclarationOverview::display_position(
            &relative,
            text,
            forge_syntax::syntax::DeclarationPosition {
                line: destination.line,
                column: destination.column,
            },
        )?;
        let row_anchor = presentation.source[(display_position.line - 1) as usize];
        for block in review
            .document
            .blocks(review.document.revision(), 0..review.document.block_count())?
        {
            for target in &block.metadata.target {
                let Some(anchor) = review.target.get(&target.id) else {
                    continue;
                };
                if matches!(&anchor.target, crate::PlanReviewTarget::Declaration { path, side: target_side, line, column } if path == &relative && target_side == side && row_anchor.is_some_and(|position| position.line == *line && Some(position.column) == *column))
                    && let Some(column) = block
                        .text
                        .row(0)
                        .filter(|row| {
                            row.get(display_position.column as usize..)
                                .is_some_and(|rest| rest.starts_with(&destination.name))
                        })
                        .map(|_| display_position.column)
                {
                    return Ok(ReviewResponse::ReviewAction(Box::new(ReviewAction::Jump(
                        BlockAnchor {
                            block: block.id.clone(),
                            position: TextPosition {
                                row: 0,
                                column: column as usize,
                            },
                        },
                    ))));
                }
            }
        }
        let source_side = if side == "baseline" {
            SourceSide::Old
        } else {
            SourceSide::New
        };
        let combined = review
            .source
            .analysis
            .clone()
            .run(|| design.declaration(&relative, source_side))?
            .context("resolved declaration snapshot is unavailable")?;
        let selected_row = *combined
            .declaration_row
            .get(&(display_position.line as usize - 1))
            .context("definition has no captured display row")?;
        let column = display_position.column as usize;
        return reveal_target(review, &relative, side, selected_row, |blocks, targets| {
            blocks.iter().enumerate().find_map(|(index, block)| {
                block.metadata.target.iter().find_map(|range| {
                    let anchor = targets.get(&range.id)?;
                    let selected = matches!(&anchor.target,
                        crate::PlanReviewTarget::Declaration { path, side: target_side, line, column: saved_column }
                            if path == &relative && target_side == side
                            && row_anchor.is_some_and(|position| position.line == *line && Some(position.column) == *saved_column));
                    (selected && block.text.row(0).and_then(|row| row.get(column..)).is_some_and(|rest| rest.starts_with(&destination.name)))
                        .then(|| (index, forge_buffer::block::BlockAnchor {
                            block: block.id.clone(), position: TextPosition { row: 0, column },
                        }))
                })
            })
        });
    }
    Ok(ReviewResponse::ReviewAction(Box::new(
        ReviewAction::Source {
            path: std::path::PathBuf::from(&destination.path),
            line: destination.line,
            column: destination.column,
        },
    )))
}
