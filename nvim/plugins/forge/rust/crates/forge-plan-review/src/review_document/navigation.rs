use std::collections::HashMap;

use forge_buffer::block::{BlockAnchor, TextPosition};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{DocumentId, TargetId};
use forge_syntax::source::SourceSide;

use crate::PlanNavigationAnchor;
use crate::error::{Context, Result, ensure};

use super::source_rows;
use super::{
    EntityDescription, EntitySource, ReadOnlyPlanReview, ReferenceJump, ReferenceList, ReviewAction,
    ReviewPatch, ReviewResponse, SymbolChoice,
};

/// List references to the selected symbol in the saved review.
pub(super) fn references(
    review: &mut ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<ReviewResponse> {
    let baseline = matches!(&anchor.target, crate::PlanReviewTarget::Declaration { side, .. } | crate::PlanReviewTarget::Call { side, .. } if side == "baseline");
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
        let design = review
            .source
            .document
            .design
            .as_ref()
            .context("declaration design is unavailable")?;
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
    let context = match review.reference_context.entry(baseline) {
        std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
        std::collections::hash_map::Entry::Vacant(entry) => entry.insert(
            crate::reference_context::ReferenceContext::build(&review.source, baseline)?,
        ),
    };
    let entries = occurrences
        .into_iter()
        .map(|reference| context.entry(reference))
        .collect::<Result<Vec<_>>>()?;
    Ok(ReviewResponse::ReferenceList(Box::new(
        ReferenceList {
            references: entries,
            revision: review.document.revision(),
        },
    )))
}

/// Reveal and jump to a reference already indexed for the review.
pub(super) fn reveal_reference(review: &mut ReadOnlyPlanReview, id: &str) -> Result<ReviewResponse> {
    let reference = review
        .reference
        .values()
        .flat_map(|index| &index.occurrence)
        .find(|reference| reference.id == id)
        .context("plan reference selection is unavailable")?
        .clone();
    let locate = |blocks: &[forge_buffer::block::BufferBlock],
                  targets: &HashMap<TargetId, PlanNavigationAnchor>| {
        blocks.iter().enumerate().find_map(|(index, block)| {
            block.metadata.target.iter().find_map(|range| {
                let anchor = targets.get(&range.id)?;
                let selected = match &anchor.target {
                    crate::PlanReviewTarget::Call {
                        path,
                        side,
                        owner,
                        name,
                        kind,
                    } => {
                        reference.kind == kind.label()
                            && path == &reference.path
                            && side == &reference.side
                            && owner == &reference.owner
                            && name == &reference.name
                    }
                    crate::PlanReviewTarget::Declaration {
                        path, side, line, ..
                    } => {
                        !matches!(
                            reference.kind.as_str(),
                            "call" | "property" | "callback" | "value" | "construct"
                        ) && path == &reference.path
                            && side == &reference.side
                            && *line == reference.line
                    }
                    _ => reference
                        .anchor
                        .as_ref()
                        .is_some_and(|saved| saved.json_path == anchor.json_path),
                };
                selected.then(|| {
                    (
                        index,
                        forge_buffer::block::BlockAnchor {
                            block: block.id.clone(),
                            position: TextPosition {
                                row: range.range.start.row,
                                column: if matches!(
                                    reference.kind.as_str(),
                                    "call" | "property" | "callback" | "value" | "construct"
                                ) {
                                    block
                                        .text
                                        .row(range.range.start.row)
                                        .unwrap_or("")
                                        .find(&reference.name)
                                        .unwrap_or(0)
                                } else {
                                    reference.column as usize
                                },
                            },
                        },
                    )
                })
            })
        })
    };
    if let Some((_, jump)) = locate(&review.document.snapshot().block, &review.target) {
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::Jump(jump),
        )));
    }
    let design = review
        .source
        .document
        .design
        .as_ref()
        .context("reference has no declaration design")?;
    let side = if reference.side == "baseline" { SourceSide::Old } else { SourceSide::New };
    let presentation = review.source.analysis.clone()
        .run(|| design.declaration(&reference.path, side))?
        .context("reference file is missing")?;
    let selected_row = presentation
        .declaration
        .source
        .iter()
        .position(|position| position.is_some_and(|position| position.line == reference.line))
        .context("reference has no declaration row")?;
    reveal_target(review, &reference.path, &reference.side, selected_row, locate)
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
    review.source
        .revealed
        .retain(|(revealed_path, _, _)| revealed_path != path);
    review.source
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
        let (selected, jump) = locate(&blocks, &targets)
            .context("reference no longer has a display occurrence")?;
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
        crate::review_blocks::group_changes(
            &mut blocks,
            &targets,
            &review.source.viewed_files,
        )?;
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
            review.source
                .files
                .as_ref()
                .is_some_and(|inventory| !inventory.loaded.contains(*file))
        })
        .map(str::to_owned);
    Ok(ReviewResponse::ReferenceJump(Box::new(
        ReferenceJump {
            change: ReviewPatch {
                patch,
                source_edit,
                annotation: review.annotation.annotation().to_vec(),
                jump: Some(jump),
            },
            demand_file,
        },
    )))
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
        let design = review
            .source
            .document
            .design
            .as_ref()
            .context("declaration design is unavailable")?;
        let symbols =
            crate::review_symbols::NarrativeSymbols::new(design, &review.source.workspace)?;
        let matching = symbols.matching(name);
        if action == "jump_entity" || action == "open" || action.starts_with("jump_symbol:") {
            if matching.len() == 1 {
                return declaration_destination(review, "proposed", matching[0].destination.clone());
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
    if let Some(design) = &review.source.document.design {
        ensure!(
            matches!(action, "jump_entity" | "open"),
            "this design action is unavailable"
        );
        if let PlanReviewTarget::File { path } = &anchor.target {
            let source = review.source.workspace.join(path);
            if design.baseline.contains_key(path) && !source.is_file() {
                return Ok(ReviewResponse::ReviewAction(Box::new(
                    ReviewAction::Message(format!(
                        "Workspace file is no longer available: {path}"
                    )),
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
        return jump_declaration(review, &anchor, row, column);
    }
    let callable = match &anchor.target {
        PlanReviewTarget::FlowEdge {
            callable_name: Some(name),
            ..
        } if row
            .match_indices(name)
            .any(|(start, _)| start <= column && column < start + name.len()) =>
        {
            Some(name.as_str())
        }
        _ => None,
    };
    let cursor_entity = (action == "jump_entity")
        .then(|| {
            review.source
                .document
                .entity_changes
                .iter()
                .filter(|entity| {
                    !entity.name.is_empty()
                        && row.match_indices(&entity.name).any(|(start, name)| {
                            let end = start + name.len();
                            let identifier = |character: char| {
                                character.is_alphanumeric() || character == '_'
                            };
                            start <= column
                                && column < end
                                && !row[..start].chars().next_back().is_some_and(identifier)
                                && !row[end..].chars().next().is_some_and(identifier)
                        })
                })
                .max_by_key(|entity| entity.name.len())
        })
        .flatten();
    let entity_name =
        cursor_entity
            .map(|entity| entity.name.as_str())
            .or_else(|| match &anchor.target {
                PlanReviewTarget::Entity { name }
                | PlanReviewTarget::FileTreeEntity { name, .. } => Some(name.as_str()),
                PlanReviewTarget::EntityMember { entity, .. }
                | PlanReviewTarget::EnumVariant { entity, .. }
                | PlanReviewTarget::EnumVariantField { entity, .. }
                    if action != "jump_entity" =>
                {
                    Some(entity.as_str())
                }
                PlanReviewTarget::FlowStep { target_name, .. }
                | PlanReviewTarget::FlowEdge { target_name, .. } => Some(target_name.as_str()),
                _ => None,
            });
    let entity = entity_name.and_then(|name| {
        review.source
            .document
            .entity_changes
            .iter()
            .find(|entity| entity.name == name)
    });
    let source_path = match &anchor.target {
        PlanReviewTarget::FlowStep {
            workspace_path: Some(path),
            workspace_line,
            ..
        }
        | PlanReviewTarget::FlowEdge {
            workspace_path: Some(path),
            workspace_line,
            ..
        } => Some((path.as_str(), workspace_line.unwrap_or(1))),
        _ => anchor.path.as_deref().map(|path| (path, 1)),
    }
    .map(|(path, line)| EntitySource {
        path: review.source.workspace.join(path),
        line,
        column: 1,
    });
    let entity_anchor = entity.and_then(|entity| review.source.rendered.navigation.anchor.iter().find(|candidate| {
        if let Some(callable) = callable.filter(|_| cursor_entity.is_none()) {
            matches!(&candidate.target, PlanReviewTarget::EntityMember { entity: name, member } if name == &entity.name && member == callable)
        } else { matches!(&candidate.target, PlanReviewTarget::Entity { name } if name == &entity.name) }
    }));
    let mut jump = None;
    if let Some(entity_anchor) = entity_anchor {
        for block in review.document.snapshot().block {
            if let Some(target) = block.metadata.target.iter().find(|target| {
                review.target
                    .get(&target.id)
                    .is_some_and(|candidate| candidate.json_path == entity_anchor.json_path)
            }) {
                let mut position = target.range.start;
                if let Some(name) = entity_name
                    && let Some(column) = block.text.row(position.row).and_then(|row| {
                        row.find(callable.filter(|_| cursor_entity.is_none()).unwrap_or(name))
                    })
                {
                    position.column = column;
                }
                jump = Some(forge_buffer::block::BlockAnchor {
                    block: block.id,
                    position,
                });
                break;
            }
        }
    }
    let info = if let Some(entity) = entity.filter(|_| action == "entity_info") {
        let description = format!(
            "# {}\n\n{}\n\n```json\n{}\n```",
            entity.name,
            entity.description,
            forge_protocol::codec::to_string_pretty(entity)?
        );
        let id = format!("plan:info:{}", uuid::Uuid::new_v4());
        let rendered = forge_markdown::markdown::MarkdownRenderer::render(
            forge_buffer::identity::BlockId("info".into()),
            &description,
            &review.width,
        )?;
        Some(BufferDocument::new(DocumentId(id), vec![rendered.block])?.snapshot())
    } else {
        None
    };
    Ok(ReviewResponse::EntityDescription(Box::new(
        EntityDescription {
            anchor: anchor.clone(),
            source: source_path,
            jump,
            info,
            entity_name: entity.map(|entity| entity.name.clone()),
            rename_allowed: entity
                .is_some_and(|entity| entity.action == crate::EntityChangeAction::Add),
            version: review.source.document.version,
            rustdoc_selection: if callable.is_some() {
                "callable"
            } else {
                "receiver"
            },
        },
    )))
}

fn resolve_declaration(
    review: &mut ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<crate::declaration::DeclarationResolution> {
    if let crate::PlanReviewTarget::Call {
        path,
        side,
        owner,
        name,
        kind,
    } = &anchor.target
    {
        let baseline = side == "baseline";
        let index = crate::reference_index::cached(
            &mut review.reference,
            &review.source.document,
            &review.source.workspace,
            baseline,
        )?;
        if let Some(identity) = index.selected(anchor, column as u32)
            && let Some(destination) = index.destination(
                &review.source.document,
                &review.source.workspace,
                identity,
                baseline,
            )?
        {
            return Ok(crate::declaration::DeclarationResolution::Resolved { destination });
        }
        let resolver = review
            .source
            .resolver
            .get()
            .context("declaration resolver is unavailable")?;
        let mut resolver = resolver.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("declaration resolver lock poisoned")
        })?;
        let resolver = if side == "baseline" {
            &mut resolver.1
        } else {
            &mut resolver.0
        };
        return Ok(match kind {
            crate::CallKind::Call | crate::CallKind::Callback => {
                resolver.callable(path, owner, name)
            }
            crate::CallKind::Property => resolver.property(path, owner, name),
            crate::CallKind::Value => resolver.value(path, owner, name),
            crate::CallKind::Construct => resolver.construct(path, owner, name),
        });
    }
    let crate::PlanReviewTarget::Declaration {
        path,
        side,
        line,
        column: saved_column,
    } = &anchor.target
    else {
        crate::error::bail!("select a declaration type or import");
    };
    let design = review
        .source
        .document
        .design
        .as_ref()
        .context("declaration design is unavailable")?;
    let text = if side == "baseline" {
        design.baseline.get(path).map(|file| &file.text)
    } else {
        design.parsed()?.proposed.get(path)
    }
    .context("declaration snapshot is unavailable")?;
    let position = forge_syntax::syntax::DeclarationOverview::token_position(
        path,
        text,
        forge_syntax::syntax::DeclarationPosition {
            line: *line,
            column: saved_column.unwrap_or(0),
        },
        row,
        column,
    )?;
    let resolver = review
        .source
        .resolver
        .get()
        .context("declaration resolver is unavailable")?;
    let mut resolver = resolver.lock().map_err(|_| {
        crate::error::PlanReviewError::Poisoned("declaration resolver lock poisoned")
    })?;
    Ok(if side == "baseline" {
        resolver.1.at(path, position.line, position.column)
    } else {
        resolver.0.at(path, position.line, position.column)
    })
}

/// Locate a saved declaration in matching workspace source.
pub(super) fn workspace_definition(
    review: &ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<Option<crate::WorkspaceDefinition>> {
    use forge_syntax::syntax::{DeclarationOverview, DeclarationPosition};
    let Some(design) = &review.source.document.design else {
        return Ok(None);
    };
    let (path, side) = match &anchor.target {
        crate::PlanReviewTarget::Call { path, side, .. }
        | crate::PlanReviewTarget::Declaration { path, side, .. } => (path, side),
        _ => return Ok(None),
    };
    let source_path = if side == "baseline" {
        path
    } else {
        design
            .moved
            .iter()
            .find(|(_, destination)| *destination == path)
            .map(|(original, _)| original)
            .unwrap_or(path)
    };
    let Some(baseline) = design.baseline.get(source_path) else {
        return Ok(None);
    };
    let Some(source) = review
        .source
        .storage
        .workspace_source(&review.source.workspace, source_path)?
    else {
        return Ok(None);
    };
    if crate::digest(source.as_bytes()) != baseline.source_digest {
        return Ok(None);
    }
    let position = match &anchor.target {
        crate::PlanReviewTarget::Declaration {
            line,
            column: saved_column,
            ..
        } => {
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
            if crate::workspace_definition::map_position(path, saved, &baseline.text, position)?
                .is_none()
            {
                return Ok(None);
            }
            crate::workspace_definition::map_position(path, saved, &source, position)?
        }
        _ => None,
    };
    Ok(position.map(|position| crate::WorkspaceDefinition {
        path: review
            .source
            .workspace
            .join(source_path)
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
    let mut selected = anchor.clone();
    let algorithm = matches!(anchor.target, crate::PlanReviewTarget::Behavior { .. });
    if let crate::PlanReviewTarget::Behavior {
        path,
        side,
        owner,
        offset,
    } = &anchor.target
    {
        let design = review
            .source
            .document
            .design
            .as_ref()
            .context("declaration design is unavailable")?;
        let (declarations, bodies) = if side == "baseline" {
            (
                design.baseline.get(path).map(|file| file.text.as_str()),
                &design.baseline_calls,
            )
        } else {
            (
                design.parsed()?.proposed.get(path).map(String::as_str),
                &design.parsed()?.proposed_calls,
            )
        };
        let body = bodies
            .get(path)
            .into_iter()
            .flatten()
            .find(|body| body.owner == *owner)
            .context("Behavior callable is unavailable")?;
        let reference = match crate::calls::algorithm_reference(
            path,
            declarations.context("Behavior declarations are unavailable")?,
            body,
            *offset,
            row,
            column,
        ) {
            Ok(Some(reference)) => reference,
            Ok(None) => {
                return Ok(ReviewResponse::ReviewAction(Box::new(
                    ReviewAction::Message(
                        "Select a parsed identifier in the behavior block.".into(),
                    ),
                )));
            }
            Err(error) => {
                return Ok(ReviewResponse::ReviewAction(Box::new(
                    ReviewAction::Message(error.to_string()),
                )));
            }
        };
        match reference {
            crate::calls::AlgorithmTarget::Binding { name, position } => {
                let destination = crate::declaration::DeclarationDestination {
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
                };
                return declaration_destination(review, side, destination);
            }
            crate::calls::AlgorithmTarget::Reference { name, kind } => {
                selected.target = crate::PlanReviewTarget::Call {
                    path: path.clone(),
                    side: side.clone(),
                    owner: owner.clone(),
                    name,
                    kind,
                };
            }
        }
    }
    let anchor = &selected;
    if !algorithm && let Some(source) = workspace_definition(review, anchor, row, column)? {
        return Ok(ReviewResponse::ReviewAction(Box::new(
            ReviewAction::WorkspaceDefinition(source),
        )));
    }
    use crate::declaration::DeclarationResolution;
    let result = resolve_declaration(review, anchor, row, column)?;
    let side = match &anchor.target {
        crate::PlanReviewTarget::Declaration { side, .. }
        | crate::PlanReviewTarget::Call { side, .. } => side,
        _ => crate::error::bail!("select a declaration type, import, or call"),
    };
    let destination = match result {
        DeclarationResolution::Resolved { destination } => destination,
        DeclarationResolution::Intrinsic => {
            return Ok(ReviewResponse::ReviewAction(Box::new(
                ReviewAction::Message(
                    "This is a language intrinsic with no source declaration.".into(),
                ),
            )));
        }
        DeclarationResolution::Invalid { reason }
        | DeclarationResolution::Ambiguous { reason }
        | DeclarationResolution::Unverified { reason } => {
            return Ok(ReviewResponse::ReviewAction(Box::new(
                ReviewAction::Message(reason),
            )));
        }
    };
    declaration_destination(review, side, destination)
}

/// Reveal a declaration from the saved plan or jump to a workspace source location.
pub(super) fn declaration_destination(
    review: &mut ReadOnlyPlanReview,
    side: &str,
    destination: crate::declaration::DeclarationDestination,
) -> Result<ReviewResponse> {
    let design = review
        .source
        .document
        .design
        .as_ref()
        .context("declaration design is unavailable")?;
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
                    return Ok(ReviewResponse::ReviewAction(Box::new(
                        ReviewAction::Jump(BlockAnchor {
                            block: block.id.clone(),
                            position: TextPosition {
                                row: 0,
                                column: column as usize,
                            },
                        }),
                    )));
                }
            }
        }
        let source_side = if side == "baseline" { SourceSide::Old } else { SourceSide::New };
        let combined = review.source.analysis.clone()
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
