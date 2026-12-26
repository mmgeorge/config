use forge_buffer::input::DocumentInput;
use forge_syntax::source::SourceSide;

use crate::PlanNavigationAnchor;
use crate::error::{Context, Result, ensure};
use crate::review_source::PlanReviewSource;

use super::{
    ReadOnlyPlanReview, RenameOccurrence, ReviewAction, ReviewPatch, ReviewResponse,
    ReviewSubmission, ReviewUpdate, WalkthroughStep,
};

/// Capture the working plan and its nonempty annotations for submission.
pub(super) fn submission(
    document: &mut ReadOnlyPlanReview,
    input: DocumentInput,
) -> Result<ReviewSubmission> {
    document.source.require_working()?;
    document.validate_input(&input)?;
    Ok(ReviewSubmission {
        plan_id: document.source.document.plan_id.to_string(),
        digest: forge_plan::digest_serialized(&document.source.document)?,
        saved_source_digest: document.source.saved_digest.to_string(),
        annotations: document
            .annotation
            .annotation()
            .iter()
            .filter(|annotation| {
                !annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty()
            })
            .map(|annotation| document.annotation.feedback_input(annotation))
            .collect::<Result<Vec<_>>>()?,
    })
}

/// Reuse unchanged file analysis and return the current review version.
pub(super) fn prepare_update(
    document: &ReadOnlyPlanReview,
    source: &mut PlanReviewSource,
) -> Result<u64> {
    document.source.require_working()?;
    source.require_working()?;
    if let Some(files) = &document.source.files {
        source.open_files(&files.loaded)?;
    }
    ensure!(
        source.document.plan_id == document.source.document.plan_id
            && source.document.version > document.source.document.version,
        "plan revision is stale"
    );
    let previous = &document.source.document.design;
    let current = &source.document.design;
    let previous_parsed = previous.parsed()?;
    let current_parsed = current.parsed()?;
    for side in [SourceSide::Old, SourceSide::New] {
        for (path, handle) in document.source.syntax.declarations(side) {
            let unchanged = match side {
                SourceSide::Old => previous.baseline.get(path).is_some_and(|file| {
                    current
                        .baseline
                        .get(path)
                        .is_some_and(|new| file.text == new.text)
                }),
                SourceSide::New => previous_parsed.proposed.get(path).is_some_and(|text| {
                    Some(text) == current_parsed.proposed.get(path)
                        && previous_parsed.proposed_calls.get(path)
                            == current_parsed.proposed_calls.get(path)
                }),
            };
            if unchanged {
                source.syntax.remember(path.clone(), side, handle.clone());
            }
        }
    }
    Ok(document.source.document.version)
}

/// Replace a working revision while preserving its current view and annotations.
pub(super) fn update(
    document: &mut ReadOnlyPlanReview,
    mut source: PlanReviewSource,
) -> Result<ReviewResponse> {
    document.source.require_working()?;
    source.require_working()?;
    source.viewed_files = source.read_viewed_files()?;
    ensure!(
        source.document.plan_id == document.source.document.plan_id
            && source.document.version > document.source.document.version,
        "plan revision is stale"
    );
    source.filter = document.source.filter;
    source.revealed = document
        .source
        .revealed
        .iter()
        .filter(|(path, side, _)| {
            let previous = &document.source.document.design;
            let current = &source.document.design;
            if side == "baseline" {
                previous.baseline.get(path) == current.baseline.get(path)
            } else {
                match (&previous.parsed, &current.parsed) {
                    (Some(previous), Some(current)) => {
                        previous.proposed.get(path) == current.proposed.get(path)
                            && previous.proposed_calls.get(path) == current.proposed_calls.get(path)
                    }
                    _ => false,
                }
            }
        })
        .cloned()
        .collect();
    source.collapse = document.source.collapse.clone();
    // The commit that saved this revision already moved the comments to its rows.
    let annotation = source.storage.annotations(
        source.path.with_extension("json"),
        source.saved_digest.clone(),
    )?;
    if let Some(files) = &mut source.files {
        files.pin(annotation.annotation());
    }
    let mut expected = document.source.document.clone();
    expected.version = source.document.version;
    expected
        .design
        .document
        .tests
        .clone_from(&source.document.design.document.tests);
    let tests_only = expected == source.document;
    let (block, target) = if tests_only
        && source.filter.show_tests
        && document
            .source
            .viewed_files
            .partial_files()
            .next()
            .is_none()
    {
        crate::review_blocks::update_tests(
            &source,
            &document.source.rendered,
            document.document.snapshot().block,
            document.target.clone(),
        )?
    } else {
        crate::review_blocks::render(&source, &document.width)?
    };
    let patch = document
        .document
        .splice(0..document.document.block_count(), block)?;
    document.source = source;
    let walkthrough = WalkthroughStep::index(&document.source);
    if walkthrough != document.walkthrough {
        document.walkthrough = walkthrough;
        document.active_step = None;
    }
    if !tests_only {
        document.reference = Default::default();
        document.reference_context = Default::default();
    }
    document.target = target;
    document.annotation = annotation;
    let source_edit = super::source_rows::changes(document);
    let result = ReviewResponse::ReviewUpdate(Box::new(ReviewUpdate {
        change: ReviewPatch {
            patch,
            source_edit,
            annotation: document.annotation.annotation().to_vec(),
            jump: None,
        },
        state: document.review_state()?,
    }));

    Ok(result)
}

/// Preview references to a selected proposed declaration.
pub(super) fn rename(
    document: &mut ReadOnlyPlanReview,
    anchor: &PlanNavigationAnchor,
    row: &str,
    column: usize,
) -> Result<ReviewResponse> {
    document.source.require_working()?;
    ensure!(
        matches!(
            &anchor.target,
            crate::PlanReviewTarget::Declaration { side, .. }
                | crate::PlanReviewTarget::Behavior { side, .. }
                if side == "proposed"
        ),
        "rename requires a proposed declaration target"
    );
    let design = &document.source.document.design;
    let index = crate::reference_index::cached(
        &mut document.reference,
        &document.source.document,
        &document.source.workspace,
        false,
    )?;
    let mut selected_anchor = anchor.clone();
    let saved_column = if let crate::PlanReviewTarget::Declaration {
        path,
        line,
        column: saved,
        ..
    } = &anchor.target
    {
        let position = forge_syntax::syntax::DeclarationOverview::token_position(
            path,
            &design.parsed()?.proposed[path],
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
    let identity = index
        .selected_algorithm(anchor, row, column)
        .or_else(|| index.selected(&selected_anchor, saved_column))
        .context("select a resolved symbol defined in the plan")?;
    let (definition_path, symbol) = index.rename_definition(&document.source.document, identity)?;
    let mut preview = Vec::new();
    // Narrative rows, test descriptions, and flows carry the inline-code mentions the rename
    // rewrites; declaration rows, doc comments included, change only through their tokens.
    let narrative = crate::review_symbols::NarrativeSymbols::new(design, std::path::Path::new(""))?;
    let snapshot = document.document.snapshot();
    for section in design.document.sections() {
        if section.path == "flows" {
            continue;
        }
        let source = section.text.lines().collect::<Vec<_>>().join("\n");
        let offsets = crate::references::narrative_mentions(
            &source,
            &narrative,
            &definition_path,
            &symbol,
            crate::references::NarrativeText::Prose,
            &mut false,
        );
        if offsets.is_empty() {
            continue;
        }
        let prefix = format!("plan:metadata:{}:", section.path);
        for block in snapshot
            .block
            .iter()
            .filter(|block| block.id.0.starts_with(&prefix))
        {
            for segment in &block.metadata.markdown_segment {
                let visible = &segment.display;
                if visible.start.row != visible.end.row
                    || visible.end.column - visible.start.column != segment.source.len()
                {
                    continue;
                }
                for &offset in &offsets {
                    if offset >= segment.source.start
                        && offset + symbol.name.len() <= segment.source.end
                    {
                        let column = visible.start.column + offset - segment.source.start;
                        preview.push(RenameOccurrence {
                            block: block.id.clone(),
                            row: Some(visible.start.row),
                            column,
                            length: symbol.name.len(),
                        });
                    }
                }
            }
        }
    }
    // Flow diagrams and test descriptions still carry their authored syntax.
    let mut fence = false;
    for block in &snapshot.block {
        let kind = if block.id.0.contains(":description:") {
            crate::references::NarrativeText::TestDescription
        } else if block.id.0.starts_with("plan:metadata:flows:") {
            crate::references::NarrativeText::Prose
        } else {
            fence = false;
            continue;
        };
        let Some(row) = block.text.row(0) else {
            continue;
        };
        let mut description_fence = false;
        let fence = if kind == crate::references::NarrativeText::TestDescription {
            &mut description_fence
        } else {
            &mut fence
        };
        for column in crate::references::narrative_mentions(
            row,
            &narrative,
            &definition_path,
            &symbol,
            kind,
            fence,
        ) {
            preview.push(RenameOccurrence {
                block: block.id.clone(),
                row: None,
                column,
                length: symbol.name.len(),
            });
        }
    }
    for block in snapshot.block {
        for target in &block.metadata.target {
            let Some(anchor) = document.target.get(&target.id) else {
                continue;
            };
            let Some(row) = block.text.row(0) else {
                continue;
            };
            for (column, _) in row.match_indices(&symbol.name) {
                let mut selected = anchor.clone();
                let saved_column = match &anchor.target {
                    crate::PlanReviewTarget::Declaration {
                        path,
                        side,
                        line,
                        column: saved,
                    } if side == "proposed" => {
                        let position = forge_syntax::syntax::DeclarationOverview::token_position(
                            path,
                            &design.parsed()?.proposed[path],
                            forge_syntax::syntax::DeclarationPosition {
                                line: *line,
                                column: saved.unwrap_or(0),
                            },
                            row,
                            column,
                        )?;
                        if let crate::PlanReviewTarget::Declaration { line, .. } =
                            &mut selected.target
                        {
                            *line = position.line;
                        }
                        position.column
                    }
                    crate::PlanReviewTarget::Behavior { side, .. } if side == "proposed" => {
                        if index.selected_algorithm(anchor, row, column) == Some(identity) {
                            preview.push(RenameOccurrence {
                                block: block.id.clone(),
                                row: None,
                                column,
                                length: symbol.name.len(),
                            });
                        }
                        continue;
                    }
                    _ => continue,
                };
                if index.selected(&selected, saved_column) == Some(identity) {
                    preview.push(RenameOccurrence {
                        block: block.id.clone(),
                        row: None,
                        column,
                        length: symbol.name.len(),
                    });
                }
            }
        }
    }
    // The editor refuses a name in this list as soon as it is entered, before it asks for
    // confirmation; the rename itself refuses the same names through the same function.
    let existing_names = crate::references::names_in_scope(
        &definition_path,
        &design.parsed()?.proposed[&definition_path],
        &symbol,
    )?;
    Ok(ReviewResponse::ReviewAction(Box::new(
        ReviewAction::Rename {
            symbol: identity.to_owned(),
            name: symbol.name.clone(),
            existing_names,
            expected_version: document.source.document.version,
            preview,
        },
    )))
}
