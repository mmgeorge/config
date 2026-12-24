use crate::review_input::FileComparison;
use forge_buffer::change::ChangeLine;
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_syntax::source::SourceSide;
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use super::*;

// The saved view can stay stable even when the review compares a different pair.
const CATALOG_PATH: &str = "catalog.rs";

#[test]
fn review_compares_split_payloads_in_one_file() -> Result<()> {
    let plan = catalog_behavior(
        "...\n- total ← subtotal(items)\n+ total ← estimate(items)\n  # keep the rounding rule\n\n  return total\n... # omitted tail",
    )?;
    let design = plan.design.as_ref().unwrap();
    let comparison = catalog_comparison(design)?;
    let old = compared_text(&comparison, SourceSide::Old);
    let new = compared_text(&comparison, SourceSide::New);
    assert!(old.contains("total ← subtotal(items)"));
    assert!(!old.contains("total ← estimate(items)"));
    assert!(new.contains("total ← estimate(items)"));
    assert!(!new.contains("total ← subtotal(items)"));
    assert!(old.contains("pub fn limit() -> u32;"));
    assert!(new.contains("pub fn limit() -> u64;"));
    assert_eq!(comparison.handle.hunks().len(), 2);
    for input in [old, new] {
        assert_eq!(input.matches("# keep the rounding rule").count(), 1);
        assert!(input.contains("... # omitted tail"));
    }
    let mut review = catalog_review(plan)?;
    let initial = review.snapshot();
    let signature = initial
        .block
        .iter()
        .find(|block| {
            block
                .text
                .row(0)
                .is_some_and(|row| row.contains("fn tally("))
                && block.metadata.conceal.is_empty()
        })
        .unwrap();
    assert_eq!(signature.metadata.collapse.len(), 1);
    refresh_catalog(&mut review)?;
    assert!(review_text(&review).contains("# keep the rounding rule"));
    Ok(())
}

#[test]
fn change_hunks_pair_only_inside_authored_boundaries() -> Result<()> {
    let plan = catalog_behavior(
        "- total ← subtotal()\n+ total ← estimate()\n...\n- count ← estimate()\n+ count ← subtotal()",
    )?;
    let review = catalog_review(plan)?;
    let text = review_text(&review);
    assert_eq!(text.matches("total ← subtotal()").count(), 1);
    assert_eq!(text.matches("count ← subtotal()").count(), 1);
    let snapshot = review.snapshot();
    let omission = snapshot
        .block
        .iter()
        .find(|block| block.text.row(0).is_some_and(|row| row.trim() == "..."))
        .unwrap();
    assert!(omission.metadata.gaps.is_empty());
    let comparison = catalog_comparison(review.source.document.design.as_ref().unwrap())?;
    let old: Vec<_> = compared_text(&comparison, SourceSide::Old)
        .lines()
        .collect();
    let new: Vec<_> = compared_text(&comparison, SourceSide::New)
        .lines()
        .collect();
    for hunk in comparison.handle.hunks().iter().take(2) {
        assert_eq!(hunk.old_lines.len(), 1);
        assert_eq!(hunk.new_lines.len(), 1);
        let before = old[hunk.old_lines.start]
            .trim()
            .split_once(" ← ")
            .unwrap()
            .0;
        let after = new[hunk.new_lines.start]
            .trim()
            .split_once(" ← ")
            .unwrap()
            .0;
        assert_eq!(before, after);
    }
    Ok(())
}

#[test]
fn progress_translates_exact_authored_rows() -> Result<()> {
    let plan = catalog_behavior("- total ← subtotal()\n+ total ← estimate()\n  return total")?;
    let comparison = catalog_comparison(plan.design.as_ref().unwrap())?;
    let [body, signature] = comparison.handle.hunks() else {
        panic!("expected one behavior edit and one signature edit")
    };
    let before = ChangeLine::Before(body.old_lines.start);
    let after = ChangeLine::After(body.new_lines.start);
    let (ChangeLine::After(saved_before), ChangeLine::After(saved_after)) = (
        comparison.saved_change(before),
        comparison.saved_change(after),
    ) else {
        panic!("both statements come from proposed behavior")
    };
    assert_eq!(saved_before + 1, saved_after);
    assert_eq!(
        comparison.current_change(ChangeLine::After(saved_before)),
        Some(before)
    );
    assert_eq!(
        comparison.current_change(ChangeLine::After(saved_after)),
        Some(after)
    );
    assert_eq!(
        comparison.current_change(ChangeLine::After(saved_before - 1)),
        None
    );
    assert_eq!(
        comparison.current_change(ChangeLine::After(saved_after + 1)),
        None
    );
    let later = ChangeLine::After(signature.new_lines.start);
    assert_eq!(
        comparison.current_change(comparison.saved_change(later)),
        Some(later)
    );
    Ok(())
}

#[test]
fn review_preserves_unsplit_declarations() -> Result<()> {
    let mut plan = catalog_behavior("- total ← subtotal()\n+ total ← estimate()")?;
    let saved = crate::render_plan(&plan)?.markdown;
    let design = plan.design.as_mut().unwrap();
    let authored = FileComparison::authored(design, CATALOG_PATH, CATALOG_PATH)?;
    assert!(compared_text(&authored, SourceSide::New).contains("- total ← subtotal()"));
    assert!(saved.contains("- total ← subtotal()"));
    design.baseline_calls.insert(
        CATALOG_PATH.into(),
        vec![catalog_body(forge_plan::FunctionBehavior::Algorithm(
            "return stored()".into(),
        ))],
    );
    design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
    let captured = catalog_comparison(design)?;
    assert!(compared_text(&captured, SourceSide::Old).contains("return stored()"));
    assert!(compared_text(&captured, SourceSide::New).contains("- total ← subtotal()"));
    design.baseline.clear();
    design.baseline_calls.clear();
    design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
    let added = catalog_comparison(design)?;
    assert!(added.sides.before.is_none());
    assert!(compared_text(&added, SourceSide::New).contains("- total ← subtotal()"));
    design.parsed_insert(
        CATALOG_PATH,
        "pub fn tally() -> u32;\n".into(),
        vec![catalog_body(forge_plan::FunctionBehavior::Algorithm(
            "return computed()".into(),
        ))],
    )?;
    let algorithm = catalog_comparison(design)?;
    assert!(algorithm.sides.before.is_none());
    assert!(compared_text(&algorithm, SourceSide::New).contains("return computed()"));
    Ok(())
}

#[test]
fn distant_edits_reveal_local_context_and_enclosing_declarations() -> Result<()> {
    let fields = catalog_fields();
    let before = format!("export class Shelf {{\n{fields}}}\n");
    let after = before
        .replace("slot_09: number", "slot_09: string")
        .replace("slot_31: number", "slot_31: string");
    let review = catalog_review(catalog_plan("catalog.ts", &before, &after)?)?;
    let text = review_text(&review);
    assert_eq!(text.matches("class Shelf").count(), 1);
    for index in [6, 7, 8, 9, 10, 11, 12, 28, 29, 30, 31, 32, 33, 34] {
        assert!(
            text.contains(&format!("slot_{index:02}")),
            "missing neighboring field {index}"
        );
    }
    assert!(!text.contains("slot_20"));
    assert!(!text.contains("slot_03"));
    Ok(())
}

#[test]
fn context_expansion_stops_at_scope_boundaries() -> Result<()> {
    let fields = catalog_fields();
    let before =
        format!("export class Shelf {{\n{fields}}}\n\nexport class Rack {{\n{fields}}}\n");
    let after = before.replacen("slot_14: number", "slot_14: string", 1);
    let mut review = catalog_review(catalog_plan("catalog.ts", &before, &after)?)?;
    for sequence in 1..=20 {
        let snapshot = review.snapshot();
        let Some((block, gap)) = snapshot.block.iter().find_map(|block| {
            block
                .metadata
                .gaps
                .iter()
                .find(|gap| gap.up || gap.down)
                .map(|gap| (block, gap))
        }) else {
            assert!(!review_text(&review).contains("class Rack"));
            assert!(review_text(&review).contains("slot_14: string"));
            assert!(sequence > 1, "expected an expandable gap");
            return Ok(());
        };
        let direction = if gap.up { "up" } else { "down" };
        review.expand_gap(&DocumentInput {
            document: DocumentId("catalog".into()),
            view: ViewId("view".into()),
            revision: snapshot.revision,
            sequence: InputSequence(sequence),
            action: format!("source_gap:{direction}:{}:{}", gap.remaining, gap.id),
            block: block.id.clone(),
            position: TextPosition { row: 0, column: 0 },
            target: None,
        })?;
    }
    panic!("expansion must exhaust the captured scope");
}

#[test]
fn saved_comment_ranges_follow_successful_replacements() -> Result<()> {
    let mut review = catalog_review(comment_catalog()?)?;
    review.annotation = Box::<CatalogThread>::default();
    let digest = review.saved_digest().to_owned();
    let first = catalog_comment(&review, "slot_17");
    let second = catalog_comment(&review, "slot_19");
    assert!(!review_text(&review).contains("slot_17"));
    review.save_annotations(&digest, vec![first])?;
    refresh_catalog(&mut review)?;
    assert!(review_text(&review).contains("slot_17"));
    review.save_annotations(&digest, vec![second])?;
    assert!(review.save_annotations("different digest", vec![]).is_err());
    refresh_catalog(&mut review)?;
    assert!(!review_text(&review).contains("slot_17"));
    assert!(review_text(&review).contains("slot_19"));
    review.save_annotations(&digest, vec![])?;
    refresh_catalog(&mut review)?;
    assert!(!review_text(&review).contains("slot_19"));
    Ok(())
}

#[test]
fn revision_layout_includes_recovered_comments() -> Result<()> {
    let mut review = catalog_review(comment_catalog()?)?;
    review.annotation = Box::<CatalogThread>::default();
    let comment = catalog_comment(&review, "slot_17");
    let digest = review.saved_digest().to_owned();
    review.save_annotations(&digest, vec![comment])?;

    let mut plan = comment_catalog()?;
    plan.version = review.source.document.version + 1;
    let mut source = crate::fixture::source(plan)?;
    source.filter = review.source.filter;
    source.storage = Arc::new(CatalogStorage(Arc::clone(&source.storage)));
    let mut next = super::super::review_source::EditableReviewSource::try_from(source)?;
    edit::EditablePlanReview::new(&mut review)?.prepare_update(&mut next)?;
    edit::EditablePlanReview::new(&mut review)?.update(next)?;
    assert_eq!(review_text(&review).matches("slot_17").count(), 1);
    let saved = review.annotation.annotation()[0].source.start_line;
    assert!(
        review
            .target
            .values()
            .any(|anchor| anchor.line == saved && anchor.label.contains("slot_17"))
    );
    Ok(())
}

fn catalog_behavior(change: &str) -> Result<forge_plan::PlanDocument> {
    let before = "pub fn tally() -> u32;\npub fn limit() -> u32;\n";
    let after = "pub fn tally() -> u32;\npub fn limit() -> u64;\n";
    let mut plan = catalog_plan(CATALOG_PATH, before, after)?;
    plan.design.as_mut().unwrap().parsed_insert(
        CATALOG_PATH,
        after.into(),
        vec![catalog_body(forge_plan::FunctionBehavior::Change(
            change.into(),
        ))],
    )?;
    Ok(plan)
}

fn catalog_body(behavior: forge_plan::FunctionBehavior) -> forge_plan::FunctionBody {
    forge_plan::FunctionBody {
        owner: "tally".into(),
        behavior: Some(behavior),
    }
}

fn catalog_plan(path: &str, before: &str, after: &str) -> Result<forge_plan::PlanDocument> {
    let mut plan = forge_plan::test_fixture("catalog", "Review the catalog");
    let mut design = forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from(
        [(path.into(), after.into())],
    ))?;
    design.baseline.insert(
        path.into(),
        forge_plan::DeclarationFile::new(path, before.into(), "before".into(), &[])?,
    );
    design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
    plan.design = Some(design);
    Ok(plan)
}

fn comment_catalog() -> Result<forge_plan::PlanDocument> {
    let fields = catalog_fields();
    let before = format!("export class Shelf {{\n{fields}}}\n");
    let after = before
        .replace("slot_03: number", "slot_03: string")
        .replace("slot_36: number", "slot_36: string");
    catalog_plan("catalog.ts", &before, &after)
}

fn catalog_fields() -> String {
    (0..42)
        .map(|index| format!("  slot_{index:02}: number;\n"))
        .collect()
}

fn catalog_review(plan: forge_plan::PlanDocument) -> Result<ReadOnlyPlanReview> {
    let mut source = crate::fixture::source(plan)?;
    source.filter = forge_syntax::syntax::DeclarationFilter::ALL;
    ReadOnlyPlanReview::new(
        DocumentId("catalog".into()),
        ViewId("view".into()),
        source,
        WidthProfile::default(),
    )
}

fn catalog_comparison(design: &forge_plan::DeclarationDesign) -> Result<FileComparison> {
    FileComparison::review(design, CATALOG_PATH, CATALOG_PATH)
}

fn compared_text(comparison: &FileComparison, side: SourceSide) -> &str {
    let input = match side {
        SourceSide::Old => &comparison.sides.before,
        SourceSide::New => &comparison.sides.after,
    };
    &input.as_ref().unwrap().declaration.text
}

fn review_text(review: &ReadOnlyPlanReview) -> String {
    review
        .snapshot()
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n")
}

fn catalog_comment(review: &ReadOnlyPlanReview, name: &str) -> ReviewAnnotation {
    let line = review
        .source
        .rendered
        .navigation
        .anchor
        .iter()
        .find(|anchor| anchor.label.contains(name))
        .unwrap()
        .line;
    ReviewAnnotation {
        id: "catalog-comment".into(),
        parent_id: None,
        source: forge_plan::PlanAnnotationInput {
            start_line: line,
            end_line: line,
            body: "Keep the catalog field visible.".into(),
            attachments: Vec::new(),
            thread_context: None,
            review: None,
            diff: None,
        },
        attachments: Vec::new(),
        anchor: None,
    }
}

fn refresh_catalog(review: &mut ReadOnlyPlanReview) -> Result<()> {
    let mut width = review.width.clone();
    width.columns -= 1;
    review.update_view(ViewId("view".into()), Some(width))?;
    Ok(())
}

#[derive(Default)]
struct CatalogThread(Vec<ReviewAnnotation>);

impl AnnotationSession for CatalogThread {
    fn annotation(&self) -> &[ReviewAnnotation] {
        &self.0
    }

    fn reanchor(&mut self, _: &crate::PlanNavigationIndex) -> Result<()> {
        Ok(())
    }

    fn replace(&mut self, items: Vec<ReviewAnnotation>) -> Result<()> {
        self.0 = items;
        Ok(())
    }

    fn feedback_input(
        &self,
        annotation: &ReviewAnnotation,
    ) -> Result<forge_plan::PlanAnnotationInput> {
        Ok(annotation.source.clone())
    }
}

struct CatalogStorage(Arc<dyn crate::review_source::ReviewStorage>);

impl crate::review_source::ReviewStorage for CatalogStorage {
    fn definition_paths(&self, target: &Path, workspace: &Path) -> Result<(PathBuf, PathBuf)> {
        self.0.definition_paths(target, workspace)
    }

    fn workspace_source(&self, workspace: &Path, path: &str) -> Result<Option<String>> {
        self.0.workspace_source(workspace, path)
    }

    fn annotations(&self, _: PathBuf, _: String) -> Result<Box<dyn AnnotationSession>> {
        Ok(Box::<CatalogThread>::default())
    }

    fn progress(&self, path: &Path) -> Result<ReviewProgress> {
        self.0.progress(path)
    }

    fn save_progress(&self, path: &Path, progress: &ReviewProgress) -> Result<()> {
        self.0.save_progress(path, progress)
    }
}


#[test]
fn moving_a_file_preserves_proposal_order_without_requesting_navigation() -> Result<()> {
    let mut plan = forge_plan::references::fixtures::scoring_plan();
    let design = plan.design.as_mut().unwrap();
    design.proposed_source.insert(
        "State.rs".into(),
        "/// Tracks a round.\npub struct State;\n".into(),
    );
    design.parsed =
        forge_plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
    let source = crate::fixture::source(plan)?;
    let mut review = ReadOnlyPlanReview::new(
        DocumentId("review".into()),
        ViewId("view".into()),
        source,
        WidthProfile::default(),
    )?;
    let original = review.snapshot().block;
    let files: Vec<_> = original
        .iter()
        .filter(|block| {
            super::super::review_blocks::change_file(&block.id) == Some(&block.id.0)
        })
        .map(|block| block.id.0.clone())
        .collect();
    assert_eq!(files.len(), 2);
    let viewed = forge_diff_view::presentation::file_review::ReviewProgress::from_files(
        [files[0].clone()].into(),
    );
    let result = review.group_review_files(&viewed)?;
    assert!(matches!(result, ReviewResponse::ReviewPatch(change) if change.jump.is_none()));
    let moved = review.snapshot().block;
    let position = |id: &str| moved.iter().position(|block| block.id.0 == id).unwrap();
    let separator = &moved[position("plan:section:changes:viewed") - 1];
    assert_eq!(separator.id.0, "plan:section:changes:unviewed:separator");
    assert_eq!(separator.text.row(0), Some(""));
    assert!(position(&files[1]) < position("plan:section:changes:viewed"));
    assert!(position("plan:section:changes:viewed") < position(&files[0]));
    review.source.viewed_files = viewed;
    review.group_review_files(&Default::default())?;
    assert_eq!(review.snapshot().block, original);
    Ok(())
}

#[test]
fn lazy_files_hide_empty_headings_and_preserve_canonical_comment_lines() -> Result<()> {
    let mut plan = forge_plan::references::fixtures::scoring_plan();
    let design = plan.design.as_mut().unwrap();
    design
        .proposed_source
        .insert("private.rs".into(), "fn private_change();\n".into());
    design.parsed =
        forge_plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
    let open = |lazy, legacy| -> Result<_> {
        let mut source = crate::fixture::source(plan.clone())?;
        source.filter.public_only = true;
        source.filter.show_tests = true;
        if lazy {
            let mut rendered = source.rendered.clone();
            if legacy {
                rendered.navigation.file_visibility.clear();
            }
            source.files = Some(crate::review_files::ReviewFiles::new(
                source.document.design.as_ref().unwrap(),
                &rendered,
                &BTreeSet::new(),
            )?);
        }
        ReadOnlyPlanReview::new(
            DocumentId("review".into()),
            ViewId("view".into()),
            source,
            WidthProfile::default(),
        )
    };
    let mut review = open(true, false)?;
    let full = open(false, false)?;
    assert_eq!(review.snapshot().block, open(true, true)?.snapshot().block);
    let file_id =
        |path: &str| format!("plan:design:file:{}", forge_plan::digest(path.as_bytes()));
    let private = file_id("private.rs");
    let public = file_id("Rounds.rs");
    let tests = format!("plan:tests:file:{}", forge_plan::digest(b"tests.rs"));
    let deferred = |review: &ReadOnlyPlanReview, file: &str| {
        (&review.document)
            .into_iter()
            .any(|row| row.id.0 == format!("{file}:hunk:deferred"))
    };
    assert!(review.document.block(&BlockId(private.clone())).is_none());
    for file in [&public, &tests] {
        assert!(deferred(&review, file));
        let id = BlockId(file.clone());
        assert_eq!(
            review.document.block(&id).unwrap().text,
            full.document.block(&id).unwrap().text
        );
    }
    let heading = format!("{public}:0");
    let source_edit = source_rows::changes(&mut review);
    let row = source_edit
        .upsert
        .iter()
        .find(|row| row.id == heading)
        .context("missing deferred file heading in the review")?;
    assert_eq!(row.file_path.as_deref(), Some("Rounds.rs"));
    let mut jumped = open(true, false)?;
    let destination = crate::declaration::DeclarationDestination {
        path: jumped
            .source
            .workspace
            .join("Rounds.rs")
            .to_string_lossy()
            .into_owned(),
        name: "score".into(),
        line: 2,
        column: 7,
        proposed: true,
        module_file: false,
    };
    let result = navigation::declaration_destination(&mut jumped, "proposed", destination)?;
    let ReviewResponse::ReferenceJump(result) = result else {
        crate::error::bail!("expected reference jump")
    };
    assert_eq!(result.demand_file.as_deref(), Some(public.as_str()));
    jumped.materialize_file(&public)?;
    let destination = result.change.jump.context("missing jump")?.block;
    assert!(jumped.document.block(&destination).is_some());
    assert!(jumped.document.block(&BlockId(private.clone())).is_none());
    assert!(deferred(&jumped, &tests));
    for file in [&tests, &public] {
        review.materialize_file(file)?;
        assert!(!deferred(&review, file));
        for (id, anchor) in &review.target {
            if let Some(expected) = full.target.get(id) {
                assert_eq!(anchor.line, expected.line, "{id:?}");
            }
        }
        if file != &public {
            assert!(deferred(&review, &public));
        }
        assert!(review.materialize_file(file)?.is_none());
    }
    assert_eq!(review.snapshot().block, full.snapshot().block);
    assert!(
        (&review.document)
            .into_iter()
            .all(|row| row.id.0 != private)
    );
    assert!(
        !(&review.document)
            .into_iter()
            .any(|row| row.id.0.starts_with(&format!("{private}:")))
    );
    review.toggle_visibility(super::FilterToggle::Public)?;
    assert!(deferred(&review, &private));
    review.materialize_file(&private)?;
    assert!((&review.document).into_iter().any(|row| {
        row.text
            .wire_rows()
            .iter()
            .any(|text| text.contains("fn private_change"))
    }));
    Ok(())
}
