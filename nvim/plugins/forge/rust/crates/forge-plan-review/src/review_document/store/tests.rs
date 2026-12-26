use std::collections::BTreeSet;

use forge_buffer::block::TextPosition;
use forge_buffer::identity::InputSequence;

use super::*;

#[test]
fn plan_gap_reveals_captured_fields_without_renumbering_the_next_declaration() -> Result<()> {
    let mut plan = forge_plan::test_fixture("plan", "Expand a declaration");
    let fields = (0..42)
        .map(|i| format!("    pub field_{i}: usize,\n"))
        .collect::<String>();
    let original = format!("pub struct Record {{\n{fields}}}\n\npub fn save();\n");
    let changed = original
        .replace("field_21:", "renamed:")
        .replace("save()", "write()");
    let path = "record.rs";
    let mut design = forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from([(
        path.into(),
        changed,
    )]))?;
    design.baseline.insert(
        path.into(),
        forge_plan::DeclarationFile {
            text: original,
            source_digest: "before".into(),
        },
    );
    design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
    plan.design = design;
    let mut source = crate::fixture::source(plan)?;
    source.filter = forge_syntax::syntax::DeclarationFilter::ALL;
    let file = format!("plan:design:file:{}", forge_plan::digest(path.as_bytes()));
    source.files = Some(crate::review_files::ReviewFiles::new(
        &source.document.design,
        &source.rendered,
        &BTreeSet::from([file]),
    )?);
    let id = DocumentId("gap-plan".into());
    let view = ViewId("view".into());
    let review =
        ReadOnlyPlanReview::new(id.clone(), view.clone(), source, WidthProfile::default())?;
    let initial = review.snapshot();
    let bar = initial
        .block
        .iter()
        .find(|block| block.metadata.gaps.first().is_some_and(|gap| gap.up))
        .expect("preceding gap");
    let gap = &bar.metadata.gaps[0];
    let input = DocumentInput {
        document: id.clone(),
        view,
        revision: initial.revision,
        sequence: InputSequence(1),
        action: format!("source_gap:up:{}:{}", gap.remaining, gap.id),
        block: bar.id.clone(),
        position: TextPosition { row: 0, column: 0 },
        target: None,
    };
    let line = |review: &ReadOnlyPlanReview| {
        review
            .target
            .values()
            .find(|anchor| anchor.label.contains("write"))
            .unwrap()
            .line
    };
    let original_line = line(&review);
    let store = PlanReviewStore::default();
    store.insert(review, store.admit(id.clone())?)?;
    store.action(input.clone(), None)?;
    assert!(store.action(input, None).is_err());
    let documents = store.document.lock().unwrap();
    let updated = &documents[&id].0;
    assert_eq!(line(updated), original_line);
    let retained = updated.document.block(&bar.id).unwrap();
    assert_eq!(retained.metadata.gaps[0].remaining + 10, gap.remaining);
    Ok(())
}

#[tokio::test]
async fn an_opened_review_reports_a_code_block_its_parser_could_not_analyze() -> Result<()> {
    let plan = forge_plan::test_fixture(
        "plan",
        "Greet the visitor.\n\n```rust\nfn greet() {}\n```\n",
    );
    let mut source = crate::fixture::source(plan)?;
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    syntax.close();
    source.analyze(&syntax, || Ok(())).await?;
    let id = DocumentId("review".into());
    let review = ReadOnlyPlanReview::new(
        id.clone(),
        ViewId("view".into()),
        source,
        WidthProfile::default(),
    )?;
    let store = PlanReviewStore::default();
    let ReviewResponse::OpenedReview(opened) = store.insert(review, store.admit(id)?)? else {
        crate::error::bail!("expected opened review")
    };
    assert_eq!(
        opened.state.syntax_diagnostic.as_deref(),
        Some("Syntax highlighting unavailable: Closed")
    );
    let mut rows = opened
        .snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows());
    assert!(rows.any(|row| row.contains("fn greet() {}")));
    Ok(())
}

#[tokio::test]
async fn walkthrough_loads_private_declarations_and_steps_in_authored_order() -> Result<()> {
    let mut plan = forge_plan::test_fixture("plan", "Walkthrough");
    let worker = concat!(
        "/// Owns pending jobs.\nstruct Worker;\n\n",
        "/// Tracks worker activity.\nenum State {\n    /// Waits for a job.\n    Idle,\n}\n\n",
        "impl Worker {\n    fn start(\n        &self,\n    );\n}\n\nfn configure();\n\nfn publish();\n\nfn private_helper();\n",
    );
    let mut design = forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from([
        ("worker.rs".into(), worker.into()),
        ("entry.rs".into(), "fn register();\n".into()),
        ("lib.rs".into(), "pub mod helpers;\n".into()),
        ("helpers.rs".into(), "pub fn helper();\n".into()),
    ]))?;
    design.parsed_mut()?.proposed_calls.insert(
        "worker.rs".into(),
        vec![forge_plan::FunctionBody {
            owner: "Worker::start".into(),
            behavior: forge_plan::FunctionBehavior::Algorithm("acquire_lease()".into()),
        }],
    );
    let fallback = crate::review_file_layout::order(&design, &Default::default())?;
    assert_eq!(
        fallback
            .iter()
            .map(String::as_str)
            .filter(|path| ["lib.rs", "helpers.rs"].contains(path))
            .collect::<Vec<_>>(),
        ["lib.rs", "helpers.rs"]
    );
    design.document.walkthrough = [
        ("worker.rs", "configure", "Introduce the worker."),
        ("entry.rs", "register", "Register the worker."),
        (
            "worker.rs",
            "Worker::start",
            "Acquire a `lease` before delivering pending jobs.\n\n```text\n  acquire_worker_and_persist_the_lease()\n```",
        ),
        ("worker.rs", "Worker", "Own the worker."),
        ("worker.rs", "State", "Represent the idle phase."),
        ("worker.rs", "publish", "Deliver the job."),
    ]
    .map(
        |(path, symbol, comment)| forge_plan::DesignWalkthroughComment {
            path: path.into(),
            symbol: symbol.into(),
            title: (symbol == "Worker::start").then(|| "Acquire the lease".into()),
            comment: comment.into(),
        },
    )
    .into();
    let order = crate::review_file_layout::order(&design, &Default::default())?;
    assert_eq!(
        order.iter().map(String::as_str).collect::<Vec<_>>(),
        ["worker.rs", "entry.rs", "lib.rs", "helpers.rs"]
    );
    plan.design = design;
    let mut source = crate::fixture::source(plan)?;
    source.filter.public_only = true;
    source.files = Some(crate::review_files::ReviewFiles::new(
        &source.document.design,
        &source.rendered,
        &BTreeSet::new(),
    )?);
    let id = DocumentId("review".into());
    let view = ViewId("view".into());
    let review =
        ReadOnlyPlanReview::new(id.clone(), view.clone(), source, WidthProfile::default())?;
    let steps: Vec<_> = review
        .walkthrough
        .iter()
        .map(|step| step.block.clone())
        .collect();
    let worker_id = review.walkthrough[0].file.clone();
    let file_block = BlockId(review.walkthrough[1].file.clone());
    let overview = review.snapshot().block[0].id.clone();
    assert!(review.document.block(&steps[0]).is_none());
    assert!(review.document.block(&BlockId(worker_id.clone())).is_some());
    let review_store = PlanReviewStore::default();
    let opened = review_store.insert(review, review_store.admit(id.clone())?)?;
    let ReviewResponse::OpenedReview(opened) = opened else {
        crate::error::bail!("expected opened review")
    };
    let progress = opened.state.walkthrough;
    assert_eq!((progress.step, progress.total), (0, 6));

    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let action = |sequence, action: &str, block: &BlockId, row| -> Result<_> {
        let reviews = review_store.document.lock().unwrap();
        let document = &reviews[&id].0.document;
        let position = TextPosition { row, column: 0 };
        let target = document
            .block(block)
            .context("missing test input block")?
            .metadata
            .target
            .iter()
            .find(|range| range.range.start <= position && position < range.range.end)
            .map(|range| range.id.clone());
        Ok(DocumentInput {
            document: id.clone(),
            revision: document.revision(),
            view: view.clone(),
            sequence: InputSequence(sequence),
            action: action.into(),
            block: block.clone(),
            position,
            target,
        })
    };
    let next = "walkthrough_next";
    let previous = "walkthrough_previous";
    for (sequence, name, cursor, cursor_row, destination, loads) in [
        (1, next, &overview, 0, 0, true),
        (2, next, &steps[0], 0, 1, true),
        (3, next, &steps[1], 0, 2, false),
        (4, previous, &steps[5], 0, 4, false),
        (5, previous, &overview, 0, 3, false),
        (6, next, &steps[4], 0, 5, false),
        (7, next, &steps[5], 0, 5, false),
    ] {
        let result = review_store
            .walkthrough(&action(sequence, name, cursor, cursor_row)?, &syntax)
            .await
            .with_context(|| {
                format!(
                    "walkthrough action {sequence} targets step {}",
                    destination + 1
                )
            })?;
        let wire = serde_json::to_value(&result)?;
        assert_eq!(wire.get("patch").is_some(), loads);
        assert!(wire.get("jump").is_some());
        let navigation = result.navigation.context("missing walkthrough jump")?;
        assert_eq!(navigation.jump.block, steps[destination]);
        assert_eq!(navigation.walkthrough.step, destination + 1);
        assert_eq!(result.change.is_some(), loads);
        let reviews = review_store.document.lock().unwrap();
        let reveal = navigation.reveal.block;
        let row = reviews[&id]
            .0
            .document
            .block(&reveal)
            .unwrap()
            .text
            .row(0)
            .unwrap();
        assert!(row.contains(
            [
                "fn configure",
                "fn register",
                ");",
                "struct Worker;",
                "}",
                "fn publish"
            ][destination]
        ));
    }
    let loaded = review_store
        .load_body(&id, &opened.state.saved_source_digest, &worker_id, &syntax)
        .await?;
    assert_eq!(forge_protocol::codec::to_string(&loaded)?, "{}");
    let signature = review_store.document.lock().unwrap()[&id]
        .0
        .walkthrough_declaration(&steps[2])?
        .block;
    let collapsed = review_store.action(action(8, "toggle_declaration", &signature, 0)?, None)?;
    let ReviewResponse::ReviewPatch(collapsed) = collapsed else {
        crate::error::bail!("expected collapse patch")
    };
    assert_eq!(
        collapsed.jump.context("missing collapse jump")?.block,
        signature
    );
    {
        let reviews = review_store.document.lock().unwrap();
        let document = &reviews[&id].0.document;
        assert!(document.block(&steps[2]).is_some());
        assert!(
            !document
                .into_iter()
                .any(|block| block.text.rows().any(|row| row.contains("acquire_lease()")))
        );
    }
    review_store.action(action(9, "toggle_declaration", &signature, 0)?, None)?;
    let viewed = review_store.action(action(10, "viewed", &steps[2], 0)?, None)?;
    assert!(matches!(viewed, ReviewResponse::ReviewPatch(change) if change.patch.is_some()));
    let unviewed = review_store.action(action(11, "unviewed", &steps[2], 0)?, None)?;
    assert!(matches!(unviewed, ReviewResponse::ReviewPatch(change) if change.patch.is_some()));
    // Reflow keeps each step inside the same file subtree and leaves source anchors intact.
    let width = WidthProfile {
        columns: 30,
        ..Default::default()
    };
    review_store.view(&id, view, Some(width.clone()))?;
    let review = &review_store.document.lock().unwrap()[&id].0;
    let blocks = review.snapshot().block;
    let index = |id: &BlockId| blocks.iter().position(|block| &block.id == id).unwrap();
    let heading = index(&BlockId(worker_id.clone()));
    assert!(heading < index(&steps[0]));
    assert!(index(&file_block) < index(&steps[1]));
    assert!(
        blocks[index(&steps[1]) - 1]
            .text
            .row(0)
            .unwrap()
            .contains("fn register();")
    );
    assert!(blocks[heading].metadata.fold.iter().any(|fold| {
        fold.id.0 == worker_id && fold.closed && index(&fold.end.block) >= index(&steps[5])
    }));
    assert!(index(&steps[2]) < index(&file_block));
    assert!(
        blocks
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("acquire_lease()"))
    );
    assert!(
        !blocks
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("private_helper"))
    );
    let authored = |index: usize| {
        review.source_anchor[&format!("{}:0", steps[index].0)]
            .walkthrough_note
            .as_ref()
            .unwrap()
    };
    assert_eq!(authored(0).heading, "1/6 Walkthrough");
    assert_eq!(authored(2).heading, "3/6 Acquire the lease");
    assert!(authored(2).body.contains('`'));
    assert_eq!(
        review.source_anchor[&format!("{}:0", steps[2].0)]
            .file_path
            .as_deref(),
        Some("worker.rs")
    );
    let anchor = &blocks[index(&steps[2])];
    assert_eq!(anchor.text.row_count(), 1);
    assert!(anchor.metadata.editable_region.is_empty());
    assert!(anchor.metadata.fold.is_empty());
    Ok(())
}
