use forge_harness::error::Result;
use forge_buffer::width::WidthProfile;
use forge_plan::implementation_report::{
    Deviation, ExecutionReview, Explanation, ImplementationReport,
};
use forge_plan_review::{design_review::render, review_annotation::relocate_annotations};

fn report() -> ImplementationReport {
    ImplementationReport {
        original_revision: 1,
        accepted_revision: 2,
        review: Some(ExecutionReview::default()),
        revisions: Vec::new(),
        file: Vec::new(),
        unavailable: Vec::new(),
    }
}

/// Cover grouped reasons, stale or duplicate IDs and conforming sibling declarations.
#[test]
fn execution_report_requires_current_explanations_and_projects_only_deviations() -> Result<()> {
    let mut report = report();
    let review = report.review.as_mut().unwrap();
    assert!(review.validate().is_err());
    review.markdown = "## Implementation\n\nUpdated the cache.".into();
    review.validate()?;
    for (id, path, before, after) in [
        (
            "changed",
            "src/cache.rs",
            Some("pub fn same();\npub fn load() -> u32;\n"),
            Some("pub fn same();\npub fn load() -> u64;\n"),
        ),
        ("removed", "src/old.rs", Some("pub fn removed();\n"), None),
        ("new", "src/new.rs", None, Some("pub fn added();\n")),
        (
            "config",
            "config.json",
            Some(r#"{"size":1}"#),
            Some(r#"{"size":2}"#),
        ),
    ] {
        review.deviations.push(Deviation {
            id: id.into(),
            path: path.into(),
            accepted: before.map(str::to_owned),
            implemented: after.map(str::to_owned),
        });
    }
    assert!(review.validate().is_err());
    review.explanations.push(Explanation {
        ids: vec![
            "changed".into(),
            "new".into(),
            "removed".into(),
            "config".into(),
        ],
        reason: " ".into(),
    });
    assert!(review.validate().is_err());
    review.explanations[0].reason = "Cache sizes need wider counters.".into();
    review.explanations[0].ids.push("new".into());
    assert!(review.validate().is_err());
    *review.explanations[0].ids.last_mut().unwrap() = "stale".into();
    assert!(review.validate().is_err());
    review.explanations[0].ids.pop();
    review.validate()?;
    let document = report.review_document("execution-report-1")?;
    let design = document.design.as_ref().unwrap();
    assert_eq!(design.document.walkthrough.len(), 4);
    assert!(!design.baseline["src/cache.rs"].text.contains("same"));
    assert!(!design.proposed_source["src/cache.rs"].contains("same"));
    assert!(design.proposed_source["src/cache.rs"].contains("u64"));
    assert!(design.baseline["src/cache.rs"].text.contains("u32"));
    assert!(!design.proposed_source.contains_key("src/old.rs"));
    assert!(!design.baseline.contains_key("src/new.rs"));
    let rendered = render(&document)?;
    assert!(rendered.markdown.contains("Plan deviations"));
    assert!(rendered.markdown.contains("config.json"));
    Ok(())
}

#[test]
fn saved_comments_follow_moved_prose_and_renamed_rows() -> Result<()> {
    let mut plan = forge_plan::references::fixtures::scoring_plan();
    plan.design.as_mut().unwrap().document.design =
        "Each round has a total.\n\nKeep the totals.\n\n`score` returns the round.\n\nRecord the winner.".into();
    let before = render(&plan)?;
    let line = |text| {
        before
            .markdown
            .lines()
            .position(|row| row.contains(text))
            .unwrap() as u32
            + 1
    };
    let comments = vec![forge_plan_review::review_annotation::ReviewAnnotation {
        id: "totals".into(),
        parent_id: None,
        anchor: None,
        attachments: Vec::new(),
        source: forge_plan::PlanAnnotationInput {
            start_line: line("Keep the totals."),
            end_line: line("`score` returns the round."),
            body: "Explain the result.".into(),
            attachments: Vec::new(),
            thread_context: None,
            diff: None,
        },
    }];
    plan.design.as_mut().unwrap().document.design =
        "Keep the totals.\n\n`score` returns the round.\n\nRecord the winner.".into();
    let moved = render(&plan)?;
    let (comments, dropped) = relocate_annotations(&before, &moved, comments);
    assert!(dropped.is_empty());
    plan.design.as_mut().unwrap().document.design =
        "Keep the totals.\n\n`tally` returns the round.\n\nRecord the winner.".into();
    let renamed = render(&plan)?;
    let (comments, dropped) = relocate_annotations(&moved, &renamed, comments);
    assert!(dropped.is_empty());
    let source = &comments[0].source;
    let rows: Vec<_> = renamed.markdown.lines().collect();
    assert_eq!(rows[source.start_line as usize - 1], "Keep the totals.");
    assert_eq!(
        rows[source.end_line as usize - 1],
        "`tally` returns the round."
    );
    Ok(())
}

#[test]
fn stored_crlf_flows_open_in_review() {
    let mut canonical = forge_plan::document::test_fixture("plan", "Review a flow.");
    let mut design = forge_plan::DeclarationDesign::default();
    design.document.objective = "Expose shared state.".into();
    design.document.background = "The fixture contains the declarations under review.".into();
    design.document.requirements = vec!["Preserve the declared behavior.".into()];
    design.document.design = "Use a focused state owner.".into();
    design.document.flows = concat!(
        "## Flow\r\nRuns once.\r\n\r\n```mermaid\r\nflowchart TD\r\n  a --> b\r\n```\r\n\r\n\r\n",
        "## Retry\r\nRuns again.\r\n\r\n```mermaid\r\nflowchart TD\r\n  b --> c\r\n```\r\n",
        "## Finish\r\nStops the flow.\r\n\r\n```mermaid\r\nflowchart TD\r\n  c --> d\r\n```",
    )
    .into();
    design.proposed_source.insert(
        "state.rs".into(),
        "/// Owns shared state.\npub struct State;\n".into(),
    );
    design.parsed = forge_plan::DeclarationDesign::scratch(design.proposed_source.clone())
        .unwrap()
        .parsed;
    canonical.design = Some(design);
    let (blocks, _) =
        forge_plan_review::project_fixture(&canonical, &WidthProfile::default()).unwrap();
    let row = |id: &str| blocks.iter().find(|block| block.id.0 == id).unwrap();
    let flow_heading = row("plan:metadata:flows:0");
    assert_eq!(flow_heading.text.wire_rows(), ["## Flow"]);
    assert!(
        flow_heading
            .metadata
            .decoration
            .iter()
            .any(|decoration| decoration.range.end.column == "## Flow".len())
    );
    for (start, end) in [(0, 6), (9, 15), (16, 22)] {
        let id = format!("plan:metadata:flows:{start}");
        let [fold] = row(id.as_str()).metadata.fold.as_slice() else {
            panic!("expected one fold on {id}");
        };
        assert_eq!(fold.id.0, id);
        assert!(fold.closed);
        assert_eq!(fold.end.block.0, format!("plan:metadata:flows:{end}"));
        assert_eq!(fold.end.position.row, 1);
    }
    for (heading, separator) in [
        ("plan:metadata:flows:9", "plan:metadata:flows:7"),
        ("plan:metadata:flows:16", "plan:metadata:flows:separator:16"),
    ] {
        let index = blocks
            .iter()
            .position(|block| block.id.0 == heading)
            .unwrap();
        assert_eq!(blocks[index - 1].id.0, separator);
        assert_eq!(blocks[index - 1].text.wire_rows(), [""]);
    }
}
