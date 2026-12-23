use forge_buffer::width::WidthProfile;
use forge_harness::error::Result;
use forge_plan::implementation_report::{
    Deviation, ExecutionReview, ImplementationFile, ImplementationReport, ImplementationReportRef,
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

#[test]
fn execution_report_projects_only_deviations() -> Result<()> {
    let mut report = report();
    let review = report.review.as_mut().unwrap();
    review.markdown = "## Implementation\n\nUpdated the cache.".into();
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
    let document = report.review_document("execution-report-1")?;
    let design = document.design.as_ref().unwrap();
    assert!(design.document.walkthrough.is_empty());
    assert!(!design.baseline["src/cache.rs"].text.contains("same"));
    assert!(!design.proposed_source["src/cache.rs"].contains("same"));
    assert!(design.proposed_source["src/cache.rs"].contains("u64"));
    assert!(design.baseline["src/cache.rs"].text.contains("u32"));
    assert!(!design.proposed_source.contains_key("src/old.rs"));
    assert!(!design.baseline.contains_key("src/new.rs"));
    let rendered = render(&document)?;
    assert!(rendered.markdown.contains("Plan deviations"));
    assert!(rendered.markdown.contains("config.json"));
    // Saved reports with explanations still attach them to the original files.
    report.review.as_mut().unwrap().explanations.push(
        forge_plan::implementation_report::Explanation {
            ids: vec!["changed".into()],
            reason: "Cache sizes need wider counters.".into(),
        },
    );
    let saved = report.review_document("execution-report-1")?;
    let notes = saved.design.unwrap().document.walkthrough;
    assert_eq!(notes.len(), 1);
    assert_eq!(notes[0].path, "src/cache.rs");
    assert_eq!(notes[0].comment, "Cache sizes need wider counters.");
    Ok(())
}

#[test]
fn execution_report_nests_file_folds_directly_under_deviations() -> Result<()> {
    let mut report = report();
    let review = report.review.as_mut().unwrap();
    review.markdown = "Updated parcel estimates.".into();
    review.checks = vec!["Parcel verification passed.".into()];
    report.file = ["estimate.rs", "distance.rs"]
        .map(|path| ImplementationFile {
            path: format!("src/{path}"),
            internal: Vec::new(),
            contract: vec!["Updated the return type.".into()],
        })
        .into();
    let projected = project_report(report)?;
    let row = |suffix| {
        projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == format!("parcel:implementation-report{suffix}"))
            .unwrap()
    };
    assert!(!row("").metadata.fold[0].closed);
    let indent = |suffix| row(suffix).metadata.layout.as_ref().unwrap().indent;
    for heading in [":implementation", ":verification", ":deviations"] {
        assert!(row(heading).metadata.fold[0].closed);
        assert_eq!(indent(heading), indent(":implementation"));
    }
    let deviations = row(":deviations");
    assert_eq!(deviations.text.row(0), Some("Plan deviations · 2 files"));
    assert_eq!(
        deviations.metadata.fold[0].end.block,
        row(":file:1:details").id
    );
    assert_eq!(row(":file:0").text.row(0), Some("src/estimate.rs"));
    for heading in [":file:0", ":file:1"] {
        assert!(row(heading).metadata.fold[0].closed);
        assert_eq!(indent(heading), indent(":deviations") + 2);
    }
    Ok(())
}

#[test]
fn execution_report_omits_the_deviations_fold_without_changed_files() -> Result<()> {
    let mut report = report();
    report.review.as_mut().unwrap().markdown = "Recorded parcel estimates.".into();
    let projected = project_report(report)?;
    assert!(
        projected
            .entry
            .block
            .iter()
            .all(|block| block.id.0 != "parcel:implementation-report:deviations")
    );
    Ok(())
}

fn project_report(report: ImplementationReport) -> Result<super::ProjectedEntry> {
    let mut exchange = forge_exchange::test_support::running_exchange("parcel");
    exchange.append_content_node(forge_exchange::ExchangeNode::ImplementationReport {
        id: "parcel:implementation-report".into(),
        reference: ImplementationReportRef {
            object_id: "saved-report".into(),
            files: report.file.len(),
            helpers: 0,
            incomplete: false,
        },
        report: Some(std::sync::Arc::new(report)),
    });
    super::project_exchange_at(&exchange, 0)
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
            review: None,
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
