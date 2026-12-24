#[test]
fn review_opens_with_collapsed_trait_implementation() -> crate::error::Result<()> {
    use crate::review_document::ReadOnlyPlanReview;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_plan::DeclarationDesign;

    let proposed = "struct Trace;\n\nimpl Sink for Trace {\n    fn record(&self);\n}\n";
    let mut plan = forge_plan::references::fixtures::scoring_plan();
    plan.design = Some(DeclarationDesign::scratch(
        [("trace.rs".into(), proposed.into())].into(),
    )?);
    let review = ReadOnlyPlanReview::new(
        DocumentId("plan".into()),
        ViewId("review".into()),
        crate::fixture::source(plan)?,
        Default::default(),
    )?;
    assert!(
        review
            .snapshot()
            .block
            .iter()
            .any(|block| block.text.row(0) == Some("impl Sink for Trace {}"))
    );
    Ok(())
}

#[test]
fn spacing_cleanup_keeps_blank_walkthrough_anchors() -> crate::error::Result<()> {
    let row = |id: &str, text: &str| -> crate::error::Result<_> {
        Ok(super::BufferBlock {
            id: super::BlockId(id.into()),
            text: super::BufferText::from_rows([text])?,
            metadata: Default::default(),
        })
    };
    let blocks = vec![
        row("plan:section:changes", "Changes")?,
        row("declaration", "fn open();")?,
        row("spacer:1", "")?,
        row("spacer:2", "")?,
        super::walkthrough_anchor(0)?,
        row("spacer:3", "")?,
        super::walkthrough_anchor(1)?,
        row("spacer:4", "")?,
        row("plan:section:changes:separator", "")?,
        row("plan:section:tests", "Tests")?,
    ];
    let kept = super::filtered_blocks(blocks, &super::HashSet::new(), true, false)?;
    assert_eq!(
        kept.iter()
            .map(|block| block.id.0.as_str())
            .collect::<Vec<_>>(),
        [
            "plan:section:changes",
            "declaration",
            "spacer:1",
            "plan:walkthrough:1",
            "spacer:3",
            "plan:walkthrough:2",
            "spacer:4",
            "plan:section:changes:separator",
            "plan:section:tests",
        ]
    );
    Ok(())
}

use super::walkthrough::{walkthrough_positions, walkthrough_rows};

#[test]
fn walkthrough_reunites_a_signature_with_its_detached_doc_comment() -> crate::error::Result<()>
{
    use forge_diff::{DisplayHunk, DisplayRow, DisplaySource};
    use forge_syntax::source::{SourceCoordinate, SourceSide};

    let path = "worker.rs";
    let source = super::super::calls::insert(
        path,
        "impl Worker {\n    /// Opens pending work.\n    fn open(\n        &self,\n        queue: Queue,\n    ) -> Result<()>;\n}\n",
        &[],
        true,
    )?;
    let step = forge_plan::DesignWalkthroughComment {
        path: path.into(),
        symbol: "Worker::open".into(),
        title: None,
        comment: "Acquire the lease first.".into(),
    };
    let anchors = || walkthrough_rows(path, &source, &[(0, &step)]);
    let (locations, _) = anchors()?;
    let heading = source.declaration_row[&1];
    let signature = source.declaration_row[&2]..=source.declaration_row[&5];
    let lines: Vec<_> = source.declaration.text.lines().collect();
    let excerpt =
        |range: std::ops::Range<usize>, group_index| super::super::review_diff::ReviewHunk {
            group: DisplayHunk::context(0..0, range.clone()),
            row: range
                .map(|line| DisplayRow {
                    group_index,
                    text: lines[line].into(),
                    source: DisplaySource::Context(SourceCoordinate {
                        side: SourceSide::New,
                        line,
                        byte_column: 0,
                    }),
                    raw_id: None,
                    comparison: Default::default(),
                })
                .collect(),
            contextual: false,
        };
    let mut diff = super::super::review_diff::FileDiff {
        gaps: Default::default(),
        changes: Default::default(),
        old_path: None,
        new_path: Some(path.into()),
        hunk: vec![
            excerpt(*signature.start()..*signature.end() + 1, 0),
            excerpt(heading..heading + 1, 1),
        ],
    };
    let positions =
        walkthrough_positions(&mut diff, SourceSide::New, &source, locations);
    assert_eq!(positions.steps[signature.end()], [0]);
    assert_eq!(positions.documentation[&heading], *signature.start());
    assert_eq!(diff.hunk.len(), 2);

    diff.hunk.remove(0);
    let (locations, _) = anchors()?;
    let positions =
        walkthrough_positions(&mut diff, SourceSide::New, &source, locations);
    assert_eq!(positions.steps[signature.end()], [0]);
    assert_eq!(positions.documentation[&heading], *signature.start());
    let supplemental = &diff.hunk[1];
    assert!(supplemental.contextual);
    let visible: Vec<_> = supplemental
        .row
        .iter()
        .filter_map(DisplayRow::new_coordinate)
        .map(|coordinate| coordinate.line)
        .collect();
    assert!(signature.into_iter().all(|row| visible.contains(&row)));
    Ok(())
}

#[test]
fn detached_documentation_moves_above_the_signature_and_hides_its_empty_hunk()
-> crate::error::Result<()> {
    let block = |id: &str, text: &str| -> crate::error::Result<_> {
        Ok(super::BufferBlock {
            id: super::BlockId(id.into()),
            text: super::BufferText::from_rows([text])?,
            metadata: Default::default(),
        })
    };
    let mut blocks = vec![
        block("file:hunk:0", "@@")?,
        block("file:hunk:0:row:0", "fn open(")?,
        block("file:hunk:0:row:1", ") -> Result<()>;")?,
        super::walkthrough_anchor(0)?,
    ];
    super::fold(&mut blocks, 0, "file:hunk:0", Default::default())?;
    blocks.push(block("file:hunk:1", "@@")?);
    blocks.push(block("file:hunk:1:row:0", "/// Opens pending work.")?);
    super::fold(&mut blocks, 4, "file:hunk:1", Default::default())?;
    let docs = blocks[5].id.clone();
    let declaration = blocks[1].id.clone();
    let detached_hunk = blocks[4].id.clone();
    let end = super::BlockAnchor {
        block: docs.clone(),
        position: super::TextPosition { row: 1, column: 0 },
    };
    let mut hidden = super::HashSet::new();
    let rendered = super::attach_walkthrough_documentation(
        blocks,
        &[(docs.clone(), end)].into(),
        [(declaration, vec![docs])].into(),
        &mut hidden,
    )?;
    assert!(hidden.contains(&detached_hunk));
    let rendered = super::filtered_blocks(rendered, &hidden, false, false)?;
    let document = forge_buffer::document::BufferDocument::new(
        forge_buffer::identity::DocumentId("plan:review".into()),
        rendered,
    )?;
    assert_eq!(
        (&document)
            .into_iter()
            .filter_map(|block| block.text.row(0))
            .collect::<Vec<_>>(),
        [
            "@@",
            "/// Opens pending work.",
            "fn open(",
            ") -> Result<()>;",
            ""
        ],
    );

    Ok(())
}

#[test]
fn file_headings_show_only_declaration_deltas_and_read_legacy_summaries()
-> crate::error::Result<()> {
    use forge_plan::DeclarationDesign;
    use forge_plan::design::{DeclarationDelta, PlanFileSummary};
    let mut plan = forge_plan::references::fixtures::scoring_plan();
    let mut design = DeclarationDesign::scratch(
        [
            ("app.rs".into(), "pub fn app();\n".into()),
            ("legacy.rs".into(), "pub fn legacy();\n".into()),
            ("missing.rs".into(), "pub fn missing();\n".into()),
            ("imports.rs".into(), "use std::path::Path;\n".into()),
            (
                "Cargo.toml".into(),
                "[package]\nname = \"example\"\nversion = \"0.1.0\"\n".into(),
            ),
        ]
        .into(),
    )?;
    assert!(design.parsed()?.file_summary.is_empty());
    plan.design = Some(design.clone());
    let original = super::render(&plan)?.markdown;
    assert!(original.contains("app.rs\n@@ +1 -0\n"));
    let counts = &mut design.parsed_mut()?.file_summary;
    counts.insert(
        "app.rs".into(),
        PlanFileSummary::Delta(DeclarationDelta {
            added: 1,
            modified: 0,
            removed: 0,
        }),
    );
    counts.insert("Cargo.toml".into(), PlanFileSummary::Lines);
    counts.insert("legacy.rs".into(), PlanFileSummary::Lines);
    counts.insert(
        "imports.rs".into(),
        PlanFileSummary::Declarations(DeclarationDelta {
            added: 0,
            modified: 1,
            removed: 0,
        }),
    );
    plan.design = Some(design);
    let rendered = super::render(&plan)?.markdown;
    assert!(rendered.contains("app.rs +1\n@@ +1 -0\n"));
    assert!(rendered.contains("legacy.rs +1\n@@ +1 -0\n"));
    assert!(rendered.contains("missing.rs\n@@ +1 -0\n"));
    assert!(rendered.contains("imports.rs\n@@ +1 -0\n"));
    assert!(rendered.contains("Cargo.toml\n@@ +3 -0\n"));
    Ok(())
}
