use forge_buffer::identity::BlockId;
use forge_buffer::node::NodeKind;
use forge_buffer::width::WidthProfile;
use forge_buffer::{ContractError, width::LayoutWidth};
use forge_buffer::{
    identity::{FoldId, InputSequence},
    node::{NodeDisplay, NodeState},
};
use forge_diff_view::file_header::{FileChange, line_count_suffix};
use forge_diff_view::presentation::{CommitRole, CommitSummary};
use forge_diff_view::view::suggestion::{SuggestionPages, project};
use forge_diff_view::view::{
    controller::{DiffView, ExpansionChange, ExpansionState, OpenIntent},
    model::NodeRef,
};
use forge_markdown::markdown::MarkdownRenderer;
use forge_markdown::{markdown::RenderedMarkdown, suggestion::SuggestionTarget};

#[test]
fn head_summary_keeps_the_source_branch_and_clips_unicode_subjects() {
    let subject = "界".repeat(100);
    let summary = CommitSummary {
        oid: "ac65289fe0000000000000000000000000000000",
        reference: "fork/topic",
        subject: &subject,
        role: CommitRole::Head,
    };
    let chunks = summary.chunks(0);
    let text: String = chunks.iter().map(|chunk| chunk.text.as_str()).collect();
    assert_eq!(text, format!("ac65289 fork/topic {}…", "界".repeat(80)));
    assert_eq!(chunks[0].capture, "ForgeStatusObjectId");
    assert_eq!(chunks[2].capture, "ForgeStatusBranch");
}

#[test]
fn file_header_fits_path_and_counts_in_display_cells() -> Result<(), ContractError> {
    let path = "workspace/project/src/界.rs";
    for (columns, expected) in [
        (80, "Modified workspace/project/src/界.rs +12 -3"),
        (27, "Modified …/src/界.rs +12 -3"),
        (4, "….rs"),
    ] {
        let profile = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let width = LayoutWidth::from(&profile);
        let chunks =
            FileChange::Modified.fitted_header(width, path, line_count_suffix(12, 3).to_vec())?;
        let row: String = chunks.iter().map(|chunk| chunk.text.as_str()).collect();
        assert_eq!(row, expected);
        assert!(width.cells(&row, 0)? <= columns);
    }
    Ok(())
}

fn review_view() -> DiffView {
    use forge_buffer::{identity::*, region::*};
    use forge_diff_view::view::model::*;
    DiffView {
        instance: DiffViewInstance {
            document: DocumentId("review".into()),
            id: DiffViewInstanceId("changes".into()),
            scope: ScopeId("revision".into()),
        },
        epoch: Epoch(1),
        options: None,
        region: DocumentRegion {
            span: BlockSpan {
                start: Boundary::DocumentStart,
                end: Boundary::DocumentEnd,
            },
            layout: RegionLayout {
                width: Default::default(),
                indent_cells: 2,
                parent: None,
            },
        },
        expansion: Default::default(),
    }
}

fn file_version() -> forge_diff_view::view::model::FileVersion {
    use forge_diff_view::view::model::*;
    FileVersion {
        file: FileId("file".into()),
        comparison: ComparisonId("pair".into()),
    }
}

#[test]
fn split_membership_keeps_section_order_and_marks_duplicate_anchors_ambiguous() {
    use forge_buffer::change::ChangeLine;
    use forge_diff_view::view::{
        anchor::*,
        grouping::{DiffGrouping, Listing},
        model::*,
    };
    let view = review_view();
    let version = file_version();
    for membership in [
        Membership::Lines(vec![ChangeLine::After(1)]),
        Membership::Subjects(vec![SubjectId("definition".into())]),
    ] {
        let file = DiffFile {
            version: version.clone(),
            path: "a.lua".into(),
            previous_path: None,
            label: FileLabel::Text("Changed".into()),
            counts: None,
            membership,
            fold: InitialFold::Fixed,
        };
        let sections = ["unviewed", "viewed"].map(|name| {
            (
                DiffSection {
                    id: SectionId(name.into()),
                    heading: None,
                    file_count: None,
                    changes: None,
                    fold: InitialFold::Fixed,
                },
                vec![file.clone()],
            )
        });
        let listing = Listing::new(view.stamp(), sections.into()).unwrap();
        let page = listing
            .sections(SectionRequest {
                view: view.stamp(),
                cursor: None,
            })
            .unwrap();
        assert_eq!(
            page.sections
                .iter()
                .map(|s| (s.id.0.as_str(), s.file_count))
                .collect::<Vec<_>>(),
            [("unviewed", Some(1)), ("viewed", Some(1))]
        );
        let mut anchors = AnchorIndex::new(view.instance.clone());
        for section in page.sections {
            let files = listing
                .files(FileRequest {
                    view: view.stamp(),
                    section: section.id.clone(),
                    cursor: None,
                })
                .unwrap();
            assert_eq!(files.files[0].membership, file.membership);
            let placement = FilePlacement {
                file: version.file.clone(),
                section: section.id,
            };
            let block = BlockId(placement.section.0.clone());
            anchors.attach("line", placement, block);
        }
        assert_eq!(
            anchors.resolve(&view.instance, &"line"),
            Resolution::Detached(DetachReason::Ambiguous)
        );
    }
}

#[test]
fn changed_layout_rejects_a_page_for_the_previous_indent() {
    use forge_buffer::change::ChangeLine;
    use forge_diff_view::view::{model::*, projection::PageRequest};
    let mut view = review_view();
    let version = file_version();
    let membership = Membership::Lines(vec![ChangeLine::After(1)]);
    let file = DiffFile {
        version: version.clone(),
        path: "a.lua".into(),
        previous_path: None,
        label: FileLabel::Text("Changed".into()),
        counts: None,
        membership,
        fold: InitialFold::Fixed,
    };
    let placement = FilePlacement {
        file: version.file.clone(),
        section: SectionId("viewed".into()),
    };
    let node = NodeState::new(
        FoldId(placement.section.0.clone()),
        NodeKind::File,
        NodeDisplay::Heading,
    );
    let request = PageRequest {
        view: view.stamp(),
        placement: placement.clone(),
        version: version.clone(),
        membership: file.membership.clone(),
        loaded_rows: 0,
        node: NodeRef {
            id: node.id.clone(),
            generation: node.generation,
        },
        layout: view.region.layout.clone(),
        limits: forge_diff_view::view::page_limits(),
    };
    assert!(view.accepts(&request, &node, &placement, &file));
    view.region.layout.indent_cells += 1;
    assert!(!view.accepts(&request, &node, &placement, &file));
}

#[test]
fn review_commands_reject_stage_and_allow_pin() {
    use forge_buffer::identity::*;
    use forge_diff_view::view::{action::*, model::*};
    let view = review_view();
    let version = file_version();
    let placement = FilePlacement {
        file: version.file.clone(),
        section: SectionId("viewed".into()),
    };
    let block = BlockId(placement.section.0.clone());
    let selection = Selection {
        request: SelectionRequest {
            instance: view.instance.clone(),
            revision: DocumentRevision(1),
            first: block.clone(),
            last: block,
            mode: SelectionMode::Node,
        },
        items: vec![SelectedFile {
            placement,
            version: version.clone(),
            changes: vec![],
            subjects: vec![],
            source: None,
        }],
    };
    let commands = Commands {
        instance: &view.instance,
        revision: DocumentRevision(1),
        authorized: &|item| item.version == version,
        commands: &|_| vec!["pin"],
        dispatch: &|_, _| Ok(ActionResult::Unchanged),
    };
    assert!(commands.execute(selection.clone(), "stage").is_err());
    assert!(matches!(
        commands.execute(selection, "pin"),
        Ok(ActionResult::Unchanged)
    ));
}

#[test]
fn continuation_obeys_latest_intent_and_retirement() {
    let mut node = NodeState::new(FoldId("file".into()), NodeKind::File, NodeDisplay::Heading);
    node.more = true;
    node.generation = 4;
    let open = OpenIntent {
        generation: 4,
        sequence: InputSequence(71),
        open: true,
    };
    let close = OpenIntent {
        sequence: InputSequence(72),
        open: false,
        ..open
    };
    let mut view = ExpansionState::default();
    assert_eq!(view.request(&node, open), ExpansionChange::Load);
    assert_eq!(view.request(&node, close), ExpansionChange::Unchanged);
    node.loaded_rows = 128;
    view.settle(
        &NodeRef {
            id: node.id.clone(),
            generation: open.generation,
        },
        open.sequence,
    );
    assert!(view.current(&node.id, close));
    assert_eq!(view.ready(&node), ExpansionChange::Unchanged);
    node.generation += 1;
    let next = OpenIntent {
        generation: 5,
        sequence: InputSequence(73),
        ..open
    };
    assert_eq!(
        view.request(&node, next),
        ExpansionChange::Publish { open: true }
    );
    view.retire(&NodeRef {
        id: node.id.clone(),
        generation: 4,
    });
    assert!(view.current(&node.id, next));
    view.settle(
        &NodeRef {
            id: node.id.clone(),
            generation: next.generation,
        },
        next.sequence,
    );
    assert!(!view.current(&node.id, next));
}

fn render(replacement: &str) -> RenderedMarkdown {
    render_pages(replacement, None, 1).0
}

fn render_pages(
    replacement: &str,
    retained: Option<&SuggestionPages>,
    pages: usize,
) -> (RenderedMarkdown, SuggestionPages) {
    let target = SuggestionTarget {
        path: "nvim/init.lua".into(),
        language: "lua".into(),
        first_line: 5,
        lines: vec!["call()".into()],
    };
    let mut rendered = MarkdownRenderer::render(
        BlockId("reply".into()),
        &format!("Before.\n\n```suggestion 5-5\n{replacement}```\n\nAfter."),
        &WidthProfile::default(),
    )
    .unwrap();
    let stream = project(&mut rendered, &target, retained, pages)
        .unwrap()
        .unwrap();
    rendered.block.validate().unwrap();
    (rendered, stream)
}

#[test]
fn suggestion_comment_preserves_context_and_original_target() {
    let rendered = render("-- comment\ncall()\n");
    let preview = rendered.suggestion.unwrap();
    let rows: Vec<_> = rendered.block.text.rows().collect();
    let first = preview.rows.start;
    assert!(rows[first].ends_with("nvim/init.lua +1 -0"));
    assert_eq!(rows[first + 1], "@@ -5,1 +5,2 @@");
    assert_eq!(
        &rows[first + 2..preview.rows.end],
        &["-- comment", "call()"]
    );
    assert!(
        rows[preview.rows.end..]
            .iter()
            .any(|row| row.contains("After."))
    );
    let metadata = rendered.block.metadata;
    for (capture, expected) in [("ForgeDeleteRange", "-5,1"), ("ForgeAddRange", "+5,2")] {
        let span = metadata
            .decoration
            .iter()
            .find(|mark| mark.range.start.row == first + 1 && mark.capture == capture)
            .expect("missing suggestion hunk range highlight");
        assert_eq!(
            &rows[first + 1][span.range.start.column..span.range.end.column],
            expected
        );
    }
    assert_eq!(metadata.fold.len(), 2);
    assert_eq!(metadata.fold[0].start.row, first + 1);
    assert_eq!(metadata.fold[1].start.row, first);
    assert!(
        metadata
            .fold
            .iter()
            .all(|fold| fold.end.position.row == preview.rows.end)
    );
    let gutter = &metadata.gutter;
    assert_eq!(gutter.len(), 2);
    assert_eq!(gutter[0].position.row, first + 2);
    assert_eq!(gutter[0].chunk[2].text.trim(), "5");
    assert_eq!(gutter[1].chunk[0].text.trim(), "5");
    assert_eq!(gutter[1].chunk[2].text.trim(), "6");
    assert!(
        rendered
            .code
            .iter()
            .any(|code| code.language == "lua" && code.row.len() == 2)
    );
    let target = metadata
        .target
        .iter()
        .find(|target| target.id == preview.target)
        .unwrap();
    assert_eq!(target.range.start.row..target.range.end.row, preview.rows);
    assert_eq!(preview.edit.original, ["call()"]);
    assert_eq!(preview.edit.replacement, ["-- comment", "call()"]);
}

#[test]
fn suggestion_empty_body_deletes_one_line() {
    let rendered = render("");
    let preview = rendered.suggestion.unwrap();
    assert!(preview.edit.replacement.is_empty());
    assert!(rendered.block.text.rows().any(|row| row.ends_with("+0 -1")));
    assert!(
        rendered
            .block
            .text
            .rows()
            .any(|row| row == "@@ -5,1 +4,0 @@")
    );
    assert!(
        rendered
            .block
            .metadata
            .decoration
            .iter()
            .any(|span| span.capture == "ForgeDeleteBg")
    );
}

#[test]
fn suggestion_across_pages_keeps_one_heading_and_all_source_rows() {
    let replacement = "new()\n".repeat(260);
    let (first, stream) = render_pages(&replacement, None, 1);
    assert_eq!(first.block.metadata.gutter.len(), 128);
    assert_eq!(first.block.metadata.section[0].revision, 1);
    assert_eq!(first.suggestion.unwrap().edit.replacement.len(), 260);
    let (second, successor) = render_pages(&replacement, Some(&stream), 2);
    assert_eq!(second.block.metadata.gutter.len(), 256);
    assert_eq!(second.block.metadata.section[0].revision, 2);
    assert_eq!(stream.pages(), 1);
    assert_eq!(successor.pages(), 2);
    let (rendered, _) = render_pages(&replacement, Some(&successor), 3);
    assert!(rendered.block.metadata.section.is_empty());
    assert_eq!(
        rendered
            .block
            .text
            .rows()
            .filter(|row| row.starts_with("@@"))
            .count(),
        1
    );
    assert_eq!(rendered.block.metadata.gutter.len(), 261);
    assert!(
        rendered
            .block
            .text
            .rows()
            .any(|row| row.ends_with("+260 -1"))
    );
    for capture in ["ForgeAddBg", "ForgeDeleteBg"] {
        assert!(
            rendered
                .block
                .metadata
                .decoration
                .iter()
                .any(|span| span.capture == capture)
        );
    }
}
