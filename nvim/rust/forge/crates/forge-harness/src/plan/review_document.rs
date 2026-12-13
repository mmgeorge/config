pub use forge_plan_review::review_document::*;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::review_annotation::{
        AnnotationSession, ReviewAnnotation, ReviewAnnotationStore,
    };
    use forge_buffer::{
        identity::{DocumentId, InputSequence, ViewId},
        input::DocumentInput,
        patch::BufferSnapshot,
        width::WidthProfile,
    };
    /// A comment on prose rows, which share their section's navigation target, keeps its rows
    /// by their rendered text when a review edit moves later rows.
    #[tokio::test]
    async fn comment_on_shared_section_rows_keeps_its_text_after_test_deletion() {
        let temporary = tempfile::tempdir().unwrap();
        let file = PlanFileStore::new(temporary.path().join("data"), temporary.path()).unwrap();
        crate::checks::configure_fixture(&file.workspace);
        let mut canonical = crate::plan::document::test_fixture("plan", "Review prose.");
        let mut design = crate::plan::DeclarationDesign::default();
        design.document.objective = "Expose shared state.".into();
        design.document.background = "The fixture contains the declarations under review.".into();
        design.document.requirements = vec!["Preserve the declared behavior.".into()];
        design.document.design =
            "Use a focused state owner.\n\nReturn every share in order.\n\nReject an empty part count."
                .into();
        design.document.tests = vec![crate::plan::design_tests::DesignTestFile {
            file: "tests.rs".into(),
            cases: ["first_case", "second_case"]
                .map(|name| crate::plan::design_tests::DesignTestCase {
                    name: name.into(),
                    target: None,
                    change: crate::plan::design_tests::DesignTestChange::New,
                    description: "covers one case".into(),
                })
                .into(),
        }];
        design.proposed_source.insert(
            "state.rs".into(),
            "/// Owns shared state.\npub struct State;\n".into(),
        );
        design.parsed = crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())
            .unwrap()
            .parsed;
        canonical.design = Some(design);
        file.write_working_document("session", "plan", &canonical)
            .unwrap();
        let (submitted, rendered, checksum) = file
            .submit_document_revision("session", "plan", 1, 1)
            .unwrap();
        let rows = rendered.markdown.lines().collect::<Vec<_>>();
        let line_of = |rows: &[&str], text: &str| {
            rows.iter()
                .position(|row| row.contains(text))
                .map(|index| index as u32 + 1)
                .unwrap()
        };
        let start = line_of(&rows, "Return every share in order.");
        let end = line_of(&rows, "Reject an empty part count.");
        let working = file.plan_dir("session", "plan").join("working.json");
        ReviewAnnotationStore::open(
            working.clone(),
            crate::plan::digest(&std::fs::read(&working).unwrap()),
        )
        .unwrap()
        .replace(vec![ReviewAnnotation {
            attachments: Vec::new(),
            parent_id: None,
            id: "comment".into(),
            anchor: None,
            source: crate::plan::PlanAnnotationInput {
                attachments: Vec::new(),
                thread_context: None,
                start_line: start,
                end_line: end,
                body: "Explain both rules.".into(),
                diff: None,
            },
        }])
        .unwrap();
        let (_, rendered, _) = file
            .remove_tests(
                "session",
                "plan",
                submitted.version,
                &checksum,
                &[crate::plan::DesignTestSelection {
                    file: "tests.rs".into(),
                    name: "first_case".into(),
                }],
                None,
            )
            .await
            .unwrap();
        let saved = ReviewAnnotationStore::open(
            working.clone(),
            crate::plan::digest(&std::fs::read(&working).unwrap()),
        )
        .unwrap()
        .annotation()
        .to_vec();
        let rows = rendered.markdown.lines().collect::<Vec<_>>();
        let source = &saved[0].source;
        assert_eq!(
            (
                rows[source.start_line as usize - 1],
                rows[source.end_line as usize - 1]
            ),
            (
                rows[line_of(&rows, "Return every share in order.") as usize - 1],
                rows[line_of(&rows, "Reject an empty part count.") as usize - 1]
            )
        );
    }

    /// Open the review of the submitted plan and request the rename preview at the declaration
    /// row containing `declaration`, `offset` characters into it.
    fn rename_preview(
        file: &PlanFileStore,
        checksum: &str,
        declaration: &str,
        offset: usize,
    ) -> (BufferSnapshot, serde_json::Value) {
        let mut source = file
            .capture_review_source("session", "plan", None, checksum)
            .unwrap();
        source.filter.show_tests = true;
        let id = DocumentId("rename".into());
        let document = ReadOnlyPlanReview::new(
            id.clone(),
            ViewId("view".into()),
            source,
            WidthProfile::default(),
            None,
        )
        .unwrap();
        let snapshot = document.snapshot();
        let rendered = snapshot
            .block
            .iter()
            .map(|block| block.text.wire_rows())
            .collect::<Vec<_>>();
        let (block, row, column) = snapshot
            .block
            .iter()
            .find_map(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .enumerate()
                    .find_map(|(row, text)| {
                        text.find(declaration)
                            .map(|column| (block.clone(), row, column + offset))
                    })
            })
            .unwrap_or_else(|| panic!("no declaration row in {rendered:#?}"));
        let target = block
            .metadata
            .target
            .iter()
            .find(|target| {
                (target.range.start.row, target.range.start.column) <= (row, column)
                    && (row, column) < (target.range.end.row, target.range.end.column)
            })
            .or_else(|| block.metadata.target.first())
            .cloned();
        let store = PlanReviewStore::default();
        let admission = store.admit(id.clone()).unwrap();
        store.insert(document, admission).unwrap();
        let result = store
            .action(
                DocumentInput {
                    document: id,
                    revision: snapshot.revision,
                    view: ViewId("view".into()),
                    sequence: InputSequence(1),
                    action: "rename_entity".into(),
                    block: block.id.clone(),
                    position: forge_buffer::block::TextPosition { row, column },
                    target: target.map(|target| target.id),
                },
                None,
            )
            .unwrap();
        (snapshot, result)
    }

    /// The rename preview lists every inline-code mention the rename rewrites, in narrative rows,
    /// test descriptions, flow text, and Mermaid labels, beside the declaration itself.
    #[test]
    fn rename_preview_lists_narrative_mentions() {
        let temporary = tempfile::tempdir().unwrap();
        let file = PlanFileStore::new(temporary.path().join("data"), temporary.path()).unwrap();
        crate::checks::configure_fixture(&file.workspace);
        let canonical = crate::plan::references::fixtures::scoring_plan();
        file.write_working_document("session", "plan", &canonical)
            .unwrap();
        let (_, _, checksum) = file
            .submit_document_revision("session", "plan", 1, 1)
            .unwrap();
        let (snapshot, result) = rename_preview(&file, &checksum, "fn score(", 3);
        let rows = snapshot
            .block
            .iter()
            .map(|block| {
                (
                    block.id.0.clone(),
                    block.text.row(0).unwrap_or("").to_owned(),
                )
            })
            .collect::<std::collections::HashMap<_, _>>();
        let mut previewed = result["rename"]["preview"]
            .as_array()
            .unwrap()
            .iter()
            .filter_map(|edit| {
                let block = edit["block"].as_str()?;
                let column = edit["column"].as_u64()? as usize;
                let row = &rows[block];
                (block.starts_with("plan:metadata:") || block.contains(":description:"))
                    .then(|| (row.trim().to_owned(), row[column..column + 5].to_owned()))
            })
            .collect::<Vec<_>>();
        previewed.sort();
        let mut expected = [
            "A[\"`play`\"] --> B[\"`score`\"]",
            "Call score once per round; play drives it.",
            "Each round calls `score`.",
            "• Keep score pure and leave scored alone.",
            "Rounds::score returns the round.",
            "`score` returns its round.",
        ]
        .map(|row| (row.to_owned(), "score".to_owned()))
        .to_vec();
        expected.sort();
        assert_eq!(previewed, expected);
    }

    /// The rename preview names every declaration already in the renamed symbol's scope, those the
    /// modified workspace file already declares as well as those the plan adds, so the editor can
    /// refuse a colliding name before it asks for confirmation; a rename to such a name sent anyway
    /// is refused and leaves the plan unchanged.
    #[test]
    fn rename_preview_lists_the_names_in_scope_and_apply_refuses_them() {
        let temporary = tempfile::tempdir().unwrap();
        let file = PlanFileStore::new(temporary.path().join("data"), temporary.path()).unwrap();
        crate::checks::configure_fixture(&file.workspace);
        let canonical = crate::plan::references::fixtures::existing_module_allocation_plan();
        let existing = &canonical.design.as_ref().unwrap().baseline["src/money.ts"].text;
        std::fs::create_dir_all(file.workspace.join("src")).unwrap();
        std::fs::write(file.workspace.join("src/money.ts"), existing).unwrap();
        file.write_working_document("session", "plan", &canonical)
            .unwrap();
        let (_, _, checksum) = file
            .submit_document_revision("session", "plan", 1, 1)
            .unwrap();
        let (_, result) = rename_preview(&file, &checksum, "function moneyAllocate(", 9);
        let existing_names = result["rename"]["existing_names"]
            .as_array()
            .unwrap_or_else(|| panic!("the preview names no existing names: {result}"))
            .iter()
            .filter_map(serde_json::Value::as_str)
            .collect::<Vec<_>>();
        assert_eq!(
            (result["rename"]["name"].as_str(), existing_names),
            (
                Some("moneyAllocate"),
                vec!["moneyAllocate", "moneyShare", "moneySplit"]
            )
        );
        let identity = result["rename"]["symbol"].as_str().unwrap();
        let working = file.read_working_document("session", "plan").unwrap();
        let refusal = file
            .rename_symbol_from_document("session", &working, identity, "moneyShare", None)
            .err()
            .map(|error| error.to_string());
        assert_eq!(
            refusal.as_deref(),
            Some("`moneyShare` already exists in this scope")
        );
        let unchanged = file.read_working_document("session", "plan").unwrap();
        assert_eq!(unchanged, working);
    }

    /// A rename rewrites rows of a section that holds a saved multi-row comment; the comment keeps
    /// its rows, matched by their text or their place in the section, rather than moving to the
    /// section's first row, which shares the rows' navigation target.
    #[test]
    fn rename_keeps_a_saved_comment_on_its_rows() {
        let temporary = tempfile::tempdir().unwrap();
        let file = PlanFileStore::new(temporary.path().join("data"), temporary.path()).unwrap();
        crate::checks::configure_fixture(&file.workspace);
        let mut canonical = crate::plan::references::fixtures::scoring_plan();
        canonical.design.as_mut().unwrap().document.design =
            "Each round has a total.\n\nKeep the totals.\n\n`score` returns the round.\n\nRecord the winner."
                .into();
        file.write_working_document("session", "plan", &canonical)
            .unwrap();
        let (submitted, rendered, checksum) = file
            .submit_document_revision("session", "plan", 1, 1)
            .unwrap();
        let line_of = |rendered: &crate::plan::RenderedPlan, text: &str| {
            rendered
                .markdown
                .lines()
                .position(|row| row.contains(text))
                .map(|index| index as u32 + 1)
                .unwrap()
        };
        let (start, end) = (
            line_of(&rendered, "Keep the totals."),
            line_of(&rendered, "`score` returns the round."),
        );
        let target = |line| {
            rendered
                .navigation
                .resolve_line(line)
                .unwrap()
                .target
                .clone()
        };
        let working = file.plan_dir("session", "plan").join("working.json");
        ReviewAnnotationStore::open(
            working.clone(),
            crate::plan::digest(&std::fs::read(&working).unwrap()),
        )
        .unwrap()
        .replace(vec![ReviewAnnotation {
            attachments: Vec::new(),
            parent_id: None,
            id: "comment".into(),
            anchor: Some(super::super::ReviewAnnotationAnchor {
                start: target(start),
                end: target(end),
            }),
            source: crate::plan::PlanAnnotationInput {
                attachments: Vec::new(),
                thread_context: None,
                start_line: start,
                end_line: end,
                body: "Explain both rules.".into(),
                diff: None,
            },
        }])
        .unwrap();
        let id = DocumentId("rename".into());
        let document = ReadOnlyPlanReview::new(
            id.clone(),
            ViewId("view".into()),
            file.capture_review_source("session", "plan", None, &checksum)
                .unwrap(),
            WidthProfile::default(),
            None,
        )
        .unwrap();
        let store = PlanReviewStore::default();
        let admission = store.admit(id.clone()).unwrap();
        store.insert(document, admission).unwrap();
        let index =
            crate::plan::references::PlanReferenceIndex::planned(&submitted, &file.workspace)
                .unwrap();
        let identity = index
            .definition
            .iter()
            .find(|((path, line, _), _)| path == "Rounds.rs" && *line == 2)
            .map(|(_, (identity, _))| identity.clone())
            .unwrap();
        let working_document = file.read_working_document("session", "plan").unwrap();
        assert_eq!(working_document.version, submitted.version);
        let (_, _, renamed, digest) = file
            .rename_symbol_from_document("session", &working_document, &identity, "tally", None)
            .unwrap();
        let mut source = super::super::review_source::EditableReviewSource::try_from(
            file.capture_review_source("session", "plan", None, &digest)
                .unwrap(),
        )
        .unwrap();
        store.prepare_update(&id, &mut source).unwrap();
        store.update(&id, source, submitted.version, None).unwrap();
        let saved = ReviewAnnotationStore::open(
            working.clone(),
            crate::plan::digest(&std::fs::read(&working).unwrap()),
        )
        .unwrap()
        .annotation()
        .to_vec();
        let rows = renamed.markdown.lines().collect::<Vec<_>>();
        let source = &saved
            .first()
            .expect("the rename dropped the comment")
            .source;
        assert_eq!(
            (
                rows[source.start_line as usize - 1],
                rows[source.end_line as usize - 1]
            ),
            ("Keep the totals.", "`tally` returns the round.")
        );
    }

    /// Open a stored plan whose flows still carry CRLF line endings from an earlier writer.
    #[test]
    fn stored_crlf_flows_open_in_review() {
        let temporary = tempfile::tempdir().unwrap();
        let file = PlanFileStore::new(temporary.path().join("data"), temporary.path()).unwrap();
        crate::checks::configure_fixture(&file.workspace);
        let mut canonical = crate::plan::document::test_fixture("plan", "Review a flow.");
        let mut design = crate::plan::DeclarationDesign::default();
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
        design.parsed = crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())
            .unwrap()
            .parsed;
        canonical.design = Some(design);
        file.write_working_document("session", "plan", &canonical)
            .unwrap();
        let (_, _, checksum) = file
            .submit_document_revision("session", "plan", 1, 1)
            .unwrap();
        let source = file
            .capture_review_source("session", "plan", Some(1), &checksum)
            .unwrap();
        let document = ReadOnlyPlanReview::new(
            DocumentId("flows".into()),
            ViewId("view".into()),
            source,
            WidthProfile::default(),
            None,
        )
        .unwrap();
        let snapshot = document.snapshot();
        let row = |id: &str| {
            snapshot
                .block
                .iter()
                .find(|block| block.id.0 == id)
                .unwrap()
        };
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
            let index = snapshot
                .block
                .iter()
                .position(|block| block.id.0 == heading)
                .unwrap();
            assert_eq!(snapshot.block[index - 1].id.0, separator);
            assert_eq!(snapshot.block[index - 1].text.wire_rows(), [""]);
        }
    }

    /// Keep code and same-section prose questions bound to their own saved selections.
    use crate::plan::PlanFileStore;
}
