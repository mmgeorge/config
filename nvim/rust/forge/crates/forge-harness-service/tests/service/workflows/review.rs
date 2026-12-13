//! Exercise saved plan projection through editor document requests.
use super::super::plan_review::OpenReview;
use super::*;
use forge_buffer::{
    block::{BufferBlock, TextPosition},
    identity::{BlockId, DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::{BufferPatch, BufferSnapshot},
};
use forge_harness::{
    buffer::session::PresentationRequest,
    plan::{PlanFileStore, PlanRecord, PlanState},
};
use serde::{Deserialize, Serialize};

use forge_plan::{DeclarationDesign, DeclarationFile, FunctionBehavior, FunctionBody};

fn save_revision(
    root: &tempfile::TempDir,
    session: &str,
    plan: &forge_plan::document::PlanDocument,
) -> Result<String> {
    let data = root.path().join("data");
    let files = PlanFileStore::new(&data, root.path())?;
    let path = files.create_working_document(session, "review", plan)?;
    let (_, _, digest) = files.submit_document_revision(session, "review", 1, 1)?;
    let saved = PlanRecord {
        id: "review".into(),
        session_id: session.into(),
        request: plan.prompt.clone(),
        title: String::new(),
        state: PlanState::AwaitingReview,
        working_path: path.to_string_lossy().into_owned(),
        document_version: 1,
        model_revision: 1,
        submitted_version: Some(1),
        user_revision: 0,
        review_digest: Some(digest.clone()),
        accepted_revision: None,
        accepted_digest: None,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        elicitation: None,
        review: None,
        question_ledger: Default::default(),
        generation: Default::default(),
        validation_warning: Vec::new(),
        created_at_ms: 1,
        updated_at_ms: 1,
    };
    #[expect(
        clippy::disallowed_methods,
        reason = "seed one saved revision without running a model turn"
    )]
    let mut store = SqliteStore::open(&data)?;
    store.save_plan(&saved)?;
    Ok(digest)
}

fn open(
    name: &str,
    digest: &str,
    plan: &forge_plan::document::PlanDocument,
) -> PresentationRequest {
    PresentationRequest::PlanOpen {
        document: DocumentId(name.into()),
        view: ViewId("plan".into()),
        plan_id: "review".into(),
        digest: digest.into(),
        revision: Some(1),
        width: Default::default(),
        expanded_files: plan
            .design
            .as_ref()
            .unwrap()
            .proposed_source
            .keys()
            .map(|path| format!("plan:design:file:{}", forge_plan::digest(path.as_bytes())))
            .collect(),
        focused_annotation: None,
        saved_source_digest: None,
    }
}

#[derive(Deserialize)]
struct ReviewUpdate {
    jump: Option<Jump>,
    patch: Option<BufferPatch>,
}

#[derive(Deserialize)]
struct Jump {
    block: BlockId,
}

struct Review {
    test: Test,
    digest: String,
    plan: forge_plan::document::PlanDocument,
}

impl Review {
    fn save(test: Test, design: DeclarationDesign) -> Result<Self> {
        let mut plan = forge_plan::document::test_fixture("review", "Review the changes.");
        plan.design = Some(design);
        let digest = save_revision(&test.state, &test.session, &plan)?;
        Ok(Self { test, digest, plan })
    }

    async fn request<T: serde::de::DeserializeOwned>(
        &self,
        request: PresentationRequest,
    ) -> Result<T> {
        let response = self
            .test
            .client
            .service
            .document(
                Some(self.test.session.clone()),
                request,
                &self.test.client.sink,
            )
            .await?;
        Ok(serde_json::from_value(response)?)
    }

    async fn snapshot(&self, name: &str) -> Result<BufferSnapshot> {
        let result: OpenReview = self.request(open(name, &self.digest, &self.plan)).await?;
        Ok(result.snapshot)
    }

    async fn mark(
        &self,
        snapshot: &BufferSnapshot,
        action: &str,
        blocks: &[&BufferBlock],
    ) -> Result<()> {
        let current = blocks.last().context("empty selection")?;
        let mut input = action_input(snapshot, action, current);
        if blocks.len() > 1
            && let Some(target) = current.metadata.target.first()
        {
            input.position = target.range.start;
        }
        self.request::<serde::de::IgnoredAny>(PresentationRequest::PlanAction {
            input,
            selected_blocks: Some(blocks.iter().map(|block| block.id.clone()).collect()),
        })
        .await?;
        Ok(())
    }
}

fn action_input(snapshot: &BufferSnapshot, action: &str, block: &BufferBlock) -> DocumentInput {
    DocumentInput {
        document: snapshot.document.clone(),
        revision: snapshot.revision,
        view: ViewId("plan".into()),
        sequence: InputSequence(1),
        action: action.into(),
        block: block.id.clone(),
        position: TextPosition { row: 0, column: 0 },
        target: block
            .metadata
            .target
            .first()
            .map(|target| target.id.clone()),
    }
}

async fn file_review() -> Result<Review> {
    let mut design = forge_plan::DeclarationDesign::scratch(
        ["a", "b", "c"]
            .map(|name| {
                (
                    format!("{name}.rs"),
                    format!("pub fn {name}();\npub fn more_{name}();\n"),
                )
            })
            .into(),
    )?;
    design.document.objective = "Review multiple files.".into();
    design.document.background = "Three files change.".into();
    design.document.requirements = vec!["Track each file.".into()];
    design.document.design = "Add three functions.".into();
    Review::save(Test::new().await?, design)
}

fn headings(snapshot: &BufferSnapshot) -> Vec<&BufferBlock> {
    snapshot
        .block
        .iter()
        .filter(|block| {
            block.id.0.starts_with("plan:design:file:") && !block.id.0.contains(":hunk:")
        })
        .collect()
}

#[tokio::test]
async fn visual_file_review_moves_only_selected_files_in_one_request() -> Result<()> {
    let review = file_review().await?;
    let snapshot = review.snapshot("batch").await?;
    let headings = headings(&snapshot);
    assert_eq!(headings.len(), 3);
    review.mark(&snapshot, "viewed", &headings[..2]).await?;

    let reopened = review.snapshot("reopened").await?;
    let viewed: Vec<_> = reopened
        .block
        .iter()
        .skip_while(|block| block.id.0 != "plan:section:changes:viewed")
        .filter(|block| headings.iter().any(|heading| heading.id == block.id))
        .map(|block| &block.id)
        .collect();
    assert_eq!(viewed, [&headings[0].id, &headings[1].id]);
    review.test.shutdown().await
}

fn changed_lines<'a>(snapshot: &'a BufferSnapshot, file: &BlockId) -> Vec<&'a BufferBlock> {
    snapshot
        .block
        .iter()
        .filter(|block| {
            block.metadata.change_scope.as_ref().is_some_and(|scope| {
                scope.file == file.0
                    && matches!(
                        scope.target,
                        forge_buffer::change::ChangeTarget::Line { .. }
                    )
            })
        })
        .collect()
}

#[tokio::test]
async fn unviewing_one_line_splits_the_file_across_sections_after_reopen() -> Result<()> {
    let review = file_review().await?;
    let original = review.snapshot("batch").await?;
    let headings = headings(&original);
    let file = &headings[0].id;
    review.mark(&original, "viewed", &headings[..2]).await?;
    let reopened = review.snapshot("reopened").await?;
    let lines = changed_lines(&reopened, file);
    assert!(lines.len() >= 2);
    review.mark(&reopened, "unviewed", &lines[..1]).await?;

    let split = review.snapshot("partial").await?;
    let index = |id: &str| split.block.iter().position(|b| b.id.0 == id).unwrap();
    let boundary = index("plan:section:changes:viewed");
    assert!(index(&lines[0].id.0) < boundary && index(&lines[1].id.0) > boundary);
    assert!(index(&file.0) < boundary && index(&format!("{}:review-viewed", file.0)) > boundary);
    review.test.shutdown().await
}

fn narrative_example() -> Result<DeclarationDesign> {
    let mut design = forge_plan::DeclarationDesign::scratch(
        [(
            "src/example.rs".into(),
            "/// Identifies the declaration referenced in the example.\npub struct Example;\n"
                .into(),
        )]
        .into(),
    )?;
    design.document.overview_markdown = Some(
        concat!(
            "| Name | Details |\n",
            "| --- | --- |\n",
            "| Example | This description occupies more table rows at the narrower review width. |\n\n",
            "> ```rust\n> fn fenced() {}\n> ```\n",
        )
        .into(),
    );
    Ok(design)
}

fn highlighted_fence(snapshot: &BufferSnapshot) -> Result<&BufferBlock> {
    let block = snapshot
        .block
        .iter()
        .find(|block| {
            block
                .text
                .row(0)
                .is_some_and(|row| row.ends_with("fn fenced() {}"))
        })
        .context("missing fenced source row")?;
    let column = block.text.row(0).unwrap().find("fn").unwrap();
    assert!(column > 0, "the quote prefix must shift the capture");
    assert!(block.metadata.decoration.iter().any(|span| {
        span.capture == "@keyword.function.rust"
            && span.range.start.column == column
            && span.range.end.column == column + 2
    }));
    assert!(
        !block.metadata.target.is_empty(),
        "the source row lost its anchor"
    );
    Ok(block)
}

#[tokio::test]
async fn saved_narrative_fence_highlights_survive_reflow() -> Result<()> {
    use forge_buffer::{patch::apply_snapshot_reference, width::WidthProfile};
    let review = Review::save(Test::new().await?, narrative_example()?)?;
    let snapshot = review.snapshot("fence-review").await?;
    let before = highlighted_fence(&snapshot)?;
    let response: ReviewUpdate = review
        .request(PresentationRequest::PlanView {
            document: snapshot.document.clone(),
            view: ViewId("plan".into()),
            width: Some(WidthProfile {
                columns: 36,
                ..Default::default()
            }),
        })
        .await?;
    let patch = response.patch.context("missing reflow patch")?;
    assert_ne!(patch.next_rows, patch.base_rows);
    let reflowed = apply_snapshot_reference(&snapshot, &patch)?;
    let after = highlighted_fence(&reflowed)?;
    assert_eq!(after.id, before.id);
    assert_eq!(after.metadata.target, before.metadata.target);
    review.test.shutdown().await
}

async fn behavior_review() -> Result<(Review, BufferSnapshot)> {
    let test = Test::new().await?;
    let path = "app.rs";
    let old = concat!(
        "pub fn app() -> App;\npub fn changed() -> u32;\npub fn removed();\n",
        "pub fn initialize(\n",
        "    transport: &AcpConnection,\n",
        "    obsolete: bool,\n",
        "    requirement: &RuntimeRequirement,\n",
        "    operation: ProviderOperation,\n",
        ") -> Result<Value, ProviderError>;\n",
    );
    std::fs::write(test.state.path().join(path), old)?;
    let new = concat!(
        "pub fn app() -> App;\npub fn changed() -> u64;\n",
        "pub fn initialize(\n",
        "    transport: &AcpConnection,\n",
        "    requirement: Option<&RuntimeRequirement>,\n",
        "    operation: ProviderOperation,\n",
        ") -> Result<Value, ProviderError>;\n",
        "/// Process new requests.\n",
        "pub fn added();\n",
    );
    let mut design = DeclarationDesign::default();
    design.baseline.insert(
        path.into(),
        DeclarationFile::new(path, old.into(), forge_plan::digest(old.as_bytes()), &[])?,
    );
    let change = "- plugin ← Plugin::default()";
    design.parsed_insert(
        path,
        new.into(),
        [
            (
                "app",
                FunctionBehavior::Change(format!(
                    "...\n{change}\n+ plugin ← Plugin::configured()\n  open(plugin)\n... # handle result\n+ if plugin.ready\n    ... # existing request handling"
                )),
            ),
            (
                "changed",
                FunctionBehavior::Change("Return the counter.".into()),
            ),
            (
                "initialize",
                FunctionBehavior::Change("+ configure(requirement)".into()),
            ),
            (
                "added",
                FunctionBehavior::Algorithm(
                    "if ready\n  return true\nrecord_retry()\nreturn false".into(),
                ),
            ),
        ]
        .map(|(owner, behavior)| FunctionBody {
            owner: owner.into(),
            behavior: Some(behavior),
        })
        .into(),
    )?;
    design.document.objective = "Update the application.".into();
    design.document.requirements = vec!["Install the plugin.".into()];
    design.document.background = "The application has an existing entry point.".into();
    design.document.design = "Update its behavior and change the counter type.".into();
    let review = Review::save(test, design)?;
    let snapshot = review.snapshot("review").await?;
    Ok((review, snapshot))
}

fn visible<'a>(snapshot: &'a BufferSnapshot, text: &str) -> Option<&'a BufferBlock> {
    snapshot.block.iter().find(|block| {
        block.text.row(0) == Some(text)
            && !block.metadata.conceal.iter().any(|conceal| conceal.line)
    })
}

fn gutter(row: &BufferBlock) -> String {
    row.metadata
        .gutter
        .iter()
        .flat_map(|mark| &mark.chunk)
        .map(|chunk| chunk.text.as_str())
        .collect()
}

fn marker(row: &BufferBlock, capture: &str) -> bool {
    row.metadata
        .gutter
        .iter()
        .flat_map(|mark| &mark.chunk)
        .any(|chunk| chunk.capture == capture)
}

#[tokio::test]
async fn saved_signature_retains_the_baseline_comment_anchor() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    // This revision predates precomputed declaration summaries.
    assert!(
        snapshot
            .block
            .iter()
            .any(|block| block.text.row(0) == Some("Modified app.rs"))
    );
    let signature = "pub fn app() -> App;";
    let app = visible(&snapshot, signature).context("missing declaration")?;
    assert_eq!(
        gutter(app).split_whitespace().collect::<Vec<_>>(),
        ["1", "1"]
    );
    let signatures = snapshot
        .block
        .iter()
        .filter(|block| block.text.row(0) == Some(signature));
    let baseline = signatures
        .clone()
        .next()
        .context("missing baseline comment anchor")?;
    assert_eq!(
        signatures
            .filter(|row| row.metadata.conceal.is_empty())
            .count(),
        1
    );
    #[derive(Serialize)]
    struct Signature<'a> {
        baseline: &'a [forge_buffer::block::Conceal],
        signature: &'a [forge_buffer::block::Gutter],
    }
    let signature = Signature {
        baseline: &baseline.metadata.conceal,
        signature: &app.metadata.gutter,
    };
    forge_test_support::protocol::assert_matches_recording(
        "plan-review-behavior-signature.json",
        &serde_json::to_value(signature)?,
    );
    review.test.shutdown().await
}

#[tokio::test]
async fn multiline_signature_changes_highlight_only_modified_parameters() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    for line in ["pub fn initialize(", ") -> Result<Value, ProviderError>;"] {
        assert!(
            gutter(visible(&snapshot, line).unwrap())
                .trim_end()
                .ends_with(char::is_numeric)
        );
    }
    assert!(gutter(visible(&snapshot, "  obsolete: bool,").unwrap()).ends_with("- "));
    assert!(visible(&snapshot, "  requirement: &RuntimeRequirement,").is_none());
    let parameter = visible(&snapshot, "  requirement: Option<&RuntimeRequirement>,")
        .context("missing modified parameter")?;
    assert!(gutter(parameter).ends_with("~ "));
    assert!(
        parameter
            .metadata
            .visible_decoration
            .iter()
            .any(|span| span.capture == "ForgeModifyRange")
    );
    review.test.shutdown().await
}

#[tokio::test]
async fn change_navigation_jumps_to_the_revised_parameter() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    let text = "    configure(requirement)";
    let usage = visible(&snapshot, text).context("missing parameter use")?;
    let parameter = visible(&snapshot, "  requirement: Option<&RuntimeRequirement>,").unwrap();
    let mut input = action_input(&snapshot, "jump_entity", usage);
    input.position.column = text.find("requirement").unwrap();
    let target = usage
        .metadata
        .target
        .iter()
        .find(|target| target.range.start <= input.position && input.position < target.range.end)
        .context("missing Change navigation target")?;
    input.target = Some(target.id.clone());
    let destination: ReviewUpdate = review
        .request(PresentationRequest::PlanAction {
            input,
            selected_blocks: None,
        })
        .await?;
    assert_eq!(
        destination.jump.context("missing navigation")?.block,
        parameter.id
    );
    review.test.shutdown().await
}

#[tokio::test]
async fn changes_keep_diff_markers_and_algorithm_highlighting() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    let removed = visible(&snapshot, "    plugin ← Plugin::default()").unwrap();
    let added = visible(&snapshot, "    plugin ← Plugin::configured()").unwrap();
    let context = visible(&snapshot, "    open(plugin)").unwrap();
    for (row, sign, number, background) in [
        (removed, "- ", "ForgeDeleteLineNr", "ForgeDeleteBg"),
        (added, "+ ", "ForgeAddLineNr", "ForgeAddBg"),
    ] {
        assert!(gutter(row).ends_with(sign));
        assert!(marker(row, number));
        assert!(
            row.metadata
                .decoration
                .iter()
                .any(|span| span.capture == background)
        );
    }
    assert!(marker(context, "ForgeContextBg"));
    let text = added.text.row(0).unwrap();
    assert!(added.metadata.visible_decoration.iter().any(|span| {
        span.capture == "@type.algorithm"
            && text.get(span.range.start.column..span.range.end.column) == Some("Plugin")
    }));
    for row in [removed, added, context] {
        assert!(
            !row.metadata
                .visible_decoration
                .iter()
                .any(|span| span.capture == "@function.call.algorithm")
        );
    }
    review.test.shutdown().await
}

#[tokio::test]
async fn change_elisions_and_saved_prose_keep_their_own_styles() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    let separator = visible(&snapshot, "    ...").context("missing leading elision")?;
    assert!(!gutter(separator).contains('└'));
    assert!(marker(separator, "ForgeContextBg"));
    for (row, start) in [
        (separator, 4),
        (
            visible(&snapshot, "      ... # existing request handling").unwrap(),
            6,
        ),
    ] {
        assert!(row.metadata.visible_decoration.iter().any(|span| {
            span.capture == "Comment"
                && span.range.start.column == start
                && span.range.end.column == row.text.row(0).unwrap().len()
        }));
    }
    let legacy =
        visible(&snapshot, "    Return the counter.").context("missing historical prose Change")?;
    assert!(gutter(legacy).ends_with("~ "));
    assert!(
        !legacy
            .metadata
            .visible_decoration
            .iter()
            .any(|span| span.capture.ends_with(".algorithm"))
    );
    review.test.shutdown().await
}

fn expanded_bodies() -> &'static [(&'static str, &'static [&'static str])] {
    &[
        (
            "pub fn app() -> App;",
            &[
                "    ...",
                "    plugin ← Plugin::default()",
                "    plugin ← Plugin::configured()",
                "    open(plugin)",
                "    ... # handle result",
                "    if plugin.ready",
                "      ... # existing request handling",
            ],
        ),
        (
            "pub fn added();",
            &[
                "    if ready",
                "      return true",
                "    record_retry()",
                "    return false",
            ],
        ),
        ("pub fn changed() -> u64;", &["    Return the counter."]),
    ]
}

async fn toggle(review: &Review, input: &mut DocumentInput) -> Result<BufferPatch> {
    let result: ReviewUpdate = review
        .request(PresentationRequest::PlanAction {
            input: input.clone(),
            selected_blocks: None,
        })
        .await?;
    assert_eq!(
        result.jump.context("missing fold destination")?.block,
        input.block
    );
    let patch = result.patch.context("missing fold update")?;
    input.revision = patch.next;
    input.sequence = input.sequence.next()?;
    Ok(patch)
}

#[tokio::test]
async fn behavior_bodies_open_in_full_and_fold_at_their_signatures() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    for absent in ["  Change", "  Algorithm", "}", "pub fn changed() -> u32;"] {
        assert!(visible(&snapshot, absent).is_none());
    }
    assert!(gutter(visible(&snapshot, "pub fn changed() -> u64;").unwrap()).ends_with("~ "));
    for added in [
        "    if ready",
        "      return true",
        "    configure(requirement)",
    ] {
        assert!(gutter(visible(&snapshot, added).unwrap()).ends_with("+ "));
    }
    let mut revision = snapshot.revision;
    let mut sequence = InputSequence(1);
    for &(text, rows) in expanded_bodies() {
        let signature = visible(&snapshot, text).context("missing fold signature")?;
        let fold = signature
            .metadata
            .collapse
            .first()
            .context("missing body fold")?;
        assert!(!fold.closed);
        assert_eq!(fold.opening.block, signature.id);
        let mut input = action_input(&snapshot, "toggle_declaration", signature);
        input.revision = revision;
        input.sequence = sequence;
        let closed = toggle(&review, &mut input).await?;
        assert!(!closed.removed_block.contains(&signature.id));
        let opened = toggle(&review, &mut input).await?;
        for row in rows {
            let block = visible(&snapshot, row).context("missing expanded body row")?;
            assert!(closed.removed_block.contains(&block.id));
            assert!(
                opened
                    .text_edit
                    .iter()
                    .any(|edit| edit.text.wire_rows().contains(row))
            );
        }
        revision = opened.next;
        sequence = input.sequence;
    }
    review.test.shutdown().await
}
