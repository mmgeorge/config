//! Exercise saved plan review through editor document requests.
use super::*;
use forge_buffer::{
    block::{BlockAnchor, BufferBlock, TextPosition},
    identity::{BlockId, DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::{BufferPatch, BufferSnapshot},
};
use forge_harness::{
    plan::{PlanFileStore, PlanRecord, PlanState},
    session::timeline::ViewRequest,
};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

use forge_harness::plan::{PlanAnnotationInput, ReviewAnnotation};
use forge_plan::{DeclarationDesign, DeclarationFile, FunctionBehavior, FunctionBody};

use crate::plan_review::{opened_review, review_response};

const ROUTE_SIGNATURE: &str = "pub fn choose_route(destination: usize);";
const REMOVED_ROUTE: &str = "    record(destination)";
const ADDED_ROUTE: &str = "    verify(destination)";
const SHARED_ROUTE: &str = "    return destination";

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
        review: None,
        generation: Default::default(),
        created_at_ms: 1,
        updated_at_ms: 1,
    };
    #[expect(
        clippy::disallowed_methods,
        reason = "seed one saved revision without running a model turn"
    )]
    let mut store = HistoryStore::open(&data)?;
    store.save_plan(&saved)?;
    Ok(digest)
}

fn open(name: &str, digest: &str, plan: &forge_plan::document::PlanDocument) -> ViewRequest {
    ViewRequest::PlanOpen {
        document: DocumentId(name.into()),
        view: ViewId("plan".into()),
        plan_id: "review".into(),
        digest: digest.into(),
        revision: Some(1),
        width: Default::default(),
        expanded_files: plan
            .design
            .proposed_source
            .keys()
            .map(|path| file_id(path))
            .collect(),
        focused_annotation: None,
        saved_source_digest: None,
    }
}

struct Review {
    test: SessionFixture,
    digest: String,
    plan: forge_plan::document::PlanDocument,
}

impl Review {
    fn save(test: SessionFixture, design: DeclarationDesign) -> Result<Self> {
        let mut plan = forge_plan::document::test_fixture("review", "Review the changes.");
        plan.design = design;
        let digest = save_revision(&test.state, &test.session, &plan)?;
        Ok(Self { test, digest, plan })
    }

    async fn request(
        &self,
        request: ViewRequest,
    ) -> Result<forge_harness::harness::sessions::ReviewResponse> {
        let response = self
            .test
            .client
            .service
            .document(Some(self.test.session.clone()), request)
            .await?;
        review_response(response)
    }

    async fn snapshot(&self, name: &str) -> Result<BufferSnapshot> {
        let response = self.request(open(name, &self.digest, &self.plan)).await?;
        Ok(opened_review(response)?.snapshot)
    }

    async fn working(
        &self,
        name: &str,
        deferred: bool,
    ) -> Result<forge_harness::harness::sessions::OpenedReview> {
        let mut request = open(name, &self.digest, &self.plan);
        if let ViewRequest::PlanOpen {
            revision,
            expanded_files,
            ..
        } = &mut request
        {
            *revision = None;
            if deferred {
                expanded_files.clear();
            }
        }
        opened_review(self.request(request).await?)
    }

    async fn save_comments(
        &self,
        opened: &forge_harness::harness::sessions::OpenedReview,
        ranges: &[(u32, u32)],
    ) -> Result<()> {
        let annotation = ranges
            .iter()
            .enumerate()
            .map(|(index, &(start_line, end_line))| ReviewAnnotation {
                id: format!("review-note-{index}"),
                parent_id: None,
                source: PlanAnnotationInput {
                    start_line,
                    end_line,
                    body: "Check this selection.".into(),
                    attachments: Vec::new(),
                    thread_context: None,
                    review: None,
                    diff: None,
                },
                attachments: Vec::new(),
            })
            .collect();
        let client = &self.test.client;
        client
            .service
            .document(
                Some(self.test.session.clone()),
                ViewRequest::PlanSaveAnnotations {
                    document: opened.snapshot.document.clone(),
                    saved_source_digest: opened.saved_source_digest().into(),
                    annotation,
                },
            )
            .await?;
        Ok(())
    }

    fn files(&self) -> Result<PlanFileStore> {
        PlanFileStore::new(self.test.state.path().join("data"), self.test.state.path())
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
        self.request(ViewRequest::PlanAction {
            input,
            selected_blocks: Some(blocks.iter().map(|block| block.id.clone()).collect()),
        })
        .await?;
        Ok(())
    }
}

fn file_id(path: &str) -> String {
    format!("plan:design:file:{}", forge_plan::digest(path.as_bytes()))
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
    design.document.overview =
        "Review multiple files.\n\nThree files change.\n\nTrack each file.\n\nAdd three functions."
            .into();
    Review::save(SessionFixture::builder().open().await?, design)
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

#[tokio::test]
async fn a_comment_stays_on_a_renamed_declaration_the_open_review_never_showed() -> Result<()> {
    let mut review = file_review().await?;
    let working = review.files()?.working_path(&review.test.session, "review");
    let line = std::fs::read_to_string(&working)?
        .lines()
        .position(|row| row.contains("pub fn b();"))
        .context("missing declaration row")? as u32
        + 1;
    let opened = review.working("before-rename", false).await?;
    review.save_comments(&opened, &[(line, line)]).await?;

    let index = forge_plan::references::PlanReferenceIndex::from_design(
        &review.plan.design,
        review.test.state.path(),
        false,
    )?;
    let symbol = index
        .definition
        .iter()
        .find(|((path, line, _), _)| path == "b.rs" && *line == 1)
        .map(|(_, (identity, _))| identity.clone())
        .context("missing declaration identity")?;
    // The request names no open review, so nothing refreshes the one opened above.
    let edited = review
        .test
        .client
        .rpc(
            Some(&review.test.session),
            forge_test::protocol::plan::RenamePlanSymbol {
                plan_id: "review".into(),
                digest: Some(review.digest.clone()),
                expected_version: 1,
                symbol,
                name: "broadcast".into(),
            },
        )
        .await?;
    review.digest = edited.plan.review_digest.context("missing edited digest")?;

    let reopened = review.working("after-rename", false).await?;
    let [comment] = reopened.annotation.as_slice() else {
        panic!("expected the comment on the renamed declaration");
    };
    let markdown = std::fs::read_to_string(&working)?;
    assert_eq!(comment.source.body, "Check this selection.");
    assert!(
        markdown
            .lines()
            .nth(comment.source.start_line as usize - 1)
            .is_some_and(|row| row.contains("pub fn broadcast();"))
    );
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
    design.document.overview = concat!(
        "| Name | Details |\n",
        "| --- | --- |\n",
        "| Example | This description occupies more table rows at the narrower review width. |\n\n",
        "> ```rust\n> fn fenced() {}\n> ```\n",
    )
    .into();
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
    use forge_buffer::width::WidthProfile;
    use forge_test_support::replica::apply_snapshot_reference;
    let review = Review::save(
        SessionFixture::builder().open().await?,
        narrative_example()?,
    )?;
    let snapshot = review.snapshot("fence-review").await?;
    let before = highlighted_fence(&snapshot)?;
    let response = review
        .request(ViewRequest::PlanView {
            document: snapshot.document.clone(),
            view: ViewId("plan".into()),
            width: Some(WidthProfile {
                columns: 36,
                ..Default::default()
            }),
        })
        .await?;
    let patch = change(&response)?.patch.context("missing reflow patch")?;
    assert_ne!(patch.next_rows, patch.base_rows);
    let reflowed = apply_snapshot_reference(&snapshot, &patch)?;
    let after = highlighted_fence(&reflowed)?;
    assert_eq!(after.id, before.id);
    assert_eq!(after.metadata.target, before.metadata.target);
    review.test.shutdown().await
}

async fn behavior_review() -> Result<(Review, BufferSnapshot)> {
    let test = SessionFixture::builder().open().await?;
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
        DeclarationFile {
            text: old.into(),
            source_digest: forge_plan::digest(old.as_bytes()),
        },
    );
    let change = "- plugin ← select(\"café\", Plugin::default())";
    design.parsed_insert(
        path,
        new.into(),
        [
            (
                "app",
                FunctionBehavior::Change(format!(
                    "...\n{change}\n+ plugin ← select(\"café\", Plugin::configured())\n  open(plugin)\n... # handle result\n+ if plugin.ready\n    ... # existing request handling"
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
            behavior: behavior,
        })
        .into(),
    )?;
    design.document.overview = "Update the application.\n\nInstall the plugin.\n\nThe application has an existing entry point.\n\nUpdate its behavior and change the counter type.".into();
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
        &signature,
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
    let destination = review
        .request(ViewRequest::PlanAction {
            input,
            selected_blocks: None,
        })
        .await?;
    assert_eq!(
        change(&destination)?
            .jump
            .context("missing navigation")?
            .block,
        parameter.id
    );
    review.test.shutdown().await
}

#[tokio::test]
async fn changes_keep_diff_markers_and_algorithm_highlighting() -> Result<()> {
    let (review, snapshot) = behavior_review().await?;
    let removed = visible(
        &snapshot,
        "    plugin ← select(\"café\", Plugin::default())",
    )
    .context("missing removed selection")?;
    let added = visible(
        &snapshot,
        "    plugin ← select(\"café\", Plugin::configured())",
    )
    .context("missing added selection")?;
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
    for (row, capture, token) in [
        (removed, "ForgeInlineDeleteBg", "default"),
        (added, "ForgeInlineAddBg", "configured"),
    ] {
        let text = row.text.row(0).unwrap();
        let actual: Vec<_> = row
            .metadata
            .visible_decoration
            .iter()
            .filter(|span| span.capture == capture)
            .map(|span| &text[span.range.start.column..span.range.end.column])
            .collect();
        assert_eq!(actual, [token]);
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
            span.capture == "ForgeMuted"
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
                "    plugin ← select(\"café\", Plugin::default())",
                "    plugin ← select(\"café\", Plugin::configured())",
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
    let result = review
        .request(ViewRequest::PlanAction {
            input: input.clone(),
            selected_blocks: None,
        })
        .await?;
    let change = change(&result)?;
    assert_eq!(
        change.jump.context("missing fold destination")?.block,
        input.block
    );
    let patch = change.patch.context("missing fold update")?;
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

/// The parts of an editor reply that move or edit an open review.
#[derive(Deserialize)]
struct ReplyChange {
    #[serde(default)]
    patch: Option<BufferPatch>,
    #[serde(default)]
    jump: Option<BlockAnchor>,
    #[serde(default)]
    annotation: Vec<ReviewAnnotation>,
}

fn change(reply: &impl Serialize) -> Result<ReplyChange> {
    Ok(serde_json::from_slice(&serde_json::to_vec(reply)?)?)
}

#[derive(Deserialize)]
struct ReplyRows {
    source_edit: SourceRows,
}

#[derive(Deserialize)]
struct SourceRows {
    upsert: Vec<SourceAddress>,
    remove: Vec<String>,
}

#[derive(Deserialize)]
struct SourceAddress {
    id: String,
    source_line: u32,
}

fn source_rows(reply: &impl Serialize) -> Result<SourceRows> {
    let rows: ReplyRows = serde_json::from_slice(&serde_json::to_vec(reply)?)?;
    Ok(rows.source_edit)
}

impl SourceRows {
    fn apply(self, rows: &mut BTreeMap<String, u32>) {
        for id in self.remove {
            rows.remove(&id);
        }
        rows.extend(self.upsert.into_iter().map(|row| (row.id, row.source_line)));
    }
}

fn saved_line(rows: &[SourceAddress], block: &BufferBlock) -> Result<u32> {
    let id = format!("{}:0", block.id.0);
    Ok(rows
        .iter()
        .find(|row| row.id == id)
        .context("missing source address")?
        .source_line)
}

async fn route_review(change: &str) -> Result<Review> {
    let test = SessionFixture::builder().open().await?;
    let path = "route.rs";
    let text = format!("{ROUTE_SIGNATURE}\n");
    std::fs::write(test.state.path().join(path), &text)?;
    let mut design = DeclarationDesign::default();
    capture_file(&mut design, path, &text);
    describe_route_design(&mut design);
    design.parsed_insert(
        path,
        text,
        vec![FunctionBody {
            owner: "choose_route".into(),
            behavior: FunctionBehavior::Change(change.into()),
        }],
    )?;
    Review::save(test, design)
}

fn capture_file(design: &mut DeclarationDesign, path: &str, source: &str) {
    design.baseline.insert(
        path.into(),
        DeclarationFile {
            text: source.into(),
            source_digest: forge_plan::digest(source.as_bytes()),
        },
    );
}

fn describe_route_design(design: &mut DeclarationDesign) {
    design.document.overview = "Update route selection.\n\nRoutes use destination identifiers.\n\nPreserve the route signature.\n\nRevise the behavior around returning the route.".into();
}

#[tokio::test]
async fn removed_change_references_use_the_authored_callable() -> Result<()> {
    let review = route_review("- record(destination)\n  return destination").await?;
    let opened = review.working("route-references", false).await?;
    let mut fold = action_input(
        &opened.snapshot,
        "toggle_declaration",
        visible(&opened.snapshot, ROUTE_SIGNATURE).context("missing route signature")?,
    );
    toggle(&review, &mut fold).await?;
    toggle(&review, &mut fold).await?;
    let reflow = review
        .request(ViewRequest::PlanView {
            document: opened.snapshot.document.clone(),
            view: ViewId("plan".into()),
            width: Some(WidthProfile {
                columns: 42,
                ..Default::default()
            }),
        })
        .await?;
    let removed = visible(&opened.snapshot, REMOVED_ROUTE).context("missing removed behavior")?;
    let mut input = action_input(&opened.snapshot, "jump_entity", removed);
    input.revision = change(&reflow)?
        .patch
        .map_or(fold.revision, |patch| patch.next);
    input.sequence = fold.sequence;
    input.position.column = REMOVED_ROUTE.find("destination").unwrap();
    let jump = review
        .request(ViewRequest::PlanAction {
            input,
            selected_blocks: None,
        })
        .await?;
    let target = visible(&opened.snapshot, ROUTE_SIGNATURE).unwrap();
    assert_eq!(
        change(&jump)?
            .jump
            .context("missing removed reference jump")?
            .block,
        target.id
    );
    review.test.shutdown().await
}

#[tokio::test]
async fn removed_pseudocode_keeps_its_proposed_feedback_target() -> Result<()> {
    use forge_test::protocol::plan::RequestPlanChanges;

    let mut review = route_review("- record(destination)\n  return destination").await?;
    let opened = review.working("route-feedback", false).await?;
    let removed = visible(&opened.snapshot, REMOVED_ROUTE).context("missing removed body row")?;
    let line = saved_line(&source_rows(&opened)?.upsert, removed)?;
    assert!(line > 0);
    review.save_comments(&opened, &[(line, line)]).await?;

    let reopened = review.working("route-feedback-reopened", false).await?;
    let [annotation] = reopened.annotation.as_slice() else {
        panic!("expected one saved note");
    };
    assert_eq!(annotation.source.start_line, line);
    let removed =
        visible(&reopened.snapshot, REMOVED_ROUTE).context("missing reopened body row")?;
    let input = action_input(&reopened.snapshot, "review", removed);
    let hold = review.test.client.hold(&review.test.session).await?;
    let request = RequestPlanChanges {
        operation_id: "route-feedback".into(),
        review: input,
        draft_source_digest: reopened.saved_source_digest().into(),
        draft_annotation: reopened.annotation,
    };
    review
        .test
        .client
        .rpc(Some(&review.test.session), request)
        .await?;
    let prompt = review.test.client.wait(&review.test.session, &hold).await?;
    assert!(prompt.contains("Check this selection."));
    assert!(prompt.contains("- record(destination)"));
    assert!(prompt.contains("route.rs"));
    review.test.shutdown().await
}

#[derive(Deserialize, Serialize)]
struct SavedProgress {
    whole: Vec<String>,
    exceptions: BTreeMap<String, Vec<forge_buffer::change::ChangeLine>>,
}

#[tokio::test]
async fn split_behavior_progress_round_trips_by_authored_row() -> Result<()> {
    use forge_buffer::change::{ChangeLine, ChangeTarget};

    let review =
        route_review("- record(destination)\n+ verify(destination)\n  return destination").await?;
    let opened = review.working("route-progress", false).await?;
    let removed = visible(&opened.snapshot, REMOVED_ROUTE).context("missing removed row")?;
    let added = visible(&opened.snapshot, ADDED_ROUTE).context("missing added row")?;
    let file = headings(&opened.snapshot)
        .into_iter()
        .next()
        .context("missing route file")?;
    review.mark(&opened.snapshot, "viewed", &[removed]).await?;

    let path = review
        .files()?
        .working_path(&review.test.session, "review")
        .with_file_name(format!(
            "review-viewed-v2-{}.json",
            opened.saved_source_digest()
        ));
    let mut persisted: SavedProgress = serde_json::from_slice(&std::fs::read(&path)?)?;
    // The authored proposal has a signature, behavior heading, then both signs and a shared row.
    assert_eq!(persisted.exceptions[&file.id.0], [ChangeLine::After(2)]);
    persisted
        .exceptions
        .get_mut(&file.id.0)
        .unwrap()
        .extend([ChangeLine::After(2), ChangeLine::After(4)]);
    std::fs::write(&path, serde_json::to_vec(&persisted)?)?;

    let reopened = review
        .working("route-progress-reopened", false)
        .await?
        .snapshot;
    let boundary = reopened
        .block
        .iter()
        .position(|block| block.id.0 == "plan:section:changes:viewed")
        .context("missing viewed section")?;
    let position = |id: &BlockId| {
        reopened
            .block
            .iter()
            .position(|block| &block.id == id)
            .unwrap()
    };
    assert!(position(&removed.id) > boundary);
    assert!(position(&added.id) < boundary);
    assert!(
        visible(&reopened, SHARED_ROUTE)
            .unwrap()
            .metadata
            .change_scope
            .as_ref()
            .is_some_and(|scope| matches!(scope.target, ChangeTarget::Context))
    );
    let remaining = &reopened.block[position(&added.id)];
    review.mark(&reopened, "viewed", &[remaining]).await?;
    let completed: SavedProgress = serde_json::from_slice(&std::fs::read(&path)?)?;
    assert_eq!(completed.whole, [file.id.0.clone()]);
    assert!(completed.exceptions.is_empty());
    review.test.shutdown().await
}

#[tokio::test]
async fn compact_file_bodies_keep_saved_feedback_positions() -> Result<()> {
    let review = catalog_review().await?;
    let path = review.files()?.working_path(&review.test.session, "review");
    let markdown = std::fs::read_to_string(path)?;
    let line_of = |declaration| -> Result<u32> {
        let index = markdown
            .lines()
            .position(|line| line.contains(declaration))
            .context("missing saved declaration")?;
        Ok(u32::try_from(index + 1)?)
    };
    let first = line_of("pub fn entry_06();")?;
    let last = line_of("pub fn entry_07();")?;
    let later = line_of("pub fn count() -> usize;")?;
    let collapsed = review.working("catalog-collapsed", true).await?;
    review
        .save_comments(&collapsed, &[(first, last), (later, later)])
        .await?;
    let opened = review.working("catalog-opened", true).await?;
    let mut addresses = BTreeMap::new();
    source_rows(&opened)?.apply(&mut addresses);
    let second = opened
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == file_id("ledger.rs"))
        .context("missing later file")?;
    let toggle = review
        .request(ViewRequest::PlanAction {
            input: action_input(&opened.snapshot, "toggle_tests", second),
            selected_blocks: None,
        })
        .await?;
    let shown = forge_test_support::replica::apply_snapshot_reference(
        &opened.snapshot,
        &change(&toggle)?.patch.context("missing tests update")?,
    )?;
    let tests = shown
        .block
        .iter()
        .find(|block| block.id.0 == "plan:section:tests")
        .context("missing tests section")?;
    source_rows(&toggle)?.apply(&mut addresses);
    let id = |block: &BufferBlock| format!("{}:0", block.id.0);
    let stable = [addresses[&id(second)], addresses[&id(tests)]];
    assert!(stable[0] > last && stable[1] > stable[0]);

    let file = opened
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == file_id("catalog.rs"))
        .context("missing catalog file")?;
    let body = review
        .request(ViewRequest::PlanBody {
            document: opened.snapshot.document.clone(),
            saved_source_digest: opened.saved_source_digest().into(),
            file: file.id.0.clone(),
        })
        .await?;
    let snapshot = forge_test_support::replica::apply_snapshot_reference(
        &shown,
        &change(&body)?
            .patch
            .context("missing deferred catalog body")?,
    )?;
    let row = visible(&snapshot, "pub fn entry_06();").context("missing pinned declaration")?;
    let positions = source_rows(&body)?;
    let end = visible(&snapshot, "pub fn entry_07();").context("missing end of pinned span")?;
    assert_eq!(saved_line(&positions.upsert, row)?, first);
    assert_eq!(saved_line(&positions.upsert, end)?, last);
    let annotations = change(&body)?.annotation;
    assert_eq!(
        (
            annotations[0].source.start_line,
            annotations[0].source.end_line
        ),
        (first, last)
    );
    assert_eq!(annotations[1].source.end_line, later);
    assert!(
        positions
            .upsert
            .iter()
            .any(|source| source.source_line == 0 && source.id.starts_with(&file.id.0))
    );
    positions.apply(&mut addresses);

    let reflow = review
        .request(ViewRequest::PlanView {
            document: opened.snapshot.document.clone(),
            view: ViewId("plan".into()),
            width: Some(WidthProfile {
                columns: 46,
                ..Default::default()
            }),
        })
        .await?;
    source_rows(&reflow)?.apply(&mut addresses);
    for (block, expected) in [
        (row, first),
        (end, last),
        (second, stable[0]),
        (tests, stable[1]),
    ] {
        assert_eq!(addresses[&id(block)], expected, "{}", block.id.0);
    }
    review.test.shutdown().await
}

async fn catalog_review() -> Result<Review> {
    use forge_plan::{PlanTestChange, PlanTestFile, test_selection::PlanTestCase};

    let catalog = (0..14)
        .map(|index| format!("pub fn entry_{index:02}();\n"))
        .collect::<String>();
    let proposal = catalog
        .replace("entry_00();", "entry_00() -> usize;")
        .replace("entry_13();", "entry_13() -> usize;");
    let mut design = DeclarationDesign::default();
    capture_file(&mut design, "catalog.rs", &catalog);
    capture_file(&mut design, "ledger.rs", "pub fn count();\n");
    design.parsed_insert("catalog.rs", proposal, Vec::new())?;
    design.parsed_insert("ledger.rs", "pub fn count() -> usize;\n".into(), Vec::new())?;
    design.document.overview = "Report catalog entries.\n\nThe catalog and ledger expose separate operations.\n\nPreserve declaration feedback.\n\nExpose counts at both catalog boundaries and in the ledger.".into();
    design.document.tests.push(PlanTestFile {
        file: "catalog_test.rs".into(),
        cases: vec![PlanTestCase {
            name: "displays_entries".into(),
            target: None,
            change: PlanTestChange::New,
            description: "Display all entries in catalog order.".into(),
        }],
    });
    let test = SessionFixture::builder().open().await?;
    std::fs::write(test.state.path().join("catalog.rs"), catalog)?;
    std::fs::write(test.state.path().join("ledger.rs"), "pub fn count();\n")?;
    Review::save(test, design)
}
