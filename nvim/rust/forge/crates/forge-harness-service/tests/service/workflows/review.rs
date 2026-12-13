//! Exercise saved plan projection through editor document requests.
use super::*;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::{BufferPatch, BufferSnapshot},
};
use forge_harness::{
    buffer::session::PresentationRequest,
    plan::{PlanFileStore, PlanRecord, PlanState},
};

fn save_revision(
    root: &tempfile::TempDir,
    session: &str,
    plan: &forge_plan::document::PlanDocument,
) -> Result<String> {
    let data = root.path().join("data");
    let files = PlanFileStore::new(&data, root.path())?;
    let path = files.create_working_document(session, "review", plan)?;
    let (_, _, digest) = files.submit_document_revision(session, "review", 1, 1)?;
    let saved: PlanRecord = serde_json::from_value(json!({
        "id":"review","session_id":session,"request":plan.prompt,"state":PlanState::AwaitingReview,
        "working_path":path,"document_version":1,"model_revision":1,"submitted_version":1,
        "user_revision":0,"review_digest":digest,"created_at_ms":1,"updated_at_ms":1
    }))?;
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

#[tokio::test]
async fn visual_file_review_moves_only_selected_files_in_one_request() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let mut plan = forge_plan::document::test_fixture("review", "Review multiple files.");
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
    plan.design = Some(design);
    let digest = save_revision(&root, &session, &plan)?;
    let call = |request| host.document(Some(session.clone()), request, &client.sink);
    let snapshot: BufferSnapshot =
        serde_json::from_value(call(open("batch", &digest, &plan)).await?["snapshot"].clone())?;
    let headings: Vec<_> = snapshot
        .block
        .iter()
        .filter(|block| {
            block.id.0.starts_with("plan:design:file:") && !block.id.0.contains(":hunk:")
        })
        .collect();
    assert_eq!(headings.len(), 3);
    let target = &headings[1].metadata.target[0];
    let request = serde_json::from_value(json!({"operation":"plan_action",
        "input":{"document":snapshot.document,"revision":snapshot.revision,"view":"plan","sequence":1,
            "action":"viewed","block":headings[1].id,"position":target.range.start,"target":target.id},
        "selected_blocks":[headings[0].id,headings[1].id]}))?;
    call(request).await?;
    let reopened: BufferSnapshot =
        serde_json::from_value(call(open("reopened", &digest, &plan)).await?["snapshot"].clone())?;
    let viewed: Vec<_> = reopened
        .block
        .iter()
        .skip_while(|block| block.id.0 != "plan:section:changes:viewed")
        .filter(|block| headings.iter().any(|heading| heading.id == block.id))
        .map(|block| &block.id)
        .collect();
    assert_eq!(viewed, [&headings[0].id, &headings[1].id]);
    // A Visual U on a single changed line splits only that file, even after reopening.
    let file = &headings[0].id.0;
    let changed: Vec<_> = reopened
        .block
        .iter()
        .filter(|b| {
            b.metadata.change_scope.as_ref().is_some_and(|s| {
                &s.file == file
                    && matches!(s.target, forge_buffer::change::ChangeTarget::Line { .. })
            })
        })
        .collect();
    assert!(changed.len() >= 2);
    let block = changed[0];
    let request = serde_json::from_value(json!({"operation":"plan_action",
        "input":{"document":"reopened","revision":reopened.revision,"view":"plan","sequence":1,
        "action":"unviewed","block":block.id,"position":{"row":0,"column":0},"target":block.metadata.target.first().map(|t| &t.id)},
        "selected_blocks":[block.id]}))?;
    call(request).await?;
    let split: BufferSnapshot =
        serde_json::from_value(call(open("partial", &digest, &plan)).await?["snapshot"].clone())?;
    let index = |id: &str| split.block.iter().position(|b| b.id.0 == id).unwrap();
    let boundary = index("plan:section:changes:viewed");
    assert!(index(&changed[0].id.0) < boundary && index(&changed[1].id.0) > boundary);
    assert!(index(file) < boundary && index(&format!("{file}:review-viewed")) > boundary);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn saved_narrative_fence_highlights_survive_reflow() -> Result<()> {
    use forge_buffer::{patch::apply_snapshot_reference, width::WidthProfile};
    let root = tempfile::tempdir()?;
    let host = service();
    let client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let mut plan = forge_plan::document::test_fixture("review", "Review the example.");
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
    plan.design = Some(design);
    let digest = save_revision(&root, &session, &plan)?;
    let call = |request| host.document(Some(session.clone()), request, &client.sink);
    let snapshot: BufferSnapshot = serde_json::from_value(
        call(open("fence-review", &digest, &plan)).await?["snapshot"].clone(),
    )?;
    let require_highlight = |snapshot: &BufferSnapshot| {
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
        Ok::<_, anyhow::Error>((block.id.clone(), block.metadata.target.clone()))
    };
    let anchor = require_highlight(&snapshot)?;
    let reflowed = call(PresentationRequest::PlanView {
        document: snapshot.document.clone(),
        view: ViewId("plan".into()),
        width: Some(WidthProfile {
            columns: 36,
            ..Default::default()
        }),
    })
    .await?;
    let patch: BufferPatch = serde_json::from_value(reflowed["patch"].clone())?;
    assert_ne!(patch.next_rows, patch.base_rows);
    let reflowed = apply_snapshot_reference(&snapshot, &patch)?;
    assert_eq!(require_highlight(&reflowed)?, anchor);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn behavior_bodies_open_in_full_and_fold_at_their_signatures() -> Result<()> {
    use forge_buffer::{block::TextPosition, identity::InputSequence, input::DocumentInput};
    use forge_plan::{DeclarationDesign, DeclarationFile, FunctionBehavior, FunctionBody};
    let root = tempfile::tempdir()?;
    let host = service();
    let client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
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
    std::fs::write(root.path().join(path), old)?;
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
    let mut plan = forge_plan::document::test_fixture("review", "Update the application.");
    plan.design = Some(design);
    let digest = save_revision(&root, &session, &plan)?;
    let call = |request| host.document(Some(session.clone()), request, &client.sink);
    let result = call(open("review", &digest, &plan)).await?;
    let snapshot: BufferSnapshot = serde_json::from_value(result["snapshot"].clone())?;
    let visible = |text| {
        snapshot.block.iter().find(|block| {
            block.text.row(0) == Some(text)
                && !block.metadata.conceal.iter().any(|conceal| conceal.line)
        })
    };
    let gutter = |row: &forge_buffer::block::BufferBlock| {
        row.metadata
            .gutter
            .iter()
            .flat_map(|mark| &mark.chunk)
            .map(|chunk| chunk.text.as_str())
            .collect::<String>()
    };
    // This revision predates precomputed declaration summaries.
    let heading = snapshot
        .block
        .iter()
        .filter_map(|block| block.text.row(0))
        .find(|text| text.starts_with("Modified") && text.contains("app.rs"))
        .unwrap();
    assert_eq!(heading, "Modified app.rs");
    let app = visible("pub fn app() -> App;").context("missing declaration")?;
    assert_eq!(
        gutter(app).split_whitespace().collect::<Vec<_>>(),
        ["1", "1"]
    );
    assert_eq!(
        snapshot
            .block
            .iter()
            .filter(
                |block| block.text.row(0) == app.text.row(0) && block.metadata.conceal.is_empty()
            )
            .count(),
        1
    );
    assert!(visible("pub fn changed() -> u32;").is_none());
    assert!(gutter(visible("pub fn changed() -> u64;").unwrap()).ends_with("~ "));
    assert!(
        gutter(visible("pub fn initialize(").unwrap())
            .trim_end()
            .ends_with(char::is_numeric)
    );
    assert!(
        gutter(visible(") -> Result<Value, ProviderError>;").unwrap())
            .trim_end()
            .ends_with(char::is_numeric)
    );
    assert!(gutter(visible("  obsolete: bool,").unwrap()).ends_with("- "));
    assert!(visible("  requirement: &RuntimeRequirement,").is_none());
    let parameter = visible("  requirement: Option<&RuntimeRequirement>,")
        .context("missing modified parameter")?;
    assert!(gutter(parameter).ends_with("~ "));
    assert!(
        parameter
            .metadata
            .visible_decoration
            .iter()
            .any(|span| span.capture == "ForgeModifyRange")
    );
    assert!(visible("  Change").is_none());
    assert!(visible("  Algorithm").is_none());
    assert!(visible("}").is_none());
    let separator = visible("    ...").context("missing leading elision")?;
    let marker = |row: &forge_buffer::block::BufferBlock, capture: &str| {
        row.metadata
            .gutter
            .iter()
            .flat_map(|gutter| &gutter.chunk)
            .any(|chunk| chunk.capture == capture)
    };
    assert!(!gutter(separator).contains('└'));
    assert!(marker(separator, "ForgeContextBg"));
    let removal = visible("    plugin ← Plugin::default()").unwrap();
    let addition = visible("    plugin ← Plugin::configured()").unwrap();
    for (row, sign, number, background) in [
        (removal, "- ", "ForgeDeleteLineNr", "ForgeDeleteBg"),
        (addition, "+ ", "ForgeAddLineNr", "ForgeAddBg"),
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
    let context = visible("    open(plugin)").unwrap();
    assert!(marker(context, "ForgeContextBg"));
    let addition_text = addition.text.row(0).unwrap();
    assert!(addition.metadata.visible_decoration.iter().any(|span| {
        span.capture == "@type.algorithm"
            && addition_text.get(span.range.start.column..span.range.end.column) == Some("Plugin")
    }));
    assert!([removal, addition, context].into_iter().all(|row| {
        row.metadata
            .visible_decoration
            .iter()
            .all(|span| span.capture != "@function.call.algorithm")
    }));
    for (row, start) in [
        (separator, 4),
        (visible("      ... # existing request handling").unwrap(), 6),
    ] {
        assert!(row.metadata.visible_decoration.iter().any(|span| {
            span.capture == "Comment"
                && span.range.start.column == start
                && span.range.end.column == row.text.row(0).unwrap().len()
        }));
    }
    let legacy = visible("    Return the counter.").context("missing historical prose Change")?;
    assert!(gutter(legacy).ends_with("~ "));
    assert!(
        legacy
            .metadata
            .visible_decoration
            .iter()
            .all(|span| !span.capture.ends_with(".algorithm"))
    );
    assert!(gutter(visible("    if ready").unwrap()).ends_with("+ "));
    assert!(gutter(visible("      return true").unwrap()).ends_with("+ "));
    assert!(visible("    return false").is_some());
    let use_text = "    configure(requirement)";
    let use_row = visible(use_text).unwrap();
    assert!(gutter(use_row).ends_with("+ "));
    let position = TextPosition {
        row: 0,
        column: use_text.find("requirement").unwrap(),
    };
    let target = use_row
        .metadata
        .target
        .iter()
        .find(|target| target.range.start <= position && position < target.range.end)
        .context("missing Change navigation target")?;
    let destination = call(PresentationRequest::PlanAction {
        input: DocumentInput {
            document: snapshot.document.clone(),
            revision: snapshot.revision,
            view: ViewId("plan".into()),
            sequence: InputSequence(1),
            action: "jump_entity".into(),
            block: use_row.id.clone(),
            position,
            target: Some(target.id.clone()),
        },
        selected_blocks: None,
    })
    .await?;
    assert_eq!(destination["jump"]["block"], parameter.id.0);
    let mut revision = snapshot.revision;
    let mut sequence = 1;
    for (signature, rows) in [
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
            ][..],
        ),
        (
            "pub fn added();",
            &[
                "    if ready",
                "      return true",
                "    record_retry()",
                "    return false",
            ][..],
        ),
        ("pub fn changed() -> u64;", &["    Return the counter."][..]),
    ] {
        let signature = visible(signature).context("missing fold signature")?;
        let fold = signature
            .metadata
            .collapse
            .first()
            .context("missing body fold")?;
        assert!(!fold.closed);
        assert_eq!(fold.opening.block, signature.id);
        let body = rows
            .iter()
            .map(|row| visible(row).context("missing expanded body row"))
            .collect::<Result<Vec<_>>>()?;
        let mut toggle = async |revision| -> Result<BufferPatch> {
            sequence += 1;
            let result = call(PresentationRequest::PlanAction {
                input: DocumentInput {
                    document: snapshot.document.clone(),
                    revision,
                    view: ViewId("plan".into()),
                    sequence: InputSequence(sequence),
                    action: "toggle_declaration".into(),
                    block: signature.id.clone(),
                    position: TextPosition { row: 0, column: 0 },
                    target: signature
                        .metadata
                        .target
                        .first()
                        .map(|target| target.id.clone()),
                },
                selected_blocks: None,
            })
            .await?;
            assert_eq!(result["jump"]["block"], signature.id.0);
            Ok(serde_json::from_value(result["patch"].clone())?)
        };
        let closed = toggle(revision).await?;
        assert!(
            body.iter()
                .all(|row| closed.removed_block.contains(&row.id))
        );
        assert!(!closed.removed_block.contains(&signature.id));
        let open = toggle(closed.next).await?;
        assert!(rows.iter().all(|row| {
            open.text_edit
                .iter()
                .any(|edit| edit.text.wire_rows().contains(row))
        }));
        revision = open.next;
    }
    let baseline = snapshot
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("pub fn app() -> App;"))
        .context("missing baseline comment anchor")?;
    forge_protocol_fixtures::assert_matches_recording(
        "plan-review-behavior-signature.json",
        &json!({
            "baseline": baseline.metadata.conceal,
            "signature": app.metadata.gutter,
        }),
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}
