use std::{collections::HashMap, sync::Arc};

use forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, DocumentId, DocumentRevision, TargetId, ViewId},
    node::{NodeKind, NodeState},
    patch::{BufferPatch, BufferSnapshot},
    width::WidthProfile,
};
use forge_diff::{ChunkLimits, saved_source::SavedDiffSource};
use forge_diff_view::saved_diff::{SavedDiffView, SavedPatchPresentation};
use forge_exchange::{
    Exchange, ExchangeChange, ToolEdit,
    input::UserInputContent,
    test_support::running_exchange,
    timeline::TimelineEntry,
    turn::{
        ToolAddress, TurnOutcome,
        test_support::{
            NativeEvent, address, item_event, message, message_completed, tool, tool_updates,
            turn_event,
        },
    },
};
use forge_provider_api::{
    AgentMessageRole, FinishedItem, InspectableArguments, ItemEvent, ItemId, ItemStart,
    ProviderChangeKind, ProviderChangeSet, ProviderFileChange, SubmissionId, TextUpdate,
    ToolDescriptor, ToolItemEvent, ToolOutcome, ToolSnapshot, ToolStatus, TurnAddress, TurnEvent,
    TurnUsageReport, UsageReportId, turn::TurnEndReason, usage::TokenUsage,
};
use forge_transcript::{
    NodePage, Transcript,
    action::{DiffSource, TranscriptAction},
    diff_view::{RenderedDiff, diff_nesting, install},
    error::{Context, Result},
    identity::DisplayId,
    nodes::{NodeAction, NodeRequest},
    update::{TimelineOperation, TimelineView},
};

const CURRENT_EDIT: &str = "@@ -1 +1 @@\n-dry();\n+mist();\n";
const PREVIOUS_PATCH: &str = "@@ -1 +1 @@\n-empty();\n+dry();\n";

struct TranscriptCase {
    transcript: Transcript,
    entries: [TimelineEntry; 1],
    positions: HashMap<String, usize>,
    revision: u64,
    node_sequence: u64,
}

impl TranscriptCase {
    fn open(exchange: Exchange, width: WidthProfile, now_ms: i64) -> Result<Self> {
        let exchange_id = exchange.id.clone();
        let entries = [TimelineEntry::Exchange {
            id: exchange_id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: Arc::new(exchange),
            agent_summaries: Vec::new(),
        }];
        let positions = [(exchange_id.clone(), 0)].into();
        let transcript = Transcript::open(
            DocumentId("tools".into()),
            ViewId("main".into()),
            width,
            &timeline(&entries, &positions, 0, now_ms),
            None,
            vec![exchange_id],
        )?;
        Ok(Self {
            transcript,
            entries,
            positions,
            revision: 0,
            node_sequence: 0,
        })
    }

    fn exchange(&self) -> &Exchange {
        self.entries[0].exchange().expect("fixture exchange")
    }

    fn apply(&mut self, event: NativeEvent, now_ms: i64) -> Result<()> {
        self.apply_batch([event], now_ms)
    }

    fn apply_batch(
        &mut self,
        events: impl IntoIterator<Item = NativeEvent>,
        now_ms: i64,
    ) -> Result<()> {
        let operations = events
            .into_iter()
            .map(|event| self.operation(event, now_ms))
            .collect::<Result<Vec<_>>>()?;
        let base = self.revision;
        self.revision += 1;
        self.transcript.update(
            &timeline(&self.entries, &self.positions, self.revision, now_ms),
            base,
            operations.iter(),
            None,
        )
    }

    fn operation(&mut self, event: NativeEvent, now_ms: i64) -> Result<TimelineOperation> {
        let exchange = self.entries[0].exchange_mut().expect("fixture exchange");
        let exchange_id = exchange.id.as_str().into();
        Ok(match exchange.update(&event.scope, &event.event, now_ms, Vec::new())? {
            ExchangeChange::Tool(ToolEdit::Append(output)) => TimelineOperation::ToolOutput {
                exchange_id,
                output,
            },
            ExchangeChange::Tool(ToolEdit::Replace(call)) => {
                let (_, tool, _) = exchange
                    .tool_history_record(&call)
                    .context("replaced tool")?;
                TimelineOperation::ToolOutputReplaced {
                    exchange_id,
                    call,
                    output: tool.output.clone(),
                }
            }
            ExchangeChange::Tool(ToolEdit::FileChanges(call)) => {
                TimelineOperation::ToolLifecycle { exchange_id, call }
            }
            ExchangeChange::Tool(ToolEdit::Lifecycle(update)) => TimelineOperation::ToolLifecycle {
                exchange_id,
                call: update.call,
            },
            ExchangeChange::Usage { .. } => TimelineOperation::Heading {
                exchange_id,
                paused: false,
            },
            change => panic!("fixture event did not change the transcript: {change:?}"),
        })
    }

    fn snapshot(&mut self) -> Result<BufferSnapshot> {
        self.transcript.flush()?;
        self.transcript.open_snapshots().map(|(frame, _)| frame)
    }

    fn set_expansion(&mut self, node: &NodeState, expanded: bool, now_ms: i64) -> Result<()> {
        self.node_sequence += 1;
        let request = NodeRequest {
            document: self.transcript.id().clone(),
            view: ViewId("main".into()),
            sequence: self.node_sequence,
            node: node.id.0.clone(),
            generation: node.generation,
            action: NodeAction::SetExpansion { expanded },
            rows: 48,
            width: self.transcript.width().clone(),
        };
        assert!(self.transcript.admit_node(&request)?);
        self.transcript
            .apply_node(request, NodePage::default(), now_ms)
    }

    fn set_expansion_by_kind(&mut self, kind: NodeKind, expanded: bool, now_ms: i64) -> Result<()> {
        let frame = self.snapshot()?;
        self.set_expansion(first_node(&frame, kind)?, expanded, now_ms)
    }

    fn patches(&mut self, from: DocumentRevision) -> Result<Vec<BufferPatch>> {
        self.transcript.flush()?;
        let (patches, snapshot, _) = self.transcript.sync(from)?;
        assert!(
            snapshot.is_none(),
            "incremental updates must remain available"
        );
        Ok(patches.into_iter().cloned().collect())
    }

    fn resize(&mut self, width: WidthProfile, now_ms: i64) -> Result<()> {
        assert!(self.transcript.resize_view(&ViewId("main".into()), width)?);
        self.transcript.redraw(
            &timeline(&self.entries, &self.positions, self.revision, now_ms),
            None,
            vec![self.entries[0].id()],
        )?;
        Ok(())
    }
}

#[test]
fn file_edit_update_preserves_fold_and_preceding_diff() -> Result<()> {
    for expanded in [false, true] {
        for preceding in [false, true] {
            assert_file_edit_update(expanded, preceding)?;
        }
    }
    Ok(())
}

fn assert_file_edit_update(expanded: bool, preceding: bool) -> Result<()> {
    let (exchange, turn) = file_edits(preceding)?;
    let call = ToolAddress {
        turn: turn.clone(),
        item_id: ItemId::new("mist").unwrap(),
    };
    let (turn_id, _, _) = exchange
        .tool_history_record(&call)
        .context("running edit")?;
    let operation = BlockId(format!("{turn_id}:content:mist:operation:changes"));
    let prior = BlockId(format!("{turn_id}:content:label:operation:changes"));
    let prompt = BlockId(format!("{}:prompt", exchange.id));
    let mut case = TranscriptCase::open(exchange, WidthProfile::default(), 47)?;
    case.set_expansion_by_kind(NodeKind::Exchange, true, 47)?;
    case.set_expansion_by_kind(NodeKind::Changes, expanded, 47)?;
    let before = case.snapshot()?;
    assert_eq!(find_block(&before, &prior).is_some(), preceding && expanded);

    let output = "Misting basil \u{3bb}\n";
    case.apply(item_event(&turn, "mist", tool_output(output)), 49)?;
    let (_, tool, _) = case
        .exchange()
        .tool_history_record(&call)
        .context("retained edit")?;
    assert_eq!(&*tool.output, output);
    assert!(case.patches(before.revision)?.is_empty());

    case.apply(item_event(&turn, "mist", tool_changes(CURRENT_EDIT)), 50)?;
    let running = case.snapshot()?;
    if expanded {
        assert!(
            required_block(&running, &operation)?
                .text
                .row(0)
                .unwrap()
                .contains("Changing 1 file")
        );
    } else {
        assert!(find_block(&running, &operation).is_none());
    }
    assert_block_retained(&before, &running, &prompt)?;
    case.apply(item_event(&turn, "mist", finished_edit()), 55)?;
    let complete = case.snapshot()?;
    assert_block_retained(&before, &complete, &prompt)?;
    assert_eq!(find_block(&complete, &operation).is_some(), expanded);
    assert_eq!(
        first_node(&complete, NodeKind::Changes)?.expansion,
        Some(expanded)
    );
    assert!(diff_text(&case.transcript, &operation)?.contains("+mist();"));

    if preceding {
        assert!(diff_text(&case.transcript, &prior)?.contains("+dry();"));
        if expanded {
            assert_block_retained(&before, &complete, &prior)?;
        }
    }

    let mut fresh = TranscriptCase::open(case.exchange().clone(), WidthProfile::default(), 55)?;
    fresh.set_expansion_by_kind(NodeKind::Exchange, true, 55)?;
    fresh.set_expansion_by_kind(NodeKind::Changes, expanded, 55)?;
    let expected = fresh.snapshot()?;
    assert_eq!(displayed_rows(&complete), displayed_rows(&expected));
    if !expanded {
        case.set_expansion_by_kind(NodeKind::Changes, true, 55)?;
        assert!(find_block(&case.snapshot()?, &operation).is_some());
    }
    Ok(())
}

#[test]
fn a_follow_up_turn_updates_usage_and_clocks_without_rewriting_earlier_rows() -> Result<()> {
    let (exchange, follow_up) = follow_up_exchange()?;
    let summary = BlockId(format!("{}:summary", exchange.id));
    let prompt = BlockId(format!("{}:prompt", exchange.id));
    let mut case = TranscriptCase::open(exchange, WidthProfile::default(), 1000)?;
    expand_tool_groups(&mut case, 1000)?;
    let before = case.snapshot()?;
    let earlier = named_tool(&before, "Inspect seedlings")?.id.clone();
    let active = named_tool(&before, "Water seedlings")?;
    let group = BlockId(
        node(active)?
            .parent
            .as_ref()
            .context("running group")?
            .0
            .clone(),
    );
    let active = active.id.clone();
    assert!(
        required_block(&before, &summary)?
            .text
            .row(0)
            .unwrap()
            .contains("Thinking")
    );

    let usage = TurnUsageReport::tokens(
        UsageReportId::new("watering-usage").unwrap(),
        None,
        900,
        Some(TokenUsage {
            output: Some(37),
            ..Default::default()
        }),
        None,
        None,
    )
    .unwrap();
    case.apply(turn_event(&follow_up, TurnEvent::Usage(usage)), 1000)?;
    let usage = case.snapshot()?;
    assert_only_changed_block(&case.patches(before.revision)?, &summary);
    assert_block_retained(&before, &usage, &prompt)?;
    assert_block_retained(&before, &usage, &earlier)?;
    assert_block_retained(&before, &usage, &active)?;
    assert_block_retained(&before, &usage, &group)?;
    assert!(required_block(&usage, &earlier)?.metadata.clocks.is_empty());
    assert_eq!(required_block(&usage, &summary)?.metadata.clocks.len(), 2);
    assert_eq!(required_block(&usage, &active)?.metadata.clocks.len(), 1);
    assert_eq!(required_block(&usage, &group)?.metadata.clocks.len(), 1);
    assert!(case.patches(usage.revision)?.is_empty());

    case.apply(
        item_event(&follow_up, "water", finished_command(None)),
        3000,
    )?;
    let stopped = case.snapshot()?;
    assert!(
        required_block(&stopped, &active)?
            .metadata
            .clocks
            .is_empty()
    );
    assert!(required_block(&stopped, &group)?.metadata.clocks.is_empty());
    assert_block_retained(&before, &stopped, &prompt)?;
    assert_block_retained(&before, &stopped, &earlier)?;

    let mut fresh = TranscriptCase::open(case.exchange().clone(), WidthProfile::default(), 3000)?;
    expand_tool_groups(&mut fresh, 3000)?;
    let full = fresh.snapshot()?;
    for id in [&summary, &active, &group] {
        let actual = required_block(&stopped, id)?;
        let expected = required_block(&full, id)?;
        assert_eq!(actual.text, expected.text, "{id:?}");
        assert_eq!(
            actual.metadata.transcript_exchange,
            expected.metadata.transcript_exchange
        );
        assert_eq!(node(actual)?.kind, node(expected)?.kind);
        assert_eq!(node(actual)?.parent, node(expected)?.parent);
        assert_eq!(node(actual)?.lifecycle, node(expected)?.lifecycle);
    }
    Ok(())
}

#[test]
fn append_preserves_fragmented_ansi_partial_rows_and_trailing_blanks() -> Result<()> {
    let mut exchange = running_exchange("seed-labels");
    let turn = address(&exchange, "labels");
    exchange.start_turn(turn.clone(), 100)?;
    let start = command("Print labels");
    let updates = tool_updates(&start, ToolStatus::Running, None, Default::default());
    tool(&mut exchange, &turn, "labels", start, updates, 120)?;
    let mut case = TranscriptCase::open(exchange, WidthProfile::default(), 150)?;
    expand_tool_groups(&mut case, 150)?;
    case.set_expansion_by_kind(NodeKind::Tool, true, 150)?;
    for chunk in [
        "\u{1b}[3",
        "1mλ",
        "\r",
        "\n\n",
        "tail",
        " continued\u{1b}[",
        "0m\n\n",
    ] {
        case.apply(item_event(&turn, "labels", tool_output(chunk)), 160)?;
    }
    let body = |frame: &BufferSnapshot| -> Result<Vec<String>> {
        let heading = named_tool(frame, "Print labels")?;
        let call = DisplayId::from_node(&node(heading)?.id.0).context("tool output action")?;
        let block = required_block(frame, &BlockId(format!("{call}:preview")))?;
        Ok(block.text.rows().map(str::to_owned).collect())
    };
    assert_eq!(
        body(&case.snapshot()?)?,
        ["└  λ", "   ", "   tail continued"]
    );
    case.apply(item_event(&turn, "labels", tool_output("last")), 170)?;
    assert_eq!(
        body(&case.snapshot()?)?,
        ["└  λ", "   ", "   tail continued", "   ", "   last"]
    );
    Ok(())
}

#[test]
fn viewer_keeps_committed_bytes_across_appends_and_replacement() -> Result<()> {
    let (mut case, turn) = fruit_tool()?;
    let frame = case.snapshot()?;
    let heading = node(named_tool(&frame, "Weigh fruit")?)?;
    let call = DisplayId::from_node(&heading.id.0).context("fruit output")?;
    let first = "plum\u{1b}[3";
    case.apply(item_event(&turn, "fruit", tool_output(first)), 130)?;
    let document = DocumentId("harvest-before".into());
    let opened = case.transcript.open_tool_output(document.clone(), call)?;
    case.set_expansion(heading, true, 140)?;
    case.apply(item_event(&turn, "fruit", tool_output("1mλ\n")), 150)?;
    assert!(displayed_rows(&case.snapshot()?).contains("plumλ"));
    let replacement = ItemEvent::Tool {
        event: ToolItemEvent::Output(TextUpdate::Replace("pear\n".into())),
    };
    case.apply_batch(
        [
            item_event(&turn, "fruit", replacement),
            item_event(&turn, "fruit", tool_output("fig")),
        ],
        160,
    )?;
    let rows = displayed_rows(&case.snapshot()?);
    assert!(rows.contains("pear") && rows.contains("fig") && !rows.contains("plum"));
    let page = case.transcript.demand_tool_output(&document, opened.revision)?;
    assert!(!page.more);
    let captured = case.transcript.tool_output_snapshot(&document).context("captured output")?;
    assert_eq!(displayed_rows(&captured), "plum");
    let path = case.transcript.export_tool_output(&document)?;
    assert_eq!(std::fs::read_to_string(path)?, first);
    case.transcript.close_tool_output(&document)?;
    Ok(())
}

#[test]
fn skipped_output_append_rejects_a_discontinuous_byte_offset() -> Result<()> {
    let (mut case, turn) = fruit_tool()?;
    case.operation(item_event(&turn, "fruit", tool_output("λ")), 130)?;
    let error = case
        .apply(item_event(&turn, "fruit", tool_output("fig")), 140)
        .expect_err("the transcript missed the first append");
    assert!(error.to_string().contains("discontinuous byte offset"));
    Ok(())
}

fn fruit_tool() -> Result<(TranscriptCase, TurnAddress)> {
    let mut exchange = running_exchange("orchard");
    let turn = address(&exchange, "harvest");
    exchange.start_turn(turn.clone(), 100)?;
    tool(
        &mut exchange,
        &turn,
        "fruit",
        command("Weigh fruit"),
        [started_tool()],
        110,
    )?;
    let mut case = TranscriptCase::open(exchange, WidthProfile::default(), 120)?;
    expand_tool_groups(&mut case, 120)?;
    Ok((case, turn))
}

#[test]
fn final_tool_output_keeps_the_tool_and_group_headings_in_place() -> Result<()> {
    let mut exchange = running_exchange("tray-count");
    let turn = address(&exchange, "count");
    exchange.start_turn(turn.clone(), 100)?;
    let start = command("Count seed trays");
    let updates = tool_updates(&start, ToolStatus::Running, None, Default::default());
    tool(&mut exchange, &turn, "count", start, updates, 120)?;
    let prompt = BlockId(format!("{}:prompt", exchange.id));
    let mut case = TranscriptCase::open(exchange, WidthProfile::default(), 150)?;
    expand_tool_groups(&mut case, 150)?;
    let before = case.snapshot()?;
    let active = named_tool(&before, "Count seed trays")?;
    let node = node(active)?;
    let call = DisplayId::from_node(&node.id.0).context("tool output action")?;
    let group_id = BlockId(node.parent.as_ref().context("tool group")?.0.clone());
    let active_id = active.id.clone();

    case.apply(
        item_event(&turn, "count", finished_command(Some("Four trays"))),
        2120,
    )?;
    let complete = case.snapshot()?;
    let active = required_block(&complete, &active_id)?;
    let group = required_block(&complete, &group_id)?;
    assert!(active.metadata.clocks.is_empty());
    assert!(group.metadata.clocks.is_empty());
    assert!(active.text.row(0).unwrap().contains("2s"));
    assert!(group.text.row(0).unwrap().contains("1/1"));
    assert_block_retained(&before, &complete, &prompt)?;
    assert!(
        case.patches(before.revision)?
            .iter()
            .all(|patch| patch.block_edit.is_empty())
    );
    let document = DocumentId("tray-count-output".into());
    let empty = case.transcript.open_tool_output(document.clone(), call)?;
    let page = case
        .transcript
        .demand_tool_output(&document, empty.revision)?;
    assert!(!page.more);
    let output = case
        .transcript
        .tool_output_snapshot(&document)
        .context("tool output page")?;
    assert!(displayed_rows(&output).contains("Four trays"));
    Ok(())
}

#[test]
fn first_tool_in_a_second_turn_adds_activity_after_the_existing_prompt() -> Result<()> {
    let mut exchange = running_exchange("first-group");
    let initial = address(&exchange, "inspect");
    exchange.start_turn(initial.clone(), 100)?;
    finish_turn(&mut exchange, &initial, 150)?;
    let follow_up = address(&exchange, "count");
    exchange.start_turn(follow_up.clone(), 200)?;

    let prompt = BlockId(format!("{}:prompt", exchange.id));
    let summary = BlockId(format!("{}:summary", exchange.id));
    let mut case = TranscriptCase::open(exchange, WidthProfile::default(), 250)?;
    case.set_expansion_by_kind(NodeKind::Exchange, true, 250)?;
    let before = case.snapshot()?;
    assert!(required_block(&before, &summary)?.metadata.fold.is_empty());
    assert!(first_node(&before, NodeKind::ToolGroup).is_err());

    let admitted = item_event(
        &follow_up,
        "count",
        ItemEvent::Started(command("Count basil")),
    );
    case.entries[0]
        .exchange_mut()
        .context("fixture exchange")?
        .apply_event(&admitted, 260)?;
    case.apply(item_event(&follow_up, "count", started_tool()), 270)?;
    let after = case.snapshot()?;
    let heading = required_block(&after, &summary)?;
    assert!(!heading.metadata.fold.is_empty());
    let thought = first_node(&after, NodeKind::Thought)?;
    let group = first_node(&after, NodeKind::ToolGroup)?;
    assert_eq!(thought.parent.as_ref(), Some(&node(heading)?.id));
    assert_eq!(group.parent.as_ref(), Some(&thought.id));
    let activity = [
        &prompt,
        &summary,
        &BlockId(thought.id.0.clone()),
        &BlockId(group.id.0.clone()),
    ];
    let order = after
        .block
        .iter()
        .map(|block| &block.id)
        .filter(|id| activity.contains(id))
        .collect::<Vec<_>>();
    assert_eq!(order.as_slice(), activity.as_slice());
    assert_block_retained(&before, &after, &prompt)?;
    let patches = case.patches(before.revision)?;
    assert!(!patches.is_empty());
    assert!(patches.iter().all(|patch| patch.removed_block.is_empty()));
    Ok(())
}

#[test]
fn a_prepared_diff_can_refit_to_the_current_view_without_reading_the_source() -> Result<()> {
    let (mut exchange, turn) = file_edits(false)?;
    exchange.apply_event(&item_event(&turn, "mist", tool_changes(CURRENT_EDIT)), 50)?;
    exchange.apply_event(&item_event(&turn, "mist", finished_edit()), 55)?;
    let call = ToolAddress {
        turn,
        item_id: ItemId::new("mist").unwrap(),
    };
    let target = TargetId(edit_block(&exchange, &call)?.0);
    let mut case = TranscriptCase::open(exchange.clone(), WidthProfile::default(), 55)?;
    let (source, model) = captured_diff(&case.transcript, &target)?;
    let prepared = RenderedDiff::render(
        target.clone(),
        source.clone(),
        model.clone(),
        case.transcript.width().clone(),
        diff_nesting(&case.transcript, &target),
    )?;
    let narrow = WidthProfile {
        columns: 24,
        ..WidthProfile::default()
    };
    case.resize(narrow.clone(), 55)?;
    let refit =
        install(&mut case.transcript, vec![prepared])?.context("diff must refit after resize")?;
    assert!(install(&mut case.transcript, refit.render()?)?.is_none());
    let actual = show_diff(&mut case, &target)?;

    let mut direct = TranscriptCase::open(exchange, narrow.clone(), 55)?;
    let render = RenderedDiff::render(
        target.clone(),
        source,
        model,
        narrow,
        diff_nesting(&direct.transcript, &target),
    )?;
    assert!(install(&mut direct.transcript, vec![render])?.is_none());
    let expected = show_diff(&mut direct, &target)?;
    assert_eq!(displayed_rows(&actual), displayed_rows(&expected));
    assert!(displayed_rows(&actual).contains("mist();"));
    Ok(())
}

fn timeline<'a>(
    entries: &'a [TimelineEntry; 1],
    positions: &'a HashMap<String, usize>,
    revision: u64,
    now_ms: i64,
) -> TimelineView<'a> {
    TimelineView {
        session_id: &entries[0].exchange().expect("fixture exchange").session_id,
        revision,
        entries,
        positions,
        heading_display: Default::default(),
        now_ms,
    }
}

fn command(title: &str) -> ItemStart {
    ItemStart::CommandExecution(ToolDescriptor {
        semantics: Default::default(),
        name: "shell".into(),
        title: title.into(),
        arguments: InspectableArguments::empty(),
    })
}

fn file_edit() -> ItemStart {
    ItemStart::FileChange(ToolDescriptor {
        semantics: Default::default(),
        name: "edit".into(),
        title: "Edit nursery inventory".into(),
        arguments: InspectableArguments::empty(),
    })
}

fn file_edits(preceding: bool) -> Result<(Exchange, TurnAddress)> {
    let mut exchange = running_exchange("nursery-edits");
    let turn = address(&exchange, "water");
    exchange.start_turn(turn.clone(), 40)?;
    if preceding {
        tool(
            &mut exchange,
            &turn,
            "label",
            file_edit(),
            [
                started_tool(),
                tool_changes(PREVIOUS_PATCH),
                finished_edit(),
            ],
            42,
        )?;
    }
    tool(
        &mut exchange,
        &turn,
        "mist",
        file_edit(),
        [started_tool()],
        46,
    )?;
    Ok((exchange, turn))
}

fn follow_up_exchange() -> Result<(Exchange, TurnAddress)> {
    let mut exchange = running_exchange("watering");
    exchange.resume(0)?;
    let initial = address(&exchange, "inspect");
    exchange.start_turn(initial.clone(), 0)?;
    tool(
        &mut exchange,
        &initial,
        "inspect",
        command("Inspect seedlings"),
        [started_tool(), finished_command(None)],
        10,
    )?;
    let reply = "The trays are dry";
    exchange.apply_event(
        &message(&initial, "reply", Some(AgentMessageRole::Response), reply),
        100,
    )?;
    exchange.apply_event(&message_completed(&initial, "reply", reply), 100)?;
    finish_turn(&mut exchange, &initial, 200)?;
    let follow_up = address(&exchange, "water");
    exchange.start_turn(follow_up.clone(), 500)?;
    let steer = "Water the seedlings";
    exchange.append_fallback_prompt(
        &follow_up.scope,
        Some("water-request".into()),
        Some(SubmissionId::try_from("water-request").unwrap()),
        UserInputContent::user_text(steer.into()),
        500,
    )?;
    tool(
        &mut exchange,
        &follow_up,
        "water",
        command("Water seedlings"),
        [started_tool()],
        600,
    )?;
    Ok((exchange, follow_up))
}

fn finish_turn(exchange: &mut Exchange, turn: &TurnAddress, now_ms: i64) -> Result<()> {
    exchange.turn_mut(turn)?.finish(
        TurnOutcome::Completed {
            stop_reason: TurnEndReason::Normal,
        },
        now_ms,
    )?;
    Ok(())
}

fn started_tool() -> ItemEvent {
    ItemEvent::Tool {
        event: ToolItemEvent::ExecutionStarted,
    }
}

fn tool_output(text: &str) -> ItemEvent {
    ItemEvent::Tool {
        event: ToolItemEvent::Output(TextUpdate::Append(text.into())),
    }
}

fn tool_changes(diff: &str) -> ItemEvent {
    ItemEvent::Tool {
        event: ToolItemEvent::Changes(ProviderChangeSet::from(vec![ProviderFileChange {
            path: "greenhouse/seedlings.rs".into(),
            move_path: None,
            kind: ProviderChangeKind::Update,
            diff: diff.into(),
        }])),
    }
}

fn finished_edit() -> ItemEvent {
    ItemEvent::Completed(FinishedItem::FileChange(ToolSnapshot {
        outcome: ToolOutcome::Succeeded,
        descriptor: None,
        output: None,
        changes: Default::default(),
    }))
}

fn finished_command(output: Option<&str>) -> ItemEvent {
    ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
        outcome: ToolOutcome::Succeeded,
        descriptor: None,
        output: output.map(Into::into),
        changes: Default::default(),
    }))
}

fn expand_tool_groups(case: &mut TranscriptCase, now_ms: i64) -> Result<()> {
    case.set_expansion_by_kind(NodeKind::Exchange, true, now_ms)?;
    for kind in [NodeKind::Thought, NodeKind::ToolGroup] {
        let snapshot = case.snapshot()?;
        for node in snapshot
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .filter(|node| node.kind == kind)
        {
            case.set_expansion(node, true, now_ms)?;
        }
    }
    Ok(())
}

fn find_block<'a>(frame: &'a BufferSnapshot, id: &BlockId) -> Option<&'a BufferBlock> {
    frame.block.iter().find(|block| &block.id == id)
}

fn required_block<'a>(frame: &'a BufferSnapshot, id: &BlockId) -> Result<&'a BufferBlock> {
    find_block(frame, id).with_context(|| format!("missing displayed block {id:?}"))
}

fn node(block: &BufferBlock) -> Result<&NodeState> {
    block.metadata.node.as_ref().context("missing node heading")
}

fn first_node(frame: &BufferSnapshot, kind: NodeKind) -> Result<&NodeState> {
    frame
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| node.kind == kind)
        .with_context(|| format!("missing {kind:?} node"))
}

fn named_tool<'a>(frame: &'a BufferSnapshot, label: &str) -> Result<&'a BufferBlock> {
    frame
        .block
        .iter()
        .find(|block| {
            block
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.kind == NodeKind::Tool)
                && block.text.rows().any(|row| row.contains(label))
        })
        .with_context(|| format!("missing tool {label:?}"))
}

fn assert_block_retained(
    before: &BufferSnapshot,
    after: &BufferSnapshot,
    id: &BlockId,
) -> Result<()> {
    let previous = required_block(before, id)?;
    let current = required_block(after, id)?;
    assert_eq!(current.text, previous.text, "text changed in {id:?}");
    // A full rerender can reproduce the same text while allocating new backing storage.
    assert!(
        std::ptr::eq(previous.text.row(0).unwrap(), current.text.row(0).unwrap()),
        "{id:?} rebuilt"
    );
    Ok(())
}

fn assert_only_changed_block(patches: &[BufferPatch], id: &BlockId) {
    assert!(!patches.is_empty());
    assert!(
        patches
            .iter()
            .all(|patch| patch.block_edit.is_empty() && patch.removed_block.is_empty())
    );
    assert!(
        patches
            .iter()
            .flat_map(|patch| &patch.metadata_edit)
            .all(|edit| &edit.block == id)
    );
}

fn diff_text<'a>(open: &'a Transcript, id: &BlockId) -> Result<&'a str> {
    match open
        .action
        .get(&TargetId(id.0.clone()))
        .and_then(TranscriptAction::diff_source)
    {
        Some(DiffSource::Patch { text, .. }) => Ok(text),
        _ => None.with_context(|| format!("missing diff action for {id:?}")),
    }
}

fn captured_diff(open: &Transcript, target: &TargetId) -> Result<(DiffSource, SavedDiffView)> {
    let source = open
        .action
        .get(target)
        .and_then(TranscriptAction::diff_source)
        .context("missing captured patch action")?;
    let DiffSource::Patch { text, .. } = source else {
        panic!("expected an inline patch")
    };
    let mut model = SavedDiffView::new(
        SavedDiffSource {
            text: Arc::clone(text),
            file: Vec::new(),
            diagnostic: None,
        },
        SavedPatchPresentation::Hunks,
    )
    .expect("fixture patch");
    let file = model
        .next_file()
        .context("missing captured file")?
        .to_owned();
    model.demand(&file, ChunkLimits::default())?;
    Ok((source.clone(), model))
}

fn show_diff(case: &mut TranscriptCase, target: &TargetId) -> Result<BufferSnapshot> {
    case.set_expansion_by_kind(NodeKind::Exchange, true, 55)?;
    case.set_expansion_by_kind(NodeKind::Changes, true, 55)?;
    let frame = case.snapshot()?;
    let operation = node(required_block(&frame, &BlockId(target.0.clone()))?)?;
    case.set_expansion(operation, true, 55)?;
    let frame = case.snapshot()?;
    let file = frame
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| node.kind == NodeKind::File && node.parent.as_ref() == Some(&operation.id))
        .context("missing refitted file")?;
    case.set_expansion(file, true, 55)?;
    case.snapshot()
}

fn edit_block(exchange: &Exchange, call: &ToolAddress) -> Result<BlockId> {
    let (turn_id, _, _) = exchange
        .tool_history_record(call)
        .context("captured edit")?;
    Ok(BlockId(format!(
        "{turn_id}:content:{}:operation:changes",
        call.item_id
    )))
}

fn displayed_rows(frame: &BufferSnapshot) -> String {
    frame
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n")
}
