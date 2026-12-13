use std::collections::HashMap;

use anyhow::Result;
use forge_buffer::width::WidthProfile;
use forge_exchange::{
    test_support::running_exchange,
    turn::test_support::{self, ObserveEvent},
};
use forge_harness::{
    buffer::projection::{ProjectedEntry, ProjectionSource, project},
    exchange::Exchange,
    timeline::TimelineEntry,
};
use serde_json::json;

/// Keep live output behind each tool's expansion across updates and reflow.
#[test]
fn live_tool_output_requires_individual_expansion() -> Result<()> {
    use forge_buffer::node::{NodeDisplay, NodeKind};
    use forge_provider_api::{ItemEvent, ItemStart, TextUpdate, ToolItemEvent};

    for agent in ["primary", "child"] {
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"live-output", "session_id":"session", "agent_id":agent, "ordinal":1,
            "prompt":"Inspect", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        for id in ["first", "latest"] {
            test_support::tool(
                &mut exchange,
                &address,
                id,
                ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                    semantics: Default::default(),
                    name: "command".into(),
                    title: format!("Run {id}"),
                    arguments: forge_provider_api::InspectableArguments::new(json!({})),
                }),
                [
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Output(TextUpdate::Replace(format!(
                            "{id}-one\n{id}-two\n{id}-three\n{id}-four\n{id}-five"
                        ))),
                    },
                ],
                1,
            )?;
        }
        let mut display = forge_harness::buffer::identity::DisplayRegistry::default();
        let mut expansion = HashMap::new();
        for columns in [80, 24] {
            let width = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let collapsed = project(
                ProjectionSource::Exchange(&exchange),
                &width,
                2,
                false,
                &expansion,
                &HashMap::new(),
                &mut display,
            )?;
            if columns == 80 {
                assert_eq!(
                    collapsed
                        .entry
                        .block
                        .iter()
                        .flat_map(|block| block.text.wire_rows())
                        .filter(|row| row.contains("Considering initial steps"))
                        .count(),
                    1
                );
            }
            let tools = collapsed
                .entry
                .block
                .iter()
                .filter_map(|block| {
                    block
                        .metadata
                        .node
                        .as_ref()
                        .filter(|node| node.kind == NodeKind::Tool)
                })
                .collect::<Vec<_>>();
            assert_eq!(tools.len(), 2);
            assert!(
                tools
                    .iter()
                    .all(|node| node.display == NodeDisplay::Heading)
            );
            assert!(collapsed.entry.block.iter().all(|block| {
                !block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("-one") || row.contains("-five"))
            }));
            let latest = tools.last().unwrap().id.0.clone();
            let group = collapsed.tool.values().next().unwrap().group.clone();
            let group_node = collapsed
                .entry
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| node.kind == NodeKind::ToolGroup)
                .unwrap();
            assert_eq!(group_node.display, NodeDisplay::Heading);
            let visible = forge_harness::buffer::sections::preview(collapsed.entry)?;
            let headings = visible
                .block
                .iter()
                .filter_map(|block| {
                    block
                        .metadata
                        .node
                        .as_ref()
                        .filter(|node| node.kind == NodeKind::Tool)
                })
                .collect::<Vec<_>>();
            assert_eq!(
                headings.len(),
                0,
                "the live group must keep its tool headings folded"
            );
            expansion.insert(group.clone(), true);
            expansion.insert(latest.clone(), true);
            let expanded = project(
                ProjectionSource::Exchange(&exchange),
                &width,
                2,
                false,
                &expansion,
                &HashMap::new(),
                &mut display,
            )?;
            let text = expanded
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join("\n");
            assert!(
                text.contains("latest-one") && text.contains("latest-five"),
                "{text}"
            );
            assert!(
                !text.contains("first-one"),
                "expanding one tool exposed another: {text}"
            );
            expansion.insert(latest, false);
            expansion.remove(&group);
        }
        let update = test_support::item_event(
            &address,
            "latest",
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("\nnew-output".into())),
            },
        );
        exchange.observe_event(&update, 3)?;
        let collapsed = project(
            ProjectionSource::Exchange(&exchange),
            &WidthProfile::default(),
            3,
            false,
            &expansion,
            &HashMap::new(),
            &mut display,
        )?;
        assert!(collapsed.entry.block.iter().all(|block| {
            !block
                .text
                .wire_rows()
                .iter()
                .any(|row| row.contains("new-output") || row.contains("latest-five"))
        }));
    }
    Ok(())
}

#[test]
fn denied_file_change_counts_as_denied_in_its_edits_group() -> Result<()> {
    use forge_provider_api::ItemStart;
    use forge_provider_api::ToolStatus;

    let mut exchange: Exchange = serde_json::from_value(json!({
        "id":"denied-change", "session_id":"session", "agent_id":"primary", "ordinal":1,
        "prompt":"Edit", "state":"running", "created_at_ms":0,
        "attributed_matches_checkpoint":false, "node_list":[]
    }))?;
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    let start = ItemStart::FileChange(forge_provider_api::ToolDescriptor {
        semantics: Default::default(),
        name: "apply_patch".into(),
        title: "Edit notes.txt".into(),
        arguments: forge_provider_api::InspectableArguments::new(json!({})),
    });
    let updates = test_support::tool_updates(&start, ToolStatus::Denied, None, Default::default());
    test_support::tool(&mut exchange, &address, "change", start, updates, 1)?;
    exchange.rebuild_tool_counter();
    let projected = project_exchange_at(&exchange, 6_000)?;
    let rows = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    let edits = rows
        .iter()
        .find(|row| row.contains("Edits ·"))
        .unwrap_or_else(|| panic!("no Edits group: {rows:#?}"));
    assert!(edits.contains("1 denied"), "{edits}");
    assert!(!edits.contains("unsuccessful"), "{edits}");
    Ok(())
}

/// Mark each tool row by its own outcome, so a stopped call never reads as a success.
#[test]
fn tool_rows_mark_each_terminal_outcome() -> Result<()> {
    use forge_buffer::node::NodeKind;
    use forge_provider_api::ItemStart;
    use forge_provider_api::ToolStatus;

    let outcomes = [
        (ToolStatus::Succeeded, "ForgeHarnessToolSuccess"),
        (ToolStatus::Failed, "ForgeHarnessToolFailure"),
        (ToolStatus::Denied, "ForgeHarnessToolDenied"),
        (ToolStatus::Cancelled, "ForgeHarnessToolInterrupted"),
        (ToolStatus::Interrupted, "ForgeHarnessToolInterrupted"),
        // The provider reports a call its tool deadline stopped as interrupted; the host's
        // timeout record marks it failed.
        (ToolStatus::Interrupted, "ForgeHarnessToolFailure"),
    ];
    let mut exchange: Exchange = serde_json::from_value(json!({
        "id":"tool-outcomes", "session_id":"session", "agent_id":"primary", "ordinal":1,
        "prompt":"Inspect", "state":"running", "created_at_ms":0,
        "attributed_matches_checkpoint":false, "node_list":[]
    }))?;
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    for (index, (status, _)) in outcomes.iter().enumerate() {
        let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: "command".into(),
            title: format!("Run {index}"),
            arguments: forge_provider_api::InspectableArguments::new(json!({})),
        });
        let updates = test_support::tool_updates(&start, *status, None, Default::default());
        test_support::tool(
            &mut exchange,
            &address,
            &index.to_string(),
            start,
            updates,
            1,
        )?;
    }
    exchange
        .tool_timeout
        .push(forge_exchange::ToolTimeoutRecord {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: forge_provider_api::ItemId::new((outcomes.len() - 1).to_string())?,
            title: format!("Run {}", outcomes.len() - 1),
            timeout_ms: 600_000,
            observed_at_ms: 0,
        });
    let projected = project_exchange_at(&exchange, 2)?;
    let markers = projected
        .entry
        .block
        .iter()
        .filter(|block| {
            block
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.kind == NodeKind::Tool)
        })
        .map(|block| {
            block
                .metadata
                .decoration
                .iter()
                .find(|decoration| decoration.capture.starts_with("ForgeHarnessTool"))
                .map(|decoration| decoration.capture.as_str())
        })
        .collect::<Vec<_>>();
    assert_eq!(
        markers,
        outcomes
            .iter()
            .map(|(_, capture)| Some(*capture))
            .collect::<Vec<_>>()
    );
    Ok(())
}

/// A native user item echoing a Forge submission must not repeat the admitted prompt row.
#[test]
fn native_echo_of_a_submission_renders_one_prompt_row() -> Result<()> {
    let mut exchange: Exchange = serde_json::from_value(json!({
        "id":"echo", "session_id":"session", "agent_id":"primary", "ordinal":1,
        "prompt":"What is this repo?", "opening":{"kind":"user","content":{"kind":"user_text","text":"What is this repo?"}}, "state":"running", "created_at_ms":0,
        "attributed_matches_checkpoint":false, "node_list":[]
    }))?;
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    for event in [
        forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
            forge_provider_api::UserMessageStart {
                text: "What is this repo?".into(),
                submission_id: Some(forge_provider_api::SubmissionId::try_from(
                    "submission".to_owned(),
                )?),
            },
        )),
        forge_provider_api::ItemEvent::Completed(forge_provider_api::ItemCompletion::UserMessage(
            forge_provider_api::MessageCompletion {
                text: "What is this repo?".to_owned().into(),
                outcome: forge_provider_api::MessageOutcome::Completed,
            },
        )),
    ] {
        exchange.observe_event(&test_support::item_event(&address, "native-echo", event), 1)?;
    }
    assert_eq!(exchange.turn[0].messages().len(), 1);
    let projected = project_exchange_at(&exchange, 2)?;
    let text = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert_eq!(text.matches("What is this repo?").count(), 1, "{text}");
    Ok(())
}

/// Steering waits outside the transcript, anchors never render, and unconfirmed rows keep
/// their text without the marker that response reveal anchors on.
#[test]
fn steering_rows_follow_their_consumption_state() -> Result<()> {
    use anyhow::Context as _;
    let mut exchange: Exchange = serde_json::from_value(json!({
        "id":"steered", "session_id":"session", "agent_id":"primary", "ordinal":1,
        "prompt":"Summarize the repo", "state":"running", "created_at_ms":0,
        "attributed_matches_checkpoint":false, "node_list":[]
    }))?;
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    exchange.turn[0].record_access_label(Some("rx"));
    let early = forge_provider_api::SubmissionId::try_from("early".to_owned())?;
    exchange.observe_event(
        &test_support::item_event(
            &address,
            "early-echo",
            forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                forge_provider_api::UserMessageStart {
                    text: "Anchored before acknowledgement".into(),
                    submission_id: Some(early.clone()),
                },
            )),
        ),
        1,
    )?;
    exchange.append_acknowledged_input(
        &address.scope,
        Some("waiting".into()),
        Some(forge_provider_api::SubmissionId::try_from(
            "waiting".to_owned(),
        )?),
        forge_harness::exchange::InputIntent::user_text("Prefer the short form".into()),
        "Prefer the short form".into(),
        2,
    )?;
    let render = |exchange: &Exchange| project_exchange_at(exchange, 3);
    let text = |projected: &ProjectedEntry| {
        projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n")
    };
    let live = render(&exchange)?;
    assert!(
        !text(&live).contains("Prefer the short form"),
        "{}",
        text(&live)
    );
    assert!(!text(&live).contains("Anchored before"), "{}", text(&live));

    exchange.append_acknowledged_input(
        &address.scope,
        Some("confirmed".into()),
        Some(early),
        forge_harness::exchange::InputIntent::user_text("Anchored before acknowledgement".into()),
        "Anchored before acknowledgement".into(),
        3,
    )?;
    let live = render(&exchange)?;
    let confirmed = live
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == "confirmed:prompt")
        .context("confirmed steer row")?;
    assert_eq!(
        confirmed.metadata.marker_highlight.as_deref(),
        Some("ForgeHarnessReadOnlyPrompt")
    );

    exchange.append_input(
        forge_harness::exchange::InputIntent::user_text("Use a short title".into()),
        "Use a short title".into(),
        3,
    )?;
    let consumed = render(&exchange)?;
    assert!(text(&consumed).contains("Use a short title"));
    assert!(!text(&consumed).contains("Steering: Use a short title"));
    let row = consumed
        .entry
        .block
        .iter()
        .find(|block| {
            block
                .text
                .wire_rows()
                .iter()
                .any(|row| row.contains("Use a short title"))
        })
        .context("consumed steering row")?;
    assert!(
        row.metadata
            .decoration
            .iter()
            .any(|decoration| decoration.capture == "ForgeHarnessPrompt")
    );

    exchange.finish(forge_harness::exchange::ExchangeOutcome::Interrupted, 4)?;
    let settled = render(&exchange)?;
    assert!(
        text(&settled)
            .lines()
            .filter(|row| *row == "● Prefer the short form")
            .count()
            == 1,
        "{}",
        text(&settled)
    );
    assert_eq!(
        text(&settled)
            .lines()
            .filter(|row| *row == "● Anchored before acknowledgement")
            .count(),
        1,
        "the confirmed prompt should replace the native echo"
    );
    let row = settled
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == "waiting:prompt")
        .context("unconfirmed row")?;
    let marker = row
        .metadata
        .layout
        .as_ref()
        .and_then(|layout| layout.marker.as_ref())
        .context("unconfirmed row marker")?;
    assert_eq!(marker.capture, "ForgeHarnessUnconfirmedPrompt");
    assert_eq!(
        row.metadata.marker_highlight.as_deref(),
        Some("ForgeHarnessReadOnlyPrompt")
    );
    assert!(
        row.metadata
            .decoration
            .iter()
            .any(|decoration| decoration.capture == "ForgeHarnessReadOnlyPrompt"),
        "unconfirmed input lost its read-only styling"
    );
    assert!(
        settled.prompt.contains(&row.id),
        "prompt navigation skipped the row"
    );
    Ok(())
}

/// A stop pauses the exchange clock, yet the newest thought it interrupts keeps its open fold
/// until the exchange settles, so the rows the stop leaves change in place.
#[test]
fn a_stop_leaves_the_newest_thought_open_until_the_exchange_settles() -> Result<()> {
    use forge_provider_api::ItemStart;
    use forge_provider_api::ToolStatus;
    let mut exchange: Exchange = serde_json::from_value(json!({
        "id":"stopping", "session_id":"session", "agent_id":"primary", "ordinal":1,
        "prompt":"Inspect", "state":"running", "created_at_ms":0,
        "attributed_matches_checkpoint":false, "node_list":[]
    }))?;
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    exchange.observe_event(
        &test_support::message(
            &address,
            "commentary",
            Some(forge_provider_api::AgentMessageRole::Commentary),
            "Reading the files",
        ),
        1,
    )?;
    let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
        semantics: Default::default(),
        name: "command".into(),
        title: "Run".into(),
        arguments: forge_provider_api::InspectableArguments::new(json!({})),
    });
    let updates =
        test_support::tool_updates(&start, ToolStatus::Succeeded, None, Default::default());
    test_support::tool(&mut exchange, &address, "read", start, updates, 2)?;
    let thought_display = |exchange: &Exchange| -> anyhow::Result<forge_buffer::node::NodeDisplay> {
        project_exchange_at(exchange, 3)?
            .entry
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == forge_buffer::node::NodeKind::Thought)
            .map(|node| node.default_display)
            .ok_or_else(|| anyhow::anyhow!("the commentary has no thought node"))
    };
    assert_eq!(
        thought_display(&exchange)?,
        forge_buffer::node::NodeDisplay::Full
    );
    exchange.collection = Some(forge_harness::exchange::ExchangeCollection::Pending);
    exchange.pause(3);
    assert_eq!(
        thought_display(&exchange)?,
        forge_buffer::node::NodeDisplay::Full,
        "the stop folded the thought it interrupted"
    );
    Ok(())
}

/// Every task row keeps its whole title visible, as `Plan submitted` does: a closed fold may
/// hide the row's body, never the rest of a wrapped title.
#[test]
fn task_and_execution_rows_keep_their_whole_title_visible() -> Result<()> {
    let title = "Add one Vitest case to tests/tax.test.ts that checks taxCompute with a zero                      amount, then call check_run with apply set to true for the format check";
    let event = |id: &str, mut detail: serde_json::Value| -> anyhow::Result<TimelineEntry> {
        detail["id"] = id.into();
        detail["session_id"] = "session".into();
        detail["owner"] =
            serde_json::to_value(forge_harness::timeline::TimelineOwner::session("session"))?;
        detail["created_at_ms"] = 1.into();
        Ok(TimelineEntry::SessionEvent {
            id: id.into(),
            created_at_ms: 1,
            event: serde_json::from_value(detail)?,
        })
    };
    let started = event(
        "started",
        json!({"kind":"task_started","start":{"kind":"plan","title":title},
            "prompt":"Harness instruction that stays folded"}),
    )?;
    let cleared = event(
        "cleared",
        json!({"kind":"task_finished","outcome":{"id":"task","kind":"plan","title":title,
            "state":"cancelled","summary":"Task cleared"}}),
    )?;
    let mut exchange = running_exchange("plan-execution-title");
    for (id, event) in [
        ("complete", json!({"kind":"completed","title":title})),
        (
            "failed",
            json!({"kind":"failed","title":title,"reason":"checks failed"}),
        ),
    ] {
        exchange.node_list.push(serde_json::from_value(json!({
            "kind":"plan_event","event":{
                "id":id,"node_count":exchange.node_list.len(),
                "content":{"kind":"execution","event":event}
            }
        }))?);
    }
    let execution = TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: exchange.created_at_ms,
        exchange: Box::new(exchange),
        agent_by_id: HashMap::new(),
    };
    for (entry, ids) in [
        (&started, &[][..]),
        (&cleared, &[][..]),
        (&execution, &["complete", "failed"][..]),
    ] {
        let projected = project(
            entry,
            &WidthProfile::default(),
            6_000,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut Default::default(),
        )?;
        let blocks = &projected.entry.block;
        let titles = if ids.is_empty() {
            vec![&blocks[0]]
        } else {
            ids.iter()
                .map(|id| {
                    blocks
                        .iter()
                        .find(|block| block.id.0 == *id)
                        .expect("execution row")
                })
                .collect()
        };
        for block in titles {
            let end = block
                .metadata
                .fold
                .first()
                .map_or(block.text.row_count(), |fold| fold.start.row);
            let visible = block.text.wire_rows()[..end].join(" ");
            assert!(
                visible.contains("for the format check"),
                "the title was folded: {visible:?}"
            );
            assert!(!visible.contains("Task cleared") && !visible.contains("Harness instruction"));
        }
    }
    Ok(())
}

/// A task start paused before its provider showed anything, and closed when the task resumed
/// in a new exchange, keeps its start notice but draws no empty heading beneath it. The same
/// exchange still draws its heading while it is paused.
#[test]
fn closed_output_free_task_start_draws_no_empty_heading() -> Result<()> {
    let mut exchange = running_exchange("goal-start");
    exchange.opening = forge_harness::exchange::ExchangeOpening::TaskStarted {
        start: forge_harness::exchange::TaskStart {
            kind: forge_harness::task::TaskKind::Goal,
            title: "Create notes/d.txt".into(),
        },
    };
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address, 0)?;
    exchange.pause_for_restart(1)?;
    let rows = |exchange: &Exchange| -> anyhow::Result<Vec<String>> {
        let projected = project_exchange_at(exchange, 2)?;
        Ok(projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .map(str::to_owned)
            .collect())
    };
    let paused = rows(&exchange)?;
    assert!(
        paused.iter().any(|row| row.contains("Paused 0s")),
        "{paused:#?}"
    );
    exchange.finish(forge_harness::exchange::ExchangeOutcome::Complete, 2)?;
    let closed = rows(&exchange)?;
    assert!(
        closed
            .iter()
            .any(|row| row.contains("Goal started: Create notes/d.txt")),
        "{closed:#?}"
    );
    assert!(
        closed.iter().all(|row| !row.contains("Thought")),
        "{closed:#?}"
    );
    Ok(())
}

/// Project an exchange with the same default fold choices as a newly opened document.
fn project_exchange_at(exchange: &Exchange, now_ms: i64) -> Result<ProjectedEntry> {
    project(
        ProjectionSource::Exchange(exchange),
        &WidthProfile::default(),
        now_ms,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut Default::default(),
    )
}
