mod checks;
mod document;
mod entries;
mod review;
mod status;
mod steering;

use std::collections::HashMap;

use forge_buffer::width::WidthProfile;
use forge_exchange::{
    test_support::running_exchange,
    turn::test_support::{self, ObserveEvent},
};
use forge_harness::error::Result;
use forge_harness::session::Exchange;
use forge_transcript::render::{RenderedEntry, EntrySource, render};
use forge_harness::session::timeline::TimelineEntry;

/// Keep live output behind each tool's expansion across updates and reflow.
#[test]
fn live_tool_output_requires_individual_expansion() -> Result<()> {
    use forge_provider_api::{ItemEvent, TextUpdate, ToolItemEvent};
    for agent in ["primary", "child"] {
        let (mut exchange, address) = live_commands(agent)?;
        let mut display =
            forge_transcript::identity::DisplayRegistry::default();
        let mut expansion = HashMap::new();
        for columns in [80, 24] {
            let width = WidthProfile {
                columns,
                ..Default::default()
            };
            let mut render = |expansion: &HashMap<String, bool>| {
                render(
                    EntrySource::standalone(&exchange),
                    &width,
                    2,
                    false,
                    expansion,
                    &HashMap::new(),
                    &mut display,
                )
            };
            let collapsed = render(&expansion)?;
            if columns == 80 {
                assert_eq!(
                    transcript_text(&collapsed)
                        .matches("Considering initial steps")
                        .count(),
                    1
                );
            }
            let (group, latest) = collapsed_tools(collapsed)?;
            expansion.insert(group.clone(), true);
            expansion.insert(latest.clone(), true);
            let expanded = transcript_text(&render(&expansion)?);
            assert!(
                expanded.contains("latest-one") && expanded.contains("latest-five"),
                "{expanded}"
            );
            assert!(
                !expanded.contains("first-one"),
                "expanding one tool exposed another: {expanded}"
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
        let collapsed = render(
            EntrySource::standalone(&exchange),
            &WidthProfile::default(),
            3,
            false,
            &expansion,
            &HashMap::new(),
            &mut display,
        )?;
        let text = transcript_text(&collapsed);
        assert!(
            !text.contains("new-output") && !text.contains("latest-five"),
            "{text}"
        );
    }
    Ok(())
}

fn transcript_text(rendered: &RenderedEntry) -> String {
    rendered
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n")
}

fn collapsed_tools(collapsed: RenderedEntry) -> Result<(String, String)> {
    use forge_buffer::node::{NodeDisplay, NodeKind};
    let nodes = || {
        collapsed
            .entry
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
    };
    let tools = nodes()
        .filter(|node| node.kind == NodeKind::Tool)
        .collect::<Vec<_>>();
    assert_eq!(tools.len(), 2);
    assert!(
        tools
            .iter()
            .all(|node| node.display == NodeDisplay::Heading)
    );
    let text = transcript_text(&collapsed);
    assert!(!text.contains("-one") && !text.contains("-five"), "{text}");
    let latest = tools.last().unwrap().id.0.clone();
    let group = collapsed.tool.values().next().unwrap().group.clone();
    let group_node = nodes()
        .find(|node| node.kind == NodeKind::ToolGroup)
        .unwrap();
    assert_eq!(group_node.display, NodeDisplay::Heading);
    let visible = forge_transcript::sections::preview(collapsed.entry)?;
    assert!(
        !visible
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .any(|node| node.kind == NodeKind::Tool),
        "the live group must keep its tool headings folded"
    );
    Ok((group, latest))
}

fn started_exchange(
    id: &str,
    agent: &str,
    prompt: &str,
) -> Result<(Exchange, forge_provider_api::TurnAddress)> {
    let mut exchange = running_exchange(id);
    exchange.agent_id = agent.into();
    exchange.prompt = prompt.into();
    exchange.opening = forge_exchange::ExchangeOpening::user_text(prompt.into());
    exchange.created_at_ms = 0;
    exchange.clock = forge_exchange::ExchangeClock::Paused { elapsed_ms: 0 };
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    Ok((exchange, address))
}

fn live_commands(agent: &str) -> Result<(Exchange, forge_provider_api::TurnAddress)> {
    use forge_provider_api::{ItemEvent, ItemStart, TextUpdate, ToolItemEvent};
    let (mut exchange, address) = started_exchange("live-output", agent, "Inspect")?;
    for id in ["first", "latest"] {
        test_support::tool(
            &mut exchange,
            &address,
            id,
            ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: "command".into(),
                title: format!("Run {id}"),
                arguments: forge_provider_api::InspectableArguments::empty(),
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
    Ok((exchange, address))
}

#[test]
fn denied_file_change_counts_as_denied_in_its_edits_group() -> Result<()> {
    use forge_provider_api::ItemStart;
    use forge_provider_api::ToolStatus;

    let (mut exchange, address) = started_exchange("denied-change", "primary", "Edit")?;
    let start = ItemStart::FileChange(forge_provider_api::ToolDescriptor {
        semantics: Default::default(),
        name: "apply_patch".into(),
        title: "Edit notes.txt".into(),
        arguments: forge_provider_api::InspectableArguments::empty(),
    });
    let updates = test_support::tool_updates(&start, ToolStatus::Denied, None, Default::default());
    test_support::tool(&mut exchange, &address, "change", start, updates, 1)?;
    exchange.rebuild_tool_counter();
    let rendered = render_exchange_at(&exchange, 6_000)?;
    let rows = rendered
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
        (ToolStatus::Cancelled, "ForgeHarnessToolCancelled"),
        (ToolStatus::Interrupted, "ForgeHarnessToolInterrupted"),
        (ToolStatus::Unknown, "ForgeHarnessToolInterrupted"),
        // The provider reports a call its tool deadline stopped as interrupted; the host's
        // timeout record marks it failed.
        (ToolStatus::Interrupted, "ForgeHarnessToolFailure"),
    ];
    let (mut exchange, address) = started_exchange("tool-outcomes", "primary", "Inspect")?;
    for (index, (status, _)) in outcomes.iter().enumerate() {
        let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: "command".into(),
            title: format!("Run {index}"),
            arguments: forge_provider_api::InspectableArguments::empty(),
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
            timed_out_at_ms: 0,
        });
    let rendered = render_exchange_at(&exchange, 2)?;
    let markers = rendered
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
    let (mut exchange, address) = started_exchange("echo", "primary", "What is this repo?")?;
    for event in [
        forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
            forge_provider_api::UserMessageStart {
                text: "What is this repo?".into(),
                submission_id: Some(forge_provider_api::SubmissionId::try_from(
                    "submission".to_owned(),
                )?),
            },
        )),
        forge_provider_api::ItemEvent::Completed(forge_provider_api::FinishedItem::UserMessage(
            forge_provider_api::MessageSnapshot {
                text: "What is this repo?".to_owned().into(),
                outcome: forge_provider_api::MessageOutcome::Completed,
            },
        )),
    ] {
        exchange.observe_event(&test_support::item_event(&address, "native-echo", event), 1)?;
    }
    assert_eq!(exchange.turn[0].messages().len(), 1);
    let rendered = render_exchange_at(&exchange, 2)?;
    let text = transcript_text(&rendered);
    assert_eq!(text.matches("What is this repo?").count(), 1, "{text}");
    Ok(())
}

/// Steering waits outside the transcript, anchors never render, and unconfirmed rows keep
/// their text without the marker that response reveal anchors on.
#[test]
fn early_native_echo_is_replaced_once_when_steering_is_confirmed() -> Result<()> {
    use forge_harness::error::Context;
    let (mut exchange, address) = steering_turn()?;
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
    assert!(!transcript_text(&render_exchange_at(&exchange, 3)?).contains("Anchored before"));
    exchange.append_acknowledged_input(
        &address.scope,
        Some("confirmed".into()),
        Some(early),
        forge_harness::session::InputIntent::user_text("Anchored before acknowledgement".into()),
        "Anchored before acknowledgement".into(),
        3,
    )?;
    let live = render_exchange_at(&exchange, 3)?;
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

    exchange.finish(forge_harness::session::ExchangeOutcome::Interrupted, 4)?;
    let text = transcript_text(&render_exchange_at(&exchange, 4)?);
    assert_eq!(
        text.lines()
            .filter(|row| *row == "● Anchored before acknowledgement")
            .count(),
        1
    );
    Ok(())
}

/// Keep trailing events beside the current message and return them to Thinking together.
#[test]
fn live_activity_keeps_reads_and_steers_after_the_current_output() -> Result<()> {
    use forge_provider_api::{AgentMessageRole, InstructionRead, TurnEvent};

    let (mut exchange, address) = steering_turn()?;
    for (item, role) in [
        ("update", AgentMessageRole::Commentary),
        ("answer", AgentMessageRole::Response),
    ] {
        exchange.observe_event(&test_support::message(&address, item, Some(role), item), 1)?;
        for file in ["one", "two"] {
            let read = TurnEvent::InstructionRead(InstructionRead {
                path: format!("/{item}/{file}/AGENTS.md"),
                file_name: "AGENTS.md".into(),
            });
            exchange.observe_event(&test_support::turn_event(&address, read), 2)?;
        }
        let text = format!("Explain {item}");
        exchange.append_input(
            forge_harness::session::InputIntent::user_text(text.clone()),
            text,
            3,
        )?;
        let rendered = render_exchange_at(&exchange, 4)?;
        let top = rendered
            .entry
            .block
            .iter()
            .filter(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.parent.is_none())
            })
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n");
        if role == AgentMessageRole::Commentary {
            let parent = rendered
                .entry
                .block
                .iter()
                .find(|block| block.text.rows().any(|row| row.contains(item)))
                .and_then(|block| block.metadata.node.as_ref())
                .unwrap();
            for label in ["Loaded 2 instructions", "Explain update"] {
                let row = rendered
                    .entry
                    .block
                    .iter()
                    .find(|block| block.text.rows().any(|row| row.contains(label)))
                    .unwrap();
                assert_eq!(
                    row.metadata.node.as_ref().unwrap().parent.as_ref(),
                    Some(&parent.id)
                );
                assert_eq!(row.metadata.layout.as_ref().unwrap().indent, 4);
            }
        } else {
            assert!(
                top.ends_with(&format!(
                    "{item}\n≡ Loaded 2 instructions\n● Explain {item}"
                )),
                "{top}"
            );
            assert!(!top.contains("Explain update"), "{top}");
            assert_eq!(
                transcript_text(&rendered)
                    .matches("Explain update")
                    .count(),
                1
            );
        }
    }
    Ok(())
}

#[test]
fn tools_after_a_steer_stay_under_the_preceding_commentary() -> Result<()> {
    use forge_buffer::node::NodeKind;
    use forge_harness::error::Context;
    use forge_provider_api::{AgentMessageRole, ItemStart, ToolStatus};

    let (mut exchange, address) = steering_turn()?;
    exchange.observe_event(
        &test_support::message(
            &address,
            "progress",
            Some(AgentMessageRole::Commentary),
            "Reading files",
        ),
        1,
    )?;
    exchange.append_input(
        forge_harness::session::InputIntent::user_text("Check the notes too".into()),
        "Check the notes too".into(),
        2,
    )?;
    let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
        semantics: Default::default(),
        name: "command".into(),
        title: "Read notes".into(),
        arguments: forge_provider_api::InspectableArguments::empty(),
    });
    let updates =
        test_support::tool_updates(&start, ToolStatus::Succeeded, None, Default::default());
    test_support::tool(&mut exchange, &address, "read", start, updates, 3)?;
    let rendered = render_exchange_at(&exchange, 4)?;
    let mut nodes = rendered
        .entry
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref());
    let commentary = nodes
        .find(|node| node.kind == NodeKind::Thought)
        .context("missing commentary")?;
    let steer = nodes
        .find(|node| node.kind == NodeKind::Message)
        .context("missing steer")?;
    let tools = nodes
        .find(|node| node.kind == NodeKind::ToolGroup)
        .context("missing tools")?;
    assert_eq!(steer.parent.as_ref(), Some(&commentary.id));
    assert_eq!(tools.parent.as_ref(), Some(&commentary.id));
    Ok(())
}

#[test]
fn consumed_steering_uses_prompt_styling() -> Result<()> {
    use forge_harness::error::Context;
    let (mut exchange, _) = steering_turn()?;
    exchange.append_input(
        forge_harness::session::InputIntent::user_text("Use a short title".into()),
        "Use a short title".into(),
        3,
    )?;
    let consumed = render_exchange_at(&exchange, 3)?;
    let text = transcript_text(&consumed);
    assert!(text.contains("Use a short title"));
    assert!(!text.contains("Steering: Use a short title"));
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

    Ok(())
}

#[test]
fn interrupted_steering_exposes_the_unconfirmed_prompt_for_navigation() -> Result<()> {
    use forge_harness::error::Context;
    let (mut exchange, address) = steering_turn()?;
    exchange.append_acknowledged_input(
        &address.scope,
        Some("waiting".into()),
        Some(forge_provider_api::SubmissionId::try_from(
            "waiting".to_owned(),
        )?),
        forge_harness::session::InputIntent::user_text("Prefer the short form".into()),
        "Prefer the short form".into(),
        2,
    )?;
    assert!(
        !transcript_text(&render_exchange_at(&exchange, 3)?).contains("Prefer the short form")
    );
    exchange.finish(forge_harness::session::ExchangeOutcome::Interrupted, 4)?;
    let settled = render_exchange_at(&exchange, 4)?;
    assert_eq!(
        transcript_text(&settled)
            .matches("● Prefer the short form")
            .count(),
        1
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

fn steering_turn() -> Result<(Exchange, forge_provider_api::TurnAddress)> {
    let (mut exchange, address) = started_exchange("steered", "primary", "Summarize the repo")?;
    exchange.turn[0].record_access_label(Some("rx"));
    Ok((exchange, address))
}

/// A stop pauses the exchange clock, yet the newest thought it interrupts keeps its open fold
/// until the exchange settles, so the rows the stop leaves change in place.
#[test]
fn a_stop_leaves_the_newest_thought_open_until_the_exchange_settles() -> Result<()> {
    use forge_provider_api::ItemStart;
    use forge_provider_api::ToolStatus;
    let (mut exchange, address) = started_exchange("stopping", "primary", "Inspect")?;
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
        arguments: forge_provider_api::InspectableArguments::empty(),
    });
    let updates =
        test_support::tool_updates(&start, ToolStatus::Succeeded, None, Default::default());
    test_support::tool(&mut exchange, &address, "read", start, updates, 2)?;
    let thought_display =
        |exchange: &Exchange| -> forge_harness::error::Result<forge_buffer::node::NodeDisplay> {
            render_exchange_at(exchange, 3)?
                .entry
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| node.kind == forge_buffer::node::NodeKind::Thought)
                .map(|node| node.default_display)
                .ok_or_else(|| {
                    forge_harness::HarnessError::Rejected(
                        "the commentary has no thought node".to_owned(),
                    )
                })
        };
    assert_eq!(
        thought_display(&exchange)?,
        forge_buffer::node::NodeDisplay::Full
    );
    exchange.collection = Some(forge_harness::session::ExchangeCollection::Pending);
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
    use forge_exchange::task::{TaskId, TaskKind, TaskOutcome, TaskOutcomeState, TaskStart};
    use forge_exchange::timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement};
    let event = |id: &str, detail| TimelineEntry::SessionEvent {
        id: id.into(),
        created_at_ms: 1,
        event: SessionEventRecord {
            id: id.into(),
            session_id: "session".into(),
            placement: TimelinePlacement::session("session"),
            created_at_ms: 1,
            detail,
        },
    };
    let started = event(
        "started",
        SessionEventKind::TaskStarted {
            start: TaskStart {
                kind: TaskKind::Plan,
                title: title.into(),
            },
            prompt: "Harness instruction that stays folded".into(),
        },
    );
    let cleared = event(
        "cleared",
        SessionEventKind::TaskFinished {
            outcome: TaskOutcome {
                id: TaskId::fresh(),
                kind: TaskKind::Plan,
                title: title.into(),
                state: TaskOutcomeState::Cancelled,
                summary: "Task cleared".into(),
            },
        },
    );
    let mut exchange = running_exchange("plan-execution-title");
    for (id, event) in [
        (
            "complete",
            forge_plan::PlanExecutionLifecycleEvent::Completed {
                title: title.into(),
            },
        ),
        (
            "failed",
            forge_plan::PlanExecutionLifecycleEvent::Failed {
                title: title.into(),
                reason: "checks failed".into(),
            },
        ),
    ] {
        exchange.append_plan_event(
            forge_plan::ExchangePlanEvent {
                id: id.into(),
                node_count: exchange.source_node_count(),
                occurred_at_ms: None,
                content: forge_plan::PlanEventContent::Execution { event },
            }
            .into(),
        );
    }
    let execution = TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: exchange.created_at_ms,
        exchange: exchange.into(),
        agent_summaries: Vec::new(),
    };
    for (entry, ids) in [
        (&started, &[][..]),
        (&cleared, &[][..]),
        (&execution, &["complete", "failed"][..]),
    ] {
        let rendered = render(
            entry,
            &WidthProfile::default(),
            6_000,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut Default::default(),
        )?;
        let blocks = &rendered.entry.block;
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
    exchange.opening = forge_harness::session::ExchangeOpening::TaskStarted {
        start: forge_harness::session::TaskStart {
            kind: forge_harness::session::tasks::TaskKind::Goal,
            title: "Create notes/d.txt".into(),
        },
    };
    let address = test_support::address(&exchange, "turn");
    exchange.start_turn(address, 0)?;
    exchange.pause_for_restart(1)?;
    let rows = |exchange: &Exchange| -> forge_harness::error::Result<Vec<String>> {
        let rendered = render_exchange_at(exchange, 2)?;
        Ok(rendered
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
    exchange.finish(forge_harness::session::ExchangeOutcome::Complete, 2)?;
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

/// Render an exchange with the default folds used by a newly opened document.
fn render_exchange_at(exchange: &Exchange, now_ms: i64) -> Result<RenderedEntry> {
    Ok(render(
        EntrySource::standalone(exchange),
        &WidthProfile::default(),
        now_ms,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut Default::default(),
    )?)
}

fn render_at(entry: &TimelineEntry, width: &WidthProfile, now_ms: i64) -> Result<RenderedEntry> {
    Ok(render(
        entry,
        width,
        now_ms,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut forge_transcript::identity::DisplayRegistry::default(),
    )?)
}
