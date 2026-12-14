//! Exercise public projection and document boundaries with native observations.
mod checks;
mod deadline;
mod document;
mod record;
mod review;

use forge_buffer::width::WidthProfile;
use forge_exchange::turn::test_support::ObserveEvent;
use forge_harness::error::Result;
use forge_harness::{
    buffer::projection::{ProjectedEntry, ProjectionSource, TranscriptAction, project},
    exchange::Exchange,
    timeline::TimelineEntry,
};
use std::collections::HashMap;

/// Project one instruction row per turn and show its full navigation path.
#[test]
fn instruction_reads_render_paths_and_preserve_navigation() -> forge_harness::error::Result<()> {
    let mut exchange = forge_exchange::test_support::running_exchange("instruction-timeline");
    let address = forge_exchange::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    let read = forge_provider_api::InstructionRead {
        path: "/fixture/nested/AGENTS.md".into(),
        file_name: "AGENTS.md".into(),
    };
    let event = forge_exchange::turn::test_support::turn_event(
        &address,
        forge_provider_api::TurnEvent::InstructionRead(read),
    );
    assert!(exchange.observe_event(&event, 1)?);
    assert!(!exchange.observe_event(&event, 1)?);
    let mut display = forge_harness::buffer::identity::DisplayRegistry::default();
    let projected = project(
        ProjectionSource::Exchange(&exchange),
        &WidthProfile::default(),
        2,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut display,
    )?;
    let text = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(
        text.contains("Instruction · /fixture/nested/AGENTS.md"),
        "{text}"
    );
    assert_eq!(
        exchange
            .node_list
            .iter()
            .filter(|node| matches!(
                node,
                forge_harness::exchange::ExchangeNode::InstructionRead { .. }
            ))
            .count(),
        1
    );
    assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, .. } if path == "/fixture/nested/AGENTS.md")));
    Ok(())
}

/// Preserve a user's identical text while suppressing a managed child report.
#[test]
fn child_result_inputs_are_hidden_by_their_report_identity() -> Result<()> {
    use forge_harness::exchange::{ExchangeNode, InputConsumption, InputIntent};
    for restored in [false, true] {
        let mut exchange = forge_exchange::test_support::running_exchange("child-report");
        let address = forge_exchange::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        exchange.append_delegation("worker", "spawn", "writer", 1)?;
        let Some(ExchangeNode::AgentReference { agent }) = exchange.node_list.last() else {
            panic!("missing child delegation")
        };
        let report = forge_exchange::agent::AgentTask::report_id(&agent.child_exchange_id);
        for (ordinal, id) in [(2, report), (3, "user-authored".to_owned())] {
            let text = "Child results".to_owned();
            if restored {
                exchange.restore_retained_steering(
                    ordinal,
                    id,
                    text,
                    InputConsumption::Consumed,
                    ordinal,
                    None,
                );
            } else {
                exchange.append_dispatched_input(
                    &address.scope,
                    Some(id),
                    None,
                    InputIntent::user_text(text.clone()),
                    text,
                    ordinal,
                )?;
            }
        }
        let projected = project_exchange_at(&exchange, 4)?;
        assert!(
            projected
                .prompt
                .iter()
                .any(|id| id.0 == "user-authored:prompt")
        );
        assert_eq!(
            projected
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .filter(|row| row.contains("Child results"))
                .count(),
            1
        );
    }
    Ok(())
}

/// Record each delegation as one static event and summarize only finished children.
#[test]
fn delegations_render_spawn_events_and_summarize_finished_children()
-> forge_harness::error::Result<()> {
    use forge_harness::exchange::ExchangeOutcome;
    let entry = delegating_exchange(
        &["explorer-done", "explorer-running", "explorer-cancelled"],
        &[
            Some(ExchangeOutcome::Complete),
            None,
            Some(ExchangeOutcome::Cancelled),
        ],
    )?;
    let projected = project_at(&entry, &WidthProfile::default(), 6_000)?;
    let rows = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    for task_name in ["explorer-done", "explorer-running", "explorer-cancelled"] {
        assert!(
            rows.contains(&format!("◇ Spawned {task_name}").as_str()),
            "{rows:#?}"
        );
    }
    assert!(
        rows.iter()
            .any(|row| row.starts_with("Agents · 1 completed · 1 cancelled · 1 running")),
        "{rows:#?}"
    );
    assert!(
        projected
            .entry
            .block
            .iter()
            .any(|block| block.id.0.ends_with(":agents") && block.metadata.fold[0].closed)
    );
    assert!(
        rows.iter()
            .any(|row| row.starts_with("✓ ") && row.contains("#1 explorer-done"))
    );
    assert!(
        rows.iter()
            .any(|row| row.starts_with("✗ ") && row.contains("#3 explorer-cancelled"))
    );
    assert!(
        !rows
            .iter()
            .any(|row| row.contains("explorer-running") && !row.starts_with("◇ Spawned")),
        "a running child appears only as its spawn event: {rows:#?}"
    );
    let spawn = rows
        .iter()
        .position(|row| *row == "◇ Spawned explorer-done")
        .unwrap();
    let summary = rows
        .iter()
        .position(|row| row.starts_with("Agents ·"))
        .unwrap();
    assert!(spawn < summary, "spawn events precede the exchange summary");
    let opened = projected
        .action
        .values()
        .filter_map(|action| match action {
            TranscriptAction::Agent { run_id } => Some(run_id.as_str()),
            _ => None,
        })
        .collect::<Vec<_>>();
    for run_id in ["child-0", "child-1", "child-2"] {
        assert!(opened.contains(&run_id), "{opened:?}");
    }
    Ok(())
}

/// A child the parent ran twice in one exchange is summarized once, by its latest run. The
/// summary once listed it twice with the two runs' different results.
#[test]
fn agents_summary_names_a_child_run_twice_once() -> forge_harness::error::Result<()> {
    use forge_harness::exchange::ExchangeOutcome;
    let mut parent = forge_exchange::test_support::running_exchange("parent");
    let address = forge_exchange::turn::test_support::address(&parent, "turn");
    parent.start_turn(address, 0)?;
    let mut child_exchange = Vec::new();
    for (index, completed_at_ms) in [(0, 2_000), (1, 5_000)] {
        assert!(parent.append_delegation("child-0", &format!("call-{index}"), "explore", 40)?);
        let Some(forge_harness::exchange::ExchangeNode::AgentReference { agent: delegation }) =
            parent.node_list.last()
        else {
            unreachable!("delegation appends a reference")
        };
        let mut child =
            forge_exchange::test_support::running_exchange(&delegation.child_exchange_id);
        child.created_at_ms = 50 + index;
        child.finish(ExchangeOutcome::Complete, completed_at_ms)?;
        child.tool_counter.completed = 2;
        child.tool_counter.total = 3;
        child_exchange.push(child);
    }
    let mut run = child_agent("child-0", "explorer-1");
    run.selection = Some(forge_harness::agent::AgentSelection {
        profile: "code-explorer".into(),
        instructions: String::new(),
        builtin: None,
        provider: forge_provider_api::ProviderId::new("codex")?,
        forked: false,
        model: "gpt-6-luna".into(),
        reasoning_effort: String::new(),
        context_window: None,
        service_tier: forge_provider_api::ServiceTier::Fast,
        access: Default::default(),
        approval_mode: Default::default(),
    });
    let entry = TimelineEntry::Exchange {
        id: parent.id.clone(),
        created_at_ms: parent.created_at_ms,
        agent_by_id: HashMap::from([(
            "child-0".to_owned(),
            TimelineEntry::AgentLifecycle {
                id: "child-0".into(),
                created_at_ms: 50,
                run: Box::new(run),
                exchange: child_exchange,
                agent: Vec::new(),
            },
        )]),
        exchange: parent.into(),
    };
    let rows = project_at(&entry, &WidthProfile::default(), 6_000)?
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .map(str::to_owned)
        .collect::<Vec<_>>();
    assert!(
        rows.iter()
            .any(|row| row.starts_with("Agents · 1/1 completed")),
        "{rows:#?}"
    );
    for action in ["Spawned", "Resumed"] {
        assert!(
            rows.contains(&format!("◇ {action} explorer #1 · 󱐌 gpt-6-luna")),
            "{rows:#?}"
        );
    }
    let leaves = rows
        .iter()
        .filter(|row| row.starts_with("✓ "))
        .collect::<Vec<_>>();
    assert_eq!(leaves.len(), 1, "{rows:#?}");
    assert!(
        leaves[0].starts_with("✓ 4s · #1 explorer · 󱐌 gpt-6-luna · 2/3 tools"),
        "{rows:#?}"
    );
    Ok(())
}

/// Restarted children stay visible while a later Stop waits for its own children to settle.
#[test]
fn agent_summary_retains_finished_children_across_restart_and_stop() -> Result<()> {
    use forge_harness::exchange::{ExchangeCollection, ExchangeOutcome};
    let mut entry = delegating_exchange(&[], &[])?;
    delegate(&mut entry, "explorer-1", "explorer-1", 100)?;
    delegate(&mut entry, "explorer-2", "explorer-2", 200)?;
    assert!(
        frame(&entry, 250).is_empty(),
        "running children have no result rows"
    );
    // The restart cancels the first turn's children before it marks the exchange stopping.
    finish_child(&mut entry, "explorer-1", ExchangeOutcome::Cancelled, 900)?;
    finish_child(&mut entry, "explorer-2", ExchangeOutcome::Cancelled, 950)?;
    let mut frames = vec![("the restart cancelled the children", frame(&entry, 960))];
    let parent = parent_mut(&mut entry);
    parent.collection = Some(ExchangeCollection::Pending);
    parent.pause_for_restart(1_000)?;
    frames.push(("the restart is collecting", frame(&entry, 1_100)));
    let parent = parent_mut(&mut entry);
    parent.collection = None;
    parent.start_turn(
        forge_exchange::turn::test_support::address(parent, "second"),
        2_000,
    )?;
    delegate(&mut entry, "explorer-3", "explorer-3", 2_100)?;
    delegate(&mut entry, "explorer-4", "explorer-4", 2_200)?;
    finish_child(&mut entry, "explorer-4", ExchangeOutcome::Complete, 4_000)?;
    frames.push(("the restarted turn runs", frame(&entry, 5_000)));
    let parent = parent_mut(&mut entry);
    parent.collection = Some(ExchangeCollection::Pending);
    parent.cancellation_requested = true;
    parent.pause(5_100);
    frames.push(("the user stopped the turn", frame(&entry, 5_200)));
    finish_child(&mut entry, "explorer-3", ExchangeOutcome::Cancelled, 5_300)?;
    let stopping = frame(&entry, 5_400);
    assert_eq!(
        leaf_names(&stopping),
        leaf_names(&frames[frames.len() - 1].1),
        "the child the stop cancelled joined the summary before the stop settled"
    );
    frames.push(("the stop cancelled the last child", stopping));
    parent_mut(&mut entry).finish(ExchangeOutcome::Cancelled, 5_500)?;
    let settled = frame(&entry, 5_600);
    assert_eq!(
        leaf_names(&settled),
        ["#1 explorer", "#2 explorer", "#3 explorer", "#4 explorer"],
        "{settled:#?}"
    );
    frames.push(("the stop settled", settled));
    for pair in frames.windows(2) {
        let ((earlier_name, earlier), (later_name, later)) = (&pair[0], &pair[1]);
        let shown = leaf_names(later);
        for name in leaf_names(earlier) {
            assert!(
                shown.contains(&name),
                "{name} left the summary between \"{earlier_name}\" and \"{later_name}\": \
                 {earlier:#?} then {later:#?}"
            );
        }
        assert!(
            heading_seconds(later) >= heading_seconds(earlier),
            "the summary's span fell between \"{earlier_name}\" and \"{later_name}\": \
             {earlier:#?} then {later:#?}"
        );
    }
    Ok(())
}

fn parent_mut(entry: &mut TimelineEntry) -> &mut Exchange {
    let TimelineEntry::Exchange { exchange, .. } = entry else {
        unreachable!("the fixture owns its parent exchange");
    };
    exchange
}
fn delegate(
    entry: &mut TimelineEntry,
    run_id: &str,
    task_name: &str,
    at_ms: i64,
) -> forge_harness::error::Result<()> {
    let TimelineEntry::Exchange {
        exchange: parent,
        agent_by_id,
        ..
    } = entry
    else {
        unreachable!("the fixture owns its parent exchange");
    };
    assert!(parent.append_delegation(run_id, &format!("call-{run_id}"), "explore", at_ms)?);
    let Some(forge_harness::exchange::ExchangeNode::AgentReference { agent: delegation }) =
        parent.node_list.last()
    else {
        unreachable!("delegation appends a reference")
    };
    let mut child = forge_exchange::test_support::running_exchange(&delegation.child_exchange_id);
    child.created_at_ms = at_ms;
    agent_by_id.insert(
        run_id.to_owned(),
        TimelineEntry::AgentLifecycle {
            id: run_id.to_owned(),
            created_at_ms: at_ms,
            run: Box::new(child_agent(run_id, task_name)),
            exchange: vec![child],
            agent: Vec::new(),
        },
    );
    Ok(())
}
fn finish_child(
    entry: &mut TimelineEntry,
    run_id: &str,
    outcome: forge_harness::exchange::ExchangeOutcome,
    at_ms: i64,
) -> forge_harness::error::Result<()> {
    let TimelineEntry::Exchange { agent_by_id, .. } = entry else {
        unreachable!("the fixture owns its parent exchange");
    };
    let Some(TimelineEntry::AgentLifecycle { exchange, .. }) = agent_by_id.get_mut(run_id) else {
        unreachable!("the fixture owns its delegated exchange");
    };
    exchange[0].finish(outcome, at_ms).map_err(Into::into)
}
fn frame(entry: &TimelineEntry, now_ms: i64) -> Vec<String> {
    project_at(entry, &WidthProfile::default(), now_ms)
        .expect("the parent projects")
        .entry
        .block
        .iter()
        .filter(|block| block.id.0.starts_with("parent:agents"))
        .flat_map(|block| block.text.wire_rows())
        .map(str::to_owned)
        .collect()
}
fn leaf_names(rows: &[String]) -> Vec<String> {
    rows.iter()
        .filter(|row| row.starts_with("✓ ") || row.starts_with("✗ "))
        .filter_map(|row| row.split(" │ ").next()?.split(" · ").nth(1))
        .map(str::to_owned)
        .collect()
}
fn heading_seconds(rows: &[String]) -> u64 {
    rows.first()
        .and_then(|heading| heading.split(" │ ").next())
        .and_then(|heading| heading.rsplit(" · ").next())
        .and_then(|span| span.trim_end_matches('s').parse().ok())
        .unwrap_or_default()
}

fn project_at(entry: &TimelineEntry, width: &WidthProfile, now_ms: i64) -> Result<ProjectedEntry> {
    project(
        entry,
        width,
        now_ms,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut forge_harness::buffer::identity::DisplayRegistry::default(),
    )
}

fn child_agent(id: &str, task_name: &str) -> forge_harness::agent::Agent {
    forge_harness::agent::Agent {
        id: id.into(),
        session_id: "session".into(),
        provider_thread_id: None,
        definition: "code-explorer".into(),
        nickname: None,
        task_name: task_name.into(),
        task_path: format!("/root/{task_name}"),
        source: forge_harness::agent::AgentSource::Model,
        selection: None,
        inbox: Vec::new(),
        state: forge_harness::agent::AgentState::Ready,
        created_at_ms: 10,
        updated_at_ms: 10,
    }
}

fn delegating_exchange(
    task_names: &[&str],
    child_outcome: &[Option<forge_harness::exchange::ExchangeOutcome>],
) -> forge_harness::error::Result<TimelineEntry> {
    let mut parent = forge_exchange::test_support::running_exchange("parent");
    let address = forge_exchange::turn::test_support::address(&parent, "turn");
    parent.start_turn(address, 0)?;
    let mut entry = TimelineEntry::Exchange {
        id: parent.id.clone(),
        created_at_ms: parent.created_at_ms,
        exchange: parent.into(),
        agent_by_id: HashMap::new(),
    };
    for (index, (task_name, outcome)) in task_names.iter().zip(child_outcome).enumerate() {
        let run_id = format!("child-{index}");
        delegate(&mut entry, &run_id, task_name, 50 + index as i64)?;
        if let Some(outcome) = outcome {
            finish_child(&mut entry, &run_id, *outcome, 5_000)?;
        }
    }
    Ok(entry)
}

#[test]
fn only_settled_replies_to_a_selection_offer_suggestion_actions() -> forge_harness::error::Result<()>
{
    let prompt = "Improve this\n\n```lua a.lua#L1-L3\none\ntwo\nthree\n```";
    let projected = project_exchange_at(&suggestion_exchange(prompt, true)?, 3)?;
    assert_eq!(suggestion_actions(&projected), 1);
    let mut block = projected
        .entry
        .block
        .iter()
        .find(|block| !block.metadata.gutter.is_empty())
        .unwrap()
        .clone();
    let file = block
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id.0.ends_with(":suggestion"))
        .unwrap()
        .id
        .clone();
    forge_buffer::region::project_children(&mut block, |id| (id == file.0).then_some(false))?;
    assert!(block.metadata.gutter.is_empty());
    assert!(block.text.rows().any(|row| row.contains("a.lua +1 -1")));
    assert!(!block.text.rows().any(|row| row.contains("TWO")));
    assert!(
        block
            .metadata
            .target
            .iter()
            .any(|target| target.id.0 == file.0)
    );

    let streaming = project_exchange_at(&suggestion_exchange(prompt, false)?, 3)?;
    assert_eq!(suggestion_actions(&streaming), 0);
    let plain = project_exchange_at(&suggestion_exchange("Improve this", true)?, 3)?;
    assert_eq!(suggestion_actions(&plain), 0);
    Ok(())
}

fn suggestion_exchange(prompt: &str, complete: bool) -> forge_harness::error::Result<Exchange> {
    let mut exchange = super::running_exchange("suggest", prompt)?;
    let address = forge_exchange::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    let reply = "Clearer.\n\n```suggestion 2-2\nTWO\n```\n";
    exchange.observe_event(
        &forge_exchange::turn::test_support::message(
            &address,
            "answer",
            Some(forge_provider_api::AgentMessageRole::Response),
            reply,
        ),
        1,
    )?;
    if complete {
        exchange.observe_event(
            &forge_exchange::turn::test_support::message_completed(&address, "answer", reply),
            2,
        )?;
    }
    Ok(exchange)
}

fn suggestion_actions(projected: &ProjectedEntry) -> usize {
    projected
        .action
        .values()
        .filter(|action| matches!(action, TranscriptAction::Suggestion { .. }))
        .count()
}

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

#[test]
fn answered_questions_keep_their_actions_and_stop_grouping_at_pending_or_user_input() -> Result<()>
{
    use forge_harness::exchange::{ExchangeInput, ExchangeNode, InputConsumption, InputIntent};
    for (pending, interrupt, expected_groups) in
        [(false, false, 1), (true, false, 3), (false, true, 2)]
    {
        let mut exchange = forge_exchange::test_support::running_exchange("preferences");
        for (index, id) in ["layout", "color", "scope"].into_iter().enumerate() {
            if interrupt && index == 1 {
                exchange.node_list.push(ExchangeNode::ExchangeInput {
                    prompt: ExchangeInput {
                        saved_steer_id: None,
                        access_label: None,
                        adopted_attachments: None,
                        steering_attachments: Vec::new(),
                        id: "intervening-input".into(),
                        question: None,
                        intent: InputIntent::user_text("Keep researching".into()),
                        text: "Keep researching".into(),
                        created_at_ms: 1,
                        submission_id: None,
                        restarted_submission: None,
                        consumption: InputConsumption::Consumed,
                    },
                });
            }
            exchange.node_list.push(ExchangeNode::QuestionPresented {
                id: id.into(),
                question: forge_plan::PlanQuestionSet {
                    id: id.into(),
                    questions: vec![forge_plan::PlanQuestion {
                        id: id.into(),
                        header: id.into(),
                        question: id.into(),
                        options: Vec::new(),
                        allow_freeform: true,
                    }],
                }
                .into(),
                answer: (!(pending && index == 1)).then(|| "Selected".into()),
            });
        }
        let projected = project_exchange_at(&exchange, 1)?;
        let mut groups = 0;
        let mut actions = Vec::new();
        for block in &projected.entry.block {
            if block
                .text
                .rows()
                .any(|row| row.contains("Answered ") || row.contains("Questions · "))
            {
                groups += 1;
            }
            for target in &block.metadata.target {
                if let Some(TranscriptAction::Question { question_set_id }) =
                    projected.action.get(&target.id)
                {
                    actions.push(question_set_id.as_str());
                }
            }
        }
        assert_eq!(groups, expected_groups);
        actions.dedup();
        assert_eq!(actions, ["layout", "color", "scope"]);
    }
    Ok(())
}
