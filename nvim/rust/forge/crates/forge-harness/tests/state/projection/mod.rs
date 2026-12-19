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
