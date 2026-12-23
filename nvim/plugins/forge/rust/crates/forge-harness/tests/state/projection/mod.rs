//! Exercise public projection and document boundaries with native observations.
mod checks;
mod deadline;
mod document;
mod record;
mod review;

use forge_buffer::width::WidthProfile;
use forge_exchange::turn::test_support::ObserveEvent;
use forge_harness::error::Result;
use forge_harness::session::Exchange;
use forge_harness::session::presentation::projection::{
    ProjectedEntry, ProjectionSource, TranscriptAction, project,
};
use forge_harness::session::updates::TimelineEntry;
use std::collections::HashMap;

#[tokio::test]
async fn verified_excerpt_expands_numbered_source_without_changing_the_quote() -> Result<()> {
    use forge_buffer::block::{GapDirection, GapExpansion};
    use forge_syntax::syntax::SourceAnalysis;
    use forge_syntax::workers::{AnalysisPool, PoolLimits};
    use forge_timeline::source_excerpt::{ExcerptCache, declaration_context};
    use forge_transcript::message::MarkdownRole;
    use std::sync::Arc;
    use std::time::{Duration, Instant};

    let source = "fn harvest() {\n    gather();\n    weigh();\n    pack();\n}";
    let quote = "```rust orchard.rs#L4-L4\n    weigh();\n```";
    let width = WidthProfile::default();
    let render = |cache: &ExcerptCache| {
        cache.render(
            "fruit",
            quote,
            MarkdownRole::Response,
            (&width).into(),
            2,
            None,
        )
    };
    let mut cache = ExcerptCache::default();
    let initial = render(&cache)?;
    let fence = initial.syntax.unwrap().linked_fence[0].clone();
    let engine = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    let context = declaration_context(
        std::path::Path::new("orchard.rs"),
        format!("fn plant() {{}}\n{source}\nfn store() {{}}"),
        &fence,
        &engine,
        Instant::now() + Duration::from_secs(1),
    )
    .await?;
    cache.remember(&initial.block.id, fence, context);
    let block = render(&cache)?.block;
    block.validate().unwrap();
    assert_eq!(block.metadata.gaps.len(), 2);
    let gap = &block.metadata.gaps[0];
    assert_eq!(gap.remaining, 1);
    assert!(block.text.row(gap.row).unwrap().trim().is_empty());
    let request = GapExpansion {
        id: gap.id.clone(),
        remaining: gap.remaining,
        direction: GapDirection::Down,
    };
    assert!(cache.expand_source_gap(&block.id, gap, &request)?.is_some());
    let expanded = render(&cache)?;
    expanded.block.validate().unwrap();
    assert_eq!(expanded.block.metadata.gaps.len(), 1);
    let row = expanded
        .block
        .text
        .rows()
        .position(|line| line.ends_with("gather();"))
        .unwrap();
    assert!(expanded.block.metadata.gutter.iter().any(|gutter| {
        gutter.position.row == row && gutter.chunk.iter().any(|chunk| chunk.text.trim() == "3")
    }));
    assert!(
        expanded
            .link
            .iter()
            .any(|link| link.destination == "orchard.rs#L3")
    );
    let remaining = &expanded.block.metadata.gaps[0];
    let upward = GapExpansion {
        id: remaining.id.clone(),
        remaining: remaining.remaining,
        direction: GapDirection::Up,
    };
    cache.expand_source_gap(&block.id, remaining, &upward)?;
    let complete = render(&cache)?.block;
    assert!(complete.metadata.gaps.is_empty());
    for (offset, line) in source.lines().enumerate() {
        let index = row - 1 + offset;
        assert!(complete.text.row(index).unwrap().ends_with(line));
        let number = (offset + 2).to_string();
        assert!(complete.metadata.gutter.iter().any(|gutter| {
            gutter.position.row == index
                && gutter.chunk.iter().any(|chunk| chunk.text.trim() == number)
        }));
    }
    Ok(())
}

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
    let mut display = forge_harness::session::presentation::identity::DisplayRegistry::default();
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
                forge_harness::session::ExchangeNode::InstructionRead { .. }
            ))
            .count(),
        1
    );
    assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, .. } if path == "/fixture/nested/AGENTS.md")));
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
        &mut forge_harness::session::presentation::identity::DisplayRegistry::default(),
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
    use forge_harness::session::{ExchangeInput, ExchangeNode, InputConsumption, InputIntent};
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
