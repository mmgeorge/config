use super::{ProjectedEntry, project_at};
use anyhow::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::{
    identity::TargetId,
    node::{NodeDisplay, NodeKind},
    width::WidthProfile,
};
use forge_checks::{CheckState, results::CaseStatus};
use forge_exchange::{checks::CheckRun, turn::test_support::ObserveEvent};
use forge_harness::buffer::identity::DisplayRegistry;
use forge_harness::{
    buffer::projection::{TranscriptAction, project},
    timeline::TimelineEntry,
};
use forge_transcript::checks::summary::check_summary;
use serde_json::json;
use std::collections::HashMap;

const FIXTURE_NOW_MS: i64 = 1_800_000_000_000;

/// Summaries distinguish latest definition outcomes, unique cases, and all executions.
#[test]
fn summaries_count_definitions_cases_and_runs_independently() -> Result<()> {
    let mut run = retried_checks()?;
    let text = rendered_text(&render_checks(&run)?);
    assert!(
        text.contains("Checks · 700ms · 7 runs · 5/5 checks passed · 3/3 cases passed"),
        "{text}"
    );
    assert!(
        text.contains("Tests · 200ms · 2 runs · 1/1 checks passed · 3/3 cases passed"),
        "{text}"
    );
    assert!(
        text.contains("Builds · 200ms · 2 runs · 1/1 passed"),
        "{text}"
    );
    assert!(!text.contains("attempt"), "{text}");
    run.commands[5].state = CheckState::Failed;
    if let Some(forge_harness::checks::adapter::AdapterResult::Tests(result)) =
        &mut run.commands[5].result
    {
        result.cases[0].status = Some(CaseStatus::Failed);
    }
    assert_eq!(
        check_summary(&run),
        "7 runs · 4/5 checks passed · 2/3 cases passed"
    );
    Ok(())
}

fn retried_checks() -> Result<CheckRun> {
    let mut commands = Vec::new();
    for (index, definition, category, state, cases) in [
        (0, "typecheck", "typecheck", "passed", vec![]),
        (
            1,
            "tests",
            "test",
            "failed",
            vec![("first", "passed"), ("second", "failed")],
        ),
        (2, "format", "format", "passed", vec![]),
        (3, "lint", "lint", "passed", vec![]),
        (4, "build", "build", "failed", vec![]),
        (
            5,
            "tests",
            "test",
            "passed",
            vec![("second", "passed"), ("third", "passed")],
        ),
        (6, "build", "build", "passed", vec![]),
    ] {
        let result = (category == "test").then(|| {
            json!({
                "category":"tests", "selection":{"ids":[],"affected":[]}, "items":[],
                "cases":cases.into_iter().map(|(id, status)| json!({
                    "id":id,"status":status,"failures":[],"output_truncated_bytes":0
                })).collect::<Vec<_>>(),
                "not_found":[],"error":null,"protocol_error":null,"exit":0,
                "cancelled":false,"unsupported":false,"output_truncated_bytes":0
            })
        });
        commands.push(json!({
            "id":format!("command-{index}"),"command":"fixture","state":state,
            "started_at_ms":index * 100,"completed_at_ms":(index + 1) * 100,
            "exit_code":0,"error":null,"stdout":"unused","stderr":"unused",
            "output":"unused","output_bytes":0,"preview":"","result":result,
            "context":{"purpose":"verify","definition_id":definition,"name":definition,
                "area":".","reason":"selected","matched_files":[],"category":category,
                "directory":".","selection":{"kind":"files","files":[format!("scope-{index}")]},
                "resolved":null,"depends_on":[]}
        }));
    }
    let run: CheckRun = serde_json::from_value(json!({
        "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":0,"completed_at_ms":700,"state":"passed",
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},"commands":commands
    }))?;
    Ok(run)
}

/// A completed execution shows one completion row, after the response of the turn whose
/// checks completed it, although the passing run and the completion were both recorded
/// after that response.
#[test]
fn plan_completion_is_one_row_after_the_response() -> Result<()> {
    use forge_exchange::turn::test_support;
    let mut exchange: forge_harness::exchange::Exchange = serde_json::from_value(json!({
        "id":"implement","session_id":"session","agent_id":"session:primary","ordinal":1,
        "prompt":"Implement","state":"running","kind":"plan_execution","created_at_ms":0,
        "attributed_matches_checkpoint":false,"node_list":[]
    }))?;
    exchange.resume(0)?;
    let address = test_support::address(&exchange, "implement");
    exchange.start_turn(address.clone(), 0)?;
    let response = "Implemented the allocation.";
    exchange.observe_event(
        &test_support::message(
            &address,
            "response",
            Some(forge_provider_api::AgentMessageRole::Response),
            response,
        ),
        1,
    )?;
    exchange.observe_event(
        &test_support::message_completed(&address, "response", response),
        1,
    )?;
    let result = forge_provider_api::TurnResult::new(
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        2,
        None,
        vec![],
        vec![],
        None,
    )?;
    let completed =
        forge_provider_runtime::test_fixtures::completed_turn(address.scope.clone(), result)?;
    exchange.observe_event(
        &test_support::turn_event(
            &address,
            forge_provider_api::TurnEvent::Completed(completed),
        ),
        2,
    )?;
    let run: CheckRun = serde_json::from_value(json!({
        "id":"plan-run","owner":forge_harness::timeline::TimelineOwner::exchange(&exchange),
        "revision":1,"shell":"system","executable":null,"workspace":".",
        "environment_digest":"test","started_at_ms":3,"completed_at_ms":4,"state":"passed",
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},"commands":[]
    }))?;
    exchange.record_check(run)?;
    exchange.node_list.push(serde_json::from_value(
        json!({"kind":"plan_event","event":{
            "id":"implement:complete","node_count":exchange.node_list.len(),
            "content":{"kind":"execution","event":{"kind":"completed","title":"Allocate money"}}
        }}),
    )?);
    exchange.finish(forge_harness::exchange::ExchangeOutcome::Complete, 5)?;
    let rows = project_rows(&TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: 0,
        exchange: exchange.into(),
        agent_by_id: HashMap::new(),
    })?;
    let completion = rows
        .iter()
        .enumerate()
        .filter(|(_, row)| row.contains("Plan complete: Allocate money"))
        .map(|(index, _)| index)
        .collect::<Vec<_>>();
    let response = rows.iter().position(|row| row.contains(response));
    assert_eq!(completion.len(), 1, "{rows:#?}");
    assert!(
        response.is_some_and(|response| response < completion[0]),
        "{rows:#?}"
    );
    Ok(())
}

/// A failed run whose selected checks never started names its cause and lists those checks,
/// leaving out checks that were never selected.
#[test]
fn exchange_results_report_a_failed_run_that_started_no_check() -> Result<()> {
    let text = exchange_rows("failed")?;
    assert!(!text.contains("No automatic checks ran"), "{text}");
    assert!(
        text.lines()
            .any(|row| row.contains("Checks · 0ms · failed · ")
                && row.contains("planned test resolution has not completed")),
        "{text}"
    );
    assert!(text.contains("lint · Skipped"), "{text}");
    assert!(!text.contains("build"), "{text}");
    Ok(())
}

/// Render restored diagnostics with precise source links, severity groups, and artifacts.
#[test]
fn diagnostic_folds_keep_the_log_and_details_with_their_attempt() -> Result<()> {
    let projected = render_checks(&diagnostic_run()?)?;
    let text = rendered_text(&projected);
    for expected in [
        "Builds · 20ms · 2 runs · 1/1 passed",
        "Run 1 · Failed · 10ms · 3 errors · 1 warning",
        "Run 2 · Passed · 10ms · 1 warning",
        "Errors · 3",
        "Warnings · 1",
        "7:3: wrong type [E0001]",
        "unfinished · Not run",
        "target/program · binary",
        "2 additional diagnostics omitted",
        "9 bytes of diagnostic text omitted",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    let blocks = &projected.entry.block;
    let index = |needle| index_of(blocks, needle);
    let build = index("Builds ·");
    let first = index("Run 1 ·");
    let second = index("Run 2 ·");
    assert_eq!(first, build + 1, "{text}");
    for (start, detail) in [(first, "wrong type"), (second, "retry warning")] {
        assert!(blocks[start + 1].text.wire_rows()[0].contains("Log"));
        assert_eq!(
            blocks[start + 1].metadata.node.as_ref().unwrap().kind,
            NodeKind::Tool
        );
        let fold = &blocks[start].metadata.fold[0];
        assert!(fold.closed);
        let end = blocks
            .iter()
            .position(|block| block.id == fold.end.block)
            .unwrap();
        assert!((start + 2..=end).contains(&index(detail)), "{text}");
        if start == first {
            assert!(end < second, "{text}");
        }
    }
    assert!(text.find("wrong type") < text.find("unused value"));
    let info = containing(&projected, "Information · 1")?;
    assert_eq!(
        info.metadata.node.as_ref().unwrap().default_display,
        NodeDisplay::Heading
    );
    Ok(())
}

#[test]
fn quickfix_only_includes_located_diagnostics_and_preserves_severity() -> Result<()> {
    let projected = render_checks(&diagnostic_run()?)?;
    assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:7, column:Some(3) } if path == "src/main.rs")));
    let quickfix = projected
        .action
        .values()
        .find_map(|action| match action {
            TranscriptAction::Quickfix { items, .. } => Some(items),
            _ => None,
        })
        .expect("located diagnostics expose quickfix");
    assert_eq!(
        quickfix.len(),
        2,
        "unlocated diagnostics must not enter quickfix"
    );
    assert_eq!(quickfix[0].line, None);
    assert_eq!(quickfix[1].line, Some(7));
    assert_eq!(quickfix[1].column, Some(3));
    assert_eq!(quickfix[1].message, "wrong type [E0001]");
    assert_eq!(
        quickfix[1].severity,
        forge_harness::checks::adapter::events::Severity::Error
    );
    assert!(
        rendered_text(&projected)
            .contains("Load diagnostics into quickfix · 2 located diagnostics")
    );
    Ok(())
}

fn diagnostic_run() -> Result<CheckRun> {
    let mut fixture = json!({
        "id":"diagnostic-run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":1,"completed_at_ms":11,"state":"failed",
        "progress":forge_plan::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[{"id":"compiler","command":"compiler","state":"failed","started_at_ms":1,"completed_at_ms":11,"exit_code":0,
            "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
            "context":{"purpose":"verify","definition_id":"compiler","name":"Compiler","area":".","reason":"selected","matched_files":[],"category":"build","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
            "result":{"category":"diagnostics","selection":{"paths":[]},"widened":null,
                "targets":[{"id":"unfinished","status":null,"duration_ms":null}],
                "diagnostics":[
                    {"severity":"warning","message":"unused value","path":"src/main.rs"},
                    {"severity":"error","message":"wrong type","path":"src/main.rs","range":{"start":{"line":7,"column":3}},"code":"E0001"},
                    {"severity":"info","message":"additional context"}],
                "truncated":{"error":2},"truncated_bytes":9,"artifacts":[["target/program","binary"]],
                "error":null,"protocol_error":null,"exit":0,"cancelled":false,"unsupported":false}}]
    });
    let mut retry = fixture["commands"][0].clone();
    retry["id"] = json!("compiler-retry");
    retry["state"] = json!("passed");
    retry["started_at_ms"] = json!(11);
    retry["completed_at_ms"] = json!(21);
    retry["result"]["diagnostics"] = json!([{"severity":"warning","message":"retry warning"}]);
    retry["result"]["truncated"] = json!({});
    retry["result"]["targets"] = json!([]);
    retry["result"]["artifacts"] = json!([]);
    fixture["commands"].as_array_mut().unwrap().push(retry);
    let run: CheckRun = serde_json::from_value(fixture)?;
    Ok(run)
}

/// Keep restored formatting failures, details, and file navigation visible.
#[test]
fn format_results_preserve_file_details_after_restore() -> Result<()> {
    let run: CheckRun = serde_json::from_value(json!({
        "id":"format-run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":1,"completed_at_ms":11,"state":"failed",
        "progress":forge_plan::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[{"id":"formatter","command":"formatter","state":"failed","started_at_ms":1,"completed_at_ms":11,"exit_code":0,
            "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
            "context":{"purpose":"verify","definition_id":"formatter","name":"Formatter","area":".","reason":"selected","matched_files":[],"category":"format","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
            "result":{"category":"format","operation":"check","selection":{"paths":[]},"widened":"checked workspace",
                "files":[{"path":"src/main.rs","status":"unformatted","message":"needs formatting","diff":"-old\n+new"},
                         {"path":"src/missing.rs","status":null,"message":null,"diff":null}],
                "truncated_bytes":9,"error":null,"protocol_error":null,"exit":0,"cancelled":false,"unsupported":false}}]
    }))?;
    let projected = render_checks(&run)?;
    let text = rendered_text(&projected);
    for expected in [
        "src/main.rs · Unformatted",
        "src/missing.rs · Not run",
        "needs formatting",
        "-old",
        "+new",
        "checked workspace",
        "9 bytes of format detail omitted",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:1, .. } if path == "src/main.rs")));
    Ok(())
}

/// Expand one capped log from the live capture.
#[test]
fn structured_stdout_renders_lazily_in_one_capped_log() -> Result<()> {
    use forge_harness::checks::adapter::OutputFormat;
    let (entry, capture) = live_log()?;
    let mut registry = DisplayRegistry::default();
    let (_, legacy) = expand_log(&entry, &mut registry)?;
    let plain = containing(&legacy, "{\"count\":2}")?;
    assert!(
        plain
            .metadata
            .decoration
            .iter()
            .all(|span| !span.capture.ends_with(".json"))
    );

    assert!(capture.set_format(OutputFormat::Jsonl));
    capture.adapter_stdout(
        "{\"count\":2}\n".repeat(110).as_bytes(),
        false,
        OutputFormat::Jsonl,
    );
    let (collapsed, expanded) = expand_log(&entry, &mut registry)?;
    assert!(
        collapsed
            .tool
            .values()
            .all(|tool| tool.preview(true).unwrap().row.is_empty())
    );
    let text = rendered_text(&expanded);
    assert!(text.contains("\"count\": 2"), "{text}");
    assert!(!text.contains("runner stderr"));
    assert!(!text.contains("Stdout · JSONL"));
    assert!(!text.contains("{\"count\":2}"));
    let body = expanded
        .entry
        .block
        .iter()
        .find(|block| {
            block
                .metadata
                .decoration
                .iter()
                .any(|span| span.capture == "@number.json")
        })
        .context("missing JSON syntax highlighting")?;
    assert_eq!(body.text.row_count(), 100);
    assert!(body.metadata.target.iter().any(|target| matches!(
        expanded.action.get(&target.id),
        Some(TranscriptAction::Tool { .. })
    )));
    assert!(
        expanded.entry.block.iter().all(|block| block
            .metadata
            .node
            .as_ref()
            .is_none_or(|node| !node.more))
    );
    Ok(())
}

fn live_log() -> Result<(TimelineEntry, forge_check_adapters::LiveCheckOutput)> {
    let mut run: CheckRun = serde_json::from_value(json!({
        "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":1,"completed_at_ms":11,"state":"passed",
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},
        "commands":[{"id":"command","command":"test","state":"passed","started_at_ms":1,"completed_at_ms":11,
            "exit_code":0,"error":null,"stdout":"unused","stderr":"unused","output_bytes":0,"preview":"",
            "context":{"purpose":"verify","definition_id":"tests","name":"Tests","area":".","reason":"selected","matched_files":[],"category":"test","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]}}]
    }))?;
    let capture = forge_check_adapters::LiveCheckOutput::new();
    run.commands[0].live_output = capture.clone();
    capture.stderr(b"runner stderr\n");
    capture.stdout(b"{\"count\":2}\n", true);
    let entry = TimelineEntry::Checks {
        id: run.id.clone(),
        created_at_ms: 1,
        run: run.into(),
    };
    Ok((entry, capture))
}

fn expand_log(
    entry: &TimelineEntry,
    registry: &mut DisplayRegistry,
) -> Result<(ProjectedEntry, ProjectedEntry)> {
    let mut render = |expansion: &HashMap<String, bool>| {
        project(
            entry,
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            expansion,
            &HashMap::new(),
            registry,
        )
    };
    let collapsed = render(&HashMap::new())?;
    assert_eq!(collapsed.tool.len(), 1);
    let id = collapsed.tool.keys().next().context("missing log")?;
    let expanded = render(&HashMap::from([(format!("{id}:tool"), true)]))?;
    Ok((collapsed, expanded))
}

/// Render contract outcomes, source navigation, and per-case output with stable identities.
#[test]
fn failed_cases_show_their_location_and_sort_before_passed_cases() -> Result<()> {
    let projected = render_checks(&adapter_run()?)?;
    let heading = by_id(&projected, "run:checks")?;
    assert!(heading.text.wire_rows()[0].contains("Checks · "));
    assert_eq!(
        heading.metadata.node.as_ref().unwrap().display,
        NodeDisplay::Heading
    );
    let run = containing(&projected, "Run 1 · Tests")?;
    assert_eq!(
        run.text
            .wire_rows()
            .join(" ")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" "),
        "Run 1 · Tests · Failed · 10ms · 1 passed · 2 failed · 1 not run · 1 not found"
    );
    let text = rendered_text(&projected);
    for expected in [
        "Suite/spec.lua",
        "breaks · Failed",
        "unfinished · Not run",
        "missing# · Not found",
        "spec.lua:17: expected value",
        "2 bytes of case output omitted",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    assert!(text.find("breaks · Failed") < text.find("Passed and skipped"));
    let successful = containing(&projected, "Passed and skipped")?;
    assert_eq!(
        successful.metadata.node.as_ref().unwrap().default_display,
        NodeDisplay::Heading
    );
    assert!(projected.action.values().any(
        |action| matches!(action, TranscriptAction::File {path,line:17, ..} if path == "spec.lua")
    ));
    Ok(())
}

#[test]
fn same_named_suites_retain_distinct_case_parents_after_history_reordering() -> Result<()> {
    let mut run = adapter_run()?;
    let mut registry = DisplayRegistry::default();
    let projected = render_in(&run, &mut registry)?;
    let failed = containing(&projected, "breaks · Failed")?;
    let parent_id = parent(failed)?;
    let suite = by_id(&projected, &parent_id.0)?;
    assert!(
        suite
            .text
            .wire_rows()
            .iter()
            .any(|row| row.trim() == "Suite/spec.lua")
    );
    let root = by_id(&projected, &parent(suite)?.0)?;
    assert!(
        root.text
            .wire_rows()
            .iter()
            .any(|row| row.trim() == "Failed and incomplete · 4 cases")
    );
    let other = containing(&projected, "other failure · Failed")?;
    assert_ne!(parent(other)?, parent_id);
    let Some(forge_harness::checks::adapter::AdapterResult::Tests(tests)) =
        &mut run.commands[0].result
    else {
        panic!("test results missing")
    };
    tests.cases.reverse();
    tests.items.reverse();
    // Exercise the same retained tree after a history serialization round trip.
    run = serde_json::from_slice(&serde_json::to_vec(&run)?)?;
    let reordered = render_in(&run, &mut registry)?;
    let row = containing(&reordered, "breaks · Failed")?;
    assert_eq!(row.id, failed.id);
    assert_eq!(parent(row)?, parent_id);
    Ok(())
}

#[test]
fn individual_case_output_is_available_only_during_the_live_run() -> Result<()> {
    let run = adapter_run()?;
    let mut projected = render_checks(&run)?;
    let failed_id = containing(&projected, "breaks · Failed")?.id.clone();
    let TranscriptAction::Tool { call_id } = projected
        .action
        .get(&TargetId(failed_id.0.clone()))
        .unwrap()
    else {
        panic!("case output action missing")
    };
    let view = projected.tool.get_mut(call_id).unwrap();
    assert_eq!(view.preview(true)?.row, ["case output only"]);
    let saved: CheckRun = serde_json::from_slice(&serde_json::to_vec(&run)?)?;
    let missing_output = render_checks(&saved)?;
    assert!(
        missing_output
            .tool
            .values()
            .any(|view| view.preview(true).is_ok_and(|preview| preview
                .row
                .iter()
                .any(|row| row.contains("Raw output is available only from the live run."))))
    );
    Ok(())
}

#[test]
fn runner_failure_stays_outside_the_previous_run_fold() -> Result<()> {
    let mut run = adapter_run()?;
    let mut retry = run.commands[0].clone();
    retry.id = "runner-only".into();
    retry.result = None;
    retry.error = Some("runner could not start".into());
    run.commands.push(retry);
    assert!(check_summary(&run).starts_with("2 runs · "));
    assert!(check_summary(&run).contains("1/3 cases passed"));
    let retried = render_checks(&run)?;
    let blocks = &retried.entry.block;
    let position = |needle| index_of(blocks, needle);
    let first = position("Run 1 · Tests");
    let second = position("Run 2 · Tests · Failed · 10ms · no cases reported");
    let first_end = &blocks[first].metadata.fold[0].end.block;
    let first_end = blocks
        .iter()
        .position(|block| &block.id == first_end)
        .unwrap();
    assert!(first < position("breaks · Failed") && first_end < second);
    assert_eq!(
        position("Runner failure · runner could not start"),
        second + 1
    );
    assert!(blocks[second + 2].text.wire_rows()[0].contains("Log"));
    Ok(())
}

fn adapter_run() -> Result<CheckRun> {
    let items = json!([
        {"id":"root#","label":"Suite"},
        {"id":"parent#","parent":"root#","label":"spec.lua"},
        {"id":"other-root#","label":"Suite"},
        {"id":"other-parent#","parent":"other-root#","label":"spec.lua"}
    ]);
    let cases = json!([
        {"id":"pass#","status":"passed","duration_ms":3,"failures":[],"item":{"id":"pass#","parent":"parent#","label":"works","case":true},"output":null,"output_truncated_bytes":0},
        {"id":"fail#","status":"failed","duration_ms":4,"failures":[{"message":"expected value","path":"spec.lua","line":17}],"item":{"id":"fail#","parent":"parent#","label":"breaks","case":true},"output_truncated_bytes":2},
        {"id":"other-fail#","status":"failed","duration_ms":4,"failures":[],"item":{"id":"other-fail#","parent":"other-parent#","label":"other failure","case":true},"output":null,"output_truncated_bytes":0},
        {"id":"pending#","status":null,"duration_ms":null,"failures":[],"item":{"id":"pending#","parent":"parent#","label":"unfinished","case":true},"output":null,"output_truncated_bytes":0}
    ]);
    let mut run: CheckRun = serde_json::from_value(json!({
        "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":1,"completed_at_ms":11,"state":"failed",
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},
        "commands":[{"id":"command","command":"test","state":"failed","started_at_ms":1,"completed_at_ms":11,
            "exit_code":1,"error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
            "context":{"purpose":"verify","definition_id":"tests","name":"Tests","area":".","reason":"selected","matched_files":[],"category":"test","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
            "result":{"category":"tests","selection":{"ids":[],"affected":[]},"items":items,"widened":null,"cases":cases,"not_found":["missing#"],"error":null,"protocol_error":null,"exit":1,"cancelled":false,"unsupported":false,"output_truncated_bytes":2}}]
    }))?;
    let Some(forge_harness::checks::adapter::AdapterResult::Tests(result)) =
        run.commands[0].result.as_mut()
    else {
        unreachable!("fixture has test results")
    };
    result.cases[1].restore_output(Some("case output only\n".into()));
    Ok(run)
}

fn render_checks(run: &CheckRun) -> Result<ProjectedEntry> {
    render_in(run, &mut DisplayRegistry::default())
}

fn render_in(run: &CheckRun, registry: &mut DisplayRegistry) -> Result<ProjectedEntry> {
    let entry = TimelineEntry::Checks {
        id: run.id.clone(),
        created_at_ms: run.started_at_ms,
        run: run.clone().into(),
    };
    project(
        &entry,
        &WidthProfile::default(),
        FIXTURE_NOW_MS,
        false,
        &HashMap::new(),
        &HashMap::new(),
        registry,
    )
}

fn rendered_text(projected: &ProjectedEntry) -> String {
    projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n")
}

fn index_of(blocks: &[BufferBlock], needle: &str) -> usize {
    blocks
        .iter()
        .position(|block| block.text.rows().any(|row| row.contains(needle)))
        .unwrap_or_else(|| panic!("missing {needle}"))
}

fn containing<'a>(projected: &'a ProjectedEntry, needle: &str) -> Result<&'a BufferBlock> {
    projected
        .entry
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains(needle)))
        .with_context(|| format!("missing row containing {needle}"))
}

fn by_id<'a>(projected: &'a ProjectedEntry, id: &str) -> Result<&'a BufferBlock> {
    projected
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == id)
        .with_context(|| format!("missing block {id}"))
}

fn parent(block: &BufferBlock) -> Result<&forge_buffer::identity::FoldId> {
    block
        .metadata
        .node
        .as_ref()
        .and_then(|node| node.parent.as_ref())
        .context("missing fold parent")
}

#[test]
fn categories_preserve_file_groups_repeated_runs_and_original_outcomes() -> Result<()> {
    let projected = render_checks(&categorized_run()?)?;
    let text = rendered_text(&projected);
    for expected in [
        "5 runs · 3/4 checks passed",
        "Lint",
        "Builds",
        "src/main.rs · 1 passed · 1 failed · 300ms",
        "Run 1 · Passed · 100ms",
        "Run 2 · Failed · 200ms",
        "Formatting · 300ms · 2 runs · 0/1 passed",
        "Tests · 300ms · 1 run · 1/1 checks passed",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    assert!(!text.contains("format check"), "{text}");
    for category in ["format", "lint", "test", "build"] {
        let block = by_id(&projected, &format!("run:category:{category}"))?;
        let node = block
            .metadata
            .node
            .as_ref()
            .context("missing category fold")?;
        assert_eq!(node.default_display, NodeDisplay::Heading);
        assert_eq!(node.display, NodeDisplay::Heading);
        assert_eq!(parent(block)?.0, "run:checks");
    }
    Ok(())
}

#[test]
fn skipped_retries_do_not_replace_the_last_executed_outcome() -> Result<()> {
    let run = categorized_run()?;
    let mut retried = run.clone();
    for attempt in 2..5 {
        let mut command = run.commands[1].clone();
        command.id = format!("retry-{attempt}");
        command.state = if attempt == 4 {
            CheckState::Passed
        } else {
            CheckState::Failed
        };
        retried.commands.push(command);
    }
    let mut independent = run.commands[0].clone();
    independent.id = "independent".into();
    independent.context.as_mut().unwrap().definition_id = "other-format".into();
    retried.commands.push(independent);
    assert_eq!(check_summary(&retried), "9 runs · 5/5 checks passed");
    let mut regression = run.commands[1].clone();
    regression.id = "regression".into();
    retried.commands.push(regression.clone());
    assert_eq!(check_summary(&retried), "10 runs · 4/5 checks passed");
    regression.id = "excluded".into();
    regression.state = CheckState::Skipped;
    retried.commands.push(regression);
    assert_eq!(check_summary(&retried), "10 runs · 4/5 checks passed");

    Ok(())
}

#[test]
fn file_groups_omit_duration_when_an_attempt_is_unfinished() -> Result<()> {
    let mut failed_run = categorized_run()?;
    failed_run.commands[0].state = CheckState::Failed;
    failed_run.commands[1].completed_at_ms = None;
    let failed_projection = render_checks(&failed_run)?;
    let heading = failed_projection
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .find(|row| row.contains("src/main.rs · 0 passed · 2 failed"))
        .expect("failed file group omitted its outcome counts");
    assert_eq!(heading.trim(), "src/main.rs · 0 passed · 2 failed");
    Ok(())
}

fn categorized_run() -> Result<CheckRun> {
    let mut commands = Vec::new();
    for (index, category, file, state) in [
        (0, "format", "src/main.rs", "passed"),
        (1, "format", "src/main.rs", "failed"),
        (2, "test", "tests/ui.lua", "passed"),
        (3, "lint", "src/main.rs", "passed"),
        (4, "build", "game", "passed"),
    ] {
        commands.push(json!({
            "id":format!("run:{index}"), "command":"echo checked", "state":state,
            "started_at_ms":1,"completed_at_ms":1 + (index + 1) * 100,"exit_code":if state == "failed" {1} else {0},
            "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
            "context":{"purpose":"verify","definition_id":category,"name":format!("{category} check"),"area":".","reason":"selected",
                "matched_files":[file],"category":category,"directory":".","selection":{"kind":"files","files":[file]},
                "resolved":null,"depends_on":[]}
        }));
    }
    let run: CheckRun = serde_json::from_value(json!({
        "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":1,"completed_at_ms":11,"state":"failed",
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},"commands":commands
    }))?;
    Ok(run)
}

/// A finished check run of a live turn is drawn once, at the exchange's level, even while
/// the reader has the turn's Thought section open.
///
/// The run was drawn inside the Thought by the commentary that owns it and again beneath the
/// Thought as the exchange's results, so an expanded live turn showed two `Checks` rows.
#[test]
fn a_check_run_of_a_live_turn_is_drawn_once() -> Result<()> {
    use forge_provider_api::AgentMessageRole;
    let mut exchange: forge_harness::exchange::Exchange = serde_json::from_value(json!({
        "id":"goal","session_id":"session","agent_id":"session:primary","ordinal":1,
        "prompt":"Continue","state":"running","created_at_ms":0,
        "attributed_matches_checkpoint":false,"node_list":[]
    }))?;
    exchange.resume(0)?;
    use forge_exchange::turn::test_support;
    let address = test_support::address(&exchange, "goal");
    exchange.start_turn(address.clone(), 1)?;
    let message = "Checking the TypeScript types before running Vitest.";
    exchange.observe_event(
        &test_support::message(
            &address,
            "commentary",
            Some(AgentMessageRole::Commentary),
            message,
        ),
        1,
    )?;
    exchange.observe_event(
        &test_support::message_completed(&address, "commentary", message),
        1,
    )?;
    record_passing_check(&mut exchange, 2)?;
    let rows = rows_of(exchange)?;
    assert_eq!(check_headings(&rows), 1, "{rows:#?}");
    Ok(())
}

fn exchange_rows(state: &str) -> Result<String> {
    let mut exchange: forge_harness::exchange::Exchange = serde_json::from_value(json!({
        "id":"implement","session_id":"session","agent_id":"session:primary","ordinal":1,
        "prompt":"Implement","state":"complete","kind":"plan_execution",
        "created_at_ms":1,"completed_at_ms":2,"attributed_matches_checkpoint":true,
        "node_list":[]
    }))?;
    let command = |id: &str, selected: bool, error: &str| {
        json!({
            "id":id,"command":"fixture","state":"skipped","selected":selected,
            "started_at_ms":null,"completed_at_ms":null,"exit_code":null,"error":error,
            "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,
            "preview":"","result":null,
            "context":{"purpose":"verify","definition_id":id,"name":id,"area":".",
                "reason":error,"matched_files":[],"category":id,"directory":".",
                "selection":{"kind":"all"},"resolved":null,"depends_on":[]}
        })
    };
    let run: CheckRun = serde_json::from_value(json!({
        "id":"plan-run","owner":forge_harness::timeline::TimelineOwner::exchange(&exchange),
        "revision":1,"shell":"system","executable":null,"workspace":".",
        "environment_digest":"test","started_at_ms":10,"completed_at_ms":20,"state":state,
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},
        "commands":[
            command("lint", true, "Not started: planned test resolution has not completed"),
            command("build", false, "Automatic execution disabled"),
        ]
    }))?;
    exchange.record_check(run)?;
    Ok(project_rows(&TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: 1,
        exchange: exchange.into(),
        agent_by_id: HashMap::new(),
    })?
    .join("\n"))
}

fn record_passing_check(
    exchange: &mut forge_harness::exchange::Exchange,
    started_at_ms: i64,
) -> Result<()> {
    let run: CheckRun = serde_json::from_value(json!({
        "id":format!("run-{started_at_ms}"),
        "owner":forge_harness::timeline::TimelineOwner::exchange(exchange),
        "revision":1,"shell":"system","executable":null,"workspace":".",
        "environment_digest":"test","started_at_ms":started_at_ms,
        "completed_at_ms":started_at_ms + 1,"state":"passed",
        "progress":forge_plan::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},"commands":[]
    }))?;
    exchange.record_check(run).map(drop)
}

fn rows_of(exchange: forge_harness::exchange::Exchange) -> Result<Vec<String>> {
    project_rows_expanded(&TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: 0,
        exchange: exchange.into(),
        agent_by_id: HashMap::new(),
    })
}

fn check_headings(rows: &[String]) -> usize {
    rows.iter()
        .filter(|row| {
            row.trim_start_matches([' ', '▸', '▾'])
                .starts_with("Checks · ")
        })
        .count()
}

fn project_rows(entry: &TimelineEntry) -> anyhow::Result<Vec<String>> {
    Ok(project_at(entry, &WidthProfile::default(), 6_000)?
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .map(str::to_owned)
        .collect())
}

fn project_rows_expanded(entry: &TimelineEntry) -> anyhow::Result<Vec<String>> {
    let mut expansion = HashMap::new();
    loop {
        let projected = project(
            entry,
            &WidthProfile::default(),
            6_000,
            false,
            &expansion,
            &HashMap::new(),
            &mut forge_harness::buffer::identity::DisplayRegistry::default(),
        )?;
        let opened = expansion.len();
        for node in projected
            .entry
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
        {
            expansion.insert(node.id.0.clone(), true);
        }
        // Opening a fold can reveal folds nested inside it, so stop once nothing new appears.
        if expansion.len() == opened {
            return Ok(projected
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect());
        }
    }
}
