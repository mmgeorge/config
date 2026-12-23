use super::{ProjectedEntry, project_at};
use forge_buffer::block::BufferBlock;
use forge_buffer::{
    identity::TargetId,
    node::{NodeDisplay, NodeKind},
    width::WidthProfile,
};
use forge_check_adapters::AdapterResult;
use forge_checks::{
    CheckCategory, CheckSelection,
    discovery::TestItem,
    results::{
        CaseResult, Diagnostic, DiagnosticResult, FormatFileResult, FormatOperation, FormatResult,
        FormatStatus, Severity, SourcePosition, SourceRange, TargetResult, TestFailure,
        TestRunResult, pending_case,
    },
};
use forge_checks::{CheckState, results::CaseStatus};
use forge_exchange::{checks::CheckRun, turn::test_support::ObserveEvent};
use forge_exchange::{
    checks::{CommandCheck, model::CheckCommand},
    test_support::{check_run, command_check},
    timeline::TimelineOwner,
};
use forge_harness::error::{Context, Result};
use forge_harness::session::presentation::identity::DisplayRegistry;
use forge_harness::session::presentation::projection::{TranscriptAction, project};
use forge_harness::session::updates::TimelineEntry;
use forge_transcript::checks::summary::check_summary;
use std::collections::HashMap;

fn recorded_run(
    id: &str,
    owner: TimelineOwner,
    state: CheckState,
    period: std::ops::Range<i64>,
    commands: Vec<CommandCheck>,
) -> CheckRun {
    let mut run = check_run(id, "session", "exchange", period.start);
    run.revision = u32::from(matches!(owner, TimelineOwner::Exchange { .. }));
    run.owner = Box::new(owner);
    run.completed_at_ms = Some(period.end);
    run.state = state;
    run.commands = commands;
    run
}

fn selected_command(
    id: &str,
    definition: &str,
    name: &str,
    category: CheckCategory,
    state: CheckState,
    period: std::ops::Range<i64>,
) -> CommandCheck {
    let mut command = command_check(id);
    command.context = Some(CheckCommand {
        outcome: None,
        purpose: Default::default(),
        preparation: None,
        operation: None,
        invocation: None,
        definition_id: definition.into(),
        name: name.into(),
        area: ".".into(),
        reason: "selected".into(),
        matched_files: Vec::new(),
        category,
        directory: ".".into(),
        selection: CheckSelection::All,
        resolved: None,
        depends_on: Vec::new(),
    });
    command.state = state;
    if state != CheckState::Skipped {
        command.started_at_ms = Some(period.start);
        command.completed_at_ms = Some(period.end);
        command.exit_code = Some(0);
    }
    command
}

fn test_results(cases: Vec<CaseResult>) -> TestRunResult {
    TestRunResult {
        diagnostics: Vec::new(),
        truncated: Default::default(),
        selection: Default::default(),
        items: Vec::new(),
        widened: None,
        cases,
        not_found: Vec::new(),
        error: None,
        protocol_error: None,
        exit: Some(0),
        cancelled: false,
        unsupported: false,
        output_truncated_bytes: 0,
    }
}

const FIXTURE_NOW_MS: i64 = 1_800_000_000_000;

/// Summaries distinguish latest definition outcomes, unique cases, and all executions.
#[test]
fn summaries_count_definitions_cases_and_runs_independently() -> Result<()> {
    let mut run = retried_checks()?;
    let text = aligned_text(&render_checks(&run)?);
    assert!(
        text.contains("Checks · 700ms · 7 runs · 5/5 checks passed · 3/3 cases passed"),
        "{text}"
    );
    assert!(
        text.lines()
            .any(|row| row.ends_with("Tests · 200ms · 2 runs · 3/3 cases passed")),
        "{text}"
    );
    assert!(
        text.contains("Builds · 200ms · 2 runs · 1/1 passed"),
        "{text}"
    );
    assert!(!text.contains("attempt"), "{text}");
    run.commands[5].state = CheckState::Failed;
    if let Some(forge_harness::session::checks::adapter::AdapterResult::Tests(result)) =
        &mut run.commands[5].result
    {
        result.cases[0].status = Some(CaseStatus::Failed);
    }
    assert_eq!(
        check_summary(&run),
        "7 runs · 4/5 checks passed · 2/3 cases passed"
    );
    assert!(
        aligned_text(&render_checks(&run)?)
            .lines()
            .any(|row| { row.ends_with("Tests · 200ms · 2 runs · 2/3 cases passed") })
    );
    Ok(())
}

fn retried_checks() -> Result<CheckRun> {
    let mut commands = Vec::new();
    for (index, definition, category, state, cases) in [
        (
            0,
            "typecheck",
            CheckCategory::TypeCheck,
            CheckState::Passed,
            vec![],
        ),
        (
            1,
            "tests",
            CheckCategory::Test,
            CheckState::Failed,
            vec![
                ("first", CaseStatus::Passed),
                ("second", CaseStatus::Failed),
            ],
        ),
        (
            2,
            "format",
            CheckCategory::Format,
            CheckState::Passed,
            vec![],
        ),
        (3, "lint", CheckCategory::Lint, CheckState::Passed, vec![]),
        (4, "build", CheckCategory::Build, CheckState::Failed, vec![]),
        (
            5,
            "tests",
            CheckCategory::Test,
            CheckState::Passed,
            vec![
                ("second", CaseStatus::Passed),
                ("third", CaseStatus::Passed),
            ],
        ),
        (6, "build", CheckCategory::Build, CheckState::Passed, vec![]),
    ] {
        let mut command = selected_command(
            &format!("command-{index}"),
            definition,
            definition,
            category,
            state,
            index * 100..(index + 1) * 100,
        );
        command.command = "fixture".into();
        command.context.as_mut().unwrap().selection = CheckSelection::Files {
            files: vec![format!("scope-{index}")],
        };
        if !cases.is_empty() {
            let cases = cases
                .into_iter()
                .map(|(id, status)| -> Result<_> {
                    let mut case = pending_case(id.to_owned().try_into()?, None)?;
                    case.status = Some(status);
                    Ok(case)
                })
                .collect::<Result<Vec<_>>>()?;
            command.result = Some(AdapterResult::Tests(test_results(cases)));
        }
        commands.push(command);
    }
    Ok(recorded_run(
        "run",
        TimelineOwner::session("session"),
        CheckState::Passed,
        0..700,
        commands,
    ))
}

/// A completed execution shows one completion row, after the response of the turn whose
/// checks completed it, although the passing run and the completion were both recorded
/// after that response.
#[test]
fn plan_completion_is_one_row_after_the_response() -> Result<()> {
    use forge_exchange::turn::test_support;
    let mut exchange = super::super::running_exchange("implement", "Implement")?;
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
    let run = recorded_run(
        "plan-run",
        TimelineOwner::exchange(&exchange),
        CheckState::Passed,
        3..4,
        Vec::new(),
    );
    exchange.record_check(run)?;
    exchange.append_projected_plan_event(
        forge_plan::ExchangePlanEvent {
            id: "implement:complete".into(),
            node_count: exchange.source_node_count(),
            occurred_at_ms: None,
            content: forge_plan::PlanEventContent::Execution {
                event: forge_plan::PlanExecutionLifecycleEvent::Completed {
                    title: "Allocate money".into(),
                },
            },
        }
        .into(),
    );
    exchange.finish(forge_harness::session::ExchangeOutcome::Complete, 5)?;
    let rows = project_rows(&TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: 0,
        exchange: exchange.into(),
        agent_summaries: Vec::new(),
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
    let text = exchange_rows()?;
    assert!(!text.contains("No automatic checks ran"), "{text}");
    assert!(
        text.lines()
            .any(|row| row.contains("Checks · 0ms · failed · ")
                && row.contains("planned test resolution has not completed")),
        "{text}"
    );
    assert!(
        text.lines()
            .any(|line| line.contains("−") && line.contains("lint")),
        "{text}"
    );
    assert!(!text.contains("build"), "{text}");
    Ok(())
}

/// Render restored diagnostics with precise source links, severity groups, and artifacts.
#[test]
fn diagnostic_folds_keep_the_log_and_details_with_their_attempt() -> Result<()> {
    let projected = render_checks(&diagnostic_run()?)?;
    let text = aligned_text(&projected);
    for expected in [
        "Builds · 20ms · 2 runs · 1/1 passed",
        "✗ 10ms · #1 Compiler ·  3 ·  1 ·  1",
        "✓ 10ms · #2 Compiler ·  1",
        "Diagnostics · 5",
        "Diagnostics · 1",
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
    let first = index("#1 Compiler");
    let second = index("#2 Compiler");
    for (index, marker, capture) in [
        (first, "✗", "ForgeDeleteRange"),
        (second, "✓", "ForgeAddRange"),
        (first, " 3", "ForgeDiagnosticError"),
    ] {
        let block = &blocks[index];
        assert!(
            block.metadata.decoration.iter().any(|span| {
                let range = &span.range;
                span.capture == capture
                    && block
                        .text
                        .row(range.start.row)
                        .and_then(|line| line.get(range.start.column..range.end.column))
                        == Some(marker)
            }),
            "missing {capture} on {marker}"
        );
    }
    assert_eq!(first, build + 1, "{text}");
    for (start, detail) in [(first, "wrong type"), (second, "retry warning")] {
        assert!(blocks[start + 1].text.wire_rows()[0].contains("Diagnostics"));
        let fold = &blocks[start].metadata.fold[0];
        assert!(fold.closed);
        let end = blocks
            .iter()
            .position(|block| block.id == fold.end.block)
            .unwrap();
        assert!((start + 2..=end).contains(&index(detail)), "{text}");
        let output = blocks[index(detail) + 1..=end]
            .iter()
            .find(|block| block.text.rows().any(|row| row.contains("Output")))
            .context("missing output in the run that reported this diagnostic")?;
        assert_eq!(output.metadata.node.as_ref().unwrap().kind, NodeKind::Tool);
        assert_eq!(parent(output)?, &fold.id);
        assert_eq!(parent(&blocks[start + 1])?, &fold.id);
        if start == first {
            assert!(end < second, "{text}");
        }
    }
    assert!(text.find("wrong type") < text.find("unused value"));
    let info = containing(&projected, "Information")?;
    assert_eq!(
        info.metadata.node.as_ref().unwrap().default_display,
        NodeDisplay::Heading
    );
    Ok(())
}

/// Keep individual source actions after removing the bulk quickfix action.
#[test]
fn diagnostic_source_targets_preserve_coordinates() -> Result<()> {
    let projected = render_checks(&diagnostic_run()?)?;
    assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:7, column:Some(3) } if path == "src/main.rs")));
    assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:1, column:None } if path == "src/main.rs")));
    assert!(!rendered_text(&projected).contains("quickfix"));
    Ok(())
}

fn diagnostic_run() -> Result<CheckRun> {
    let diagnostic = |severity, message: &str, path: Option<&str>| Diagnostic {
        related: Vec::new(),
        severity,
        message: message.into(),
        path: path.map(str::to_owned),
        range: None,
        code: None,
        source: None,
        target: None,
        rendered: None,
        fixes: Vec::new(),
    };
    let mut wrong_type = diagnostic(Severity::Error, "wrong type", Some("src/main.rs"));
    wrong_type.range = Some(SourceRange::new(SourcePosition::new(7, 3)?, None)?);
    wrong_type.code = Some("E0001".into());
    let mut compiler = selected_command(
        "compiler",
        "compiler",
        "Compiler",
        CheckCategory::Build,
        CheckState::Failed,
        1..11,
    );
    let mut retry = selected_command(
        "compiler-retry",
        "compiler",
        "Compiler",
        CheckCategory::Build,
        CheckState::Passed,
        11..21,
    );
    retry.command = "compiler".into();
    let result = DiagnosticResult {
        selection: Default::default(),
        widened: None,
        targets: vec![TargetResult {
            id: "unfinished".to_owned().try_into()?,
            status: None,
            duration_ms: None,
        }],
        diagnostics: vec![
            diagnostic(Severity::Warning, "unused value", Some("src/main.rs")),
            wrong_type,
            diagnostic(Severity::Info, "additional context", None),
        ],
        truncated: [(Severity::Error, 2)].into(),
        truncated_bytes: 9,
        artifacts: vec![("target/program".into(), Some("binary".into()))],
        error: None,
        protocol_error: None,
        exit: Some(0),
        cancelled: false,
        unsupported: false,
    };
    retry.result = Some(AdapterResult::Diagnostics(DiagnosticResult {
        diagnostics: vec![diagnostic(Severity::Warning, "retry warning", None)],
        targets: Vec::new(),
        truncated: Default::default(),
        artifacts: Vec::new(),
        ..result.clone()
    }));
    compiler.result = Some(AdapterResult::Diagnostics(result));
    Ok(recorded_run(
        "diagnostic-run",
        TimelineOwner::session("session"),
        CheckState::Failed,
        1..11,
        vec![compiler, retry],
    ))
}

/// Keep restored formatting failures, details, and file navigation visible.
#[test]
fn format_results_preserve_file_details_after_restore() -> Result<()> {
    let mut command = selected_command(
        "formatter",
        "formatter",
        "Formatter",
        CheckCategory::Format,
        CheckState::Failed,
        1..11,
    );
    command.result = Some(AdapterResult::Format(FormatResult {
        diagnostics: Vec::new(),
        truncated: Default::default(),
        operation: FormatOperation::Check,
        selection: Default::default(),
        widened: Some("checked workspace".into()),
        files: vec![
            FormatFileResult {
                path: "src/main.rs".into(),
                status: Some(FormatStatus::Unformatted),
                message: Some("needs formatting".into()),
                diff: Some("-old\n+new".into()),
            },
            FormatFileResult {
                path: "src/missing.rs".into(),
                status: None,
                message: None,
                diff: None,
            },
        ],
        truncated_bytes: 9,
        error: None,
        protocol_error: None,
        exit: Some(0),
        cancelled: false,
        unsupported: false,
    }));
    let run = recorded_run(
        "format-run",
        TimelineOwner::session("session"),
        CheckState::Failed,
        1..11,
        vec![command],
    );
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
    use forge_harness::session::checks::adapter::OutputFormat;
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
    let mut command = selected_command(
        "command",
        "tests",
        "Tests",
        CheckCategory::Test,
        CheckState::Passed,
        1..11,
    );
    command.command = "test".into();
    let mut run = recorded_run(
        "run",
        TimelineOwner::session("session"),
        CheckState::Passed,
        1..11,
        vec![command],
    );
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
    let run = containing(&projected, "#1 Tests")?;
    assert_eq!(
        run.text
            .wire_rows()
            .join(" ")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" "),
        "✗ 10ms · #1 Tests · 1 passed · 2 failed · 1 not run · 1 not found"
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
    let Some(forge_harness::session::checks::adapter::AdapterResult::Tests(tests)) =
        &mut run.commands[0].result
    else {
        panic!("test results missing")
    };
    tests.cases.reverse();
    tests.items.reverse();
    let reordered = render_in(&run, &mut registry)?;
    let row = containing(&reordered, "breaks · Failed")?;
    assert_eq!(row.id, failed.id);
    assert_eq!(parent(row)?, parent_id);
    Ok(())
}

#[test]
fn missing_case_output_explains_that_only_live_runs_retain_it() -> Result<()> {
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
    let mut saved = run;
    let Some(AdapterResult::Tests(tests)) = &mut saved.commands[0].result else {
        panic!("test results missing")
    };
    for case in &mut tests.cases {
        case.restore_output(None);
    }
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

/// A missing selection explains the failure even when no test case ran.
#[test]
fn missing_selection_highlights_the_count_instead_of_reporting_an_empty_run() -> Result<()> {
    let mut run = adapter_run()?;
    let Some(AdapterResult::Tests(result)) = &mut run.commands[0].result else {
        panic!("test results missing")
    };
    result.cases.clear();
    result.items.clear();
    let projected = render_checks(&run)?;
    let block = containing(&projected, "#1 Tests")?;
    let title = block.text.row(0).context("test heading")?;
    assert_eq!(title, "✗ 10ms · #1 Tests · 1 not found");
    let highlights = block
        .metadata
        .decoration
        .iter()
        .filter(|span| span.capture == "ForgeDeleteRange")
        .map(|span| &title[span.range.start.column..span.range.end.column])
        .collect::<Vec<_>>();
    assert_eq!(highlights, ["✗", "1 not found"]);
    Ok(())
}

/// Millisecond durations in other categories must not pad a short test run.
#[test]
fn run_durations_align_within_their_category() -> Result<()> {
    let mut run = retried_checks()?;
    for (index, duration) in [(1, 7_000), (5, 14_000)] {
        let command = &mut run.commands[index];
        command.completed_at_ms = command.started_at_ms.map(|start| start + duration);
    }
    let projected = render_checks(&run)?;
    let text = rendered_text(&projected);
    assert!(text.contains("✗  7s · #1 tests"), "{text}");
    assert!(text.contains("✓ 14s · #2 tests"), "{text}");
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
    let first = position("#1 Tests");
    let second = position("✗ 10ms · #2 Tests · no cases reported");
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
    assert!(blocks[second + 2].text.wire_rows()[0].contains("Output"));
    Ok(())
}

fn adapter_run() -> Result<CheckRun> {
    let item = |id: &str, parent: Option<&str>, label: &str, case: bool| -> Result<TestItem> {
        Ok(TestItem {
            id: id.to_owned().try_into()?,
            parent: parent.map(|name| name.to_owned().try_into()).transpose()?,
            label: label.into(),
            case,
            name: None,
            path: None,
            line: None,
        })
    };
    let mut cases = Vec::new();
    for (id, parent, label, status, duration_ms) in [
        (
            "pass#",
            "parent#",
            "works",
            Some(CaseStatus::Passed),
            Some(3),
        ),
        (
            "fail#",
            "parent#",
            "breaks",
            Some(CaseStatus::Failed),
            Some(4),
        ),
        (
            "other-fail#",
            "other-parent#",
            "other failure",
            Some(CaseStatus::Failed),
            Some(4),
        ),
        ("pending#", "parent#", "unfinished", None, None),
    ] {
        let leaf = item(id, Some(parent), label, true)?;
        let mut case = pending_case(leaf.id.clone(), Some(leaf))?;
        case.status = status;
        case.duration_ms = duration_ms;
        cases.push(case);
    }
    cases[1].failures.push(TestFailure {
        message: "expected value".into(),
        path: Some("spec.lua".into()),
        line: Some(17),
    });
    cases[1].output_truncated_bytes = 2;
    cases[1].restore_output(Some("case output only\n".into()));
    let mut result = test_results(cases);
    result.items = vec![
        item("root#", None, "Suite", false)?,
        item("parent#", Some("root#"), "spec.lua", false)?,
        item("other-root#", None, "Suite", false)?,
        item("other-parent#", Some("other-root#"), "spec.lua", false)?,
    ];
    result.not_found.push("missing#".to_owned().try_into()?);
    result.exit = Some(1);
    result.output_truncated_bytes = 2;
    let mut command = selected_command(
        "command",
        "tests",
        "Tests",
        CheckCategory::Test,
        CheckState::Failed,
        1..11,
    );
    command.command = "test".into();
    command.exit_code = Some(1);
    command.result = Some(AdapterResult::Tests(result));
    Ok(recorded_run(
        "run",
        TimelineOwner::session("session"),
        CheckState::Failed,
        1..11,
        vec![command],
    ))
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

/// Compare labels independently of padding calculated from other visible columns.
fn aligned_text(projected: &ProjectedEntry) -> String {
    rendered_text(projected)
        .lines()
        .map(|line| line.split_whitespace().collect::<Vec<_>>().join(" "))
        .collect::<Vec<_>>()
        .join("\n")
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
fn categories_align_repeated_runs_and_preserve_file_scopes_and_outcomes() -> Result<()> {
    let projected = render_checks(&categorized_run()?)?;
    let text = aligned_text(&projected);
    for expected in [
        "5 runs · 3/4 checks passed",
        "Lint",
        "Builds",
        "✓ 100ms · #1 format check · src/main.rs",
        "✗ 200ms · #2 format check · src/main.rs",
        "Format · 300ms · 2 runs · 0/1 passed",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    assert!(
        text.lines()
            .any(|row| row.ends_with("Tests · 300ms · 1 run")),
        "{text}"
    );
    let offset = |needle| -> Result<usize> {
        let row = containing(&projected, needle)?.text.wire_rows()[0];
        row.find('#').context("missing run number")
    };
    assert_eq!(offset("#1 format check")?, offset("#1 lint check")?);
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
fn unfinished_attempt_omits_its_duration_without_hiding_earlier_runs() -> Result<()> {
    let mut failed_run = categorized_run()?;
    failed_run.commands[0].state = CheckState::Failed;
    failed_run.commands[1].completed_at_ms = None;
    let failed_projection = render_checks(&failed_run)?;
    let text = aligned_text(&failed_projection);
    assert!(
        text.contains("✗ 100ms · #1 format check · src/main.rs"),
        "{text}"
    );
    let retry = text
        .lines()
        .find(|row| row.contains("#2 format check"))
        .context("missing retry")?;
    assert!(
        retry.contains('✗') && retry.contains("src/main.rs"),
        "{retry}"
    );
    assert!(!retry.contains("ms"), "{retry}");
    Ok(())
}

fn categorized_run() -> Result<CheckRun> {
    let mut commands = Vec::new();
    for (index, category, definition, file, state) in [
        (
            0,
            CheckCategory::Format,
            "format",
            "src/main.rs",
            CheckState::Passed,
        ),
        (
            1,
            CheckCategory::Format,
            "format",
            "src/main.rs",
            CheckState::Failed,
        ),
        (
            2,
            CheckCategory::Test,
            "test",
            "tests/ui.lua",
            CheckState::Passed,
        ),
        (
            3,
            CheckCategory::Lint,
            "lint",
            "src/main.rs",
            CheckState::Passed,
        ),
        (4, CheckCategory::Build, "build", "game", CheckState::Passed),
    ] {
        let mut command = selected_command(
            &format!("run:{index}"),
            definition,
            &format!("{definition} check"),
            category,
            state,
            1..1 + (index + 1) * 100,
        );
        command.command = "echo checked".into();
        command.exit_code = Some(i32::from(state == CheckState::Failed));
        let context = command.context.as_mut().unwrap();
        context.matched_files = vec![file.into()];
        context.selection = CheckSelection::Files {
            files: vec![file.into()],
        };
        commands.push(command);
    }
    Ok(recorded_run(
        "run",
        TimelineOwner::session("session"),
        CheckState::Failed,
        1..11,
        commands,
    ))
}

/// A finished check run of a live turn is drawn once, at the exchange's level, even while
/// the reader has the turn's Thought section open.
///
/// The run was drawn inside the Thought by the commentary that owns it and again beneath the
/// Thought as the exchange's results, so an expanded live turn showed two `Checks` rows.
#[test]
fn a_check_run_of_a_live_turn_is_drawn_once() -> Result<()> {
    use forge_provider_api::AgentMessageRole;
    let mut exchange = super::super::running_exchange("goal", "Continue")?;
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

fn exchange_rows() -> Result<String> {
    let mut exchange = super::super::running_exchange("implement", "Implement")?;
    exchange.finish(forge_harness::session::ExchangeOutcome::Complete, 2)?;
    let command = |id: &str, category, selected: bool, error: &str| {
        let mut command = selected_command(id, id, id, category, CheckState::Skipped, 0..0);
        command.command = "fixture".into();
        command.selected = selected;
        command.error = Some(error.into());
        command.context.as_mut().unwrap().reason = error.into();
        command
    };
    let run = recorded_run(
        "plan-run",
        TimelineOwner::exchange(&exchange),
        CheckState::Failed,
        10..20,
        vec![
            command(
                "lint",
                CheckCategory::Lint,
                true,
                "Not started: planned test resolution has not completed",
            ),
            command(
                "build",
                CheckCategory::Build,
                false,
                "Automatic execution disabled",
            ),
        ],
    );
    exchange.record_check(run)?;
    Ok(project_rows(&TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: 1,
        exchange: exchange.into(),
        agent_summaries: Vec::new(),
    })?
    .join("\n"))
}

fn record_passing_check(
    exchange: &mut forge_harness::session::Exchange,
    started_at_ms: i64,
) -> Result<()> {
    let run = recorded_run(
        &format!("run-{started_at_ms}"),
        TimelineOwner::exchange(exchange),
        CheckState::Passed,
        started_at_ms..started_at_ms + 1,
        Vec::new(),
    );
    exchange.record_check(run).map(drop).map_err(Into::into)
}

fn rows_of(exchange: forge_harness::session::Exchange) -> Result<Vec<String>> {
    project_rows_expanded(&TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: 0,
        exchange: exchange.into(),
        agent_summaries: Vec::new(),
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

fn project_rows(entry: &TimelineEntry) -> forge_harness::error::Result<Vec<String>> {
    Ok(project_at(entry, &WidthProfile::default(), 6_000)?
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .map(str::to_owned)
        .collect())
}

fn project_rows_expanded(entry: &TimelineEntry) -> forge_harness::error::Result<Vec<String>> {
    let mut expansion = HashMap::new();
    loop {
        let projected = project(
            entry,
            &WidthProfile::default(),
            6_000,
            false,
            &expansion,
            &HashMap::new(),
            &mut forge_harness::session::presentation::identity::DisplayRegistry::default(),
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
