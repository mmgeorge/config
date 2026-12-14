//! Compose settled outcomes and preserve grouping by check, execution, and test ancestry.
use super::{
    CheckRows, SummaryLabels, category_key, category_label,
    summary::{CheckLeaf, LeafResult, check_leaves, check_summary, summarize_checks},
};
use crate::duration::duration_label;
use crate::error::Result;
use crate::{
    identity::DisplayId,
    tool::ToolOutputView,
    transcript::{ToolHeading, TranscriptRenderer},
};
use forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, TargetId},
};
use forge_checks::{
    CheckCategory, CheckState,
    adapter_result::AdapterResult,
    discovery::{TestItem, TestItemId},
    results::CaseStatus,
};
use forge_exchange::checks::{CheckEventKind, CheckRun};
use std::collections::BTreeMap;

struct RunColumns {
    category: usize,
    duration: usize,
    number: usize,
    name: usize,
}

const CATEGORIES: [CheckCategory; 6] = [
    CheckCategory::TypeCheck,
    CheckCategory::Test,
    CheckCategory::Format,
    CheckCategory::Lint,
    CheckCategory::Build,
    CheckCategory::Custom,
];

fn pad_right(rows: &impl CheckRows, text: &str, cells: usize) -> String {
    format!(
        "{text}{}",
        " ".repeat(cells.saturating_sub(rows.display_cells(text)))
    )
}

fn pad_left(rows: &impl CheckRows, text: &str, cells: usize) -> String {
    format!(
        "{}{text}",
        " ".repeat(cells.saturating_sub(rows.display_cells(text)))
    )
}

fn run_numbers(run: &CheckRun) -> BTreeMap<String, usize> {
    let mut definitions = BTreeMap::<&str, usize>::new();
    let mut numbers = BTreeMap::new();
    for check in &run.commands {
        let category = check
            .context
            .as_ref()
            .map_or(CheckCategory::TypeCheck, |context| context.category);
        if !CATEGORIES.contains(&category)
            || check.state == CheckState::Pending
            || (check.state == CheckState::Skipped && !check.selected)
        {
            continue;
        }
        let definition = check
            .context
            .as_ref()
            .map_or(check.command.as_str(), |context| {
                context.definition_id.as_str()
            });
        let number = definitions.entry(definition).or_default();
        *number += 1;
        numbers.insert(check.id.clone(), *number);
    }
    numbers
}

fn run_columns<R: CheckRows>(
    rows: &R,
    run: &CheckRun,
    now_ms: i64,
    numbers: &BTreeMap<String, usize>,
) -> RunColumns {
    let mut max_category = 0;
    let mut max_duration = 0;
    let mut max_number = 1;
    let mut max_name = 0;
    for check in &run.commands {
        let Some(number) = numbers.get(&check.id) else {
            continue;
        };
        let (category, name) = check.context.as_ref().map_or(
            (CheckCategory::TypeCheck, check.command.as_str()),
            |context| (context.category, context.name.as_str()),
        );
        max_category = max_category.max(rows.display_cells(category_label(category)));
        if let Some(elapsed) = check.elapsed_ms(now_ms) {
            max_duration = max_duration.max(rows.display_cells(&duration_label(elapsed)));
        }
        max_name = max_name.max(rows.display_cells(name));
        max_number = max_number.max(rows.display_cells(&number.to_string()));
    }
    RunColumns {
        category: max_category,
        duration: max_duration,
        number: max_number,
        name: max_name,
    }
}

fn run_heading<R: CheckRows>(
    rows: &R,
    leaf: &CheckLeaf<'_>,
    number: usize,
    now_ms: i64,
    columns: &RunColumns,
) -> String {
    let check = leaf.check;
    let name = check
        .context
        .as_ref()
        .map_or(check.command.as_str(), |context| context.name.as_str())
        .replace(['\r', '\n'], " ");
    let scope = if leaf.scope != name {
        format!(" · {}", leaf.scope.replace(['\r', '\n'], " "))
    } else {
        String::new()
    };
    let duration = leaf
        .elapsed_ms(now_ms)
        .map_or_else(String::new, duration_label);
    let mut heading = format!(
        "{} {} · {} {}{}",
        state_icon(leaf.state()),
        pad_left(rows, &duration, columns.duration),
        pad_left(rows, &format!("#{number}"), columns.number + 1),
        pad_right(rows, &name, columns.name),
        scope,
    );
    if let Some(AdapterResult::Diagnostics(result)) = &check.result {
        for (severity, icon, _) in super::SEVERITIES {
            let count = result
                .diagnostics
                .iter()
                .filter(|entry| entry.severity == severity)
                .count()
                + result.truncated.get(&severity).copied().unwrap_or_default();
            if count > 0 {
                heading.push_str(&format!(" · {icon} {}", super::diagnostic_count(count)));
            }
        }
    }
    heading.trim_end().to_owned()
}

fn state_icon(state: CheckState) -> &'static str {
    match state {
        CheckState::Pending => "○",
        CheckState::Running => "⠋",
        CheckState::Passed => "✓",
        CheckState::Failed | CheckState::ConfigurationError | CheckState::ExecutionError => "✗",
        CheckState::Blocked | CheckState::Interrupted | CheckState::Stale | CheckState::Stopped => {
            "!"
        }
        CheckState::Skipped => "−",
    }
}

/// Render the run heading, including a saved configuration event when present.
pub fn heading(run: &CheckRun) -> String {
    if run.context.is_some()
        && run
            .lifecycle
            .iter()
            .any(|event| matches!(event.kind, CheckEventKind::ConfigurationSaved))
    {
        return run
            .lifecycle
            .last()
            .map(|event| event.text.clone())
            .unwrap_or_else(|| "Check configuration saved".into());
    }
    format!(
        "Checks · {} · {}",
        duration_label(run.duration_ms()),
        check_summary(run)
    )
}

/// Place each category and its command details in the enclosing check section.
pub fn categories<R: CheckRows>(rows: &mut R, run: &CheckRun, now_ms: i64) -> Result<()> {
    let numbers = run_numbers(run);
    let columns = run_columns(rows, run, now_ms, &numbers);
    let mut categories = Vec::new();
    let mut elapsed_width = 0;
    let mut runs_width = 0;
    for category in CATEGORIES {
        let commands = run.commands.iter().filter(|command| {
            command
                .context
                .as_ref()
                .map_or(CheckCategory::TypeCheck, |context| context.category)
                == category
        });
        if !commands
            .clone()
            .any(|command| numbers.contains_key(&command.id))
        {
            continue;
        }
        let elapsed = duration_label(
            commands
                .clone()
                .filter_map(|command| command.elapsed_ms(now_ms))
                .fold(0, u64::saturating_add),
        );
        let labels = if category == CheckCategory::Test {
            SummaryLabels::Latest
        } else {
            SummaryLabels::Compact
        };
        let summary = summarize_checks(commands, labels).unwrap_or_else(|| "not started".into());
        elapsed_width = elapsed_width.max(rows.display_cells(&elapsed));
        if let Some((runs, _)) = summary.split_once(" · ") {
            runs_width = runs_width.max(rows.display_cells(runs));
        }
        categories.push((category, elapsed, summary));
    }
    for (category, elapsed, summary) in categories {
        let leaves = check_leaves(run, category);
        let category_id = format!("{}:category:{}", run.id, category_key(category));
        let summary = match summary.split_once(" · ") {
            Some((runs, rest)) => format!("{} · {rest}", pad_right(rows, runs, runs_width)),
            None => summary,
        };
        rows.check_row(
            &category_id,
            &format!(
                "{} · {} · {summary}",
                pad_right(rows, category_label(category), columns.category),
                pad_left(rows, &elapsed, elapsed_width),
            ),
            None,
        )?;
        let section = rows.begin_group(2);
        if category == CheckCategory::Test {
            test_runs(rows, now_ms, &leaves, &category_id, &columns, &numbers)?;
            rows.finish_group(section, &category_id, true);
            continue;
        }
        for leaf in &leaves {
            let check = leaf.check;
            let run_number = numbers.get(&check.id).copied().unwrap_or(1);
            let run_id = format!("{category_id}:run:{}", R::source_key(check.id.as_bytes()));
            rows.check_run_heading(
                &run_id,
                &run_heading(rows, leaf, run_number, now_ms, &columns),
                leaf.state(),
            )?;
            let run_section = rows.begin_group(2);
            match &check.result {
                Some(AdapterResult::Diagnostics(result)) => {
                    rows.check_diagnostics(&check.id, result, &run_id)?;
                }
                Some(AdapterResult::Format(result)) => {
                    rows.check_format(&check.id, result, &run_id)?;
                }
                Some(AdapterResult::Tests(_)) | None => {}
            }
            rows.check_leaf(leaf, "Output")?;
            rows.finish_group(run_section, &run_id, true);
        }
        rows.finish_group(section, &category_id, true);
    }

    Ok(())
}

/// Keep a build's log and parsed results under the execution that produced them.
fn test_runs<R: CheckRows>(
    rows: &mut R,
    now_ms: i64,
    leaves: &[CheckLeaf<'_>],
    category_id: &str,
    columns: &RunColumns,
    numbers: &BTreeMap<String, usize>,
) -> Result<()> {
    for attempts in leaves.chunk_by(|left, right| left.check.id == right.check.id) {
        let check = attempts[0].check;
        let id = format!("{category_id}:run:{}", R::source_key(check.id.as_bytes()));
        let log = CheckLeaf {
            check,

            result: LeafResult::Command,
            group: attempts[0].group.clone(),
            scope: attempts[0].scope.clone(),
            name: None,
        };
        let run_number = numbers.get(&check.id).copied().unwrap_or(1);
        let mut title = run_heading(rows, &log, run_number, now_ms, columns);
        let mut counts = [0; 5];
        let (passed, failed): (Vec<_>, Vec<_>) = attempts
            .iter()
            .filter_map(|leaf| {
                let bucket = match leaf.result {
                    LeafResult::Command => return None,
                    LeafResult::Case(case) => match case.status {
                        Some(CaseStatus::Passed) => 0,
                        Some(CaseStatus::Failed | CaseStatus::TimedOut | CaseStatus::Errored) => 1,
                        Some(CaseStatus::Skipped) => 2,
                        None => 3,
                    },
                    LeafResult::NotFound(_) => 4,
                };
                counts[bucket] += 1;
                Some(leaf.clone())
            })
            .partition(|leaf| matches!(leaf.state(), CheckState::Passed | CheckState::Skipped));
        if counts[..3].iter().sum::<usize>() == 0 {
            title.push_str(" · no cases reported");
        }
        for (count, label) in
            counts
                .into_iter()
                .zip(["passed", "failed", "skipped", "not run", "not found"])
        {
            if count > 0 {
                title.push_str(&format!(" · {count} {label}"));
            }
        }
        rows.check_run_heading(&id, &title, log.state())?;
        let section = rows.begin_group(2);
        let runner_failure = check
            .result
            .as_ref()
            .and_then(AdapterResult::tests)
            .and_then(|result| result.protocol_error.as_deref().or(result.error.as_deref()))
            .or(check.error.as_deref());
        if let Some(failure) = runner_failure
            && !failed.iter().any(|leaf| {
                matches!(leaf.result, LeafResult::Case(case)
                        if case.failures.iter().any(|item| item.message == failure))
            })
        {
            let label = if check.state == CheckState::Skipped {
                "Reason"
            } else {
                "Runner failure"
            };
            rows.check_row(
                &format!("{id}:error"),
                &format!("{label} · {failure}"),
                None,
            )?;
        }
        for (cases, suffix, label, closed) in [
            (failed, "failed", "Failed and incomplete", false),
            (passed, "passed", "Passed and skipped", true),
        ] {
            if !cases.is_empty() {
                let group = format!("{id}:{suffix}");
                let noun = if cases.len() == 1 { "case" } else { "cases" };
                rows.check_row(&group, &format!("{label} · {} {noun}", cases.len()), None)?;
                let cases_section = rows.begin_group(2);
                check_test_tree(rows, &cases, &group)?;
                rows.finish_group(cases_section, &group, closed);
            }
        }
        rows.check_leaf(&log, "Output")?;
        rows.finish_group(section, &id, true);
    }
    Ok(())
}

/// Render retained adapter ancestry using command and item identities, without recursive calls.
fn check_test_tree<R: CheckRows>(
    rows: &mut R,
    leaves: &[CheckLeaf<'_>],
    group: &str,
) -> Result<()> {
    let Some(first) = leaves.first() else {
        return Ok(());
    };
    let Some(tests) = first.check.result.as_ref().and_then(AdapterResult::tests) else {
        return Ok(());
    };
    let items = tests
        .items
        .iter()
        .map(|item| (&item.id, item))
        .collect::<BTreeMap<_, _>>();
    let mut active = BTreeMap::<&TestItemId, &TestItem>::new();
    let mut cases = BTreeMap::<Option<&TestItemId>, Vec<&CheckLeaf<'_>>>::new();
    for leaf in leaves {
        let parent = match leaf.result {
            LeafResult::Case(case) => case.item.as_ref().and_then(|item| item.parent.as_ref()),
            LeafResult::NotFound(_) | LeafResult::Command => None,
        };
        cases
            .entry(parent.filter(|id| items.contains_key(id)))
            .or_default()
            .push(leaf);
        let mut next = parent;
        while let Some(item) = next.and_then(|id| items.get(id)).copied() {
            if active.insert(&item.id, item).is_some() {
                break;
            }
            next = item.parent.as_ref();
        }
    }
    let mut children = BTreeMap::<Option<&TestItemId>, Vec<&TestItem>>::new();
    for item in active.values() {
        children
            .entry(item.parent.as_ref().filter(|id| active.contains_key(id)))
            .or_default()
            .push(item);
    }

    // Retained trees can be deeply nested; explicit enter/exit events avoid stack overflow.
    enum Visit<'a, 'run, Group> {
        Children(Option<&'run TestItemId>),
        Group(&'run TestItem),
        Leaf(&'a CheckLeaf<'run>),
        End(Group, String),
    }
    let mut visits = vec![Visit::Children(None)];
    while let Some(visit) = visits.pop() {
        match visit {
            Visit::Children(parent) => {
                if let Some(leaves) = cases.get(&parent) {
                    let mut ordered = leaves.clone();
                    ordered.sort_by_key(|leaf| leaf.identity());
                    visits.extend(ordered.into_iter().rev().map(Visit::Leaf));
                }
                if let Some(items) = children.get(&parent) {
                    visits.extend(items.iter().rev().map(|item| Visit::Group(item)));
                }
            }
            Visit::Group(mut item) => {
                let mut label = item.label.clone();
                while !cases.contains_key(&Some(&item.id))
                    && let Some([child]) = children.get(&Some(&item.id)).map(Vec::as_slice)
                {
                    item = child;
                    label.push('/');
                    label.push_str(&item.label);
                }
                let identity = R::item_key(&first.check.id, item.id.as_str())?;
                let id = format!("{group}:item:{identity}");
                rows.check_row(&id, &label, None)?;
                let section = rows.begin_group(2);
                visits.push(Visit::End(section, id));
                visits.push(Visit::Children(Some(&item.id)));
            }
            Visit::Leaf(leaf) => {
                rows.check_leaf(leaf, leaf.name.as_deref().unwrap_or("Test"))?;
            }
            Visit::End(section, id) => {
                rows.finish_group(section, &id, false);
            }
        }
    }
    Ok(())
}

impl TranscriptRenderer<'_> {
    /// Build one check heading and retain its output source for lazy expansion.
    pub fn check_output(
        &self,
        leaf: &CheckLeaf<'_>,
        label: &str,
        call_id: DisplayId,
        now_ms: i64,
        expanded: bool,
    ) -> Result<(BufferBlock, ToolOutputView)> {
        let check = leaf.check;
        let state = leaf.state();
        let elapsed = leaf.elapsed_ms(now_ms);
        let failed = matches!(
            state,
            CheckState::Failed
                | CheckState::Blocked
                | CheckState::ConfigurationError
                | CheckState::ExecutionError
        );
        let command_log = matches!(leaf.result, LeafResult::Command)
            && check.context.as_ref().is_some_and(|context| {
                matches!(context.category, CheckCategory::Build | CheckCategory::Test)
            });
        let label = label.replace(['\r', '\n'], " ");
        let output_row = label == "Output";
        let title = if output_row || command_log {
            label
        } else {
            format!("{label} · {}", leaf.status_label())
        };
        let heading = forge_exchange::turn::ToolCall::projection(
            call_id.to_string(),
            "check".into(),
            title.clone(),
            if failed {
                forge_exchange::turn::ToolState::Failed
            } else if check.completed_at_ms.is_some()
                || elapsed.is_some()
                || state == CheckState::Skipped
            {
                forge_exchange::turn::ToolState::Completed
            } else {
                forge_exchange::turn::ToolState::Running
            },
            elapsed.map(|_| 0),
            elapsed.map(|value| i64::try_from(value).unwrap_or(i64::MAX)),
        );
        let mut output = if let LeafResult::Case(case) = leaf.result {
            match case.output() {
                Some(text) => ToolOutputView::from_stream(call_id, text.clone()),
                None => ToolOutputView::new(
                    call_id,
                    if check.live_output.available() {
                        "No case output was captured."
                    } else {
                        "Raw output is available only from the live run."
                    },
                ),
            }
        } else if let LeafResult::NotFound(_) = leaf.result {
            ToolOutputView::new(call_id, "The requested item has no case in the run plan.")
        } else if state == CheckState::Skipped {
            ToolOutputView::new(
                call_id,
                check.error.as_deref().unwrap_or("The check did not start."),
            )
        } else {
            ToolOutputView::check_log(call_id, check.live_output.clone())
        };
        output.heading(&heading, forge_exchange::turn::ToolInstant::wall(now_ms));
        output.group = leaf.group.clone();

        if expanded {
            output.load_check_log();
        }
        let block = self.tool_header(
            BlockId(format!("{call_id}:tool")),
            TargetId(format!("{call_id}:tool")),
            ToolHeading {
                shell: None,
                kind: "check",
                elapsed_ms: if output_row || command_log {
                    None
                } else {
                    elapsed
                },
                state: heading.state(),
                title: &title,
                expanded,
            },
        )?;

        Ok((block, output))
    }
}

/// Present retained failures, file locations, and output truncation after the log.
pub fn details(rows: &mut impl CheckRows, call_id: DisplayId, leaf: &CheckLeaf<'_>) -> Result<()> {
    let check = leaf.check;
    if let LeafResult::Case(case) = leaf.result {
        for (index, failure) in case.failures.iter().enumerate() {
            let location = failure
                .path
                .as_ref()
                .map(|path| format!("{path}:{}: ", failure.line.unwrap_or(1)))
                .unwrap_or_default();
            let action = failure.path.as_ref().map(|path| super::CheckAction::File {
                path: path.clone(),
                line: usize::try_from(failure.line.unwrap_or(1)).expect("source line fits usize"),
                column: None,
            });
            rows.check_row(
                &format!("{call_id}:failure:{index}"),
                &format!("{location}{}", failure.message),
                action,
            )?;
        }
        if case.output_truncated_bytes > 0 {
            rows.check_row(
                &format!("{call_id}:truncated"),
                &format!(
                    "{} bytes of case output omitted",
                    case.output_truncated_bytes
                ),
                None,
            )?;
        }
    }
    if matches!(leaf.result, LeafResult::Command)
        && !check
            .context
            .as_ref()
            .is_some_and(|context| context.category == CheckCategory::Test)
        && let Some(error) = &check.error
    {
        rows.check_row(&format!("{call_id}:error"), error, None)?;
    }

    Ok(())
}
