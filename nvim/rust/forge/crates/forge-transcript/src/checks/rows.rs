//! Compose settled outcomes and preserve grouping by check, execution, and test ancestry.
use super::{
    CheckRows, SummaryLabels, category_key, category_label,
    summary::{CheckLeaf, LeafResult, check_leaves, check_summary, summarize_checks},
};
use crate::duration::duration_label;
use crate::{
    identity::DisplayId,
    tool::ToolOutputView,
    transcript::{ToolHeading, TranscriptRenderer},
};
use anyhow::Result;
use forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, TargetId},
};
use forge_checks::{
    CheckCategory, CheckState,
    adapter_result::AdapterResult,
    discovery::{TestItem, TestItemId},
    results::{CaseStatus, Severity},
};
use forge_exchange::checks::{CheckEventKind, CheckRun, CommandCheck};
use std::collections::BTreeMap;

/// Identify the command for a quickfix list without retaining its execution context.
fn diagnostic_title(command: &CommandCheck) -> &str {
    command
        .context
        .as_ref()
        .map_or(&command.command, |context| &context.name)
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
    for category in [
        CheckCategory::TypeCheck,
        CheckCategory::Test,
        CheckCategory::Format,
        CheckCategory::Lint,
        CheckCategory::Build,
        CheckCategory::Custom,
    ] {
        let leaves = check_leaves(run, category);
        if leaves.is_empty() {
            continue;
        }
        let category_id = format!("{}:category:{}", run.id, category_key(category));
        let duration = run
            .commands
            .iter()
            .filter(|check| {
                check
                    .context
                    .as_ref()
                    .map_or(CheckCategory::TypeCheck, |context| context.category)
                    == category
            })
            .filter_map(|check| check.elapsed_ms(now_ms))
            .fold(0, u64::saturating_add);
        rows.check_row(
            &category_id,
            &format!(
                "{} · {} · {}",
                category_label(category),
                duration_label(duration),
                summarize_checks(
                    run.commands.iter().filter(|command| {
                        command
                            .context
                            .as_ref()
                            .map_or(CheckCategory::TypeCheck, |context| context.category)
                            == category
                    }),
                    if category == CheckCategory::Test {
                        SummaryLabels::Latest
                    } else {
                        SummaryLabels::Compact
                    },
                )
                // Only selected checks that never started reach this fallback.
                .unwrap_or_else(|| "not started".into())
            ),
            None,
        )?;
        let section = rows.begin_group(2);
        if category == CheckCategory::Build {
            build_runs(rows, now_ms, &leaves, &category_id)?;
            rows.finish_group(section, &category_id, true);
            continue;
        }
        if category == CheckCategory::Test {
            test_runs(rows, now_ms, &leaves, &category_id)?;
            rows.finish_group(section, &category_id, true);
            continue;
        }
        for command in &run.commands {
            if command
                .context
                .as_ref()
                .is_some_and(|context| context.category == category)
            {
                match &command.result {
                    Some(AdapterResult::Diagnostics(result)) => {
                        rows.check_diagnostics(
                            &command.id,
                            diagnostic_title(command),
                            result,
                            &category_id,
                        )?;
                    }
                    Some(AdapterResult::Format(result)) => {
                        rows.check_format(&command.id, result, &category_id)?;
                    }
                    Some(AdapterResult::Tests(_)) | None => {}
                }
            }
        }
        {
            let group_id = &category_id;
            let mut scopes = BTreeMap::<String, Vec<CheckLeaf<'_>>>::new();
            for leaf in leaves {
                scopes.entry(leaf.scope.clone()).or_default().push(leaf);
            }
            for (scope, leaves) in scopes {
                let scope_id = format!("{group_id}:{}", R::source_key(scope.as_bytes()));
                if leaves.len() == 1 && leaves[0].name.is_none() {
                    rows.check_leaf(&leaves[0], &scope)?;
                    continue;
                }
                let outcomes =
                    CheckRun::summarize_states(leaves.iter().map(CheckLeaf::state), None);
                let elapsed = leaves.iter().try_fold(0_u64, |total, leaf| {
                    Some(total.saturating_add(leaf.elapsed_ms(now_ms)?))
                });
                let duration = elapsed
                    .map(|elapsed| format!(" · {}", duration_label(elapsed)))
                    .unwrap_or_default();
                rows.check_row(&scope_id, &format!("{scope} · {outcomes}{duration}"), None)?;
                let scope_section = rows.begin_group(2);
                let mut names = BTreeMap::<(String, String), Vec<&CheckLeaf<'_>>>::new();
                for leaf in &leaves {
                    names
                        .entry((
                            leaf.name.clone().unwrap_or_default(),
                            leaf.identity().unwrap_or_default().to_owned(),
                        ))
                        .or_default()
                        .push(leaf);
                }
                for ((name, _), attempts) in names {
                    if attempts.len() == 1 {
                        let label = if name.is_empty() {
                            attempts[0]
                                .check
                                .context
                                .as_ref()
                                .map_or("Check", |context| context.name.as_str())
                        } else {
                            &name
                        };
                        rows.check_leaf(attempts[0], label)?;
                    } else {
                        let named_section = if name.is_empty() {
                            None
                        } else {
                            let id = format!("{scope_id}:{}", R::source_key(name.as_bytes()));
                            rows.check_row(&id, &name, None)?;
                            Some((rows.begin_group(2), id))
                        };
                        for (index, leaf) in attempts.iter().enumerate() {
                            let label = format!("Run {}", index + 1);
                            rows.check_leaf(leaf, &label)?;
                        }
                        if let Some((section, id)) = named_section {
                            rows.finish_group(section, &id, false);
                        }
                    }
                }
                rows.finish_group(scope_section, &scope_id, false);
            }
        }
        rows.finish_group(section, &category_id, true);
    }

    Ok(())
}

/// Keep a build's log and parsed results under the execution that produced them.
fn build_runs<R: CheckRows>(
    rows: &mut R,
    now_ms: i64,
    leaves: &[CheckLeaf<'_>],
    category_id: &str,
) -> Result<()> {
    let show_scope = leaves.windows(2).any(|pair| {
        pair[0].scope != pair[1].scope
            || pair[0]
                .check
                .context
                .as_ref()
                .map(|context| &context.definition_id)
                != pair[1]
                    .check
                    .context
                    .as_ref()
                    .map(|context| &context.definition_id)
    });
    for (index, leaf) in leaves.iter().enumerate() {
        let check = leaf.check;
        let id = format!("{category_id}:run:{}", R::source_key(check.id.as_bytes()));
        let mut title = format!("Run {}", index + 1);
        if show_scope {
            let name = check
                .context
                .as_ref()
                .map_or(&check.command, |context| &context.name);
            title.push_str(&format!(" · {}", name.replace(['\r', '\n'], " ")));
            if leaf.scope != *name {
                title.push_str(&format!(" · {}", leaf.scope.replace(['\r', '\n'], " ")));
            }
        }
        title.push_str(&format!(" · {}", leaf.status_label()));
        if let Some(elapsed) = leaf.elapsed_ms(now_ms) {
            title.push_str(&format!(" · {}", duration_label(elapsed)));
        }
        let diagnostics = match &check.result {
            Some(AdapterResult::Diagnostics(result)) => Some(result),
            _ => None,
        };
        if let Some(result) = diagnostics {
            for (severity, label) in [(Severity::Error, "error"), (Severity::Warning, "warning")] {
                let count = result
                    .diagnostics
                    .iter()
                    .filter(|item| item.severity == severity)
                    .count()
                    + result.truncated.get(&severity).copied().unwrap_or_default();
                if count > 0 {
                    let plural = if count == 1 { "" } else { "s" };
                    title.push_str(&format!(" · {count} {label}{plural}"));
                }
            }
        }
        rows.check_row(&id, &title, None)?;
        let section = rows.begin_group(2);
        rows.check_leaf(leaf, "Log")?;
        if let Some(result) = diagnostics {
            rows.check_diagnostics(&check.id, diagnostic_title(check), result, &id)?;
        }
        rows.finish_group(section, &id, true);
    }
    Ok(())
}

fn test_runs<R: CheckRows>(
    rows: &mut R,
    now_ms: i64,
    leaves: &[CheckLeaf<'_>],
    category_id: &str,
) -> Result<()> {
    let mut run_number = 0;
    for attempts in leaves.chunk_by(|left, right| left.check.id == right.check.id) {
        let check = attempts[0].check;
        let id = format!("{category_id}:run:{}", R::source_key(check.id.as_bytes()));
        let name = check
            .context
            .as_ref()
            .map_or(&check.command, |context| &context.name);
        let log = CheckLeaf {
            check,

            result: LeafResult::Command,
            group: attempts[0].group.clone(),
            scope: attempts[0].scope.clone(),
            name: None,
        };
        let mut title = if check.state == CheckState::Skipped {
            "Not started".into()
        } else {
            run_number += 1;
            format!("Run {run_number}")
        };
        title.push_str(&format!(
            " · {} · {}",
            name.replace(['\r', '\n'], " "),
            log.status_label()
        ));
        if let Some(elapsed) = log.elapsed_ms(now_ms) {
            title.push_str(&format!(" · {}", duration_label(elapsed)));
        }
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
        rows.check_row(&id, &title, None)?;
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
        rows.check_leaf(&log, "Log")?;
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
                let identity = serde_json::to_vec(&(&first.check.id, &item.id))?;
                let id = format!("{group}:item:{}", R::source_key(&identity));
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
        let title = if command_log {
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
                elapsed_ms: if command_log { None } else { elapsed },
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
