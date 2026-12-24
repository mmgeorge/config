use super::{CheckCategory, CheckConfig, CheckDefinition, CheckScope, CheckSelection};
use crate::error::{Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
/// Describes a proposed command without recording it as an executed check.
pub struct CheckPreview {
    /// Saved definition identity used to correlate preview and execution.
    pub id: String,
    /// Execution stage shown before the command.
    pub category: CheckCategory,
    /// Concrete command, or the template when implementation is still required.
    pub command: String,
    /// Requested coverage policy.
    pub scope: CheckScope,
    /// Selection reason or the unresolved prerequisite.
    pub reason: String,
    /// Whether required input values or plan context are still unavailable.
    pub pending: bool,
    /// Whether the proposed change set selects this definition.
    pub selected: bool,
}

/// Supply planned test coverage without coupling selection to a plan document.
pub struct PlannedTests<'a> {
    /// Checks selected for full-suite execution.
    pub whole_suites: std::collections::BTreeSet<&'a str>,
    /// Whether any test remains to execute.
    pub present: bool,
    /// Whether the document contains any test files, including removals.
    pub has_files: bool,
}

/// Preview validated explicit selectors without constructing a check adapter.
pub fn explicit(
    definitions: &[crate::explicit::Definition],
    invocations: &[crate::explicit::Invocation],
) -> Result<Vec<CheckPreview>> {
    invocations
        .iter()
        .map(|invocation| {
            let definition = definitions
                .iter()
                .find(|definition| definition.name() == invocation.check)
                .ok_or_else(|| {
                    crate::error::rejected!("unknown planned check: {}", invocation.check)
                })?;
            Ok(CheckPreview {
                id: invocation.check.clone(),
                category: definition.category(),
                command: definition.template(invocation)?,
                scope: CheckScope::All,
                reason: serde_json::to_string(&invocation.select)?,
                pending: false,
                selected: true,
            })
        })
        .collect()
}

/// Preview the checks and prerequisites selected by an older saved plan.
pub fn planned(
    config: &CheckConfig,
    files: &[String],
    mut included: Vec<String>,
    plan: &PlannedTests<'_>,
) -> Result<Vec<CheckPreview>> {
    included.extend(config.definitions.iter().filter(|check| {
        check.enabled && check.category == CheckCategory::Test
            && (planned_suite(check, plan) || plan.present)
    }).map(|check| check.id.clone()));
    let mut previews = previews(config, &included)?;
    let selection = selections(config, files, &previews)?;
    let edits = config.definitions.iter().zip(&previews)
        .filter(|(definition, preview)| {
            preview.selected && definition.runner.command().is_some_and(|command| command.edits_sources)
        })
        .map(|(definition, _)| definition.id.as_str())
        .collect();
    let order = config.order_edits_first(edits)?;
    for (definition, preview) in config.definitions.iter().zip(&mut previews) {
        if definition.category == CheckCategory::Test {
            describe_test_preview(preview, definition, plan);
        } else if preview.selected {
            if selection.get(&definition.id).is_some_and(CheckSelection::no_changed_paths) {
                preview.selected = false;
                preview.reason = "No matching changes".into();
            } else if definition.runner.command().is_some_and(|command| command.inputs.is_some()) {
                preview.pending = true;
                preview.reason = "Command inputs will be resolved during Check".into();
            }
        }
    }
    let mut rows = previews.into_iter().map(Some).collect::<Vec<_>>();
    Ok(order.into_iter().map(|index| rows[index].take().expect("check appears once")).collect())
}

fn previews(config: &CheckConfig, included: &[String]) -> Result<Vec<CheckPreview>> {
    let indices: BTreeMap<_, _> = config.definitions.iter().enumerate()
        .map(|(index, check)| (check.id.as_str(), index)).collect();
    for id in included {
        let index = indices.get(id.as_str()).ok_or_else(|| crate::error::rejected!("unknown check id"))?;
        ensure!(
            config.definitions[*index].enabled,
            "selected check is disabled; re-enable it in /checks"
        );
    }
    let mut rows: Vec<_> = config.definitions.iter().map(|check| CheckPreview {
        id: check.id.clone(),
        category: check.category,
        command: check.runner.display(),
        scope: check.scope,
        reason: if !check.enabled {
            "Disabled for this task"
        } else if included.contains(&check.id) {
            "Explicitly requested"
        } else {
            "Not requested"
        }.into(),
        pending: false,
        selected: included.contains(&check.id),
    }).collect();
    loop {
        let mut added = false;
        for (index, check) in config.definitions.iter().enumerate() {
            if !rows[index].selected {
                continue;
            }
            for dependency in &check.depends_on {
                let index = indices.get(dependency.as_str())
                    .ok_or_else(|| crate::error::rejected!("missing prerequisite {dependency}"))?;
                let row = &mut rows[*index];
                if !row.selected {
                    row.selected = true;
                    row.reason = format!("Required by {}", check.name);
                    added = true;
                }
            }
        }
        if !added {
            return Ok(rows);
        }
    }
}

fn selections(
    config: &CheckConfig,
    files: &[String],
    previews: &[CheckPreview],
) -> Result<BTreeMap<String, CheckSelection>> {
    let ids: Vec<_> = previews.iter().filter(|row| row.selected).map(|row| row.id.clone()).collect();
    if ids.is_empty() {
        return Ok(BTreeMap::new());
    }
    let request = crate::RunRequest::Selected(crate::SelectedChecks { ids, ..Default::default() });
    request.selections(config, Some(files))
}

fn describe_test_preview(preview: &mut CheckPreview, check: &CheckDefinition, plan: &PlannedTests<'_>) {
    let whole = planned_suite(check, plan);
    preview.pending = preview.selected && plan.present && !whole;
    preview.reason = if !check.enabled {
        "Disabled for this plan"
    } else if whole {
        "Reviewer requested the whole test suite"
    } else if !plan.present && preview.selected {
        return;
    } else if !plan.has_files {
        "No test execution requested by this plan"
    } else if !plan.present {
        "No test execution requested; removed tests will be verified absent during Check"
    } else {
        "Planned test locations will be resolved during Check"
    }.into();
}

fn planned_suite(check: &CheckDefinition, plan: &PlannedTests<'_>) -> bool {
    plan.whole_suites.contains(check.id.as_str())
}
