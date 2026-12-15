use super::{CheckCategory, CheckConfig, CheckScope, CheckSelection};
use crate::error::Result;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, path::Path};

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

/// Include test definitions for requested suites or remaining planned cases.
pub fn planned(
    workspace: &Path,
    config: &CheckConfig,
    files: &[String],
    mut included: Vec<String>,
    planned: &PlannedTests<'_>,
) -> Result<Vec<CheckPreview>> {
    for check in &config.definitions {
        if check.enabled
            && check.category == CheckCategory::Test
            && (planned.whole_suites.contains(check.id.as_str()) || planned.present)
            && !included.contains(&check.id)
        {
            included.push(check.id.clone());
        }
    }
    resolve(workspace, config, files, &included, Some(planned))
}

/// Builds a read-only preview from task inputs without creating run history or output files.
fn resolve(
    workspace: &Path,
    config: &CheckConfig,
    files: &[String],
    included: &[String],
    plan: Option<&PlannedTests<'_>>,
) -> Result<Vec<CheckPreview>> {
    let request = crate::RunRequest::Selected(crate::SelectedChecks {
        include: included.to_vec(),
        ..Default::default()
    });
    let inventory = super::ChangeInventory::Known(files.to_vec());
    let applicability =
        super::applicability::resolve_selection(&request, config, &inventory, plan.is_none())?;
    let request = crate::RunRequest::Selected(crate::SelectedChecks {
        ids: applicability
            .iter()
            .filter(|item| item.selected)
            .map(|item| item.id.clone())
            .collect(),
        ..Default::default()
    });
    let selection = if request.ids.is_empty() {
        BTreeMap::new()
    } else {
        request.selections(config, &inventory)?
    };
    let mut result = Vec::new();
    let preparing = config
        .definitions
        .iter()
        .filter(|definition| {
            request.ids.contains(&definition.id)
                && definition
                    .runner
                    .command()
                    .is_some_and(|operation| operation.prepare)
        })
        .map(|definition| definition.id.clone())
        .collect();
    for index in config.order_preparing(&preparing)? {
        let definition = &config.definitions[index];
        let applicable = &applicability[index];
        let scope = selection
            .get(&definition.id)
            .cloned()
            .unwrap_or(CheckSelection::All);
        let operation = definition.runner.command();
        let mut preview = CheckPreview {
            id: definition.id.clone(),
            category: definition.category,
            command: definition.runner.display(),
            scope: definition.scope,
            reason: applicable.reason.clone(),
            pending: false,
            selected: applicable.selected,
        };
        if let Some(plan) = plan
            && definition.category == CheckCategory::Test
        {
            let whole = plan.whole_suites.contains(definition.id.as_str());
            let present = plan.present;
            preview.selected = applicable.selected;
            preview.pending = preview.selected && present && !whole;
            preview.reason = if !definition.enabled {
                "Disabled for this plan"
            } else if whole {
                "Reviewer requested the whole test suite"
            } else if !present && applicable.selected {
                &applicable.reason
            } else if !plan.has_files {
                "No test execution requested by this plan"
            } else if !present {
                "No test execution requested; removed tests will be verified absent during Check"
            } else {
                "Planned test ownership will be resolved during Check"
            }
            .into();
            result.push(preview);
            continue;
        }
        if applicable.selected && scope.default_empty() {
            preview.selected = false;
            preview.reason = "No matching changes".into();
        } else if plan.is_some() {
            if applicable.selected && operation.is_some_and(|command| command.inputs.is_some()) {
                preview.pending = true;
                preview.reason = "Command inputs will be resolved during Check".into();
            }
        } else if applicable.selected
            && let Some(operation) = operation
        {
            match super::invocation::resolve(
                workspace,
                &definition.directory,
                operation,
                &scope,
                &applicable.matched_files,
            ) {
                Ok(invocations) => {
                    for invocation in invocations {
                        let mut item = preview.clone();
                        if operation.args.is_some() {
                            item.command = invocation.display();
                        }
                        if !invocation.files.is_empty() {
                            item.reason = if included.contains(&definition.id)
                                || applicable.reason.starts_with("Required by")
                            {
                                format!(
                                    "{}. Inputs: {}",
                                    applicable.reason,
                                    invocation.files.join(", ")
                                )
                            } else {
                                format!("Changed: {}", invocation.files.join(", "))
                            };
                        }
                        result.push(item);
                    }
                    continue;
                }
                Err(error) => {
                    preview.pending = true;
                    preview.reason = format!("Pending validation: {error:#}");
                }
            }
        }
        result.push(preview);
    }
    Ok(result)
}
