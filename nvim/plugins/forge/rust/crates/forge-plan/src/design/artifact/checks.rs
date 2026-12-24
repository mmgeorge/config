use super::ArtifactReport;
use crate::design_document::DesignDocument;
use crate::error::Result;
use std::collections::BTreeSet;

/// Read the authored checks in order and derive the selected definitions.
pub(super) fn read(
    text: &str,
    config: &forge_checks::CheckConfig,
    explicit: Option<&[forge_checks::explicit::Definition]>,
    document: &mut DesignDocument,
    report: &mut ArtifactReport<'_>,
) {
    let Some(definitions) = explicit else {
        document.checks = parse_check_ids(text, config, report);
        return;
    };
    document.check_invocations = parse_invocations(text, definitions, report);
    let mut seen = BTreeSet::new();
    document.checks = document
        .check_invocations
        .iter()
        .map(|invocation| invocation.check.as_str())
        .filter(|&name| seen.insert(name))
        .map(str::to_owned)
        .collect();
}

/// Render explicit check invocations without changing their order.
pub(super) fn render(document: &DesignDocument) -> Result<String> {
    if !document.check_invocations.is_empty() {
        let mut text = String::new();
        for invocation in &document.check_invocations {
            text.push_str(&serde_json::to_string(invocation)?);
            text.push('\n');
        }
        return Ok(text);
    }
    Ok(document.checks.iter().map(|id| format!("{id}\n")).collect())
}

/// Validate explicit invocations in authored order.
fn parse_invocations(
    text: &str,
    definitions: &[forge_checks::explicit::Definition],
    report: &mut ArtifactReport<'_>,
) -> Vec<forge_checks::explicit::Invocation> {
    use forge_checks::explicit::{Invocation, Operation};
    let mut invocations = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() {
            continue;
        }
        let invocation: Invocation = match serde_json::from_str(line) {
            Ok(invocation) => invocation,
            Err(error) => {
                report.syntax(
                    index + 1,
                    line,
                    format!("expected one check invocation JSON object per line: {error}"),
                );
                continue;
            }
        };
        let result = definitions
            .iter()
            .find(|definition| definition.name() == invocation.check)
            .ok_or_else(|| crate::error::rejected!("unknown check: {}", invocation.check))
            .and_then(|definition| {
                crate::error::ensure!(
                    invocation.operation != Operation::Fix,
                    "fix is not a verification operation"
                );
                definition
                    .validate_invocation(&invocation)
                    .map_err(Into::into)
            });
        if let Err(error) = result {
            report.check(index + 1, line, format!("{error:#}"));
        } else {
            invocations.push(invocation);
        }
    }
    invocations
}

/// Read the selected IDs and append their transitive prerequisites in order.
pub(super) fn parse_check_ids(
    text: &str,
    config: &forge_checks::CheckConfig,
    report: &mut ArtifactReport<'_>,
) -> Vec<String> {
    let mut listed: Vec<(usize, String)> = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let number = index + 1;
        let id = line.trim();
        let id = id.strip_prefix("- ").map_or(id, str::trim);
        if id.is_empty() {
            continue;
        }
        if id.contains(char::is_whitespace) || id.starts_with('[') {
            report.syntax(
                number,
                id,
                "list one check ID per line, such as `unit`".into(),
            );
            continue;
        }
        if listed.iter().any(|(_, listed)| listed == id) {
            report.syntax(number, id, "the check is listed twice".into());
            continue;
        }
        listed.push((number, id.to_owned()));
    }
    let mut selected = listed.iter().map(|(_, id)| id.clone()).collect::<Vec<_>>();
    let definition = |id: &str| {
        config
            .definitions
            .iter()
            .find(|definition| definition.id == id)
    };
    for (number, id) in &listed {
        match definition(id) {
            None => report.check(
                *number,
                id,
                format!(
                    "no configured check has this ID; configured checks are {}",
                    config
                        .definitions
                        .iter()
                        .filter(|definition| definition.enabled)
                        .map(|definition| definition.id.as_str())
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            ),
            Some(definition) if !definition.enabled => report.check(
                *number,
                id,
                "the check is disabled in the check configuration".into(),
            ),
            Some(_) => {}
        }
    }
    // Follow prerequisites transitively; an index walk visits each appended ID once.
    let mut position = 0;
    while position < selected.len() {
        if let Some(definition) = definition(&selected[position]) {
            for prerequisite in &definition.depends_on {
                if !selected.contains(prerequisite) {
                    selected.push(prerequisite.clone());
                }
            }
        }
        position += 1;
    }
    selected
}
