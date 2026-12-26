use super::ArtifactReport;
use crate::design_document::DesignDocument;
use crate::error::Result;
use std::collections::BTreeSet;

/// Read the authored checks in order and derive the selected definitions.
pub(super) fn read(
    text: &str,
    definitions: &[forge_checks::explicit::Definition],
    document: &mut DesignDocument,
    report: &mut ArtifactReport<'_>,
) {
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
    let mut text = String::new();
    for invocation in &document.check_invocations {
        text.push_str(&serde_json::to_string(invocation)?);
        text.push('\n');
    }
    Ok(text)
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
