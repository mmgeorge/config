use super::ArtifactReport;
use crate::design::DeclarationDesign;
use crate::design_document::DesignWalkthroughComment;
use crate::error::Result;
use forge_syntax::syntax::DeclarationOverview;
use serde_json::value::RawValue;
use std::collections::{BTreeSet, HashMap, HashSet};

/// Keep each entry's source position even when objects span lines or share a line.
pub(super) fn parse(
    text: &str,
    report: &mut ArtifactReport<'_>,
) -> Vec<(usize, DesignWalkthroughComment)> {
    if text.trim().is_empty() {
        return Vec::new();
    }
    let entries = match serde_json::from_str::<Vec<&RawValue>>(text) {
        Ok(entries) => entries,
        Err(error) => {
            walkthrough_json_error(report, &error, 1, 0);
            return Vec::new();
        }
    };
    let (mut offset, mut line, mut column) = (0, 1, 0);
    let mut comments = Vec::new();
    for entry in entries {
        let entry = entry.get();
        let start = entry.as_ptr() as usize - text.as_ptr() as usize;
        let preceding = &text[offset..start];
        line += preceding.bytes().filter(|byte| *byte == b'\n').count();
        column = preceding
            .rsplit_once('\n')
            .map_or(column + preceding.len(), |(_, tail)| tail.len());
        offset = start;
        if !entry.starts_with('{') {
            report.syntax(line, "", "walkthrough entry must be a JSON object".into());
            continue;
        }
        match serde_json::from_str(entry) {
            Ok(comment) => comments.push((line, comment)),
            Err(error) => walkthrough_json_error(report, &error, line, column),
        }
    }
    comments
}

fn walkthrough_json_error(
    report: &mut ArtifactReport<'_>,
    error: &serde_json::Error,
    first_line: usize,
    first_column: usize,
) {
    let line = first_line + error.line().saturating_sub(1);
    let column = error.column() + if error.line() <= 1 { first_column } else { 0 };
    let message = error.to_string();
    let location = format!(" at line {} column {}", error.line(), error.column());
    let message = message.strip_suffix(&location).unwrap_or(&message);
    report.syntax(
        line,
        "",
        format!("invalid walkthrough JSON at line {line} column {column}: {message}"),
    );
    report.diagnostic.last_mut().unwrap().column =
        u32::try_from(column.saturating_sub(1)).unwrap_or(u32::MAX);
}

/// Resolve the walkthrough entries in their authored order against the reviewed files.
pub(super) fn validate(
    design: &DeclarationDesign,
    entries: Vec<(usize, DesignWalkthroughComment)>,
    report: &mut ArtifactReport<'_>,
) -> Result<Vec<DesignWalkthroughComment>> {
    if entries.is_empty() {
        return Ok(Vec::new());
    }
    let parsed = design.parsed()?;
    let changed: HashSet<_> = design
        .changed_paths()
        .into_iter()
        .map(|path| design.moved.get(&path).cloned().unwrap_or(path))
        .collect();
    let mut symbols_by_path = HashMap::new();
    let mut anchors = HashSet::new();
    let mut comments = Vec::new();
    for (line, mut entry) in entries {
        crate::resolution_deadline::ResolutionDeadline::check()?;
        if entry
            .title
            .as_deref()
            .is_some_and(|title| title.contains('\0'))
        {
            report.content(line, &entry.path, "title must contain no NUL bytes".into());
        }
        if entry.comment.trim().is_empty() || entry.comment.contains('\0') {
            report.content(
                line,
                &entry.path,
                "comment must contain text and no NUL bytes".into(),
            );
        }
        if !changed.contains(&entry.path) {
            report.content(
                line,
                &entry.path,
                "path must identify a changed file at its review path".into(),
            );
            continue;
        }
        let symbols = symbols_by_path.entry(entry.path.clone()).or_insert_with(|| {
            let source = if design.proposed_source.contains_key(&entry.path) {
                parsed.proposed.get(&entry.path).map(String::as_str)
            } else {
                design
                    .baseline
                    .get(&entry.path)
                    .map(|file| file.text.as_str())
            };
            source
                .and_then(|source| DeclarationOverview::review_symbols(&entry.path, source))
                .unwrap_or_default()
        });
        let Some(symbol) =
            forge_syntax::syntax::resolve_symbol(symbols, &entry.symbol, |symbol| &symbol.name)
        else {
            let candidates = symbols
                .iter()
                .map(|symbol| symbol.name.as_str())
                .collect::<BTreeSet<_>>()
                .into_iter()
                .collect::<Vec<_>>()
                .join(", ");
            let candidates = if candidates.is_empty() {
                "(none)"
            } else {
                &candidates
            };
            report.content(
                line,
                &entry.symbol,
                format!(
                    "unknown or ambiguous symbol in {}. Valid symbols: {candidates}",
                    entry.path
                ),
            );
            continue;
        };
        entry.symbol.clone_from(&symbol.name);
        if !anchors.insert((entry.path.clone(), entry.symbol.clone())) {
            report.content(line, &entry.path, "duplicate walkthrough anchor".into());
        }
        comments.push(entry);
    }
    Ok(comments)
}
