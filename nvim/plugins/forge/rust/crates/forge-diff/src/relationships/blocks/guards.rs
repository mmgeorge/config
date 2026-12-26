//! Align an unbraced guard with its expanded body inside a proven block move.
use crate::{LineComparison, StructuralChange, StructuralRow, matching::structural::moved_line};
use forge_syntax::syntax::ParsedSource;
use std::{collections::HashMap, ops::Range};

pub(super) struct Guard {
    pub(super) original: usize,
    pub(super) lines: Range<usize>,
}

fn parts(text: &str) -> Option<(&str, &str)> {
    let (condition, body) = text.strip_prefix("if (")?.split_once(") ")?;
    let key = condition
        .rsplit_once("===")
        .or_else(|| condition.rsplit_once("!=="))
        .map(|(_, rhs)| rhs.trim().rsplit('.').next().unwrap_or(rhs))
        .unwrap_or(condition);
    Some((key, body))
}

pub(super) fn match_expanded(
    old: &[&str],
    new: &[&str],
    start: usize,
    destination: usize,
) -> Vec<Guard> {
    let mut candidates = HashMap::new();
    for (index, &text) in old.iter().enumerate() {
        if let Some((key, body)) = parts(text)
            && body != "{"
        {
            candidates
                .entry(key)
                .and_modify(|entry| *entry = None)
                .or_insert(Some(index));
        }
    }
    let mut revised = HashMap::new();
    for (index, lines) in new.windows(3).enumerate() {
        if let Some((key, "{")) = parts(lines[0])
            && lines[2] == "}"
        {
            revised
                .entry(key)
                .and_modify(|entry| *entry = None)
                .or_insert(Some(index));
        }
    }
    let mut guards: Vec<_> = revised
        .into_iter()
        .filter_map(|(key, j)| {
            let i = candidates.get(key).copied()??;
            let line = destination + j?;
            Some(Guard {
                original: start + i,
                lines: line..line + 3,
            })
        })
        .collect();
    guards.sort_unstable_by_key(|g| g.original);
    guards
}

impl Guard {
    pub(super) fn compare(
        &self,
        before: &ParsedSource,
        after: &ParsedSource,
        remaining: &mut usize,
    ) -> Option<[LineComparison; 3]> {
        let old = before.source_row(self.original)?;
        let split = old.find(") ")? + 1;
        let line = self.lines.start;
        let header = after
            .source_row(line)?
            .trim_end()
            .strip_suffix('{')?
            .trim_end();
        let mut rows = [
            moved_line(
                before.source(),
                &old[..split],
                header,
                self.original,
                line,
                remaining,
            )?,
            moved_line(
                before.source(),
                &old[split..],
                after.source_row(line + 1)?,
                self.original,
                line + 1,
                remaining,
            )?,
            LineComparison {
                inline: Some(Vec::new()),
                ..Default::default()
            },
        ];
        for part in rows[1].inline.iter_mut().flatten() {
            part.old_column += split;
        }
        rows[1].counterpart = None;
        for row in &mut rows {
            row.structural = Some(StructuralRow {
                old: self.original..self.original + 1,
                new: self.lines.clone(),
                change: row
                    .structural
                    .as_ref()
                    .map_or(StructuralChange::Preserved, |unit| unit.change),
            });
        }
        Some(rows)
    }
}
