//! Preserve expression text that leaves a matched row for a new local binding.
use crate::comparison::{
    ComparisonError, Relationship,
    state::{ComparisonContext, ComparisonState},
};
use crate::intraline::{IntralinePolicy, LineComparison};
use crate::structural::{Change, StructuralRow};
use forge_syntax::{
    profile::Outcome,
    source::SourceSide::{New, Old},
    syntax::{
        ParsedSource,
        normalized::{Kind, Role, Unit},
    },
};
use std::{
    collections::{BTreeMap, HashMap, HashSet},
    ops::Range,
};

pub(super) mod retained;

type BindingKey<'a> = (Option<usize>, &'a str);

#[derive(Clone, Copy)]
struct Position {
    hunk: usize,
    index: usize,
    line: usize,
}

struct Binding {
    position: Position,
    initializer: Range<usize>,
    line_start: usize,
    indent: usize,
}

struct Transfer {
    usage: Position,
    original: Range<usize>,
    destination: Range<usize>,
    old_line: usize,
    separator: usize,
}

/// Refine paired rows before publishing rename variants. Keep raw edits intact.
pub(super) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    let [left, right] = &state.affected.units;
    if left.is_empty() || right.is_empty() {
        return Ok(());
    }
    let phase = context
        .budget
        .profile()
        .measure("structural.expression_transfers");
    let mut bindings = HashMap::new();
    let mut transfers = BTreeMap::new();
    let mut count = 0;
    let policy = IntralinePolicy::default();
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        if hunk.new_lines.len() > policy.line_pairs || hunk.new_bytes.len() > policy.input_bytes {
            continue;
        }
        let decision = &mut state.decisions.hunks[index];
        if decision.structural.is_none() && !hunk.old_lines.is_empty() {
            continue;
        }
        for (offset, line) in hunk.new_lines.clone().enumerate() {
            context.check()?;
            let position = Position {
                hunk: index,
                index: hunk.old_lines.len() + offset,
                line,
            };
            let Some(text) = after.source_row(line) else {
                continue;
            };
            let start = byte_offset(after, text);
            let row = decision
                .structural
                .as_mut()
                .map(|rows| &mut rows[position.index]);
            let Some(row) = row.filter(|row| row.inline.is_some() || row.counterpart.is_some())
            else {
                if let Some((key, binding)) = binding(right, text, start, position) {
                    bindings
                        .entry(key)
                        .and_modify(|previous| *previous = None)
                        .or_insert(Some(binding));
                }
                continue;
            };
            let Some(removed) = row.inline.as_ref().and_then(|parts| parts.first()) else {
                continue;
            };
            let Some(old_line) = removed.old_line.or(row.counterpart) else {
                continue;
            };
            let Some(old) = before.source_row(old_line) else {
                continue;
            };
            if let Some(column) = reordered_sum(left, right, before, after, old, text) {
                row.spans.clear();
                row.spans.push(column);
                row.inline = Some(Vec::new());
                if let Some(unit) = &mut row.structural {
                    unit.change = Change::Insertion
                }
                count += 1;
                continue;
            }
            let Some((name, separator)) = replacement_name(row, text) else {
                continue;
            };
            let offset = byte_offset(after, name);
            let Some(usage) = node(right, offset..offset + name.len(), Kind::Identifier) else {
                continue;
            };
            let key = (scope(right, usage), name);
            let Some(Some(binding)) = bindings.get(&key) else {
                continue;
            };
            let value = removed.text.as_str()[separator..].trim_start();
            let end = byte_offset(before, old) + removed.old_column + removed.text.len();
            let Some(start) = end.checked_sub(value.len()) else {
                continue;
            };
            let original = start..end;
            if value.is_empty() || before.source().text().get(original.clone()) != Some(value) {
                continue;
            }
            let Some(destination) =
                transferred(left, right, after, original.clone(), binding, value)
            else {
                continue;
            };
            let transfer = Transfer {
                usage: position,
                original,
                destination,
                old_line,
                separator,
            };
            transfers
                .entry(binding.position.line)
                .and_modify(|previous| *previous = None)
                .or_insert(Some((key, transfer)));
        }
    }
    for (key, transfer) in transfers.into_values().flatten() {
        context.check()?;
        let Some(Some(binding)) = bindings.get(&key) else {
            continue;
        };
        publish(context, state, binding, transfer);
        count += 1;
    }
    phase.finish(Outcome::Completed, count, 0);
    Ok(())
}

/// Keep the declaration's new prefix and the use site's replacement independently actionable.
fn publish(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
    binding: &Binding,
    transfer: Transfer,
) {
    let position = binding.position;
    let declaration = &mut state.decisions.hunks[position.hunk];
    let hunk = &state.raw.hunks()[position.hunk];
    let rows = declaration.structural.get_or_insert_with(|| {
        vec![LineComparison::default(); hunk.old_lines.len() + hunk.new_lines.len()]
    });
    let row = &mut rows[position.index];
    row.whole_line_change = false;
    row.inline = Some(Vec::new());
    row.structural = Some(StructuralRow {
        old: transfer.old_line..transfer.old_line + 1,
        new: position.line..position.line + 1,
        change: Change::Insertion,
    });
    row.spans.clear();
    row.spans
        .push(binding.indent..transfer.destination.start - binding.line_start);

    let usage = &mut state.decisions.hunks[transfer.usage.hunk];
    let rows = usage
        .structural
        .as_mut()
        .expect("only paired syntax rows propose transfers");
    let row = &mut rows[transfer.usage.index];
    let removed = row
        .inline
        .as_mut()
        .expect("a transfer replaces one inline removal");
    if transfer.separator > 0 {
        removed[0].text.truncate(transfer.separator);
    } else {
        removed.clear();
        if let Some(unit) = &mut row.structural {
            unit.change = Change::Insertion
        }
    }
    state.relationships.push(Relationship::Move(
        context.location(Old, transfer.original),
        context.location(New, transfer.destination),
    ));
}

/// Get the absolute position of a borrowed source row.
fn byte_offset(source: &ParsedSource, line: &str) -> usize {
    line.as_ptr().addr() - source.source().text().as_ptr().addr()
}

/// Locate a complete captured unit, including nested expressions at the same offset.
fn node(units: &[Unit], range: Range<usize>, kind: Kind) -> Option<usize> {
    let first = units.partition_point(|unit| unit.bytes.start < range.start);
    (first..units.len())
        .take_while(|&i| units[i].bytes.start == range.start)
        .find(|&i| units[i].bytes == range && units[i].kind == kind)
}

/// Keep declarations and references in the same lexical body.
fn scope(units: &[Unit], index: usize) -> Option<usize> {
    let mut parent = units[index].parent;
    while let Some(i) = parent {
        let unit = &units[i];
        if unit.role == Role::Body
            || matches!(unit.kind, Kind::Function | Kind::Control | Kind::Type)
        {
            return Some(i);
        }
        parent = unit.parent;
    }
    None
}

/// Index only stand-alone bindings whose initializer ends on this row.
fn binding<'a>(
    units: &[Unit],
    text: &'a str,
    start: usize,
    position: Position,
) -> Option<(BindingKey<'a>, Binding)> {
    let end = start + text.trim_end().len();
    let first = units.partition_point(|unit| unit.bytes.start < start);
    let index = (first..units.len())
        .take_while(|&i| units[i].bytes.start < end)
        .find(|&i| units[i].kind == Kind::Binding && units[i].bytes.end == end)?;
    let unit = &units[index];
    let name = unit.subject.as_ref()?;
    let name = text.get(name.start.checked_sub(start)?..name.end.checked_sub(start)?)?;
    let value = units[index + 1..unit.subtree_end]
        .iter()
        .find(|child| child.parent == Some(index) && child.role == Role::Value)?;
    let binding = Binding {
        position,
        initializer: value.bytes.clone(),
        line_start: start,
        indent: text.len() - text.trim_start().len(),
    };
    Some(((scope(units, index), name), binding))
}

/// Match the explicit replacement or the retained key of a shorthand field.
fn replacement_name<'a>(row: &LineComparison, text: &'a str) -> Option<(&'a str, usize)> {
    let [removed] = row.inline.as_deref()? else {
        return None;
    };
    match row.spans.as_slice() {
        [span] if span.start == removed.column => Some((text.get(span.clone())?, 0)),
        [] if removed.text.as_str().starts_with(':') => {
            let prefix = text.get(..removed.column)?;
            Some((
                prefix
                    .rsplit(|c: char| !c.is_alphanumeric() && c != '_')
                    .next()?,
                1,
            ))
        }
        _ => None,
    }
}

/// Require an identical call or expression at the end of the new initializer.
fn transferred(
    left: &[Unit],
    right: &[Unit],
    after: &ParsedSource,
    original: Range<usize>,
    binding: &Binding,
    value: &str,
) -> Option<Range<usize>> {
    let end = binding.initializer.end;
    let start = end.checked_sub(value.len())?;
    if start < binding.initializer.start || after.source().text().get(start..end)? != value {
        return None;
    }
    for kind in [Kind::Expression, Kind::Call] {
        if node(left, original.clone(), kind).is_some() && node(right, start..end, kind).is_some() {
            return Some(start..end);
        }
    }
    None
}

/// Preserve reordered signed terms when exactly one new term joins an existing sum.
fn reordered_sum(
    left: &[Unit],
    right: &[Unit],
    before: &ParsedSource,
    after: &ParsedSource,
    old: &str,
    new: &str,
) -> Option<Range<usize>> {
    if new.len() <= old.len() || !old.contains('+') {
        return None;
    }
    let (prefix, original) = sum_terms(left, before, old)?;
    let (head, revised) = sum_terms(right, after, new)?;
    if head != prefix || revised.len() != original.len() + 1 {
        return None;
    }
    let mut remaining: HashSet<_> = original.iter().copied().collect();
    if remaining.len() != original.len() {
        return None;
    }
    let mut addition = None;
    let mut retained = original.iter();
    let mut inverted = false;
    let mut column = head.len();
    for term in revised {
        if remaining.remove(term) {
            inverted |= retained.next() != Some(&term);
        } else if addition.replace(column..column + term.len()).is_some()
            || original.contains(&term)
        {
            return None;
        }
        column += term.len();
    }
    if inverted && remaining.is_empty() {
        addition
    } else {
        None
    }
}

/// Read simple operands from a complete returned expression, retaining each operator.
fn sum_terms<'a>(
    units: &[Unit],
    source: &ParsedSource,
    line: &'a str,
) -> Option<(&'a str, Vec<&'a str>)> {
    let start = byte_offset(source, line);
    let end = start + line.len();
    let first = units.partition_point(|unit| unit.bytes.start < start);
    let index = (first..units.len())
        .take_while(|&i| units[i].bytes.start < end)
        .find(|&i| units[i].kind == Kind::Return && units[i].bytes.end == end)?;
    let mut operands = units
        .get(index + 1..units[index].subtree_end)?
        .iter()
        .filter(|unit| unit.kind == Kind::Identifier);
    let mut previous = operands.next()?.bytes.end.checked_sub(start)?;
    let head = line.get(..previous)?;
    let mut terms = Vec::new();
    for operand in operands {
        // A qualified name and its components may all be identifiers.
        // Overlapping ranges are not independent operands of a flat sum.
        let operator = line.get(previous..operand.bytes.start.checked_sub(start)?)?;
        if !matches!(operator.trim(), "+" | "-") {
            return None;
        }
        let next = operand.bytes.end.checked_sub(start)?;
        terms.push(line.get(previous..next)?);
        previous = next;
    }
    (previous == line.len()).then_some((head, terms))
}
