//! Refine spans on structurally established pairs without claiming other rows.
use super::rules;
use crate::{LineComparison, structural::Change};
use forge_syntax::syntax::normalized::{Kind, Unit};
use std::ops::Range;

/// Refine one-to-one syntax edits using the original separators. The syntax
/// tokens omit spaces. Only extend a span when deleting it reproduces the
/// other row exactly, without consuming any indentation.
pub(super) fn boundaries(
    before: &forge_syntax::syntax::ParsedSource,
    number: usize,
    old: &str,
    new: &str,
    removed: &mut [crate::InlineRemoval],
    added: &mut [Range<usize>],
) -> Option<()> {
    match (removed, added) {
        ([], [span]) => {
            *span = match super::literal::spacing_edit(old, new) {
                Some((removed, inserted)) if removed.is_empty() => inserted,
                _ => with_separator(new, old, span.clone())?,
            };
        }
        ([part], []) => {
            let start = part.old_column;
            let range = match super::literal::spacing_edit(old, new) {
                Some((removed, inserted)) if inserted.is_empty() => removed,
                _ => with_separator(old, new, start..start + part.text.len())?,
            };
            part.text = before.source().view(old.get(range.clone())?)?;
            part.old_column = range.start;
            part.column = range.start;
        }
        ([part], [prefix, replacement]) if prefix.end <= replacement.start => {
            // A new wrapper can precede a substitution that needs a space.
            let at = part.old_column;
            let anchor = at.checked_add(prefix.len())?;
            if prefix.start > at
                || replacement.start <= anchor
                || old.get(..prefix.start)? != new.get(..prefix.start)?
                || old.get(prefix.start..at)? != new.get(prefix.end..anchor)?
                || old.get(at + part.text.len()..)? != new.get(replacement.end..)?
                || !new.get(anchor..replacement.start)?.trim().is_empty()
            {
                return None;
            }
            part.column = anchor;
            replacement.start = anchor;
        }
        ([open, close], []) => {
            // In nested wrappers the first equal closer belongs to the
            // surviving inner call. Strike the opener's actual partner.
            let start = open.old_column;
            let (line, end) = before.delimiter_partner(number, start)?;
            if line != number
                || end <= close.old_column
                || old.get(end..end + close.text.len())? != close.text.as_str()
                || old.get(..start)? != new.get(..start)?
                || old.get(start + open.text.len()..end)?
                    != new.get(start..end.checked_sub(open.text.len())?)?
                || old.get(end + close.text.len()..)? != new.get(end - open.text.len()..)?
            {
                return None;
            }
            close.text = before
                .source()
                .view(old.get(end..end + close.text.len())?)?;
            close.column = end - open.text.len();
            close.old_column = end;
        }
        _ => return None,
    }
    Some(())
}

fn with_separator(long: &str, short: &str, range: Range<usize>) -> Option<Range<usize>> {
    let extra = long.len().checked_sub(short.len() + range.len())?;
    if extra == 0 {
        return None;
    }
    let indent = long.len() - long.trim_start().len();
    for start in [Some(range.start), range.start.checked_sub(extra)]
        .into_iter()
        .flatten()
    {
        let end = start + range.len() + extra;
        if start >= indent
            && long.get(..start) == short.get(..start)
            && long
                .get(end..)
                .is_some_and(|tail| Some(tail) == short.get(start..))
            && long.get(start..range.start)?.trim().is_empty()
            && long.get(range.end..end)?.trim().is_empty()
        {
            return Some(start..end);
        }
    }
    None
}

/// Spaces alone cannot anchor words inside a replacement phrase. Preserve
/// any unchanged words, punctuation, and the surrounding quote boundaries.
pub(in crate::matching) fn quoted_phrase(
    source: &forge_syntax::source::SourceVersion,
    old: &str,
    new: &str,
    removed: &mut Vec<crate::InlineRemoval>,
    added: &mut Vec<Range<usize>>,
) -> Option<Range<usize>> {
    if removed.len() < 2 || removed.len() != added.len() {
        return None;
    }
    let start = removed.first()?.old_column;
    let last = removed.last()?;
    let old_range = start..last.old_column + last.text.len();
    let new_range = added.first()?.start..added.last()?.end;
    let quote = old.get(..start)?.rfind(['"', '\''])?;
    let delimiter = old[quote..].chars().next()?;
    if old.get(..start)? != new.get(..new_range.start)?
        || !old.get(old_range.end..)?.starts_with(delimiter)
        || !new.get(new_range.end..)?.starts_with(delimiter)
    {
        return None;
    }
    let words = |text: &str| {
        text.chars()
            .all(|c| c.is_alphanumeric() || c.is_whitespace())
    };
    let deleted = old.get(old_range.clone())?;
    if !words(deleted) || !words(new.get(new_range.clone())?) {
        return None;
    }
    let mut end = (start, new_range.start);
    for (fragment, span) in removed.iter().zip(added.iter()) {
        if fragment.column != span.start
            || fragment.old_line != removed[0].old_line
            || !old.get(end.0..fragment.old_column)?.trim().is_empty()
            || !new.get(end.1..span.start)?.trim().is_empty()
            || !old
                .get(fragment.old_column..)?
                .starts_with(fragment.text.as_str())
        {
            return None;
        }
        end = (fragment.old_column + fragment.text.len(), span.end);
    }
    removed[0].text = source.view(deleted)?;
    removed.truncate(1);
    added.truncate(1);
    added[0] = new_range;
    Some(old_range)
}

/// Adding braces around an unchanged assignment preserves the complete statement.
pub(super) fn wrapped_assignment(original: &str, revised: &str, lines: &[Range<usize>]) -> bool {
    let Some(header) = revised[lines[0].clone()].trim_end().strip_suffix('{') else {
        return false;
    };
    let statement = revised[lines[1].clone()].trim();
    revised[lines[2].clone()].trim() == "}"
        && statement.contains(" = ")
        && original
            .trim()
            .strip_prefix(header.trim())
            .is_some_and(|body| body.trim() == statement)
}

/// A matching method tail alone cannot prove receiver identity. Require a
/// newly introduced local whose initializer derives from the old receiver.
pub(super) fn introduced_receiver(
    units: &[Unit],
    indexes: &[usize],
    source: &str,
    window: Range<usize>,
    receiver: &str,
    name: &str,
) -> bool {
    let first = indexes.partition_point(|&i| units[i].bytes.start < window.start);
    indexes[first..]
        .iter()
        .map(|&i| &units[i])
        .take_while(|unit| unit.bytes.start < window.end)
        .any(|unit| {
            unit.kind == Kind::Binding
                && unit.bytes.end <= window.end
                && unit
                    .subject
                    .as_ref()
                    .is_some_and(|subject| &source[subject.clone()] == name)
                && source[unit.bytes.clone()]
                    .split_once('=')
                    .is_some_and(|(_, value)| {
                        value
                            .trim_start()
                            .strip_prefix(receiver)
                            .is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
                    })
        })
}

pub(super) fn refine_row(
    row: &mut LineComparison,
    line: &str,
    derived: impl Fn(&str, &str) -> bool,
) {
    let Some(removed) = row.inline.as_mut() else {
        return;
    };
    let mut i = 0;
    while i < row.spans.len() {
        let range = row.spans[i].clone();
        let Some(value) = line.get(range.clone()) else {
            return;
        };
        let prior = removed.iter().position(|item| item.column == range.start);
        if let Some((prefix, key)) = rules::property_insert(line, &range) {
            row.spans[i] = key;
            if !prefix.is_empty() {
                row.spans.insert(i, prefix);
                i += 1;
            }
        } else if let Some(index) = prior {
            let old = removed[index].text.as_str();
            if old.ends_with(')')
                && let Some(tail) = value.strip_prefix(old)
                && rules::binary_extension(tail.trim_start())
            {
                row.spans[i].start += old.len();
                removed.remove(index);
                if removed.is_empty()
                    && let Some(unit) = &mut row.structural
                {
                    unit.change = Change::Insertion;
                }
            } else if let Some((callee, target, operator)) = extended_argument(old, value) {
                removed[index].text.truncate(callee);
                row.spans[i].end = range.start + target;
                row.spans
                    .insert(i + 1, range.start + operator..range.end - 1);
                i += 1;
            } else if let Some((literal, operator)) = rules::extended_literal(old, value) {
                row.spans[i].end = range.start + literal;
                row.spans.insert(i + 1, range.start + operator..range.end);
                i += 1;
            } else if let Some((name, suffix)) = value.split_once('.')
                && suffix.contains('(')
                && let Some(receiver) = old
                    .strip_suffix(suffix)
                    .and_then(|text| text.strip_suffix('.'))
                && derived(receiver, name)
            {
                let length = receiver.len();
                removed[index].text.truncate(length);
                row.spans[i].end = range.start + name.len();
            }
        } else if rules::binary_extension(value)
            && line[..range.start].ends_with(' ')
            && (i == 0 || row.spans[i - 1].end < range.start - 1)
        {
            row.spans[i].start -= 1;
        }
        i += 1;
    }
}

/// Locate a retained argument when a new callee takes an extended expression.
fn extended_argument(old: &str, new: &str) -> Option<(usize, usize, usize)> {
    let (name, argument) = old.strip_suffix(')')?.split_once('(')?;
    let (target, expression) = new.strip_suffix(')')?.split_once('(')?;
    if !rules::identifier(name)
        || !target.split('.').all(rules::identifier)
        || argument.is_empty()
        || argument.contains(['(', ')', ','])
    {
        return None;
    }
    let tail = expression.strip_prefix(argument)?;
    rules::binary_extension(tail.trim_start()).then_some((
        name.len(),
        target.len(),
        target.len() + 1 + argument.len(),
    ))
}

#[cfg(test)]
mod tests {
    use crate::matching::structural::moved_line;
    use forge_syntax::source::{Representation, SourceVersion};

    #[test]
    fn only_whitespace_between_replaced_words_joins_a_phrase() {
        let original = "  label: \"Select red apples\",";
        let revised = "    label: \"Select green pears\",";
        let source = SourceVersion::new(original.as_bytes().to_vec(), Representation::Raw).unwrap();
        let row = moved_line(&source, source.text(), revised, 1, 3, &mut 32).unwrap();
        let removed = row.inline.unwrap();
        assert_eq!(removed.len(), 1);
        assert_eq!(removed[0].text, "red apples");
        assert_eq!(removed[0].old_column, original.find("red").unwrap());
        assert_eq!(removed[0].column, revised.find("green").unwrap());
        assert_eq!(row.spans.len(), 1);
        assert_eq!(&revised[row.spans[0].clone()], "green pears");

        let original = "label: \"Select red ripe apples\",";
        let revised = "label: \"Select green ripe pears\",";
        let source = SourceVersion::new(original.as_bytes().to_vec(), Representation::Raw).unwrap();
        let row = moved_line(&source, source.text(), revised, 1, 3, &mut 32).unwrap();
        assert_eq!(row.spans.len(), 2);
    }
}
