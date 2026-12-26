//! Recognize a loop over a local collection converted to a map callback.
//! Require the same binding and the same terminal operation on its result.
use super::Endpoint;
use forge_syntax::syntax::ParsedSource;

pub(super) fn identity<'a>(
    source: &'a ParsedSource,
    line: usize,
    close: usize,
    old: bool,
) -> Option<(&'a str, &'a str)> {
    let head = source.source_row(line)?.trim();
    if old {
        let (_, name) = head
            .strip_prefix("for (")?
            .strip_suffix(") {")?
            .split_once(" of ")?;
        let declaration = source
            .source_row(line.checked_sub(1)?)?
            .trim()
            .strip_prefix("const ")?;
        let value = declaration.strip_prefix(name)?.strip_prefix(" = ")?;
        let call = value.rfind('(')?;
        Some((name, &value[value[..call].rfind('.')?..]))
    } else {
        let (name, value) = head.strip_prefix("const ")?.split_once(" = ")?;
        if !value.contains(".map(") || !value.ends_with("=> {") {
            return None;
        }
        let tail = source
            .source_row(close + 1)?
            .trim()
            .strip_prefix("return ")?
            .strip_prefix(name)?;
        tail.starts_with('.').then_some((name, tail))
    }
}

pub(super) fn converted(
    before: &ParsedSource,
    after: &ParsedSource,
    a: Endpoint,
    b: Endpoint,
) -> bool {
    identity(before, a.line, a.close, true)
        .is_some_and(|key| Some(key) == identity(after, b.line, b.close, false))
}

/// A changed control form or callback expression replaces the complete expression.
/// The terminal call retains its receiver boundary and its original arguments.
pub(super) fn emphasize(
    row: &mut crate::LineComparison,
    source: &forge_syntax::source::SourceVersion,
    old: &str,
    new: &str,
    line: usize,
    terminal: bool,
) {
    let left = old.len() - old.trim_start().len();
    let right = new.len() - new.trim_start().len();
    let mut removed = Vec::new();
    let mut spans = Vec::new();
    let mut replace = |a: std::ops::Range<usize>, b: std::ops::Range<usize>| {
        removed.push(crate::InlineRemoval {
            old_line: Some(line),
            old_column: a.start,
            column: b.start,
            text: source
                .view(&old[a])
                .expect("callback belongs to original source"),
        });
        spans.push(b);
    };
    if terminal {
        let Some((binding, _)) = old.split_once(" = ") else {
            return;
        };
        let Some((keyword, call)) = new.trim_start().split_once(' ') else {
            return;
        };
        let Some(dot) = call.find('.') else { return };
        let Some(end) = old.strip_suffix(&call[dot..]) else {
            return;
        };
        let value = right + keyword.len() + 1;
        replace(left..binding.len() + 2, right..value - 1);
        replace(binding.len() + 3..end.len(), value..value + dot);
    } else {
        replace(left..old.len(), right..new.len());
    }
    row.inline = Some(removed);
    row.spans = spans;
    if let Some(unit) = &mut row.structural {
        unit.change = crate::StructuralChange::Substitution;
    }
}
