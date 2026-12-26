//! A cut and paste can put two halves of an expression edit in separate
//! raw hunks. Recover equal operands without reassigning any retained byte.
use crate::comparison::{
    ComparisonError, Location, Span,
    state::{ComparisonContext, ComparisonState},
};
use forge_syntax::{
    source::SourceSide::{New, Old},
    syntax::normalized::{Kind, Role, Unit},
};
use std::{collections::BTreeMap, ops::Range};

#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum Key<'a> {
    Comparison(&'a str, &'a str),
    Argument(&'a str, &'a str),
}

type Ranges = BTreeMap<usize, Range<usize>>;

pub(super) fn retain(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    if state.affected.units.iter().any(|units| units.is_empty()) {
        return Ok(());
    }
    let source = state.raw.source();
    let text = [source.old().text(), source.new_side().text()];
    let mut candidates = BTreeMap::new();
    for (side, units) in state.affected.units.iter().enumerate() {
        for &index in &state.affected.indexes[side] {
            context.check()?;
            let Some(key) = key(units, index, text[side]) else {
                continue;
            };
            let entry = candidates.entry(key).or_insert(Some([None, None]));
            if let Some(pair) = entry
                && pair[side].replace(index).is_some()
            {
                *entry = None;
            }
        }
    }
    let mut fragments = [Ranges::new(), Ranges::new()];
    for (key, pair) in candidates {
        context.check()?;
        let Some([Some(old), Some(new)]) = pair else {
            continue;
        };
        let a = &state.affected.units[0][old];
        let b = &state.affected.units[1][new];
        let mut pair = |x: Range<usize>, y: Range<usize>| {
            fragments[0].insert(x.start, y.clone());
            fragments[1].insert(y.start, x);
        };
        match key {
            Key::Argument(..) if a.role != b.role => pair(a.bytes.clone(), b.bytes.clone()),
            Key::Comparison(..) => {
                let left = &text[0][a.bytes.clone()];
                let right = &text[1][b.bytes.clone()];
                if left == right {
                    continue;
                }
                let prefix = forge_syntax::source::common_prefix_bytes(left, right);
                let suffix =
                    forge_syntax::source::common_suffix_bytes(&left[prefix..], &right[prefix..]);
                if prefix > 0 && suffix > 0 {
                    pair(
                        a.bytes.start..a.bytes.start + prefix,
                        b.bytes.start..b.bytes.start + prefix,
                    );
                    pair(
                        a.bytes.end - suffix..a.bytes.end,
                        b.bytes.end - suffix..b.bytes.end,
                    );
                }
            }
            _ => {}
        }
    }
    if fragments[0].is_empty() {
        return Ok(());
    }

    let mut available = [BTreeMap::new(), BTreeMap::new()];
    for span in &state.spans {
        match span {
            Span::Removed(old, _) => {
                available[0].insert(old.bytes.start, old.bytes.end);
            }
            Span::Added(new) => {
                available[1].insert(new.bytes.start, new.bytes.end);
            }
            Span::Retained(..) => {}
        }
    }
    let mut result = Vec::with_capacity(state.spans.len());
    for span in state.spans.drain(..) {
        let (side, location, point) = match span {
            Span::Removed(old, at) => (0, old, at),
            Span::Added(new) => (1, new, None),
            other => {
                result.push(other);
                continue;
            }
        };
        let mut start = location.bytes.start;
        let slice = |bytes| Location {
            bytes,
            ..location.clone()
        };
        let change = |bytes| {
            if side == 0 {
                Span::Removed(slice(bytes), point.clone())
            } else {
                Span::Added(slice(bytes))
            }
        };
        for (&at, target) in fragments[side].range(location.bytes.clone()) {
            let end = at + target.len();
            if end > location.bytes.end
                || at < start
                || !available[1 - side]
                    .range(..=target.start)
                    .next_back()
                    .is_some_and(|(_, &limit)| target.end <= limit)
            {
                continue;
            }
            if start < at {
                result.push(change(start..at));
            }
            if side == 0 {
                result.push(Span::Retained(
                    context.location(Old, at..end),
                    context.location(New, target.clone()),
                ));
            }
            start = end;
        }
        if start < location.bytes.end {
            result.push(change(start..location.bytes.end));
        }
    }
    state.spans = result;
    Ok(())
}

fn key<'a>(units: &[Unit], index: usize, text: &'a str) -> Option<Key<'a>> {
    let unit = &units[index];
    let read = |range: &Range<usize>| &text[range.clone()];
    match unit.kind {
        Kind::Expression => {
            let [left, operator, right] = &units[index + 1..unit.subtree_end] else {
                return None;
            };
            if left.kind != Kind::Identifier
                || operator.kind != Kind::Punctuation
                || !matches!(right.kind, Kind::Literal | Kind::Identifier)
                || !matches!(read(&operator.bytes), "<" | "<=" | ">" | ">=" | "==" | "!=")
            {
                return None;
            }
            Some(Key::Comparison(read(&left.bytes), read(&right.bytes)))
        }
        Kind::Literal => {
            let mut parent = &units[unit.parent?];
            if parent.kind == Kind::Field && unit.role == Role::Value {
                let object = &units[parent.parent?];
                if object.kind != Kind::Object {
                    return None;
                }
                parent = &units[object.parent?];
            }
            if parent.role != Role::Argument {
                return None;
            }
            let call = &units[parent.parent?];
            if call.kind != Kind::Call {
                return None;
            }
            Some(Key::Argument(
                read(call.subject.as_ref()?),
                read(&unit.bytes),
            ))
        }
        _ => None,
    }
}
