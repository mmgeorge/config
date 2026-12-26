use crate::matching::{Decision, MatchingRule, score};
use std::ops::Range;

/// Check a single identifier without punctuation from a qualified path.
pub(super) fn identifier(text: &str) -> bool {
    text.starts_with(|c: char| c.is_alphabetic() || c == '_' || c == '$')
        && text
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '$')
}

/// A shorthand field between two retained fields owns its trailing comma.
/// If the previous value also changed, keep that substitution separate.
pub(crate) fn property_insert(
    text: &str,
    span: &Range<usize>,
) -> Option<(Range<usize>, Range<usize>)> {
    let changed = text.get(span.clone())?;
    if !changed.contains(',') {
        return None;
    }
    let prefix = text.get(..span.start)?;
    if !prefix
        .rsplit_once('{')
        .is_some_and(|(_, fields)| !fields.contains(['}', '(']))
    {
        return None;
    }
    if text.get(span.end..)?.starts_with(',')
        && let Some((value, property)) = changed.split_once(',')
        && identifier(property.trim_start())
        && (value.is_empty() || value.chars().all(|c| c.is_alphanumeric() || c == '_'))
    {
        let key = span.end - property.trim_start().len();
        return Some((span.start..span.start + value.len(), key..span.end + 1));
    }
    if let Some(property) = changed.trim().strip_suffix(',')
        && identifier(property)
        && prefix.trim_end().ends_with(',')
    {
        let start = span.end - changed.trim_start().len();
        return Some((span.start..span.start, start..start + property.len() + 1));
    }
    None
}

pub(crate) fn binary_extension(text: &str) -> bool {
    ["+ ", "- ", "* ", "/ ", "&& ", "|| ", "?? "]
        .iter()
        .any(|token| text.starts_with(*token))
}

/// A replaced literal and an appended expression form two distinct edits.
pub(crate) fn extended_literal(old: &str, new: &str) -> Option<(usize, usize)> {
    let numeric = |text: &str| {
        text.starts_with(char::is_numeric)
            && text
                .chars()
                .all(|c| c.is_numeric() || matches!(c, '_' | '.'))
    };
    let (first, rest) = new.split_once(' ')?;
    (numeric(old) && numeric(first) && binary_extension(rest.trim_start()))
        .then_some((first.len(), new.len() - rest.trim_start().len()))
}

pub(crate) enum Rule {
    Identifier,
    NumericLiteral,
    DelimiterOwner,
    Punctuation,
    Whitespace,
}

pub(crate) struct Features<'a> {
    before: &'a str,
    after: &'a str,
}

impl MatchingRule<Features<'_>> for Rule {
    fn labels(&self) -> [&'static str; 3] {
        match self {
            Self::Identifier => [
                "rule.token.identifier",
                "rule.token.identifier.weight",
                "rule.token.identifier.veto",
            ],
            Self::NumericLiteral => [
                "rule.token.numeric_literal",
                "rule.token.numeric_literal.weight",
                "rule.token.numeric_literal.veto",
            ],
            Self::DelimiterOwner => [
                "rule.token.delimiter_owner",
                "rule.token.delimiter_owner.weight",
                "rule.token.delimiter_owner.veto",
            ],
            Self::Punctuation => [
                "rule.token.punctuation",
                "rule.token.punctuation.weight",
                "rule.token.punctuation.veto",
            ],
            Self::Whitespace => [
                "rule.token.whitespace",
                "rule.token.whitespace.weight",
                "rule.token.whitespace.veto",
            ],
        }
    }

    fn evaluate(&self, features: &Features<'_>) -> Decision {
        let text = features.before;
        match self {
            Self::Identifier
                if text.starts_with(char::is_alphabetic)
                    && features.after.starts_with(char::is_alphabetic) =>
            {
                Decision::Weight(1)
            }
            Self::NumericLiteral if text.starts_with(char::is_numeric) => Decision::Reject,
            Self::DelimiterOwner if text.contains(['(', ')', '[', ']', '{', '}']) => {
                Decision::Reject
            }
            Self::Punctuation if text.contains(|c: char| !c.is_alphanumeric() && c != '_') => {
                Decision::Reject
            }
            Self::Whitespace if text.contains(char::is_whitespace) => Decision::Reject,
            _ => Decision::Neutral,
        }
    }
}

/// Preserve a shared identifier suffix only at a component boundary.
pub(crate) fn identifier_prefix<'a>(before: &'a str, after: &'a str) -> Option<(&'a str, &'a str)> {
    let input = Features { before, after };
    if score(
        &input,
        &[
            &Rule::Identifier,
            &Rule::NumericLiteral,
            &Rule::DelimiterOwner,
            &Rule::Punctuation,
            &Rule::Whitespace,
        ],
    )? == 0
    {
        return None;
    }
    let suffix = before
        .char_indices()
        .rev()
        .zip(after.chars().rev())
        .take_while(|((_, a), b)| a == b)
        .filter(|((_, c), _)| c.is_uppercase() || *c == '_')
        .map(|((index, _), _)| before.len() - index)
        .last()?;
    // A single-letter suffix following an underscore can qualify the whole
    // name. Keep that spelling intact when the base changes.
    (suffix < before.len()
        && suffix < after.len()
        && !before[before.len() - suffix..]
            .strip_prefix('_')
            .is_some_and(|part| part.chars().count() == 1))
    .then(|| {
        (
            &before[..before.len() - suffix],
            &after[..after.len() - suffix],
        )
    })
}
