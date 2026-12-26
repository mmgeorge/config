use crate::line_matching::{Line, Subject, runs, same_delimited_operands};
use crate::matching::{Decision, MatchingRule, score};
use unicode_segmentation::UnicodeSegmentation;

pub(crate) enum Rule {
    RecordIdentity,
    SubjectAgreement,
    TokenSimilarity,
    QuotedPhrase,
    NumericOperands,
}

pub(crate) struct Features<'a> {
    before: &'a Line<'a>,
    after: &'a Line<'a>,
}

impl MatchingRule<Features<'_>> for Rule {
    fn labels(&self) -> [&'static str; 3] {
        match self {
            Self::RecordIdentity => [
                "rule.line.record_identity",
                "rule.line.record_identity.weight",
                "rule.line.record_identity.veto",
            ],
            Self::SubjectAgreement => [
                "rule.line.subject_agreement",
                "rule.line.subject_agreement.weight",
                "rule.line.subject_agreement.veto",
            ],
            Self::TokenSimilarity => [
                "rule.line.token_similarity",
                "rule.line.token_similarity.weight",
                "rule.line.token_similarity.veto",
            ],
            Self::QuotedPhrase => [
                "rule.line.quoted_phrase",
                "rule.line.quoted_phrase.weight",
                "rule.line.quoted_phrase.veto",
            ],
            Self::NumericOperands => [
                "rule.line.numeric_operands",
                "rule.line.numeric_operands.weight",
                "rule.line.numeric_operands.veto",
            ],
        }
    }

    fn evaluate(&self, input: &Features<'_>) -> Decision {
        use Subject::*;
        match (self, input.before.subject, input.after.subject) {
            (Self::RecordIdentity, Some(Record(a, b)), Some(Record(c, d))) if a != c || b != d => {
                Decision::Reject
            }
            (
                Self::SubjectAgreement,
                Some(Binding(a) | Declaration(a)),
                Some(Binding(b) | Declaration(b)),
            )
            | (Self::SubjectAgreement, Some(Call(a)), Some(Call(b)))
                if a != b =>
            {
                Decision::Reject
            }
            (Self::TokenSimilarity, _, _) => {
                Decision::Weight(input.before.similarity(input.after) as i64)
            }
            (Self::QuotedPhrase, Some(Key(a)), Some(Key(b)))
                if a == b && shared_string_prefix(input.before.content, input.after.content) =>
            {
                Decision::Weight(20_000 / 3)
            }
            (Self::NumericOperands, None, None)
                if numeric_expression(input.before, input.after) =>
            {
                Decision::Weight(20_000 / 3)
            }
            _ => Decision::Neutral,
        }
    }
}

pub(crate) fn evaluate(before: &Line<'_>, after: &Line<'_>) -> usize {
    let input = Features { before, after };
    let Some(weight) = score(
        &input,
        &[
            &Rule::RecordIdentity,
            &Rule::SubjectAgreement,
            &Rule::TokenSimilarity,
        ],
    ) else {
        return 0;
    };
    // A matching expression can rescue a low-overlap pair. It must never
    // override an identity veto or outrank an exact match.
    if weight != 0 {
        return usize::try_from(weight).unwrap_or_default();
    }
    score(&input, &[&Rule::QuotedPhrase, &Rule::NumericOperands])
        .and_then(|weight| usize::try_from(weight).ok())
        .unwrap_or_default()
}

/// Preserve an unchanged field key or a single identifier's surrounding syntax.
pub(super) fn isolated_substitution(
    a: &Line<'_>,
    b: &Line<'_>,
    neighbors: [Option<(&Line<'_>, &Line<'_>)>; 2],
) -> bool {
    let left = a.content;
    let right = b.content;
    if left.is_empty() || right.is_empty() || left == right {
        return false;
    }
    if a.subject == b.subject
        && left.contains(char::is_alphanumeric)
        && crate::matching::token::literal::spacing_edit(left, right).is_some()
    {
        return true;
    }
    let repeated_edit = || {
        let Some(change) = word_change(left, right) else {
            return false;
        };
        neighbors
            .into_iter()
            .flatten()
            .any(|(old, new)| word_change(old.content, new.content) == Some(change))
    };
    match (a.subject, b.subject) {
        (Some(Subject::Record(..)), _) | (_, Some(Subject::Record(..))) => return false,
        (Some(Subject::Key(x)), Some(Subject::Key(y))) => {
            if x == y {
                return true;
            }
            // A shared scalar default alone cannot identify a field. Require a
            // retained qualified name or a complete multiword payload.
            let Some((_, value)) = left.split_once(':') else {
                return false;
            };
            if !right
                .split_once(':')
                .is_some_and(|(_, other)| value == other)
                || word_change(left, right).is_none()
            {
                return false;
            }
            let qualified = x
                .rsplit_once('.')
                .zip(y.rsplit_once('.'))
                .is_some_and(|((root, _), (name, _))| !root.is_empty() && name == root);
            let value = value.trim().trim_end_matches(',');
            let quoted = value
                .strip_prefix('"')
                .and_then(|body| body.strip_suffix('"'))
                .is_some_and(|text| !text.trim().is_empty());
            return qualified && quoted
                || runs(value)
                    .filter(|word| word.starts_with(char::is_alphabetic))
                    .nth(1)
                    .is_some();
        }
        (Some(Subject::Key(name)), None) => return retained_field(left, right, name),
        (None, Some(Subject::Key(name))) => return retained_field(right, left, name),
        (Some(Subject::Key(_)), _) | (_, Some(Subject::Key(_))) => return false,
        (Some(Subject::Call(_)), Some(Subject::Call(_))) => {
            // A nested invocation is a stronger anchor than an empty
            // argument list or a shared scalar default.
            return left.split_once('(').zip(right.split_once('(')).is_some_and(
                |((_, args), (_, revised))| {
                    args == revised && args.contains('(') && args.contains(char::is_alphabetic)
                },
            );
        }
        (Some(Subject::Call(_)), None) => return extended_call(left, right),
        (None, Some(Subject::Call(_))) => return extended_call(right, left),
        (Some(Subject::Call(_)), _) | (_, Some(Subject::Call(_))) => return false,
        (Some(Subject::Binding(x)), Some(Subject::Binding(y)))
            if x != y
                && left.strip_prefix(x) == right.strip_prefix(y)
                && (x == "_"
                    || y == "_"
                    || x.strip_suffix(y).is_some_and(|head| head.ends_with('.'))
                    || y.strip_suffix(x).is_some_and(|head| head.ends_with('.'))) =>
        {
            return true;
        }
        (
            Some(Subject::Binding(_) | Subject::Declaration(_)),
            Some(Subject::Binding(_) | Subject::Declaration(_)),
        ) if a.subject != b.subject => {
            if repeated_edit() {
                return true;
            }
        }
        _ => {}
    }
    if a.subject.is_none()
        && b.subject.is_none()
        && (repeated_edit() || local_edit(left, right) || stable_syntax(left, right))
    {
        return true;
    }
    let word = |c: char| c.is_alphanumeric() || c == '_';
    let mut start = a
        .content
        .bytes()
        .zip(b.content.bytes())
        .take_while(|(x, y)| x == y)
        .count();
    start = a.content.floor_char_boundary(start);
    let prefix = a.content[..start].trim_end_matches(word);
    let left = &a.content[prefix.len()..];
    let right = &b.content[prefix.len()..];
    let suffix = left.trim_start_matches(word);
    if left.len() == suffix.len()
        || right.len() <= suffix.len()
        || right.trim_start_matches(word) != suffix
    {
        return false;
    }
    let prefix = prefix.trim();
    let suffix = suffix.trim_start();
    let marked_text = prefix.starts_with('#') || prefix.ends_with("{{") && suffix.starts_with("}}");
    let assignment = !prefix.is_empty() && suffix.starts_with('=') && !suffix.starts_with("==")
        || suffix
            .strip_prefix('+')
            .is_some_and(|rest| rest.starts_with('=') && rest.contains(word));
    let header = suffix == "{" && !prefix.is_empty() && prefix.chars().all(word);
    let operand = suffix.is_empty()
        && !prefix.is_empty()
        && (prefix == "?" || prefix.chars().all(|c| c.is_ascii_uppercase()));
    marked_text
        || assignment
        || header
        || operand
        || prefix.contains(word)
            && suffix.contains(word)
            && prefix.ends_with('{')
            && suffix.starts_with('}')
        || prefix.ends_with('.') && suffix.starts_with('(') && suffix.contains(word)
        || suffix == ";" && prefix.chars().all(word) && !prefix.is_empty()
}

/// Recognize a qualified call followed by arithmetic on the same argument.
fn extended_call(call: &str, expression: &str) -> bool {
    let Some((_, argument)) = call.split_once('(') else {
        return false;
    };
    let Some((path, rest)) = expression.split_once('(') else {
        return false;
    };
    argument.ends_with(')')
        && argument.contains(char::is_alphabetic)
        && path.contains("::")
        && path
            .split("::")
            .all(|name| !name.is_empty() && name.chars().all(|c| c == '_' || c.is_alphanumeric()))
        && rest
            .strip_prefix(argument)
            .is_some_and(|tail| crate::matching::token::rules::binary_extension(tail.trim_start()))
}

/// Pair short expressions by their retained operators, operands or repeated binding.
fn stable_syntax(old: &str, new: &str) -> bool {
    if let Some((name, _)) = word_change(old, new)
        && runs(old).filter(|word| *word == name).nth(1).is_some()
    {
        return true;
    }
    let digits = |c: char| c.is_ascii_digit();
    let head = old.trim_end_matches(digits);
    if head.len() < old.len()
        && head == new.trim_end_matches(digits)
        && head.len() < new.len()
        && head.contains(char::is_alphabetic)
        && head.trim_end().ends_with(['=', '-'])
    {
        return true;
    }
    let mut left = runs(old);
    let mut right = runs(new);
    let Some((prefix, revised_prefix)) = left.next().zip(right.next()) else {
        return false;
    };
    let Some((operand, revised)) = left.next().zip(right.next()) else {
        return false;
    };
    let Some((tail, revised_tail)) = left.next().zip(right.next()) else {
        return false;
    };
    if !operand.contains(char::is_alphabetic) || !revised.contains(char::is_alphabetic) {
        return false;
    }
    if operand == revised {
        // Preserve the operand when a prefix replaces a postfix between
        // the same outer delimiters.
        let operator =
            |text: &str| text.len() == 1 && text.starts_with(|c: char| c.is_ascii_punctuation());
        return left.next().is_none()
            && right.next().is_none()
            && (prefix.strip_prefix(revised_prefix).is_some_and(operator)
                && revised_tail.strip_suffix(tail).is_some_and(operator)
                || revised_prefix.strip_prefix(prefix).is_some_and(operator)
                    && tail.strip_suffix(revised_tail).is_some_and(operator));
    }
    // Two swapped operands share no ordered pair of words.
    prefix == revised_prefix
        && prefix.contains(['[', '('])
        && tail == revised_tail
        && tail.contains(',')
        && left.next() == Some(revised)
        && right.next() == Some(operand)
        && left.eq(right)
}

/// Require one consistent identifier substitution with all separators retained.
fn word_change<'a>(old: &'a str, new: &'a str) -> Option<(&'a str, &'a str)> {
    let mut remaining = runs(new);
    let mut change = None;
    let mut anchor = false;
    for left in runs(old) {
        let right = remaining.next()?;
        if left == right {
            anchor |= left.chars().any(char::is_alphabetic);
        } else if left.starts_with(char::is_alphabetic)
            && right.starts_with(char::is_alphabetic)
            && change.is_none_or(|pair| pair == (left, right))
        {
            change = Some((left, right));
        } else {
            return None;
        }
    }
    if anchor && remaining.next().is_none() {
        change
    } else {
        None
    }
}

/// Keep a field whose modifier, annotation or shorthand changes around the same key.
fn retained_field(field: &str, other: &str, name: &str) -> bool {
    let Some(tail) = field.strip_prefix(name) else {
        return false;
    };
    if let Some(prefix) = other.strip_suffix(field) {
        return prefix.starts_with(|c: char| c.is_ascii_punctuation())
            && prefix.ends_with(char::is_whitespace)
            && prefix.contains('(')
            && prefix.trim_end().ends_with(')');
    }
    let Some(rest) = other.strip_prefix(name) else {
        return false;
    };
    if rest == "," && tail.ends_with(',') {
        let value = tail.trim_start_matches(':').trim_end_matches(',').trim();
        return !value.is_empty() && value.chars().all(|c| c.is_alphanumeric() || c == '_');
    }
    rest.strip_suffix(tail).is_some_and(|modifier| {
        modifier.len() == 1
            && modifier.starts_with(|c: char| c.is_ascii_punctuation() && !matches!(c, '_' | ':'))
    })
}

/// Use an unchanged label and delimiters for short numeric or typographic edits.
fn local_edit(old: &str, new: &str) -> bool {
    let prefix: usize = old
        .graphemes(true)
        .zip(new.graphemes(true))
        .take_while(|(a, b)| a == b)
        .map(|(a, _)| a.len())
        .sum();
    let suffix: usize = old[prefix..]
        .graphemes(true)
        .rev()
        .zip(new[prefix..].graphemes(true).rev())
        .take_while(|(a, b)| a == b)
        .map(|(a, _)| a.len())
        .sum();
    let a = &old[prefix..old.len() - suffix];
    let b = &new[prefix..new.len() - suffix];
    let head = &old[..prefix];
    let tail = &old[old.len() - suffix..];
    let anchor = head.chars().chain(tail.chars()).any(char::is_alphabetic);
    if anchor && same_delimited_operands(old, new) {
        return true;
    }
    if matches!(head, "<" | "</") && tail == ">" && (a.is_empty() || b.is_empty()) {
        return a.chars().chain(b.chars()).all(char::is_alphanumeric);
    }
    if matches!((a, b), ("'", "\"") | ("\"", "'")) {
        return !head.trim().is_empty() || !tail.trim().is_empty();
    }
    if !anchor || head.is_empty() || tail.is_empty() {
        return false;
    }
    if a.is_empty() || b.is_empty() {
        return a.len() + b.len() == 1
            && a.chars()
                .chain(b.chars())
                .all(|c| c.is_ascii_punctuation() && c != '_');
    }
    (!a.is_ascii() || !b.is_ascii())
        && a.graphemes(true).count() == 1
        && b.graphemes(true).count() == 1
}

/// A property retaining a quoted phrase can replace the rest of the message.
fn shared_string_prefix(a: &str, b: &str) -> bool {
    fn value(line: &str) -> Option<&str> {
        let text = line.split_once(':')?.1.trim().trim_end_matches(',');
        let quote = text.chars().next()?;
        if !matches!(quote, '"' | '\'') {
            return None;
        }
        text.strip_prefix(quote)?.strip_suffix(quote)
    }
    let (Some(a), Some(b)) = (value(a), value(b)) else {
        return false;
    };
    a.split_whitespace()
        .zip(b.split_whitespace())
        .take_while(|(left, right)| left == right)
        .take(3)
        .count()
        == 3
}

/// Preserve the complete expression skeleton when only numeric operands vary.
fn numeric_expression(a: &Line<'_>, b: &Line<'_>) -> bool {
    if !a.content.starts_with(['?', ':']) || !a.shares_ordered_words(b) {
        return false;
    }
    let mut right = b.content.split_whitespace();
    for left in a.content.split_whitespace() {
        let Some(other) = right.next() else {
            return false;
        };
        if left != other
            && !(left.bytes().all(|c| c.is_ascii_digit())
                && other.bytes().all(|c| c.is_ascii_digit()))
        {
            return false;
        }
    }
    right.next().is_none()
}
