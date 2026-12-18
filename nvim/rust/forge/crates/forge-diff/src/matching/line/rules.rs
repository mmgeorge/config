use crate::line_matching::{Line, Subject};
use crate::matching::{Decision, MatchingRule, score};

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
            Self::RecordIdentity => ["rule.line.record_identity", "rule.line.record_identity.weight", "rule.line.record_identity.veto"],
            Self::SubjectAgreement => ["rule.line.subject_agreement", "rule.line.subject_agreement.weight", "rule.line.subject_agreement.veto"],
            Self::TokenSimilarity => ["rule.line.token_similarity", "rule.line.token_similarity.weight", "rule.line.token_similarity.veto"],
            Self::QuotedPhrase => ["rule.line.quoted_phrase", "rule.line.quoted_phrase.weight", "rule.line.quoted_phrase.veto"],
            Self::NumericOperands => ["rule.line.numeric_operands", "rule.line.numeric_operands.weight", "rule.line.numeric_operands.veto"],
        }
    }

    fn evaluate(&self, input: &Features<'_>) -> Decision {
        use Subject::*;
        match (self, input.before.subject, input.after.subject) {
            (Self::RecordIdentity, Some(Record(a, b)), Some(Record(c, d))) if a != c || b != d => Decision::Reject,
            (Self::SubjectAgreement, Some(Binding(a) | Declaration(a)), Some(Binding(b) | Declaration(b)))
            | (Self::SubjectAgreement, Some(Call(a)), Some(Call(b))) if a != b => Decision::Reject,
            (Self::TokenSimilarity, _, _) => Decision::Weight(input.before.similarity(input.after) as i64),
            (Self::QuotedPhrase, Some(Key(a)), Some(Key(b)))
                if a == b && shared_string_prefix(input.before.content, input.after.content) =>
                Decision::Weight(20_000 / 3),
            (Self::NumericOperands, None, None)
                if numeric_expression(input.before, input.after) => Decision::Weight(20_000 / 3),
            _ => Decision::Neutral,
        }
    }
}

pub(crate) fn evaluate(before: &Line<'_>, after: &Line<'_>) -> usize {
    let input = Features { before, after };
    let Some(weight) = score(&input, &[&Rule::RecordIdentity, &Rule::SubjectAgreement, &Rule::TokenSimilarity])
    else { return 0 };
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
pub(super) fn isolated_substitution(a: &Line<'_>, b: &Line<'_>) -> bool {
    match (a.subject, b.subject) {
        (Some(Subject::Record(..)), _) | (_, Some(Subject::Record(..))) => return false,
        (Some(Subject::Key(left)), Some(Subject::Key(right))) => return left == right,
        (Some(Subject::Key(_)), _) | (_, Some(Subject::Key(_))) => return false,
        _ => {}
    }
    let word = |c: char| c.is_alphanumeric() || c == '_';
    let mut start = a.content.bytes().zip(b.content.bytes()).take_while(|(x, y)| x == y).count();
    start = a.content.floor_char_boundary(start);
    let prefix = a.content[..start].trim_end_matches(word);
    let left = &a.content[prefix.len()..];
    let right = &b.content[prefix.len()..];
    let suffix = left.trim_start_matches(word);
    if left.len() == suffix.len() || right.len() <= suffix.len() || right.trim_start_matches(word) != suffix {
        return false;
    }
    let prefix = prefix.trim();
    let suffix = suffix.trim_start();
    let marked_text = prefix.starts_with('#') || prefix.ends_with("{{") && suffix.starts_with("}}");
    let assignment = !prefix.is_empty() && suffix.starts_with('=') && !suffix.starts_with("==")
        || suffix.strip_prefix('+').is_some_and(|rest| rest.starts_with('=') && rest.contains(word));
    marked_text || assignment
        || prefix.ends_with('.') && suffix.starts_with('(') && suffix.contains(word)
        || suffix == ";" && prefix.chars().all(word) && !prefix.is_empty()
}

/// A property retaining a quoted phrase can replace the rest of the message.
fn shared_string_prefix(a: &str, b: &str) -> bool {
    fn value(line: &str) -> Option<&str> {
        let text = line.split_once(':')?.1.trim().trim_end_matches(',');
        let quote = text.chars().next()?;
        if !matches!(quote, '"' | '\'') { return None; }
        text.strip_prefix(quote)?.strip_suffix(quote)
    }
    let (Some(a), Some(b)) = (value(a), value(b)) else { return false };
    a.split_whitespace().zip(b.split_whitespace())
        .take_while(|(left, right)| left == right).take(3).count() == 3
}

/// Preserve the complete expression skeleton when only numeric operands vary.
fn numeric_expression(a: &Line<'_>, b: &Line<'_>) -> bool {
    if !a.content.starts_with(['?', ':']) || !a.shares_ordered_words(b) {
        return false;
    }
    let mut right = b.content.split_whitespace();
    for left in a.content.split_whitespace() {
        let Some(other) = right.next() else { return false };
        if left != other && !(left.bytes().all(|c| c.is_ascii_digit())
            && other.bytes().all(|c| c.is_ascii_digit()))
        {
            return false;
        }
    }
    right.next().is_none()
}
