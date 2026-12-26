use crate::line_matching::{self, Line, LinePair};
use forge_syntax::profile::{Outcome, Profile};
use std::collections::HashMap;

pub(crate) fn resolve(old: &[&str], new: &[&str], profile: &Profile) -> Vec<LinePair> {
    let (before, after, vocabulary) = features(old, new, profile);
    let scores = candidates(&before, &after, vocabulary, profile);
    let mut pairs = alignment(&before, &after, &scores, profile);
    // A short substitution can lack enough words to score. Only admit a
    // one-to-one gap between established neighbors, never a competing row.
    let mut previous = (0, 0);
    let mut extra = Vec::new();
    let mut prior = None;
    for (a, b) in pairs
        .iter()
        .map(|pair| (pair.old, pair.new))
        .chain(std::iter::once((old.len(), new.len())))
    {
        let (i, j) = previous;
        if a == i + 1
            && b == j + 1
            && line_matching::unique(&before, i)
            && line_matching::unique(&after, j)
            && scores[i * after.len()..(i + 1) * after.len()]
                .iter()
                .all(|&score| score == 0)
            && scores
                .iter()
                .skip(j)
                .step_by(after.len())
                .all(|&score| score == 0)
            && (before[i].subject == after[j].subject
                || unique_field(&before, i) && unique_field(&after, j))
            && super::rules::isolated_substitution(
                &before[i],
                &after[j],
                [prior, before.get(a).zip(after.get(b))],
            )
        {
            extra.push(LinePair { old: i, new: j });
        }
        previous = (a + 1, b + 1);
        prior = before.get(a).zip(after.get(b));
    }
    if !extra.is_empty() {
        pairs.extend(extra);
        pairs.sort_unstable_by_key(|pair| pair.old);
    }
    pairs
}

/// Reject an inferred key change when another field shares its key or payload.
fn unique_field(lines: &[Line<'_>], index: usize) -> bool {
    let field = &lines[index];
    if !matches!(field.subject, Some(line_matching::Subject::Key(_))) {
        return true;
    }
    fn payload(text: &str) -> Option<&str> {
        text.split_once(':')
            .map(|(_, value)| value.trim().trim_end_matches(','))
    }
    let value = payload(field.content);
    !lines.iter().enumerate().any(|(other, line)| {
        index != other
            && matches!(line.subject, Some(line_matching::Subject::Key(_)))
            && (field.subject == line.subject || payload(line.content) == value)
    })
}

fn features<'a>(
    old: &[&'a str],
    new: &[&'a str],
    profile: &Profile,
) -> (Vec<Line<'a>>, Vec<Line<'a>>, usize) {
    let phase = profile.measure("line.features");
    let mut dictionary = HashMap::new();
    let mut before: Vec<_> = old
        .iter()
        .map(|line| Line::parse(line, &mut dictionary))
        .collect();
    let mut after: Vec<_> = new
        .iter()
        .map(|line| Line::parse(line, &mut dictionary))
        .collect();
    line_matching::recognize_records(old, new, &mut before, &mut after);
    line_matching::demote_repeated_declarations(&mut before);
    line_matching::demote_repeated_declarations(&mut after);
    phase.finish(Outcome::Completed, before.len() + after.len(), 0);
    (before, after, dictionary.len())
}

fn candidates(
    before: &[Line<'_>],
    after: &[Line<'_>],
    vocabulary: usize,
    profile: &Profile,
) -> Vec<usize> {
    let phase = profile.measure("line.candidates");
    let mut scores = line_matching::candidate_scores(before, after, vocabulary);
    line_matching::score_property_renames(before, after, &mut scores);
    phase.finish(
        Outcome::Completed,
        scores.len(),
        std::mem::size_of_val(scores.as_slice()),
    );
    scores
}

fn alignment(
    before: &[Line<'_>],
    after: &[Line<'_>],
    scores: &[usize],
    profile: &Profile,
) -> Vec<LinePair> {
    let phase = profile.measure("line.alignment");
    let mut pairs = line_matching::align(scores, before.len(), after.len());
    pairs.retain(|pair| {
        line_matching::unique(before, pair.old) && line_matching::unique(after, pair.new)
    });
    phase.finish(Outcome::Completed, pairs.len(), 0);
    pairs
}
