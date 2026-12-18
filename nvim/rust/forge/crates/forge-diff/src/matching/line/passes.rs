use crate::line_matching::{self, Line, LinePair};
use forge_syntax::profile::{Outcome, Profile};
use std::collections::HashMap;

pub(crate) fn resolve(old: &[&str], new: &[&str], profile: &Profile) -> Vec<LinePair> {
    let (before, after, vocabulary) = features(old, new, profile);
    let scores = candidates(&before, &after, vocabulary, profile);
    alignment(&before, &after, &scores, profile)
}

fn features<'a>(old: &[&'a str], new: &[&'a str], profile: &Profile) -> (Vec<Line<'a>>, Vec<Line<'a>>, usize) {
    let phase = profile.measure("line.features");
    let mut dictionary = HashMap::new();
    let mut before: Vec<_> = old.iter().map(|line| Line::parse(line, &mut dictionary)).collect();
    let mut after: Vec<_> = new.iter().map(|line| Line::parse(line, &mut dictionary)).collect();
    line_matching::recognize_records(old, new, &mut before, &mut after);
    line_matching::demote_repeated_declarations(&mut before);
    line_matching::demote_repeated_declarations(&mut after);
    phase.finish(Outcome::Completed, before.len() + after.len(), 0);
    (before, after, dictionary.len())
}

fn candidates(before: &[Line<'_>], after: &[Line<'_>], vocabulary: usize, profile: &Profile) -> Vec<usize> {
    let phase = profile.measure("line.candidates");
    let mut scores = line_matching::candidate_scores(before, after, vocabulary);
    line_matching::score_property_renames(before, after, &mut scores);
    phase.finish(Outcome::Completed, scores.len(), std::mem::size_of_val(scores.as_slice()));
    scores
}

fn alignment(before: &[Line<'_>], after: &[Line<'_>], scores: &[usize], profile: &Profile) -> Vec<LinePair> {
    let phase = profile.measure("line.alignment");
    let mut pairs = line_matching::align(scores, before.len(), after.len());
    pairs.retain(|pair| line_matching::unique(before, pair.old) && line_matching::unique(after, pair.new));
    phase.finish(Outcome::Completed, pairs.len(), 0);
    pairs
}
