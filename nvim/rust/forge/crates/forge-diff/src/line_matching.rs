//! Infer order-preserving line correspondence inside one admitted replacement.

use std::collections::{HashMap, HashSet};

use crate::intraline::{FallbackReason, IntralinePolicy};

/// Zero-based offsets in the removed and added runs, independent of character spans.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct LinePair {
    /// Offset in the removed run.
    pub old: usize,
    /// Offset in the added run.
    pub new: usize,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum Subject<'a> {
    Call(&'a str),
    Binding(&'a str),
    Declaration(&'a str),
    Key(&'a str),
    Record(&'a str, &'a str),
}

struct Line<'a> {
    subject: Option<Subject<'a>>,
    words: Vec<usize>,
    occurrences: Vec<Occurrence>,
}

impl<'a> Line<'a> {
    fn parse(text: &'a str, dictionary: &mut HashMap<&'a str, usize>) -> Self {
        let mut words = Vec::new();
        let mut occurrences = Vec::new();
        for word in text
            .split(|c: char| !c.is_alphanumeric() && c != '_')
            .filter(|word| !word.is_empty())
        {
            let next = dictionary.len();
            let id = *dictionary.entry(word).or_insert(next);
            let position = words.len();
            occurrences.push(Occurrence {
                id,
                first: position,
                last: position,
                count: 1,
            });
            words.push(id);
        }
        // A sorted multiset avoids a hash lookup for every token of every candidate.
        occurrences.sort_unstable_by_key(|entry| entry.id);
        occurrences.dedup_by(|next, previous| {
            if next.id != previous.id {
                return false;
            }
            previous.count += next.count;
            previous.first = previous.first.min(next.first);
            previous.last = previous.last.max(next.last);
            true
        });
        Self {
            subject: subject(text.trim_start()),
            words,
            occurrences,
        }
    }

    fn weight(&self) -> usize {
        self.words.len() + usize::from(self.subject.is_some())
    }

    fn score(&self, other: &Self) -> usize {
        // A unique explicit declaration survives even if its initializer is rewritten.
        let declaration =
            matches!(self.subject, Some(Subject::Declaration(_))) && self.subject == other.subject;
        let total = self.weight() + other.weight();
        // Even complete overlap of the shorter side must reach Dice similarity 2/3.
        if total == 0 || (!declaration && 3 * self.weight().min(other.weight()) < total) {
            return 0;
        }
        let same_subject = match (self.subject, other.subject) {
            (Some(a), Some(b)) if a == b => true,
            (Some(Subject::Declaration(a)), Some(Subject::Binding(b)))
            | (Some(Subject::Binding(a)), Some(Subject::Declaration(b)))
                if a == b =>
            {
                true
            }
            (Some(Subject::Call(_)), Some(Subject::Call(_)))
            | (
                Some(Subject::Binding(_) | Subject::Declaration(_)),
                Some(Subject::Binding(_) | Subject::Declaration(_)),
            )
            | (Some(Subject::Key(_)), Some(Subject::Key(_)))
            | (Some(Subject::Record(..)), Some(Subject::Record(..))) => return 0,
            _ => false,
        };
        let mut shared = usize::from(same_subject);
        let mut remaining = other.occurrences.as_slice();
        for occurrence in &self.occurrences {
            while let Some((partner, rest)) = remaining.split_first() {
                if partner.id > occurrence.id {
                    break;
                }
                remaining = rest;
                if partner.id == occurrence.id {
                    shared += occurrence.count.min(partner.count);
                    break;
                }
            }
        }
        if declaration && 3 * shared < total {
            return 20_000 / 3;
        }
        if 3 * shared < total || (!same_subject && !self.shares_ordered_words(other)) {
            return 0;
        }
        2 * shared * 10_000 / total
    }

    fn shares_ordered_words(&self, other: &Self) -> bool {
        // A later distinct word can follow any earlier match if its last
        // occurrence follows the earliest partner seen so far.
        let mut earliest = None;
        for &word in &self.words {
            let Ok(index) = other
                .occurrences
                .binary_search_by_key(&word, |token| token.id)
            else {
                continue;
            };
            let partner = &other.occurrences[index];
            if let Some((first, previous)) = earliest {
                if previous != word && first < partner.last {
                    return true;
                }
                if first <= partner.first {
                    continue;
                }
            }
            earliest = Some((partner.first, word));
        }
        false
    }
}

struct Occurrence {
    id: usize,
    first: usize,
    last: usize,
    count: usize,
}

/// Find changed pairs shared by every optimal alignment, in source order.
/// Reject one-sided, invalid and over-budget runs before indexing their text.
/// An empty result means no pair has enough evidence.
pub fn match_lines(
    policy: IntralinePolicy,
    old: &[&str],
    new: &[&str],
) -> Result<Vec<LinePair>, FallbackReason> {
    policy.validate(old, new)?;
    let mut pairs = align_lines(old, new);
    pairs.retain(|pair| old[pair.old] != new[pair.new]);
    Ok(pairs)
}

/// Align admitted lines, including those equal after reference normalization.
pub(crate) fn align_lines(old: &[&str], new: &[&str]) -> Vec<LinePair> {
    let mut dictionary = HashMap::new();
    if old.len() == 1 && new.len() == 1 {
        let matched =
            Line::parse(old[0], &mut dictionary).score(&Line::parse(new[0], &mut dictionary)) > 0;
        return if matched {
            vec![LinePair { old: 0, new: 0 }]
        } else {
            Vec::new()
        };
    }
    let mut before: Vec<_> = old
        .iter()
        .map(|line| Line::parse(line, &mut dictionary))
        .collect();
    let mut after: Vec<_> = new
        .iter()
        .map(|line| Line::parse(line, &mut dictionary))
        .collect();
    recognize_records(old, new, &mut before, &mut after);
    demote_repeated_declarations(&mut before);
    demote_repeated_declarations(&mut after);
    let scores = candidate_scores(&before, &after, dictionary.len());
    let mut pairs = align(&scores, before.len(), after.len());
    pairs.retain(|pair| unique(&before, pair.old) && unique(&after, pair.new));
    pairs
}

fn demote_repeated_declarations(lines: &mut [Line<'_>]) {
    let mut names = HashMap::new();
    for line in lines.iter() {
        if let Some(Subject::Declaration(name)) = line.subject {
            *names.entry(name).or_insert(0) += 1;
        }
    }
    for line in lines {
        if let Some(Subject::Declaration(name)) = line.subject
            && names[name] > 1
        {
            line.subject = Some(Subject::Binding(name));
        }
    }
}

// A quoted field can distinguish similar records when multiple distinct
// values survive on both sides. One edited string alone proves no identity.
fn recognize_records<'a>(
    old: &[&'a str],
    new: &[&'a str],
    before: &mut [Line<'a>],
    after: &mut [Line<'a>],
) {
    let Some(fields) = old
        .iter()
        .chain(new)
        .map(|text| record_field(text))
        .collect::<Option<Vec<_>>>()
    else {
        return;
    };
    let name = fields[0].0;
    if fields.iter().any(|field| field.0 != name) {
        return;
    }
    let (removed, added) = fields.split_at(old.len());
    let values: HashSet<_> = removed.iter().map(|field| field.1).collect();
    let mut shared = added
        .iter()
        .map(|field| field.1)
        .filter(|value| values.contains(value));
    let Some(first) = shared.next() else { return };
    if !shared.any(|value| value != first) {
        return;
    }
    for (line, (key, value)) in before.iter_mut().chain(after).zip(fields) {
        line.subject = Some(Subject::Record(key, value));
    }
}

fn record_field(text: &str) -> Option<(&str, &str)> {
    let body = text.trim_start().strip_prefix('{')?;
    for field in body.split(',') {
        let (key, value) = field.split_once(':')?;
        let key = key.trim().trim_matches('"');
        if key.is_empty() || !key.chars().all(|c| c.is_alphanumeric() || c == '_') {
            return None;
        }
        if let Some(quoted) = value.trim_start().strip_prefix('"') {
            let (value, tail) = quoted.split_once('"')?;
            return (!value.is_empty() && !value.contains('\\') && matches!(tail.trim(), "" | "}"))
                .then_some((key, value));
        }
    }
    None
}

fn subject(text: &str) -> Option<Subject<'_>> {
    let name_end = |c: char| !(c.is_alphanumeric() || matches!(c, '_' | '.'));
    if let Some(quoted) = text.strip_prefix('"')
        && let Some((key, tail)) = quoted.split_once('"')
        && key.chars().any(|c| c.is_alphanumeric() || c == '_')
        && tail.trim_start().starts_with(':')
    {
        return Some(Subject::Key(key));
    }
    let declaration = ["let mut ", "let ", "const ", "local ", "var "]
        .into_iter()
        .find_map(|prefix| text.strip_prefix(prefix));
    let text = declaration.unwrap_or(text).trim_start();
    let (name, tail) = text.split_at(text.find(name_end)?);
    if name.is_empty() || name.starts_with('.') {
        return None;
    }
    match tail.trim_start().as_bytes() {
        [b'(', ..] => Some(Subject::Call(name)),
        [b':', b':', ..] | [b'=', b'=' | b'>', ..] => None,
        [b':', ..] => Some(Subject::Key(name)),
        [b'=', ..] if declaration.is_some() => Some(Subject::Declaration(name)),
        [b'=', ..] => Some(Subject::Binding(name)),
        _ => None,
    }
}

fn unique(lines: &[Line<'_>], index: usize) -> bool {
    let line = &lines[index];
    !lines.iter().enumerate().any(|(position, other)| {
        position != index && other.subject == line.subject && other.words == line.words
    })
}

fn candidate_scores(old: &[Line<'_>], new: &[Line<'_>], vocabulary: usize) -> Vec<usize> {
    // The 64-row admission limit lets each word's posting list fit in one mask.
    let mut postings = vec![0_u64; vocabulary];
    for (index, line) in old.iter().enumerate() {
        for word in &line.occurrences {
            postings[word.id] |= 1 << index;
        }
    }
    let mut scores = vec![0; old.len() * new.len()];
    for (column, line) in new.iter().enumerate() {
        let mut candidates = line
            .occurrences
            .iter()
            .fold(0, |mask, word| mask | postings[word.id]);
        while candidates != 0 {
            let row = candidates.trailing_zeros() as usize;
            candidates &= candidates - 1;
            scores[row * new.len() + column] = old[row].score(line);
        }
    }
    scores
}

fn align(scores: &[usize], rows: usize, columns: usize) -> Vec<LinePair> {
    if scores.iter().all(|&score| score == 0) {
        return Vec::new();
    }
    let stride = columns + 1;
    let mut prefix = vec![0; (rows + 1) * stride];
    for row in 0..rows {
        for column in 0..columns {
            let start = row * stride + column;
            prefix[start + stride + 1] = prefix[start + 1]
                .max(prefix[start + stride])
                .max(prefix[start] + scores[row * columns + column]);
        }
    }

    // Every path consumes each old row once, by skipping it or pairing it.
    // Combine the prefix and rolling suffix at every such transition. Only a
    // unique optimal partner with no optimal skip survives.
    let best = prefix[rows * stride + columns];
    let mut suffix = vec![0; stride];
    let mut current = vec![0; stride];
    let mut pairs = Vec::new();
    for row in (0..rows).rev() {
        let mut partner = None;
        let mut ambiguous = prefix[row * stride + columns] == best;
        for column in (0..columns).rev() {
            let before = prefix[row * stride + column];
            let score = scores[row * columns + column];
            let paired = score + suffix[column + 1];
            current[column] = current[column + 1].max(suffix[column]).max(paired);
            ambiguous |= before + suffix[column] == best;
            if score > 0 && before + paired == best {
                ambiguous |= partner.replace(column).is_some();
            }
        }
        if !ambiguous && let Some(new) = partner {
            pairs.push(LinePair { old: row, new });
        }
        std::mem::swap(&mut current, &mut suffix);
    }
    pairs.reverse();
    pairs
}
