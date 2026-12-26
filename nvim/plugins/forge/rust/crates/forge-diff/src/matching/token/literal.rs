//! Refine edits inside an already paired source fragment.
use std::ops::Range;
use unicode_segmentation::UnicodeSegmentation;

/// Keep common words and punctuation outside a literal substitution.
/// The two ranges are relative to the original and revised fragments.
pub(crate) fn single_edit(old: &str, new: &str) -> Option<(Range<usize>, Range<usize>)> {
    if old.is_empty() || new.is_empty() || old == new {
        return None;
    }
    if let Some(edit) = spacing_edit(old, new).or_else(|| grapheme_edit(old, new)) {
        return Some(edit);
    }
    let prefix = old.chars().next()?;
    let delimited = !prefix.is_alphanumeric() && prefix != '_' && new.starts_with(prefix);
    let numeric = prefix.is_ascii_digit() && new.as_bytes()[0].is_ascii_digit();
    if !delimited && !numeric && !old.contains(char::is_whitespace) {
        return None;
    }
    let left = offsets(old);
    let right = offsets(new);
    let mut first = 0;
    let mut a = left.len() - 1;
    let mut b = right.len() - 1;
    while first < a
        && first < b
        && old[left[first]..left[first + 1]] == new[right[first]..right[first + 1]]
    {
        first += 1;
    }
    while a > first && b > first && old[left[a - 1]..left[a]] == new[right[b - 1]..right[b]] {
        a -= 1;
        b -= 1;
    }
    if first == 0 && left[a] == old.len() && right[b] == new.len() {
        return None;
    }
    Some((left[first]..left[a], right[first]..right[b]))
}

/// Find a single interior spacing change, even when it splits a word in two.
pub(crate) fn spacing_edit(old: &str, new: &str) -> Option<(Range<usize>, Range<usize>)> {
    let space = |c: char| matches!(c, ' ' | '\t');
    let start = old
        .bytes()
        .zip(new.bytes())
        .take_while(|(a, b)| a == b)
        .count();
    let left = old.get(start..)?;
    let right = new.get(start..)?;
    if start == 0
        || old[..start].trim().is_empty()
        || !(left.starts_with(space) || right.starts_with(space))
    {
        return None;
    }
    let suffix = left.trim_start_matches(space);
    if suffix.is_empty() || suffix != right.trim_start_matches(space) {
        return None;
    }
    let ranges = (
        start..old.len() - suffix.len(),
        start..new.len() - suffix.len(),
    );
    for (text, range) in [(old, &ranges.0), (new, &ranges.1)] {
        if !text.is_ascii()
            && [range.start, range.end]
                .iter()
                .any(|&at| !text.grapheme_indices(true).any(|(index, _)| index == at))
        {
            return None;
        }
    }
    Some(ranges)
}

/// Locate both delimiters when a complete unchanged value gains or loses quotes.
pub(crate) fn quotation(old: &str, new: &str) -> Option<[(Range<usize>, Range<usize>); 2]> {
    let (bare, wrapped) = if old.len() < new.len() {
        (old, new)
    } else {
        (new, old)
    };
    let quote = wrapped.chars().next()?;
    if bare.is_empty()
        || !matches!(quote, '"' | '\'' | '`')
        || wrapped.strip_prefix(quote)?.strip_suffix(quote)? != bare
        || wrapped.graphemes(true).next()?.len() != 1
        || wrapped.graphemes(true).next_back()?.len() != 1
    {
        return None;
    }
    let end = bare.len();
    if old.len() < new.len() {
        Some([(0..0, 0..1), (end..end, end + 1..new.len())])
    } else {
        Some([(0..1, 0..0), (end + 1..old.len(), end..end)])
    }
}

/// Separate a numeric magnitude from an adjacent unit. An identifier that
/// starts with a letter keeps its embedded digits as part of the name.
pub(crate) fn offsets(text: &str) -> Vec<usize> {
    let mut offsets = Vec::new();
    let mut word = false;
    let mut number_end = 0;
    let mut unit = false;
    let mut visit = |index: usize, character: char| {
        if index < number_end {
            return;
        }
        // A path separator cannot supply a single colon to a field.
        if character == ':' && index > 0 && text.as_bytes()[index - 1] == b':' {
            return;
        }
        let identifier = character.is_alphanumeric() || character == '_';
        if character.is_ascii_digit() && (!word || unit) {
            offsets.push(index);
            number_end = index + number_length(&text[index..]);
            word = false;
            unit = false;
            return;
        }
        if !identifier || !word {
            offsets.push(index);
            unit = identifier && index != 0 && index == number_end;
        }
        word = identifier;
    };
    if text.is_ascii() && !text.contains('\r') {
        for (index, character) in text.char_indices() {
            visit(index, character);
        }
    } else {
        for (index, cluster) in text.grapheme_indices(true) {
            if let Some(character) = cluster.chars().next() {
                visit(index, character);
            }
        }
    }
    offsets.push(text.len());
    offsets
}

/// Consume a numeric spelling, including decimal fractions and exponents.
fn number_length(text: &str) -> usize {
    let bytes = text.as_bytes();
    if let [b'0', prefix, digit, ..] = bytes {
        let radix = match prefix {
            b'x' | b'X' => Some(16),
            b'b' | b'B' => Some(2),
            b'o' | b'O' => Some(8),
            _ => None,
        };
        if radix.is_some_and(|base| char::from(*digit).is_digit(base)) {
            return bytes
                .iter()
                .take_while(|&&c| c.is_ascii_alphanumeric() || c == b'_')
                .count();
        }
    }
    let digits = |bytes: &[u8]| {
        bytes
            .iter()
            .take_while(|&&c| c.is_ascii_digit() || c == b'_')
            .count()
    };
    let mut end = digits(bytes);
    if bytes.get(end) == Some(&b'.') && bytes.get(end + 1).is_some_and(u8::is_ascii_digit) {
        end += 1 + digits(&bytes[end + 1..]);
    }
    if matches!(bytes.get(end), Some(b'e' | b'E')) {
        let start = end + 1 + usize::from(matches!(bytes.get(end + 1), Some(b'+' | b'-')));
        if bytes.get(start).is_some_and(u8::is_ascii_digit) {
            end = start + digits(&bytes[start..]);
        }
    }
    end
}

/// Locate a single changed grapheme without detaching its combining marks.
pub(crate) fn grapheme_edit(old: &str, new: &str) -> Option<(Range<usize>, Range<usize>)> {
    if old.is_empty() || new.is_empty() || (old.is_ascii() && new.is_ascii()) {
        return None;
    }
    let mut left = old.graphemes(true);
    let mut right = new.graphemes(true);
    let mut start = 0;
    loop {
        match (left.next(), right.next()) {
            (Some(a), Some(b)) if a == b => start += a.len(),
            (a, b) => {
                if a.is_none_or(str::is_ascii) && b.is_none_or(str::is_ascii) {
                    return None;
                }
                let end = start + a.map_or(0, str::len);
                let revised = start + b.map_or(0, str::len);
                if old[end..] == new[revised..] {
                    return Some((start..end, start..revised));
                }
                if old[start..] == new[revised..] {
                    return Some((start..start, start..revised));
                }
                if old[end..] == new[start..] {
                    return Some((start..end, start..start));
                }
                return None;
            }
        }
    }
}
