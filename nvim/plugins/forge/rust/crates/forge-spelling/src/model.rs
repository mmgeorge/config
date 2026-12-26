use crate::{
    TextError,
    contract::{CorrectRequest, CorrectionDecision, CorrectionIdentity, CorrectionReason},
    token,
};
use sha2::{Digest, Sha256};
use std::{
    collections::{HashMap, HashSet},
    io::{BufRead, Cursor},
    sync::atomic::{AtomicBool, Ordering},
};
use symspell_rs::{SymSpell, Verbosity};

const UNIGRAM: &[u8] = include_bytes!("../assets/frequency_dictionary_en_82_765.txt");
const BIGRAM: &[u8] = include_bytes!("../assets/frequency_bigramdictionary_en_243_342.txt");
const HARPER_VOCABULARY: &str = include_str!("../assets/harper-3.2.0.txt");
const UNIGRAM_CHECKSUM: &str = "5eb7d9ca29ba3aee23d11b8b3d3aa048d7e94538b468eeffd9e07f76de7d5125";
const BIGRAM_CHECKSUM: &str = "c7775c2d4d25930146ae07de85c228330f9b8b6a81c3cc8f6fa52e10246e3de8";
const HARPER_CHECKSUM: &str = "74ea4c41b0279cb3d59a5d7279b8d458eb4dc0984971cdc4fdd2f9aae301efdd";
pub(crate) const MODEL_REVISION: &str = "en-US-bigram-8";

/// Own the validated immutable lexical and contextual base shared by terminology profiles.
pub(crate) struct Model {
    dictionary: SymSpell,
    unigram: HashMap<String, f64>,
    recognized: HashSet<&'static str>,
    bigram: HashMap<(String, String), f64>,
    predecessor: HashMap<String, f64>,
    total: f64,
    revision: String,
    candidates: crate::cache::Memo<String, Vec<symspell_rs::Suggestion>>,
    contexts: crate::cache::Memo<(String, String), f64>,
}
impl Model {
    /// Validate complete input streams before publishing any candidate dictionary.
    pub(crate) fn load(
        unigram: impl BufRead,
        bigram: impl BufRead,
        closed: &AtomicBool,
    ) -> Result<Self, TextError> {
        let mut dictionary = SymSpell::new(2, None, 7, 1);
        let mut frequencies = HashMap::new();
        let mut contexts = HashMap::new();
        let mut predecessor = HashMap::new();
        let mut digest = Sha256::new();
        let mut total = 0.0;
        if format!("{:x}", Sha256::digest(HARPER_VOCABULARY.as_bytes())) != HARPER_CHECKSUM {
            return Err(TextError::Checksum);
        }
        let mut recognized = HashSet::new();
        for word in HARPER_VOCABULARY.lines() {
            if closed.load(Ordering::Acquire) {
                return Err(TextError::Closed);
            }
            recognized.insert(word);
        }
        digest.update(HARPER_VOCABULARY.as_bytes());
        digest.update([0]);
        for (ordinal, line) in unigram.lines().enumerate() {
            if closed.load(Ordering::Acquire) {
                return Err(TextError::Closed);
            }
            let line = line?;
            digest.update(line.as_bytes());
            digest.update(b"\n");
            let fields: Vec<_> = line.split_whitespace().collect();
            if fields.len() != 2 {
                return Err(TextError::Dictionary {
                    line: ordinal + 1,
                    message: "expected word and count".into(),
                });
            }
            let count: usize = fields[1].parse().map_err(|_| TextError::Dictionary {
                line: ordinal + 1,
                message: "invalid frequency".into(),
            })?;
            if count == 0 || fields[0].to_lowercase() != fields[0] {
                return Err(TextError::Dictionary {
                    line: ordinal + 1,
                    message: "word must be lowercase with a positive frequency".into(),
                });
            }
            dictionary.create_dictionary_entry(fields[0], count);
            *frequencies.entry(fields[0].to_owned()).or_insert(0.0) += count as f64;
            total += count as f64;
        }
        if frequencies.is_empty() {
            return Err(TextError::Dictionary {
                line: 0,
                message: "empty vocabulary".into(),
            });
        }
        for (ordinal, line) in bigram.lines().enumerate() {
            if closed.load(Ordering::Acquire) {
                return Err(TextError::Closed);
            }
            let line = line?;
            digest.update(line.as_bytes());
            digest.update(b"\n");
            let fields: Vec<_> = line.split_whitespace().collect();
            if fields.len() != 3 {
                return Err(TextError::Dictionary {
                    line: ordinal + 1,
                    message: "expected two words and count".into(),
                });
            }
            let count: usize = fields[2].parse().map_err(|_| TextError::Dictionary {
                line: ordinal + 1,
                message: "invalid bigram frequency".into(),
            })?;
            if count == 0 {
                return Err(TextError::Dictionary {
                    line: ordinal + 1,
                    message: "bigram frequency must be positive".into(),
                });
            }
            *contexts
                .entry((fields[0].to_owned(), fields[1].to_owned()))
                .or_insert(0.0) += count as f64;
            *predecessor.entry(fields[0].to_owned()).or_insert(0.0) += count as f64;
        }
        if contexts.is_empty() {
            return Err(TextError::Dictionary {
                line: 0,
                message: "empty contextual model".into(),
            });
        }
        let revision = format!("{:x}", digest.finalize());
        Ok(Self {
            dictionary,
            unigram: frequencies,
            recognized,
            bigram: contexts,
            predecessor,
            total,
            revision,
            candidates: crate::cache::Memo::new(256),
            contexts: crate::cache::Memo::new(1024),
        })
    }

    /// Load the reproducible offline assets bundled with the executable.
    pub(crate) fn bundled(closed: &AtomicBool) -> Result<Self, TextError> {
        if format!("{:x}", Sha256::digest(UNIGRAM)) != UNIGRAM_CHECKSUM
            || format!("{:x}", Sha256::digest(BIGRAM)) != BIGRAM_CHECKSUM
        {
            return Err(TextError::Checksum);
        }
        Self::load(Cursor::new(UNIGRAM), Cursor::new(BIGRAM), closed)
    }

    /// Get the content identity of the frequency model and protected vocabulary.
    pub(crate) fn revision(&self) -> &str {
        &self.revision
    }

    /// Preserve recognized spellings while correcting unknown words and applying explicit rules.
    pub(crate) fn correct(
        &self,
        request: CorrectRequest,
        terminology: &HashSet<String>,
        overlay: Option<&SymSpell>,
        closed: &AtomicBool,
    ) -> Result<CorrectionDecision, TextError> {
        let (words, position) =
            token::target(&request.context, &request.target, &request.protected)?;
        let original = words[position].text;
        let identity = CorrectionIdentity {
            profile: request.profile,
            profile_revision: request.profile_revision,
            occurrence: request.occurrence,
            model_revision: MODEL_REVISION.into(),
            dictionary_revision: self.revision.clone(),
        };
        if closed.load(Ordering::Acquire) {
            return Err(TextError::Closed);
        }
        if !token::supports_english_correction(original) {
            return Ok(CorrectionDecision::Unchanged { identity });
        }
        let normalized = original.to_lowercase();
        let protected_word = self.recognizes(&normalized, terminology);
        if original.starts_with(|letter: char| letter.is_ascii_lowercase())
            && original.bytes().any(|letter| letter.is_ascii_uppercase())
            && original.bytes().all(|letter| letter.is_ascii_alphabetic())
        {
            if !protected_word
                && let Some(replacement) = self.correct_identifier(original, terminology, overlay)
            {
                return Ok(CorrectionDecision::Replace {
                    identity,
                    original: original.into(),
                    replacement,
                    reasons: vec![CorrectionReason::Spelling],
                });
            }
            return Ok(CorrectionDecision::Unchanged { identity });
        }
        let mut candidates = self.suggestions(&normalized, overlay);
        if !candidates
            .iter()
            .any(|candidate| candidate.term == normalized)
        {
            candidates.push(symspell_rs::Suggestion {
                term: normalized.clone(),
                distance: 0,
                count: 0,
            });
        }
        let contraction = match normalized.as_str() {
            "im" => Some("i'm"),
            "ive" => Some("i've"),
            "cant" => Some("can't"),
            "dont" => Some("don't"),
            "wont" => Some("won't"),
            "isnt" => Some("isn't"),
            "arent" => Some("aren't"),
            "wasnt" => Some("wasn't"),
            "werent" => Some("weren't"),
            "doesnt" => Some("doesn't"),
            "didnt" => Some("didn't"),
            "havent" => Some("haven't"),
            "hasnt" => Some("hasn't"),
            "hadnt" => Some("hadn't"),
            "couldnt" => Some("couldn't"),
            "wouldnt" => Some("wouldn't"),
            "shouldnt" => Some("shouldn't"),
            "mustnt" => Some("mustn't"),
            "neednt" => Some("needn't"),
            _ => None,
        };
        if let Some(contraction) = contraction {
            candidates.retain(|candidate| candidate.term == contraction);
            if candidates.is_empty() {
                candidates.push(symspell_rs::Suggestion {
                    term: contraction.into(),
                    distance: 1,
                    count: 0,
                });
            }
        } else if protected_word {
            candidates.retain(|candidate| candidate.term == normalized);
        }
        let start = token::sentence_start(&request.context, request.target.start);
        let left = position
            .checked_sub(1)
            .filter(|previous| words[*previous].offset >= start)
            .map(|previous| words[previous].text.to_lowercase());
        let right = words
            .get(position + 1)
            .filter(|next| {
                !request.context[request.target.end..next.offset].contains(['.', '!', '?'])
            })
            .map(|next| next.text.to_lowercase());
        let score = |candidate: &symspell_rs::Suggestion| {
            let lexical = if let Some(left) = &left {
                self.conditional(left, &candidate.term).ln()
            } else {
                0.3 * self.probability(&candidate.term).ln()
            };
            let lexical = lexical
                + right
                    .as_ref()
                    .map_or(0.0, |right| self.conditional(&candidate.term, right).ln());
            let prior = if candidate.term == normalized {
                0.0
            } else {
                -self.edit_prior(&normalized, &candidate.term, candidate.distance)
            };
            // Offset the 2.0 insertion penalty without cancelling the second edit penalty.
            let dictionary_bonus =
                if candidate.distance > 0 && terminology.contains(&candidate.term) {
                    2.5 / candidate.distance as f64
                } else {
                    0.0
                };
            lexical + prior + dictionary_bonus
        };
        let mut selected = &candidates[0];
        let mut selected_score = score(selected);
        for candidate in &candidates {
            if closed.load(Ordering::Acquire) {
                return Err(TextError::Closed);
            }
            let value = score(candidate);
            if value > selected_score || value == selected_score && candidate.term == normalized {
                selected = candidate;
                selected_score = value;
            }
        }
        let mut replacement = token::preserve_case(original, &selected.term);
        let mut reasons = Vec::new();
        if selected.term != normalized {
            reasons.push(if self.unigram.contains_key(&normalized) {
                CorrectionReason::ContextualChoice
            } else {
                CorrectionReason::Spelling
            });
        }
        if original == "i" {
            replacement = "I".into();
            reasons.push(CorrectionReason::StandaloneI);
        }
        if matches!(
            replacement.to_lowercase().replace('\u{2019}', "'").as_str(),
            "i'm" | "i'll" | "i've" | "i'd" | "i'd've" | "i'll've"
        ) && replacement.starts_with('i')
        {
            replacement.replace_range(..1, "I");
            reasons.push(CorrectionReason::FirstPersonContraction);
        }
        if request.target.start == start
            && let Some(first) = replacement.chars().next()
            && first.is_alphabetic()
        {
            let capitalized = first
                .to_uppercase()
                .chain(replacement[first.len_utf8()..].chars())
                .collect::<String>();
            if capitalized != replacement {
                reasons.push(CorrectionReason::SentenceStart);
                replacement = capitalized;
            }
        }
        if replacement == original {
            return Ok(CorrectionDecision::Unchanged { identity });
        }
        Ok(CorrectionDecision::Replace {
            identity,
            original: original.into(),
            replacement,
            reasons,
        })
    }

    /// Protect both complete words and identifier parts before ranking suggestions.
    fn recognizes(&self, normalized: &str, terminology: &HashSet<String>) -> bool {
        let canonical = normalized.replace('\u{2019}', "'");
        self.unigram.contains_key(&canonical)
            || self.recognized.contains(canonical.as_str())
            || terminology.contains(normalized)
    }

    /// Replace one unknown part while preserving all other bytes of a lower camel case word.
    fn correct_identifier(
        &self,
        original: &str,
        terminology: &HashSet<String>,
        overlay: Option<&SymSpell>,
    ) -> Option<String> {
        let mut unknown = None;
        let mut start = 0;
        for end in original
            .match_indices(|letter: char| letter.is_ascii_uppercase())
            .map(|(offset, _)| offset)
            .chain([original.len()])
        {
            let part = &original[start..end];
            let normalized = part.to_ascii_lowercase();
            if !self.recognizes(&normalized, terminology) {
                if unknown.is_some() || part.len() == 1 {
                    return None;
                }
                unknown = Some((start..end, normalized));
            }
            start = end;
        }
        let (range, spelling) = unknown?;
        let mut candidates = self.suggestions(&spelling, overlay);
        candidates.retain(|candidate| {
            candidate.distance == 1 && candidate.term.bytes().all(|byte| byte.is_ascii_lowercase())
        });
        let selected = candidates.iter().max_by_key(|candidate| candidate.count)?;
        if candidates.len() > 1
            && (!removes_duplicate(&spelling, &selected.term)
                || candidates
                    .iter()
                    .any(|other| other.term != selected.term && other.count == selected.count))
        {
            return None;
        }
        let mut replacement = original.to_owned();
        let corrected = token::preserve_case(&original[range.clone()], &selected.term);
        replacement.replace_range(range, &corrected);
        Some(replacement)
    }

    /// Merge profile suggestions without caching them across profiles.
    fn suggestions(
        &self,
        normalized: &str,
        overlay: Option<&SymSpell>,
    ) -> Vec<symspell_rs::Suggestion> {
        let mut candidates = self.candidates.get(normalized).unwrap_or_else(|| {
            let candidates =
                self.dictionary
                    .lookup(normalized, Verbosity::All, 2, &None, None, false);
            self.candidates
                .insert(normalized.to_owned(), candidates.clone());
            candidates
        });
        if let Some(overlay) = overlay {
            for candidate in overlay.lookup(normalized, Verbosity::All, 2, &None, None, false) {
                if !candidates
                    .iter()
                    .any(|existing| existing.term == candidate.term)
                {
                    candidates.push(candidate);
                }
            }
        }
        candidates
    }

    /// Smooth unseen words without excluding the user's original spelling.
    fn probability(&self, word: &str) -> f64 {
        (self.unigram.get(word).copied().unwrap_or(1.0) + 1.0) / self.total
    }

    /// Interpolate observed adjacency and unigram probability for sparse contexts.
    fn conditional(&self, left: &str, right: &str) -> f64 {
        let key = (left.to_owned(), right.to_owned());
        if let Some(probability) = self.contexts.get(&key) {
            return probability;
        }
        let count = self
            .bigram
            .get(&(left.to_owned(), right.to_owned()))
            .copied()
            .unwrap_or(0.0);
        let total = self.predecessor.get(left).copied().unwrap_or(0.0).max(1.0);
        let probability = 0.5 * count / total + 0.5 * self.probability(right);
        self.contexts.insert(key, probability);
        probability
    }

    /// Weight spelling edits independently from corpus frequency for unknown words.
    fn edit_prior(&self, original: &str, candidate: &str, distance: usize) -> f64 {
        let original_chars: Vec<_> = original.chars().collect();
        let candidate_chars: Vec<_> = candidate.chars().collect();
        let transposed = original_chars.len() == candidate_chars.len()
            && (0..original_chars.len().saturating_sub(1)).any(|position| {
                let mut changed = original_chars.clone();
                changed.swap(position, position + 1);
                changed == candidate_chars
            });
        let vowel_change = original_chars.len() == candidate_chars.len()
            && original_chars
                .iter()
                .zip(&candidate_chars)
                .filter(|(first, second)| first != second)
                .all(|(first, second)| "aeiouy".contains(*first) && "aeiouy".contains(*second));
        let channel = if transposed {
            0.5
        } else if original_chars.len() != candidate_chars.len() {
            2.0
        } else if vowel_change {
            1.2
        } else {
            6.8
        };
        channel + distance.saturating_sub(1) as f64 * 5.0
    }
}

/// Distinguish a repeated keystroke from competing one-edit matches such as tesst → tests.
fn removes_duplicate(spelling: &str, candidate: &str) -> bool {
    if spelling.len() != candidate.len() + 1 {
        return false;
    }
    let deleted = spelling
        .bytes()
        .zip(candidate.bytes())
        .take_while(|(left, right)| left == right)
        .count();
    deleted > 0 && spelling.as_bytes()[deleted] == spelling.as_bytes()[deleted - 1]
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::contract::{ByteRange, OccurrenceId, ProfileId};

    /// Keep the bundled protection vocabulary when callers replace the frequency assets.
    #[test]
    fn custom_frequency_assets_preserve_harper_words() {
        let model = Model::load(
            Cursor::new("the 100\noch 10\n"),
            Cursor::new("the och 10\n"),
            &AtomicBool::new(false),
        )
        .unwrap();
        let decision = model
            .correct(
                CorrectRequest {
                    profile: ProfileId::try_from("custom".to_owned()).unwrap(),
                    profile_revision: "revision".into(),
                    occurrence: OccurrenceId::try_from("occurrence".to_owned()).unwrap(),
                    context: "the oh ".into(),
                    target: ByteRange { start: 4, end: 6 },
                    protected: Vec::new(),
                },
                &HashSet::new(),
                None,
                &AtomicBool::new(false),
            )
            .unwrap();
        assert!(matches!(decision, CorrectionDecision::Unchanged { .. }));
        assert!(!model.unigram.contains_key("oh"));
        assert_eq!(model.total, 110.0);
    }
}
