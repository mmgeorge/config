//! Exact statistics and evictable handles for authorized source snapshots.
use forge_syntax::source::SourceVersion;
use crate::{cache::AnalysisHandle, source::DocumentPair};

/// Opaque lookup retained by an authorized Git snapshot until eviction.
#[derive(Clone, Copy, Debug)]
pub struct PreparedEdits(crate::cache::AnalysisKey);

impl PreparedEdits {
    pub fn load(self, store: &crate::cache::AnalysisStore) -> Option<AnalysisHandle> {
        store.get(self.0)
    }
}

/// Statistics can keep exact edits for a future view when spare capacity exists.
pub enum CountSource {
    Hit(PreparedEdits),
    Retained(PreparedEdits),
    Transient,
}

pub fn count_changes(
    source: DocumentPair<SourceVersion>,
    store: Option<&crate::cache::AnalysisStore>,
) -> Result<(crate::LineCounts, CountSource), crate::cache::CacheError> {
    let Some(store) = store else {
        return Ok((crate::raw::compute_counts(&source), CountSource::Transient));
    };
    let key = crate::cache::AnalysisKey {
        source: source.as_ref().map(|side| side.identity()),
        matcher: crate::cache::MatcherKey::Lines,
    };
    if let Some(handle) = store.get(key) {
        return Ok((handle.line_counts(), CountSource::Hit(PreparedEdits(key))));
    }
    let Ok(reservation) = store.try_reserve(crate::engine::reservation_bytes(&source)) else {
        return Ok((crate::raw::compute_counts(&source), CountSource::Transient));
    };
    let diff = crate::raw::compute_hunks(source);
    let counts = diff.line_counts();
    store.insert(key, reservation, diff)?;
    Ok((counts, CountSource::Retained(PreparedEdits(key))))
}
