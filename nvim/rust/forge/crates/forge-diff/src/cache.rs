//! Cache eviction releases only cache ownership. Consumer handles retain their admission charge.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use crate::comparison::{Diff, state::Decisions, store::ComparisonKey};
use crate::raw::RawDiff;
use forge_syntax::source::SourceIdentity;
use forge_syntax::syntax::SyntaxLanguage;

/// Distinguish the requested line matcher from each grammar's declaration matcher.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum MatcherKey {
    /// Ordinary line matching.
    Lines,
    /// Declaration matching, including line fallback within the same request.
    Declarations(SyntaxLanguage),
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) struct AnalysisKey {
    pub source: crate::source::DocumentPair<SourceIdentity>,
    /// Comparison strategy used to compute or request this result.
    pub matcher: MatcherKey,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct AnalysisBytes {
    pub source: usize,
    pub result: usize,
}

#[derive(Clone, Copy, Debug)]
pub struct CacheLimits {
    pub entries: usize,
    pub source_bytes: usize,
    pub result_bytes: usize,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct CacheUsage {
    pub admitted_entries: usize,
    pub cached_entries: usize,
    pub bytes: AnalysisBytes,
}

impl std::fmt::Display for CacheError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "diff cache error: {self:?}")
    }
}

impl std::error::Error for CacheError {}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CacheError {
    Saturated,
    AccountingOverflow,
    ForeignReservation,
    InsufficientReservation,
    WrongIdentity,
}

pub(crate) struct AnalysisCache {
    limits: CacheLimits,
    accounting: Arc<Mutex<CacheUsage>>,
    entry: HashMap<AnalysisKey, CachedEntry>,
    clock: u64,
    comparisons: HashMap<Arc<ComparisonKey>, (u64, Arc<Diff>)>,
}

/// Shares one retention budget between repository reads and scheduled display analysis.
/// Cache locks never cover file reads, comparison, or waits on worker completion.
pub struct AnalysisStore {
    cache: Mutex<AnalysisCache>,
}

impl AnalysisStore {
    pub(crate) fn comparison(&self, key: &ComparisonKey) -> Option<Arc<Diff>> {
        let mut cache = self.cache.lock().expect("analysis store poisoned");
        cache.clock = cache.clock.saturating_add(1);
        let clock = cache.clock;
        let (used, diff) = cache.comparisons.get_mut(key)?;
        *used = clock;
        Some(diff.clone())
    }

    /// Charge live work without evicting resident results. Only a successful
    /// retaining subscriber can request eviction at publication.
    pub(crate) fn live(&self, bytes: AnalysisBytes, entries: usize) -> Result<AnalysisReservation, CacheError> {
        self.cache.lock().expect("analysis store poisoned").admit(bytes, entries, false)
    }

    pub(crate) fn reserve_comparison(&self, bytes: usize) -> Result<AnalysisReservation, CacheError> {
        self.live(AnalysisBytes { source: 0, result: bytes }, 0)
    }

    pub(crate) fn publish(&self, key: Arc<ComparisonKey>, diff: Arc<Diff>, speculative: bool) -> usize {
        let mut cache = self.cache.lock().expect("analysis store poisoned");
        let mut evicted = 0;
        loop {
            let usage = cache.usage();
            if usage.admitted_entries <= cache.limits.entries
                && usage.bytes.source <= cache.limits.source_bytes
                && usage.bytes.result <= cache.limits.result_bytes
                && usage.cached_entries < cache.limits.entries
            {
                cache.clock = cache.clock.saturating_add(1);
                let clock = cache.clock;
                cache.comparisons.insert(key, (clock, diff));
                return evicted;
            }
            if speculative || !cache.evict_oldest() {
                return evicted;
            }
            evicted += 1;
        }
    }

    pub fn new(limits: CacheLimits) -> Self {
        Self {
            cache: Mutex::new(AnalysisCache::new(limits)),
        }
    }

    pub(crate) fn get(&self, key: AnalysisKey) -> Option<AnalysisHandle> {
        self.cache.lock().expect("analysis store poisoned").get(key)
    }

    pub fn usage(&self) -> CacheUsage {
        self.cache.lock().expect("analysis store poisoned").usage()
    }

    pub fn limits(&self) -> CacheLimits {
        self.cache.lock().expect("analysis store poisoned").limits
    }


    /// Admits speculative retention only when unused capacity exists, without evicting results.
    pub(crate) fn try_reserve(&self, bytes: AnalysisBytes) -> Result<AnalysisReservation, CacheError> {
        self.cache
            .lock()
            .expect("analysis store poisoned")
            .admit(bytes, 1, true)
    }

    pub(crate) fn insert(
        &self,
        key: AnalysisKey,
        reservation: AnalysisReservation,
        diff: RawDiff,
    ) -> Result<AnalysisHandle, CacheError> {
        self.cache
            .lock()
            .expect("analysis store poisoned")
            .insert(key, reservation, diff)
    }

}

/// Tracks one live analysis and its source and result allocations independently from cache retention.
pub(crate) struct AnalysisReservation {
    entries: usize,
    accounting: Arc<Mutex<CacheUsage>>,
    bytes: AnalysisBytes,
}

#[derive(Clone)]
pub struct AnalysisHandle(
    Arc<RetainedAnalysis>,
    pub(crate) Option<Arc<Decisions>>,
    Retention,
);

pub(crate) type RootHints = [std::sync::Weak<forge_syntax::syntax::ParsedSource>; 2];

#[derive(Clone, Default)]
struct Retention {
    profile: forge_syntax::profile::Profile,
    local: Option<Arc<AnalysisReservation>>,
    overlay: Option<Arc<AnalysisReservation>>,
    roots: RootHints,
}

impl AnalysisHandle {
    /// The observing caller's profile is attached after cache lookup.
    pub fn profile(&self) -> &forge_syntax::profile::Profile {
        &self.2.profile
    }

    pub(crate) fn observe(&mut self, profile: forge_syntax::profile::Profile) {
        self.2.profile = profile;
    }

    pub fn structural_rows(&self, index: usize, hide_renames: bool) -> Option<&[crate::LineComparison]> {
        let hunk = self.decisions()?.hunks.get(index)?;
        if hide_renames {
            hunk.renamed.as_deref().or(hunk.structural.as_deref())
        } else {
            hunk.structural.as_deref()
        }
    }

    /// Displaced originals and destinations must fall back together, even across pages.
    pub fn structural_cost(&self, index: usize) -> usize {
        self.decisions().and_then(|d| d.hunks.get(index)).map_or(0, |h| h.shared_cost)
    }

    pub fn replacement(&self, index: usize) -> Option<&crate::intraline::Replacement> {
        self.decisions()?.hunks.get(index)?.replacement.as_ref()
    }

    pub fn extractions(&self) -> &[crate::Extraction] {
        self.decisions().map_or(&[], |decisions| decisions.extractions.as_slice())
    }

    pub fn moved_comment(&self, line: usize) -> Option<&crate::LineComparison> {
        self.decisions()?.comments.get(&line)
    }

    pub(crate) fn owned(diff: RawDiff, reservation: Option<AnalysisReservation>) -> Self {
        Self(Arc::new(RetainedAnalysis { diff, _reservation: reservation }), None, Retention::default())
    }

    pub(crate) fn attach(&mut self, rows: Arc<Decisions>, charge: Option<Arc<AnalysisReservation>>) {
        self.1 = Some(rows);
        self.2.local = charge;
    }

    pub(crate) fn retain_overlay(&mut self, charge: Option<Arc<AnalysisReservation>>) {
        self.2.overlay = charge;
    }

    pub(crate) fn roots(&self) -> RootHints {
        self.2.roots.clone()
    }

    pub(crate) fn remember_roots(&mut self, roots: RootHints) {
        self.2.roots = roots;
    }

    pub(crate) fn decisions(&self) -> Option<&Decisions> {
        self.1.as_deref()
    }
}

struct RetainedAnalysis {
    diff: RawDiff,
    _reservation: Option<AnalysisReservation>,
}

struct CachedEntry {
    handle: AnalysisHandle,
    used: u64,
}

impl Default for CacheLimits {
    fn default() -> Self {
        Self {
            entries: 4096,
            source_bytes: 128 * 1024 * 1024,
            result_bytes: 64 * 1024 * 1024,
        }
    }
}

impl AnalysisCache {
    pub fn new(limits: CacheLimits) -> Self {
        Self {
            limits,
            accounting: Arc::new(Mutex::new(CacheUsage::default())),
            entry: HashMap::new(),
            clock: 0,
            comparisons: HashMap::new(),
        }
    }

    pub fn usage(&self) -> CacheUsage {
        let mut usage = *self
            .accounting
            .lock()
            .expect("analysis accounting poisoned");
        usage.cached_entries = self.entry.len() + self.comparisons.len();
        usage
    }

    fn admit(
        &self,
        bytes: AnalysisBytes,
        entries: usize,
        speculative: bool,
    ) -> Result<AnalysisReservation, CacheError> {
        let mut usage = self.accounting.lock().expect("analysis accounting poisoned");
        if speculative && (usage.admitted_entries >= self.limits.entries
            || bytes.source > self.limits.source_bytes.saturating_sub(usage.bytes.source)
            || bytes.result > self.limits.result_bytes.saturating_sub(usage.bytes.result))
        {
            return Err(CacheError::Saturated);
        }
        let admitted = usage.admitted_entries.checked_add(entries).ok_or(CacheError::AccountingOverflow)?;
        let source = usage.bytes.source.checked_add(bytes.source).ok_or(CacheError::AccountingOverflow)?;
        let result = usage.bytes.result.checked_add(bytes.result).ok_or(CacheError::AccountingOverflow)?;
        usage.admitted_entries = admitted;
        usage.bytes = AnalysisBytes { source, result };
        Ok(AnalysisReservation { accounting: self.accounting.clone(), bytes, entries })
    }

    fn evict_oldest(&mut self) -> bool {
        let raw = self.entry.iter().min_by_key(|(_, entry)| entry.used);
        let comparison = self.comparisons.iter().min_by_key(|(_, (used, _))| *used);
        if let Some((key, (used, _))) = comparison
            && raw.is_none_or(|(_, entry)| *used < entry.used)
        {
            let key = key.clone();
            return self.comparisons.remove(&key).is_some();
        }
        if let Some((&key, _)) = raw {
            return self.evict(key);
        }
        false
    }

    pub(crate) fn get(&mut self, key: AnalysisKey) -> Option<AnalysisHandle> {
        self.clock = self.clock.saturating_add(1);
        let entry = self.entry.get_mut(&key)?;
        entry.used = self.clock;
        Some(entry.handle.clone())
    }

    /// Validates identity and retained capacities before publishing the result to consumers.
    pub(crate) fn insert(
        &mut self,
        key: AnalysisKey,
        reservation: AnalysisReservation,
        diff: RawDiff,
    ) -> Result<AnalysisHandle, CacheError> {
        if !Arc::ptr_eq(&self.accounting, &reservation.accounting) {
            return Err(CacheError::ForeignReservation);
        }
        if key.source != diff.source().as_ref().map(|side| side.identity()) {
            return Err(CacheError::WrongIdentity);
        }
        if diff.retained_source_bytes() > reservation.bytes.source
            || diff.retained_result_bytes() > reservation.bytes.result
        {
            return Err(CacheError::InsufficientReservation);
        }
        if let Some(existing) = self.get(key) {
            return Ok(existing);
        }
        let handle = AnalysisHandle::owned(diff, Some(reservation));
        let usage = self.usage();
        if usage.admitted_entries <= self.limits.entries
            && usage.bytes.source <= self.limits.source_bytes
            && usage.bytes.result <= self.limits.result_bytes
        {
            self.entry.insert(
                key,
                CachedEntry {
                    handle: handle.clone(),
                    used: self.clock,
                },
            );
        }
        Ok(handle)
    }

    pub(crate) fn evict(&mut self, key: AnalysisKey) -> bool {
        self.entry.remove(&key).is_some()
    }
}

impl std::ops::Deref for AnalysisHandle {
    type Target = RawDiff;

    fn deref(&self) -> &Self::Target {
        &self.0.diff
    }
}

impl Drop for AnalysisReservation {
    fn drop(&mut self) {
        let mut usage = self
            .accounting
            .lock()
            .expect("analysis accounting poisoned");
        usage.admitted_entries -= self.entries;
        usage.bytes.source -= self.bytes.source;
        usage.bytes.result -= self.bytes.result;
    }
}
