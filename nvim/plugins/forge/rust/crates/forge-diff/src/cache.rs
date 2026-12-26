//! Cache eviction releases only cache ownership. Consumer handles retain their admission charge.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use crate::comparison::{Diff, state::Decisions, store::ComparisonKey};
use crate::raw::RawDiff;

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

pub(crate) struct AnalysisCache {
    limits: CacheLimits,
    accounting: Arc<Mutex<CacheUsage>>,
    clock: u64,
    comparisons: HashMap<Arc<ComparisonKey>, (u64, Arc<Diff>)>,
}

/// Bounds retained comparisons and accounts for every live result.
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

    /// Charge a live raw comparison without evicting cached results.
    ///
    /// Only a successful retaining subscriber can request eviction at publication.
    pub(crate) fn charge_raw(&self, diff: &RawDiff) -> AnalysisReservation {
        let bytes = AnalysisBytes {
            source: diff.retained_source_bytes(),
            result: diff.retained_result_bytes(),
        };
        self.cache
            .lock()
            .expect("analysis store poisoned")
            .charge(bytes, 1)
    }

    /// Charge live derived decisions, whose sources the raw comparison already covers.
    pub(crate) fn charge_result(&self, result: usize) -> AnalysisReservation {
        self.cache
            .lock()
            .expect("analysis store poisoned")
            .charge(AnalysisBytes { source: 0, result }, 0)
    }

    pub fn publish(&self, key: Arc<ComparisonKey>, diff: Arc<Diff>, speculative: bool) -> usize {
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

    pub fn usage(&self) -> CacheUsage {
        self.cache.lock().expect("analysis store poisoned").usage()
    }
}

/// Tracks one live analysis and its source and result allocations independently from cache retention.
pub struct AnalysisReservation {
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

    pub fn observe(&mut self, profile: forge_syntax::profile::Profile) {
        self.2.profile = profile;
    }

    pub fn structural_rows(
        &self,
        index: usize,
        hide_renames: bool,
    ) -> Option<&[crate::LineComparison]> {
        let hunk = self.decisions()?.hunks.get(index)?;
        if hide_renames {
            hunk.renamed.as_deref().or(hunk.structural.as_deref())
        } else {
            hunk.structural.as_deref()
        }
    }

    /// Displaced originals and destinations must fall back together, even across pages.
    pub fn structural_cost(&self, index: usize) -> usize {
        self.decisions()
            .and_then(|d| d.hunks.get(index))
            .map_or(0, |h| h.shared_cost)
    }

    pub fn replacement(&self, index: usize) -> Option<&crate::intraline::Replacement> {
        self.decisions()?.hunks.get(index)?.replacement.as_ref()
    }

    pub fn extractions(&self) -> &[crate::Extraction] {
        self.decisions()
            .map_or(&[], |decisions| decisions.extractions.as_slice())
    }

    pub fn moved_comment(&self, line: usize) -> Option<&crate::LineComparison> {
        self.decisions()?.comments.get(&line)
    }

    pub(crate) fn owned(diff: RawDiff, reservation: Option<AnalysisReservation>) -> Self {
        Self(
            Arc::new(RetainedAnalysis {
                diff,
                _reservation: reservation,
            }),
            None,
            Retention::default(),
        )
    }

    pub(crate) fn attach(
        &mut self,
        rows: Arc<Decisions>,
        charge: Option<Arc<AnalysisReservation>>,
    ) {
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
    pub(crate) fn new(limits: CacheLimits) -> Self {
        Self {
            limits,
            accounting: Arc::new(Mutex::new(CacheUsage::default())),
            clock: 0,
            comparisons: HashMap::new(),
        }
    }

    pub(crate) fn usage(&self) -> CacheUsage {
        let mut usage = *self
            .accounting
            .lock()
            .expect("analysis accounting poisoned");
        usage.cached_entries = self.comparisons.len();
        usage
    }

    fn charge(&self, bytes: AnalysisBytes, entries: usize) -> AnalysisReservation {
        let mut usage = self
            .accounting
            .lock()
            .expect("analysis accounting poisoned");
        usage.admitted_entries += entries;
        usage.bytes.source += bytes.source;
        usage.bytes.result += bytes.result;
        AnalysisReservation {
            accounting: self.accounting.clone(),
            bytes,
            entries,
        }
    }

    fn evict_oldest(&mut self) -> bool {
        let oldest = self
            .comparisons
            .iter()
            .min_by_key(|(_, (used, _))| *used)
            .map(|(key, _)| Arc::clone(key));
        oldest.is_some_and(|key| self.comparisons.remove(&key).is_some())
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
