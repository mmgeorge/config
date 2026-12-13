//! Bind broker observations to shared syntax. Reuse graph results only for verified source views.

#[cfg(test)]
mod tests;

use crate::storage::objects::{FileStamp, source_stamp};
use anyhow::Result;
use forge_trace::TraceStore;
use std::{
    collections::{BTreeMap, VecDeque},
    future::Future,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Instant,
};

use forge_plan::analysis::PlanAnalysisCache as DeclarationCache;
use forge_plan::analysis::{CAPACITY, Observed};
pub use forge_plan::analysis::{PlanCacheCounts, overview};

/// Own workspace observations separately from reusable declaration analysis.
#[derive(Default)]
pub(crate) struct PlanAnalysisCache {
    pub(crate) declarations: Arc<DeclarationCache>,
    drafts: Mutex<Entries<PathBuf, (FileStamp, Arc<Observed>)>>,
    objects: Mutex<Entries<String, Arc<Observed>>>,
}
impl PlanAnalysisCache {
    pub(crate) fn account(&self, counts: &mut PlanCacheCounts) {
        self.declarations.account(counts);
        counts.drafts += self
            .drafts
            .lock()
            .expect("draft cache poisoned")
            .values
            .len();
        counts.objects += self
            .objects
            .lock()
            .expect("object cache poisoned")
            .values
            .len();
    }

    pub(crate) fn new(
        trace: Arc<TraceStore>,
        session: String,
        runtime: Option<Arc<forge_syntax::syntax::SourceAnalysis>>,
    ) -> Self {
        Self {
            declarations: Arc::new(DeclarationCache::new(
                super::diagnostics(trace),
                session,
                runtime,
            )),
            ..Self::default()
        }
    }

    pub(crate) async fn scope<T>(self: Arc<Self>, work: impl Future<Output = T>) -> T {
        self.declarations.clone().scope(work).await
    }

    pub(crate) fn run<T>(self: Arc<Self>, work: impl FnOnce() -> T) -> T {
        self.declarations.clone().run(work)
    }
    /// Only immutable object identities supplied by the capture store are accepted here.
    pub(super) fn object(&self, id: &str, load: impl FnOnce() -> Result<String>) -> Result<String> {
        let started = Instant::now();
        if let Ok(entries) = self.objects.lock()
            && let Some(text) = entries.values.get(id).cloned()
        {
            drop(entries);
            self.declarations.log("object", id, true, started);
            return Ok(text.text().to_owned());
        }
        let text = load()?;
        if let Ok(mut entries) = self.objects.lock() {
            entries.insert(id.into(), self.declarations.observe(&text));
        }
        self.declarations.log("object", id, false, started);
        Ok(text)
    }

    pub(super) fn remember_write(&self, path: &Path, file: &std::fs::File, text: &str) {
        if let Ok(stamp) = crate::storage::objects::handle_stamp(file)
            && source_stamp(path).is_ok_and(|current| current == stamp)
            && let Ok(mut entries) = self.drafts.lock()
        {
            entries.insert(path.into(), (stamp, self.declarations.observe(text)));
        }
    }

    /// Only initial draft observation may trust a stamp. Commit reads bypass this method.
    pub(super) fn read_draft(&self, path: &Path) -> Result<String> {
        let started = Instant::now();
        let Ok(before) = source_stamp(path) else {
            self.declarations
                .log("draft", &path.to_string_lossy(), false, started);
            return Ok(std::fs::read_to_string(path)?);
        };
        if let Ok(entries) = self.drafts.lock()
            && let Some((stamp, text)) = entries.values.get(path)
            && *stamp == before
        {
            let text = text.clone();
            drop(entries);
            self.declarations
                .log("draft", &path.to_string_lossy(), true, started);
            return Ok(text.text().to_owned());
        }
        use std::io::Read;
        let mut file = std::fs::File::open(path)?;
        let opened = crate::storage::objects::handle_stamp(&file).ok();
        let mut text = String::new();
        file.read_to_string(&mut text)?;
        if opened.as_ref() == Some(&before)
            && crate::storage::objects::handle_stamp(&file).is_ok_and(|stamp| stamp == before)
            && source_stamp(path).is_ok_and(|after| after == before)
            && let Ok(mut entries) = self.drafts.lock()
        {
            entries.insert(path.into(), (before, self.declarations.observe(&text)));
        }
        self.declarations
            .log("draft", &path.to_string_lossy(), false, started);
        Ok(text)
    }
}

struct Entries<K, V> {
    values: BTreeMap<K, V>,
    order: VecDeque<K>,
}

impl<K, V> Default for Entries<K, V> {
    fn default() -> Self {
        Self {
            values: BTreeMap::new(),
            order: VecDeque::new(),
        }
    }
}

impl<K: Ord + Clone, V> Entries<K, V> {
    fn insert(&mut self, key: K, value: V) {
        if self.values.insert(key.clone(), value).is_none() {
            self.order.push_back(key);
            if self.order.len() > CAPACITY
                && let Some(old) = self.order.pop_front()
            {
                self.values.remove(&old);
            }
        }
    }
}
