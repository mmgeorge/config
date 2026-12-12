//! Bind broker observations to shared syntax. Reuse graph results only for verified source views.

#[cfg(test)]
mod tests;

use super::FunctionBody;
use crate::storage::objects::{FileStamp, source_stamp};
use crate::trace::TraceStore;
use anyhow::Result;
use forge_diff::source::{Representation, SourceError, SourceVersion};
use forge_diff::syntax::{
    DeclarationAnalysis, SourceProvider, DeclarationComment, DeclarationContract, DeclarationIndex,
    DeclarationIndexTiming,
};
use std::{
    collections::{BTreeMap, VecDeque},
    future::Future,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Instant,
};

tokio::task_local! {
    static ACTIVE: Arc<PlanAnalysisCache>;
}

/// Keep the previous resolver cache's entry budget. Evict one oldest entry at a time.
const CAPACITY: usize = 512;

#[derive(Default)]
pub(crate) struct PlanAnalysisCache {
    pub(super) presentations: super::calls::PresentationCache,
    pub(crate) resolution: crate::declaration::ResolutionCache,
    analysis: Mutex<AnalysisStore>,
    runtime: Option<Arc<forge_diff::syntax::SourceAnalysis>>,
    inputs: Mutex<Entries<Input, Arc<Observed>>>,
    drafts: Mutex<Entries<PathBuf, (FileStamp, Arc<Observed>)>>,
    objects: Mutex<Entries<String, Arc<Observed>>>,
    trace: Option<(Arc<TraceStore>, String)>,
}

#[derive(Clone, Eq, PartialEq, Ord, PartialOrd)]
struct Input(Arc<String>);

impl std::borrow::Borrow<str> for Input {
    fn borrow(&self) -> &str {
        &self.0
    }
}

struct Observed {
    text: Input,
    version: Result<SourceVersion, SourceError>,
    local: Mutex<Vec<Arc<forge_diff::syntax::ParsedSource>>>,
}

impl SourceProvider for PlanAnalysisCache {
    fn budget(&self) -> forge_diff::workers::WorkBudget {
        super::resolution_deadline::ResolutionDeadline::budget()
    }

    fn acquire(
        &self,
        language: forge_diff::syntax::SyntaxLanguage,
        text: &str,
    ) -> Result<Arc<forge_diff::syntax::ParsedSource>, forge_diff::syntax::SyntaxError> {
        use forge_diff::syntax::{ParsedSource, SyntaxError};
        let budget = self.budget();
        budget.check().map_err(|_| SyntaxError::Deadline)?;
        let input = self.observe(text);
        let version = input.version.clone().map_err(|error| SyntaxError::Language(error.to_string()))?;
        if let Some(runtime) = &self.runtime {
            return runtime.parse_inline(version, language, &budget);
        }
        // Standalone plan stores have no runtime or worker pool.
        if let Some(root) = input.local.lock().unwrap().iter().find(|root| root.language() == language) {
            return Ok(root.clone());
        }
        let root = ParsedSource::standalone(version, language, &budget)?;
        input.local.lock().unwrap().push(root.clone());
        Ok(root)
    }
}

impl PlanAnalysisCache {
    pub(crate) fn account(&self, counts: &mut crate::service::PlanCacheCounts) {
        counts.presentations += self.presentations.entry_count();
        counts.resolvers += self.resolution.entry_count();
        counts.analyses += self.analysis.lock().expect("analysis cache poisoned").order.len();
        counts.inputs += self.inputs.lock().expect("input cache poisoned").values.len();
        counts.drafts += self.drafts.lock().expect("draft cache poisoned").values.len();
        counts.objects += self.objects.lock().expect("object cache poisoned").values.len();
    }

    pub(crate) fn new(trace: Arc<TraceStore>, session: String, runtime: Option<Arc<forge_diff::syntax::SourceAnalysis>>) -> Self {
        Self { runtime, trace: Some((trace, session)), ..Self::default() }
    }

    pub(crate) async fn scope<T>(self: Arc<Self>, work: impl Future<Output = T>) -> T {
        forge_diff::syntax::INPUTS.scope(self.clone(), ACTIVE.scope(self, work)).await
    }

    pub(crate) fn run<T>(self: Arc<Self>, work: impl FnOnce() -> T) -> T {
        forge_diff::syntax::INPUTS.sync_scope(self.clone(), || ACTIVE.sync_scope(self, work))
    }

    /// Bind a draft, immutable object or transformation to one shared byte allocation.
    fn observe(&self, text: &str) -> Arc<Observed> {
        if let Some(input) = self.inputs.lock().unwrap().values.get(text) {
            return input.clone();
        }
        let key = Input(Arc::new(text.to_owned()));
        let value = Arc::new(Observed {
            version: SourceVersion::from_shared(key.0.clone(), Representation::Raw),
            text: key.clone(),
            local: Mutex::default(),
        });
        let mut inputs = self.inputs.lock().unwrap();
        if let Some(existing) = inputs.values.get(text) {
            return existing.clone();
        }
        inputs.insert(key, value.clone());
        value
    }

    pub(crate) fn log(&self, kind: &str, path: &str, hit: bool, started: Instant) {
        if let Some((trace, session)) = &self.trace
            && trace.is_enabled()
        {
            trace.record_ref(session, "plan.cache.lookup", &serde_json::json!({
                "kind": kind, "stage_item": path, "cached": hit,
                "duration_ms": started.elapsed().as_secs_f64() * 1000.0,
            }));
        }
    }

    /// Only immutable object identities supplied by the capture store are accepted here.
    pub(super) fn object(&self, id: &str, load: impl FnOnce() -> Result<String>) -> Result<String> {
        let started = Instant::now();
        if let Ok(entries) = self.objects.lock()
            && let Some(text) = entries.values.get(id).cloned()
        {
            drop(entries);
            self.log("object", id, true, started);
            return Ok(text.text.0.as_ref().clone());
        }
        let text = load()?;
        if let Ok(mut entries) = self.objects.lock() {
            entries.insert(id.into(), self.observe(&text));
        }
        self.log("object", id, false, started);
        Ok(text)
    }

    pub(super) fn remember_write(&self, path: &Path, file: &std::fs::File, text: &str) {
        if let Ok(stamp) = crate::storage::objects::handle_stamp(file)
            && source_stamp(path).is_ok_and(|current| current == stamp)
            && let Ok(mut entries) = self.drafts.lock()
        {
            entries.insert(path.into(), (stamp, self.observe(text)));
        }
    }

    /// Only initial draft observation may trust a stamp. Commit reads bypass this method.
    pub(super) fn read_draft(&self, path: &Path) -> Result<String> {
        let started = Instant::now();
        let Ok(before) = source_stamp(path) else {
            self.log("draft", &path.to_string_lossy(), false, started);
            return Ok(std::fs::read_to_string(path)?);
        };
        if let Ok(entries) = self.drafts.lock()
            && let Some((stamp, text)) = entries.values.get(path)
            && *stamp == before
        {
            let text = text.clone();
            drop(entries);
            self.log("draft", &path.to_string_lossy(), true, started);
            return Ok(text.text.0.as_ref().clone());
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
            entries.insert(path.into(), (before, self.observe(&text)));
        }
        self.log("draft", &path.to_string_lossy(), false, started);
        Ok(text)
    }
}

pub(crate) use forge_diff::syntax::{Callables, Indexed, Positions};

type Slot<T> = Mutex<Option<Arc<T>>>;

#[derive(Default)]
struct Analysis {
    proposal: once_cell::sync::OnceCell<(String, Vec<FunctionBody>)>,
    exposure: Slot<super::conformance::Exposure>,
}

/// Look up borrowed text without allocating a copy on every hit. The same path can
/// have simultaneous baseline, proposal and workspace versions.
#[derive(Default)]
struct AnalysisStore {
    paths: BTreeMap<String, BTreeMap<Input, Arc<Analysis>>>,
    order: VecDeque<(String, Input)>,
}

impl AnalysisStore {
    fn entry(&mut self, path: &str, text: Input) -> Arc<Analysis> {
        if let Some(value) = self.paths.get(path).and_then(|versions| versions.get(&text)) {
            return value.clone();
        }
        let value = Arc::new(Analysis::default());
        self.paths.entry(path.into()).or_default().insert(text.clone(), value.clone());
        self.order.push_back((path.into(), text));
        if self.order.len() > CAPACITY
            && let Some((path, text)) = self.order.pop_front()
            && let Some(versions) = self.paths.get_mut(&path)
        {
            versions.remove(&text);
            if versions.is_empty() {
                self.paths.remove(&path);
            }
        }
        value
    }
}

struct Entries<K, V> {
    values: BTreeMap<K, V>,
    order: VecDeque<K>,
}

impl<K, V> Default for Entries<K, V> {
    fn default() -> Self {
        Self { values: BTreeMap::new(), order: VecDeque::new() }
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

pub(super) fn exposure(
    path: &str,
    text: &str,
    current: impl FnOnce(&super::conformance::Exposure) -> Result<bool>,
    build: impl FnOnce() -> Result<super::conformance::Exposure>,
) -> Result<Arc<super::conformance::Exposure>> {
    let started = Instant::now();
    let Some(cache) = active() else { return build().map(Arc::new) };
    let observed = cache.observe(text);
    let entry = cache.analysis.lock().ok().map(|mut store| store.entry(path, observed.text.clone()));
    let Some(entry) = entry else { return build().map(Arc::new) };
    let previous = entry.exposure.lock().ok().and_then(|slot| slot.clone());
    if let Some(previous) = previous
        && current(&previous)?
    {
        cache.log("exposure", path, true, started);
        return Ok(previous);
    }
    let value = Arc::new(build()?);
    if let Ok(mut slot) = entry.exposure.lock() {
        *slot = Some(value.clone());
    }
    cache.log("exposure", path, false, started);
    Ok(value)
}

pub(crate) fn active() -> Option<Arc<PlanAnalysisCache>> {
    ACTIVE.try_with(Arc::clone).ok()
}

pub(crate) fn worker<T>(work: impl FnOnce() -> T) -> impl FnOnce() -> T {
    let cache = ACTIVE.try_with(Arc::clone).ok();
    move || match cache {
        Some(cache) => cache.run(work),
        None => work(),
    }
}

pub(crate) fn indexed(
    path: &str,
    text: &str,
    timing: &mut DeclarationIndexTiming,
) -> Result<(Arc<Indexed>, bool)> {
    project(path, text, "index", |analysis| analysis.indexed(timing))
        .map_err(|error| anyhow::anyhow!("{path}: {error:?}"))
}

pub(crate) fn index(path: &str, text: &str) -> Result<Arc<DeclarationIndex>> {
    Ok(indexed(path, text, &mut DeclarationIndexTiming::default())?.0.index.clone())
}

pub(crate) fn overview(path: &str, source: &str) -> Result<Arc<String>> {
    project(path, source, "overview", |analysis| analysis.overview()).map(|pair| pair.0)
}

pub(super) fn formatted(path: &str, source: &str, width: usize) -> Result<String> {
    let text = overview(path, source)?;
    project(path, &text, "formatted", |analysis| analysis.formatted(width))
        .map(|pair| (*pair.0).clone())
        .map_err(|error| anyhow::anyhow!("format captured declarations for {path}: {error}"))
}

pub(crate) fn contract(path: &str, text: &str) -> Result<Arc<DeclarationContract>> {
    project(path, text, "contract", |analysis| analysis.contract()).map(|pair| pair.0)
}

pub(super) fn validated(path: &str, text: &str) -> Result<String> {
    project(path, text, "declarations", |analysis| analysis.declarations()).map(|pair| (*pair.0).clone())
}

pub(super) fn proposal(
    path: &str,
    text: &str,
    parse: impl FnOnce() -> Result<(String, Vec<FunctionBody>)>,
) -> Result<(String, Vec<FunctionBody>)> {
    let Some(cache) = active() else { return parse() };
    let started = Instant::now();
    let input = cache.observe(text);
    let entry = cache.analysis.lock().unwrap().entry(path, input.text.clone());
    let mut hit = true;
    let value = entry.proposal.get_or_try_init(|| {
        hit = false;
        parse()
    });
    cache.log("proposal", path, hit, started);
    value.cloned()
}

pub(crate) fn callables(path: &str, text: &str) -> Result<Arc<Callables>> {
    project(path, text, "callables", |analysis| analysis.callables()).map(|pair| pair.0)
}

pub(super) fn comments(path: &str, text: &str) -> Result<Arc<Vec<DeclarationComment>>> {
    project(path, text, "comments", |analysis| analysis.comments()).map(|pair| pair.0)
}

fn project<T>(
    path: &str,
    text: &str,
    kind: &str,
    build: impl FnOnce(&DeclarationAnalysis) -> Result<(Arc<T>, bool), forge_diff::syntax::SyntaxError>,
) -> Result<(Arc<T>, bool)> {
    let started = Instant::now();
    let cache = active();
    let result = DeclarationAnalysis::for_input(path, text).and_then(|analysis| build(&analysis));
    if let Some(cache) = cache {
        cache.log(kind, path, result.as_ref().is_ok_and(|pair| pair.1), started);
    }
    super::resolution_deadline::ResolutionDeadline::check()?;
    result.map_err(|error| anyhow::anyhow!("{error:?}"))
}
