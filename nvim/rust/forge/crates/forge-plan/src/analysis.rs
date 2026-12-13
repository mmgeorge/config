//! Bind broker observations to shared syntax. Reuse graph results only for verified source views.

use super::FunctionBody;
use anyhow::Result;
use forge_syntax::source::{Representation, SourceError, SourceVersion};
use forge_syntax::syntax::{
    DeclarationAnalysis, DeclarationComment, DeclarationContract, DeclarationIndex,
    DeclarationIndexTiming, SourceProvider,
};
use std::{
    collections::{BTreeMap, VecDeque},
    future::Future,
    sync::{Arc, Mutex},
    time::Instant,
};

tokio::task_local! {
    static ACTIVE: Arc<PlanAnalysisCache>;
}

/// Keep the previous resolver cache's entry budget. Evict one oldest entry at a time.
pub const CAPACITY: usize = 512;

#[derive(Default)]
pub struct PlanAnalysisCache {
    pub(crate) presentations: super::calls::PresentationCache,
    pub(crate) resolution: crate::declaration::ResolutionCache,
    analysis: Mutex<AnalysisStore>,
    runtime: Option<Arc<forge_syntax::syntax::SourceAnalysis>>,
    inputs: Mutex<Entries<Input, Arc<Observed>>>,
    trace: Option<(Arc<dyn crate::diagnostics::PlanTrace>, String)>,
}

#[derive(Clone, Eq, PartialEq, Ord, PartialOrd)]
struct Input(Arc<String>);

impl std::borrow::Borrow<str> for Input {
    fn borrow(&self) -> &str {
        &self.0
    }
}

pub struct Observed {
    text: Input,
    version: Result<SourceVersion, SourceError>,
    local: Mutex<Vec<Arc<forge_syntax::syntax::ParsedSource>>>,
}

impl Observed {
    /// Borrow the exact bytes retained for a captured source.
    pub fn text(&self) -> &str {
        &self.text.0
    }
}

impl SourceProvider for PlanAnalysisCache {
    fn budget(&self) -> forge_syntax::workers::WorkBudget {
        super::resolution_deadline::ResolutionDeadline::budget()
    }

    fn acquire(
        &self,
        language: forge_syntax::syntax::SyntaxLanguage,
        text: &str,
    ) -> Result<Arc<forge_syntax::syntax::ParsedSource>, forge_syntax::syntax::SyntaxError> {
        use forge_syntax::syntax::{ParsedSource, SyntaxError};
        let budget = self.budget();
        budget.check().map_err(|_| SyntaxError::Deadline)?;
        let input = self.observe(text);
        let version = input
            .version
            .clone()
            .map_err(|error| SyntaxError::Language(error.to_string()))?;
        if let Some(runtime) = &self.runtime {
            return runtime.parse_inline(version, language, &budget);
        }
        // Standalone plan stores have no runtime or worker pool.
        if let Some(root) = input
            .local
            .lock()
            .unwrap()
            .iter()
            .find(|root| root.language() == language)
        {
            return Ok(root.clone());
        }
        let root = ParsedSource::standalone(version, language, &budget)?;
        input.local.lock().unwrap().push(root.clone());
        Ok(root)
    }
}

impl PlanAnalysisCache {
    /// Count the entries retained by a single broker.
    pub fn account(&self, counts: &mut PlanCacheCounts) {
        counts.presentations += self.presentations.entry_count();
        counts.resolvers += self.resolution.entry_count();
        counts.analyses += self
            .analysis
            .lock()
            .expect("analysis cache poisoned")
            .order
            .len();
        counts.inputs += self
            .inputs
            .lock()
            .expect("input cache poisoned")
            .values
            .len();
    }

    pub fn new(
        trace: Arc<dyn crate::diagnostics::PlanTrace>,
        session: String,
        runtime: Option<Arc<forge_syntax::syntax::SourceAnalysis>>,
    ) -> Self {
        Self {
            runtime,
            trace: Some((trace, session)),
            ..Self::default()
        }
    }

    pub async fn scope<T>(self: Arc<Self>, work: impl Future<Output = T>) -> T {
        forge_syntax::syntax::INPUTS
            .scope(self.clone(), ACTIVE.scope(self, work))
            .await
    }

    pub fn run<T>(self: Arc<Self>, work: impl FnOnce() -> T) -> T {
        forge_syntax::syntax::INPUTS.sync_scope(self.clone(), || ACTIVE.sync_scope(self, work))
    }

    /// Bind a draft, immutable object or transformation to one shared byte allocation.
    pub fn observe(&self, text: &str) -> Arc<Observed> {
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

    pub fn log(&self, kind: &str, path: &str, hit: bool, started: Instant) {
        if let Some((trace, session)) = &self.trace
            && trace.is_enabled()
        {
            #[derive(serde::Serialize)]
            struct Lookup<'a> {
                kind: &'a str,
                stage_item: &'a str,
                cached: bool,
                duration_ms: f64,
            }
            trace.record_ref(
                session,
                "plan.cache.lookup",
                &serde_json::to_value(Lookup {
                    kind,
                    stage_item: path,
                    cached: hit,
                    duration_ms: started.elapsed().as_secs_f64() * 1000.0,
                })
                .expect("serialize cache lookup"),
            );
        }
    }
}
pub use forge_syntax::syntax::{Callables, Indexed, Positions};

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
        if let Some(value) = self
            .paths
            .get(path)
            .and_then(|versions| versions.get(&text))
        {
            return value.clone();
        }
        let value = Arc::new(Analysis::default());
        self.paths
            .entry(path.into())
            .or_default()
            .insert(text.clone(), value.clone());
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

pub(crate) fn exposure(
    path: &str,
    text: &str,
    current: impl FnOnce(&super::conformance::Exposure) -> Result<bool>,
    build: impl FnOnce() -> Result<super::conformance::Exposure>,
) -> Result<Arc<super::conformance::Exposure>> {
    let started = Instant::now();
    let Some(cache) = active() else {
        return build().map(Arc::new);
    };
    let observed = cache.observe(text);
    let entry = cache
        .analysis
        .lock()
        .ok()
        .map(|mut store| store.entry(path, observed.text.clone()));
    let Some(entry) = entry else {
        return build().map(Arc::new);
    };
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

pub fn index(path: &str, text: &str) -> Result<Arc<DeclarationIndex>> {
    Ok(indexed(path, text, &mut DeclarationIndexTiming::default())?
        .0
        .index
        .clone())
}

pub fn overview(path: &str, source: &str) -> Result<Arc<String>> {
    project(path, source, "overview", |analysis| analysis.overview()).map(|pair| pair.0)
}

pub(crate) fn formatted(path: &str, source: &str, width: usize) -> Result<String> {
    let text = overview(path, source)?;
    project(path, &text, "formatted", |analysis| {
        analysis.formatted(width)
    })
    .map(|pair| (*pair.0).clone())
    .map_err(|error| anyhow::anyhow!("format captured declarations for {path}: {error}"))
}

pub(crate) fn contract(path: &str, text: &str) -> Result<Arc<DeclarationContract>> {
    project(path, text, "contract", |analysis| analysis.contract()).map(|pair| pair.0)
}

pub(crate) fn validated(path: &str, text: &str) -> Result<String> {
    project(path, text, "declarations", |analysis| {
        analysis.declarations()
    })
    .map(|pair| (*pair.0).clone())
}

pub(crate) fn proposal(
    path: &str,
    text: &str,
    parse: impl FnOnce() -> Result<(String, Vec<FunctionBody>)>,
) -> Result<(String, Vec<FunctionBody>)> {
    let Some(cache) = active() else {
        return parse();
    };
    let started = Instant::now();
    let input = cache.observe(text);
    let entry = cache
        .analysis
        .lock()
        .unwrap()
        .entry(path, input.text.clone());
    let mut hit = true;
    let value = entry.proposal.get_or_try_init(|| {
        hit = false;
        parse()
    });
    cache.log("proposal", path, hit, started);
    value.cloned()
}

pub fn callables(path: &str, text: &str) -> Result<Arc<Callables>> {
    project(path, text, "callables", |analysis| analysis.callables()).map(|pair| pair.0)
}

pub(crate) fn comments(path: &str, text: &str) -> Result<Arc<Vec<DeclarationComment>>> {
    project(path, text, "comments", |analysis| analysis.comments()).map(|pair| pair.0)
}

fn project<T>(
    path: &str,
    text: &str,
    kind: &str,
    build: impl FnOnce(
        &DeclarationAnalysis,
    ) -> Result<(Arc<T>, bool), forge_syntax::syntax::SyntaxError>,
) -> Result<(Arc<T>, bool)> {
    let started = Instant::now();
    let cache = active();
    let result = DeclarationAnalysis::for_input(path, text).and_then(|analysis| build(&analysis));
    if let Some(cache) = cache {
        cache.log(
            kind,
            path,
            result.as_ref().is_ok_and(|pair| pair.1),
            started,
        );
    }
    super::resolution_deadline::ResolutionDeadline::check()?;
    result.map_err(|error| anyhow::anyhow!("{error:?}"))
}
/// Resident plan entries across live session controllers.
#[derive(Default, serde::Serialize)]
pub struct PlanCacheCounts {
    pub presentations: usize,
    pub resolvers: usize,
    pub analyses: usize,
    pub inputs: usize,
    pub drafts: usize,
    pub objects: usize,
}
#[cfg(test)]
mod tests;
