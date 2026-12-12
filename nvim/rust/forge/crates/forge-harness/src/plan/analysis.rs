//! Broker-local memoization of pure file analysis. Reuse graph results only for verified source views.

#[cfg(test)]
mod tests;

use super::FunctionBody;
use crate::storage::objects::{FileStamp, source_stamp};
use crate::trace::TraceStore;
use anyhow::Result;
use forge_diff::syntax::{
    DeclarationCallable, DeclarationCalls, DeclarationComment, DeclarationContract, DeclarationIndex,
    DeclarationIndexTiming, DeclarationOverview,
};
use std::{
    collections::{BTreeMap, VecDeque},
    future::Future,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Instant,
};

tokio::task_local! {
    static ACTIVE: Arc<DeclarationCache>;
}

/// Keep the previous resolver cache's entry budget. Evict one oldest entry at a time.
const CAPACITY: usize = 512;

#[derive(Default)]
pub(crate) struct DeclarationCache {
    pub(super) presentations: super::calls::PresentationCache,
    pub(crate) resolution: crate::declaration::ResolutionCache,
    analysis: Mutex<AnalysisStore>,
    drafts: Mutex<Entries<PathBuf, (FileStamp, Arc<str>)>>,
    objects: Mutex<Entries<String, Arc<str>>>,
    trace: Option<(Arc<TraceStore>, String)>,
}

impl DeclarationCache {
    pub(crate) fn new(trace: Arc<TraceStore>, session: String) -> Self {
        Self { trace: Some((trace, session)), ..Self::default() }
    }

    pub(crate) async fn scope<T>(self: Arc<Self>, work: impl Future<Output = T>) -> T {
        ACTIVE.scope(self, work).await
    }

    pub(crate) fn run<T>(self: Arc<Self>, work: impl FnOnce() -> T) -> T {
        ACTIVE.sync_scope(self, work)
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
            return Ok(text.to_string());
        }
        let text = load()?;
        if let Ok(mut entries) = self.objects.lock() {
            entries.insert(id.into(), Arc::from(text.as_str()));
        }
        self.log("object", id, false, started);
        Ok(text)
    }

    pub(super) fn remember_write(&self, path: &Path, file: &std::fs::File, text: &str) {
        if let Ok(stamp) = crate::storage::objects::handle_stamp(file)
            && source_stamp(path).is_ok_and(|current| current == stamp)
            && let Ok(mut entries) = self.drafts.lock()
        {
            entries.insert(path.into(), (stamp, Arc::from(text)));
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
            return Ok(text.to_string());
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
            entries.insert(path.into(), (before, Arc::from(text.as_str())));
        }
        self.log("draft", &path.to_string_lossy(), false, started);
        Ok(text)
    }
}

/// Per-line candidates preserve extraction order and support cursors inside names.
#[derive(Default)]
pub(crate) struct Positions {
    references: BTreeMap<u32, Vec<usize>>,
    symbols: BTreeMap<u32, Vec<usize>>,
}

impl Positions {
    fn new(index: &DeclarationIndex) -> Self {
        let mut positions = Self::default();
        for (offset, reference) in index.reference.iter().enumerate() {
            positions.references.entry(reference.position.line).or_default().push(offset);
        }
        for (offset, symbol) in index.symbol.iter().enumerate() {
            positions.symbols.entry(symbol.position.line).or_default().push(offset);
        }
        positions
    }

    pub(crate) fn references(&self, line: u32) -> impl Iterator<Item = usize> + '_ {
        self.references.get(&line).into_iter().flatten().copied()
    }

    pub(crate) fn symbols(&self, line: u32) -> impl Iterator<Item = usize> + '_ {
        self.symbols.get(&line).into_iter().flatten().copied()
    }
}

pub(crate) struct Indexed {
    pub index: Arc<DeclarationIndex>,
    pub positions: Arc<Positions>,
}

pub(super) struct Callables {
    functions: Vec<DeclarationCallable>,
    owners: BTreeMap<String, usize>,
}

impl Callables {
    pub fn get(&self, owner: &str) -> Option<&DeclarationCallable> {
        self.owners.get(owner).map(|offset| &self.functions[*offset])
    }

    pub fn iter(&self) -> std::slice::Iter<'_, DeclarationCallable> {
        self.functions.iter()
    }

    pub fn ordered(&self) -> &[DeclarationCallable] {
        &self.functions
    }
}

type Slot<T> = Mutex<Option<Arc<T>>>;

#[derive(Default)]
struct Analysis {
    overview: Slot<String>,
    formatted: Slot<String>,
    validated: Slot<String>,
    proposal: Slot<(String, Vec<FunctionBody>)>,
    index: Slot<Indexed>,
    callables: Slot<Callables>,
    comments: Slot<Vec<DeclarationComment>>,
    contract: Slot<DeclarationContract>,
    exposure: Slot<super::conformance::Exposure>,
}

/// Look up borrowed text without allocating a copy on every hit. The same path can
/// have simultaneous baseline, proposal and workspace versions.
#[derive(Default)]
struct AnalysisStore {
    paths: BTreeMap<String, BTreeMap<Arc<str>, Arc<Analysis>>>,
    order: VecDeque<(String, Arc<str>)>,
}

impl AnalysisStore {
    fn entry(&mut self, path: &str, text: &str) -> Arc<Analysis> {
        if let Some(value) = self.paths.get(path).and_then(|versions| versions.get(text)) {
            return value.clone();
        }
        let text = Arc::<str>::from(text);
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
    let entry = cache.analysis.lock().ok().map(|mut store| store.entry(path, text));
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

pub(crate) fn active() -> Option<Arc<DeclarationCache>> {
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
    lookup(path, text, "index", |entry| &entry.index, || {
        let (index, measured) = DeclarationIndex::extract_timed(path, text)
            .map_err(|error| anyhow::anyhow!("{path}: {error:?}"))?;
        *timing = measured;
        Ok(Indexed {
            positions: Arc::new(Positions::new(&index)),
            index: Arc::new(index),
        })
    })
}

pub(crate) fn index(path: &str, text: &str) -> Result<Arc<DeclarationIndex>> {
    Ok(indexed(path, text, &mut DeclarationIndexTiming::default())?.0.index.clone())
}

pub(crate) fn overview(path: &str, source: &str) -> Result<Arc<String>> {
    lookup(path, source, "overview", |entry| &entry.overview, || {
        DeclarationOverview::extract(path, source).map_err(|error| anyhow::anyhow!("{error:?}"))
    }).map(|(value, _)| value)
}

pub(super) fn formatted(path: &str, source: &str, width: usize) -> Result<String> {
    let text = overview(path, source)?;
    let key = format!("{width}:{path}");
    lookup(&key, &text, "formatted", |entry| &entry.formatted, || {
        DeclarationOverview::format_with_width(path, &text, width)
            .map_err(|error| anyhow::anyhow!("format captured declarations for {path}: {error:?}"))
    }).map(|(value, _)| (*value).clone())
}

pub(crate) fn contract(path: &str, text: &str) -> Result<Arc<DeclarationContract>> {
    lookup(path, text, "contract", |entry| &entry.contract, || {
        DeclarationContract::parse(path, text).map_err(|error| anyhow::anyhow!("{error:?}"))
    }).map(|(value, _)| value)
}

pub(super) fn validated(path: &str, text: &str) -> Result<String> {
    lookup(path, text, "declarations", |entry| &entry.validated, || {
        DeclarationOverview::parse(path, text).map_err(|error| anyhow::anyhow!("{error:?}"))
    }).map(|(value, _)| (*value).clone())
}

pub(super) fn proposal(
    path: &str,
    text: &str,
    parse: impl FnOnce() -> Result<(String, Vec<FunctionBody>)>,
) -> Result<(String, Vec<FunctionBody>)> {
    lookup(path, text, "proposal", |entry| &entry.proposal, parse)
        .map(|(value, _)| (*value).clone())
}

pub(super) fn callables(path: &str, text: &str) -> Result<Arc<Callables>> {
    lookup(path, text, "callables", |entry| &entry.callables, || {
        let functions = DeclarationCalls::extract(path, text, true)
            .map_err(|error| anyhow::anyhow!("{error:?}"))?;
        let owners = functions.iter().enumerate()
            .map(|(offset, function)| (function.owner.clone(), offset))
            .collect();
        Ok(Callables { functions, owners })
    }).map(|(value, _)| value)
}

pub(super) fn comments(path: &str, text: &str) -> Result<Arc<Vec<DeclarationComment>>> {
    lookup(path, text, "comments", |entry| &entry.comments, || {
        DeclarationOverview::comments(path, text).map_err(|error| anyhow::anyhow!("{error:?}"))
    }).map(|(value, _)| value)
}

/// In-memory texts include frozen, rewritten and synthetic inputs without a filesystem stamp.
/// Match exact bytes and parser path. Only builders for the same input and stage serialize.
fn lookup<T>(
    path: &str,
    text: &str,
    kind: &'static str,
    slot: impl FnOnce(&Analysis) -> &Slot<T>,
    build: impl FnOnce() -> Result<T>,
) -> Result<(Arc<T>, bool)> {
    let started = Instant::now();
    let Ok(cache) = ACTIVE.try_with(Arc::clone) else {
        return Ok((Arc::new(build()?), false));
    };
    let entry = {
        let Ok(mut entries) = cache.analysis.lock() else {
            return Ok((Arc::new(build()?), false));
        };
        entries.entry(path, text)
    };
    let Ok(mut stored) = slot(&entry).lock() else {
        return Ok((Arc::new(build()?), false));
    };
    let hit = stored.is_some();
    let value = match &*stored {
        Some(value) => value.clone(),
        None => {
            let value = Arc::new(build().inspect_err(|_| {
                cache.log(kind, path, false, started);
            })?);
            *stored = Some(value.clone());
            value
        }
    };
    drop(stored);
    cache.log(kind, path, hit, started);
    Ok((value, hit))
}
