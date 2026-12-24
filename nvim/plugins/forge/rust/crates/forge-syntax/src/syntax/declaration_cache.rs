//! Cache declaration analysis for one source snapshot.
use super::{
    ConfigurationFormat, DeclarationCallable, DeclarationCalls, DeclarationComment,
    DeclarationContract, DeclarationIndex, DeclarationIndexTiming, DeclarationOverview,
    SyntaxError,
};
use once_cell::sync::OnceCell;
use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

type Slot<T> = OnceCell<Arc<T>>;
type CacheResult<T> = Result<(Arc<T>, bool), SyntaxError>;

/// Analyze declarations for one input while keeping its diagnostic path local.
pub struct DeclarationAnalysis<'a> {
    path: &'a str,
    text: &'a str,
    cache: Arc<DeclarationCache>,
}

impl<'a> DeclarationAnalysis<'a> {
    /// Select a grammar before consulting shared state. Configuration policies vary by path.
    pub fn for_input(path: &'a str, text: &'a str) -> Result<Self, SyntaxError> {
        let cache = match DeclarationOverview::language(path) {
            Some(language) if ConfigurationFormat::for_path(path).is_none() => {
                super::tree::acquire(language, text)?.declaration_cache.clone()
            }
            _ => Arc::default(),
        };
        Ok(Self { path, text, cache })
    }

    /// Get the index together with its ordered line candidates.
    pub fn indexed(&self, timing: &mut DeclarationIndexTiming) -> CacheResult<Indexed> {
        get_or_build(&self.cache.index, || {
            let (index, measured) = DeclarationIndex::extract_timed(self.path, self.text)?;
            *timing = measured;
            Ok(Indexed {
                positions: Arc::new(Positions::new(&index)),
                index: Arc::new(index),
            })
        })
    }

    /// Extract a declaration overview from repository source.
    pub fn overview(&self) -> CacheResult<String> {
        get_or_build(&self.cache.overview, || {
            DeclarationOverview::extract(self.path, self.text)
        })
    }

    /// Format signatures for a particular display width.
    pub fn formatted(&self, width: usize) -> CacheResult<String> {
        let slot = self
            .cache
            .formatted
            .lock()
            .unwrap()
            .entry(width)
            .or_default()
            .clone();
        get_or_build(&slot, || {
            DeclarationOverview::format_with_width(self.path, self.text, width)
        })
    }

    /// Validate plan signatures using plan-specific recovery.
    pub fn declarations(&self) -> CacheResult<String> {
        get_or_build(&self.cache.validated, || {
            DeclarationOverview::parse(self.path, self.text)
        })
    }

    /// Get the contract before workspace exposure filtering.
    pub fn contract(&self) -> CacheResult<DeclarationContract> {
        get_or_build(&self.cache.contract, || {
            DeclarationContract::parse(self.path, self.text)
        })
    }

    /// Get callable order and owner lookup together.
    pub fn callables(&self) -> CacheResult<Callables> {
        get_or_build(&self.cache.callables, || {
            let functions = DeclarationCalls::extract(self.path, self.text, true)?;
            let owners = functions
                .iter()
                .enumerate()
                .map(|(offset, function)| (function.owner.clone(), offset))
                .collect();
            Ok(Callables { functions, owners })
        })
    }

    /// Read comments independently of validation.
    pub fn comments(&self) -> CacheResult<Vec<DeclarationComment>> {
        get_or_build(&self.cache.comments, || {
            DeclarationOverview::comments(self.path, self.text)
        })
    }
}

/// Per-line candidates preserve extraction order and support cursors inside names.
#[derive(Default)]
pub struct Positions {
    references: BTreeMap<u32, Vec<usize>>,
    symbols: BTreeMap<u32, Vec<usize>>,
}

impl Positions {
    fn new(index: &DeclarationIndex) -> Self {
        let mut positions = Self::default();
        for (offset, reference) in index.reference.iter().enumerate() {
            positions
                .references
                .entry(reference.position.line)
                .or_default()
                .push(offset);
        }
        for (offset, symbol) in index.symbol.iter().enumerate() {
            positions
                .symbols
                .entry(symbol.position.line)
                .or_default()
                .push(offset);
        }
        positions
    }

    pub fn references(&self, line: u32) -> impl Iterator<Item = usize> + '_ {
        self.references.get(&line).into_iter().flatten().copied()
    }

    pub fn symbols(&self, line: u32) -> impl Iterator<Item = usize> + '_ {
        self.symbols.get(&line).into_iter().flatten().copied()
    }
}

pub struct Indexed {
    pub index: Arc<DeclarationIndex>,
    pub positions: Arc<Positions>,
}

#[derive(Default)]
pub struct Callables {
    functions: Vec<DeclarationCallable>,
    owners: BTreeMap<String, usize>,
}

impl Callables {
    pub fn get(&self, owner: &str) -> Option<&DeclarationCallable> {
        self.owners
            .get(owner)
            .map(|offset| &self.functions[*offset])
    }

    pub fn iter(&self) -> std::slice::Iter<'_, DeclarationCallable> {
        self.functions.iter()
    }

    pub fn ordered(&self) -> &[DeclarationCallable] {
        &self.functions
    }
}

#[derive(Default)]
pub(super) struct DeclarationCache {
    overview: Slot<String>,
    formatted: Mutex<BTreeMap<usize, Arc<Slot<String>>>>,
    validated: Slot<String>,
    pub(super) index: Slot<Indexed>,
    callables: Slot<Callables>,
    comments: Slot<Vec<DeclarationComment>>,
    contract: Slot<DeclarationContract>,
}

impl DeclarationCache {
    pub(super) fn account(&self, usage: &mut super::SyntaxUsage) {
        usage.overviews += usize::from(self.overview.get().is_some());
        usage.validated += usize::from(self.validated.get().is_some());
        usage.callables += usize::from(self.callables.get().is_some());
        usage.comments += usize::from(self.comments.get().is_some());
        usage.contracts += usize::from(self.contract.get().is_some());
        let formatted = self
            .formatted
            .lock()
            .expect("formatted overview cache poisoned");
        usage.formatted += formatted
            .values()
            .filter(|slot| slot.get().is_some())
            .count();
    }
}

fn get_or_build<T>(slot: &Slot<T>, build: impl FnOnce() -> Result<T, SyntaxError>) -> CacheResult<T> {
    let mut hit = true;
    let result = slot.get_or_try_init(|| {
        hit = false;
        let budget = super::tree::budget();
        budget.check().map_err(super::service::stop_error)?;
        let result = build()?;
        budget.check().map_err(super::service::stop_error)?;
        Ok::<_, SyntaxError>(Arc::new(result))
    })?;
    Ok((result.clone(), hit))
}
