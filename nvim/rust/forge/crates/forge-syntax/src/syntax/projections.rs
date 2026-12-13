//! File-local projections. Workspace visibility and plan interpretation stay with callers.
use super::{
    ConfigurationFormat, DeclarationCallable, DeclarationCalls, DeclarationComment,
    DeclarationContract, DeclarationIndex, DeclarationIndexTiming, DeclarationOverview,
    SyntaxError,
};
use once_cell::sync::OnceCell;
use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

type Slot<T> = OnceCell<Arc<T>>;
type Projection<T> = Result<(Arc<T>, bool), SyntaxError>;

/// Bind projection requests to their exact input while keeping diagnostic paths local.
pub struct DeclarationAnalysis<'a> {
    path: &'a str,
    text: &'a str,
    slots: Arc<Projections>,
}

impl<'a> DeclarationAnalysis<'a> {
    /// Select a grammar before consulting shared state. Configuration policies vary by path.
    pub fn for_input(path: &'a str, text: &'a str) -> Result<Self, SyntaxError> {
        let slots = match DeclarationOverview::language(path) {
            Some(language) if ConfigurationFormat::for_path(path).is_none() => {
                super::tree::acquire(language, text)?.projections.clone()
            }
            _ => Arc::default(),
        };
        Ok(Self { path, text, slots })
    }

    /// Get the index together with its ordered line candidates.
    pub fn indexed(&self, timing: &mut DeclarationIndexTiming) -> Projection<Indexed> {
        project(&self.slots.index, || {
            let (index, measured) = DeclarationIndex::extract_timed(self.path, self.text)?;
            *timing = measured;
            Ok(Indexed {
                positions: Arc::new(Positions::new(&index)),
                index: Arc::new(index),
            })
        })
    }

    /// Project strict repository source.
    pub fn overview(&self) -> Projection<String> {
        project(&self.slots.overview, || {
            DeclarationOverview::extract(self.path, self.text)
        })
    }

    /// Format signatures for a particular display width.
    pub fn formatted(&self, width: usize) -> Projection<String> {
        let slot = self
            .slots
            .formatted
            .lock()
            .unwrap()
            .entry(width)
            .or_default()
            .clone();
        project(&slot, || {
            DeclarationOverview::format_with_width(self.path, self.text, width)
        })
    }

    /// Validate plan signatures using plan-specific recovery.
    pub fn declarations(&self) -> Projection<String> {
        project(&self.slots.validated, || {
            DeclarationOverview::parse(self.path, self.text)
        })
    }

    /// Get the contract before workspace exposure filtering.
    pub fn contract(&self) -> Projection<DeclarationContract> {
        project(&self.slots.contract, || {
            DeclarationContract::parse(self.path, self.text)
        })
    }

    /// Get callable order and owner lookup together.
    pub fn callables(&self) -> Projection<Callables> {
        project(&self.slots.callables, || {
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
    pub fn comments(&self) -> Projection<Vec<DeclarationComment>> {
        project(&self.slots.comments, || {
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
pub(super) struct Projections {
    overview: Slot<String>,
    formatted: Mutex<BTreeMap<usize, Arc<Slot<String>>>>,
    validated: Slot<String>,
    pub(super) index: Slot<Indexed>,
    callables: Slot<Callables>,
    comments: Slot<Vec<DeclarationComment>>,
    contract: Slot<DeclarationContract>,
}

impl Projections {
    pub(super) fn account(&self, usage: &mut super::SyntaxUsage) {
        usage.overviews += usize::from(self.overview.get().is_some());
        usage.validated += usize::from(self.validated.get().is_some());
        usage.callables += usize::from(self.callables.get().is_some());
        usage.comments += usize::from(self.comments.get().is_some());
        usage.contracts += usize::from(self.contract.get().is_some());
        let formatted = self
            .formatted
            .lock()
            .expect("formatted projections poisoned");
        usage.formatted += formatted
            .values()
            .filter(|slot| slot.get().is_some())
            .count();
    }
}

fn project<T>(slot: &Slot<T>, build: impl FnOnce() -> Result<T, SyntaxError>) -> Projection<T> {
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
