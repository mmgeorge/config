//! Completed roots, protected by the same lock as parse admission.

use std::collections::HashMap;
use std::sync::Arc;

use super::ParsedSource;
use super::service::ParseKey;

const CACHE_ENTRIES: usize = 4096;

/// Retain recently used roots independently of references held by live views.
#[derive(Default)]
pub(super) struct SourceCache {
    entries: HashMap<ParseKey, (u64, Arc<ParsedSource>)>,
    sequence: u64,
}

impl SourceCache {
    pub(super) fn get(&mut self, key: &ParseKey) -> Option<Arc<ParsedSource>> {
        self.sequence = self.sequence.saturating_add(1);
        let (used, root) = self.entries.get_mut(key)?;
        *used = self.sequence;
        Some(root.clone())
    }

    pub(super) fn insert(&mut self, key: ParseKey, root: Arc<ParsedSource>) {
        if self.entries.len() >= CACHE_ENTRIES && !self.entries.contains_key(&key) {
            let oldest = *self
                .entries
                .iter()
                .min_by_key(|(_, (used, _))| *used)
                .unwrap()
                .0;
            self.entries.remove(&oldest);
        }
        self.entries.insert(key, (self.sequence, root));
    }

    /// Count resident allocations once regardless of the number of live consumers.
    pub(super) fn usage(&self, active_jobs: usize) -> super::SyntaxUsage {
        let mut usage = super::SyntaxUsage {
            active_jobs,
            cached_entries: self.entries.len(),
            ..Default::default()
        };
        let mut sources = std::collections::HashSet::new();
        for (_, root) in self.entries.values() {
            if sources.insert(root.source().bytes().as_ptr()) {
                usage.source_bytes += root.source().retained_bytes();
            }
            root.account(&mut usage);
        }
        usage
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source::{Representation, SourceVersion};
    use crate::syntax::{ParseRequest, SourceAnalysis, SyntaxError, SyntaxLanguage};
    use crate::workers::{AnalysisPool, PoolLimits, WorkBudget, WorkPriority};

    fn request(text: &str, representation: Representation) -> ParseRequest {
        ParseRequest {
            source: SourceVersion::new(text.as_bytes().to_vec(), representation).unwrap(),
            language: SyntaxLanguage::Rust,
            priority: WorkPriority::Foreground,
            deadline: None,
        }
    }

    #[test]
    fn failed_stages_can_retry_without_poisoning_the_root() {
        let analysis = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 1,
        })));
        let input = request("fn run() {}", Representation::Raw);
        let expired =
            WorkBudget::with_expiry_signal(0, Arc::new(std::sync::atomic::AtomicBool::new(true)));
        let active = WorkBudget::new(0, None);
        let parse = |budget: &WorkBudget| {
            analysis.parse_inline(input.source.clone(), input.language, budget)
        };
        assert!(matches!(parse(&expired), Err(SyntaxError::Deadline)));
        assert_eq!(analysis.usage().cached_entries, 0);
        let root = parse(&active).unwrap();
        assert!(matches!(
            root.declarations_with_budget(&expired),
            Err(SyntaxError::Deadline)
        ));
        let highlight = |budget: &WorkBudget| {
            root.highlights
                .get_or_try_init(|| super::super::highlight::prepare(&root, budget).map(Arc::new))
        };
        assert!(matches!(highlight(&expired), Err(SyntaxError::Deadline)));
        assert!(root.highlights.get().is_none());
        assert_eq!(root.declarations().len(), 1);
        assert!(highlight(&active).is_ok());
        assert!(Arc::ptr_eq(&root, &parse(&active).unwrap()));
        let usage = analysis.usage();
        assert_eq!(usage.root_trees, 1);
        assert_eq!(usage.evidence_sets, 1);
        assert!(usage.captures > 0);
    }
}
