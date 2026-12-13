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
    use std::time::Instant;

    fn request(text: &str, representation: Representation) -> ParseRequest {
        ParseRequest {
            source: SourceVersion::new(text.as_bytes().to_vec(), representation).unwrap(),
            language: SyntaxLanguage::Rust,
            priority: WorkPriority::Foreground,
            deadline: None,
        }
    }

    #[tokio::test]
    async fn outlines_are_lazy_and_shared_per_source_version() {
        let analysis = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 1,
        })));
        let input = request("fn run() {}", Representation::Raw);
        let root = analysis.parse(input.clone()).await.unwrap();
        assert!(root.outline.get().is_none());
        let outline = root.outline();
        assert_eq!(outline.scope.len(), 1);
        assert!(root.highlights.get().is_none());

        let edited = analysis
            .parse(request("// removed", Representation::Raw))
            .await
            .unwrap();
        assert!(edited.outline().scope.is_empty());
        let rendered = analysis.analyze(input).await.unwrap();
        assert!(Arc::ptr_eq(&outline, &rendered.outline()));
        assert_eq!(analysis.usage().outlines, 2);
        assert_eq!(analysis.usage().highlights, 1);
    }

    #[tokio::test]
    async fn concurrent_structure_and_rendering_share_one_root() {
        let pool = Arc::new(AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 1,
        }));
        let analysis = SourceAnalysis::new(pool.clone());
        let text = "pub fn café() {}";
        let input = request(text, Representation::Raw);
        let (first, second) = tokio::join!(
            analysis.parse(input.clone()),
            analysis.declarations(input.clone())
        );
        let root = first.unwrap();
        assert!(Arc::ptr_eq(&root, &second.unwrap()));
        assert_eq!(root.declarations()[0].name, "café");
        assert!(root.highlights.get().is_none());
        let (left, right) = tokio::join!(
            analysis.analyze(input.clone()),
            analysis.analyze(input.clone())
        );
        let left = left.unwrap();
        assert!(Arc::ptr_eq(&root, &left.root));
        assert!(Arc::ptr_eq(&left.highlights, &right.unwrap().highlights));
        assert!(!left.captures().is_empty());

        for representation in [Representation::GitCanonical, Representation::DisplayOnly] {
            let other = analysis.parse(request(text, representation)).await.unwrap();
            assert!(!Arc::ptr_eq(&root, &other));
        }
        let mut other = input.clone();
        other.language = SyntaxLanguage::Typescript;
        assert!(!Arc::ptr_eq(&root, &analysis.parse(other).await.unwrap()));

        let mut expired = input.clone();
        expired.deadline = Some(Instant::now());
        assert!(matches!(
            analysis.parse(expired).await,
            Err(SyntaxError::Deadline)
        ));
        analysis.close();
        assert!(matches!(
            analysis.parse(input.clone()).await,
            Err(SyntaxError::Closed)
        ));
        let independent = SourceAnalysis::new(pool);
        assert!(independent.parse(input).await.is_ok());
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

    #[test]
    fn touching_a_root_preserves_recency_and_eviction_keeps_live_results() {
        let pool = Arc::new(AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 1,
        }));
        let analysis = SourceAnalysis::new(pool);
        let parse = |number| {
            let input = request(&format!("fn item{number}() {{}}"), Representation::Raw);
            analysis
                .parse_inline(input.source, input.language, &WorkBudget::new(0, None))
                .unwrap()
        };
        let first = parse(0);
        let held = parse(1);
        for number in 2..CACHE_ENTRIES {
            parse(number);
        }
        assert!(Arc::ptr_eq(&first, &parse(0)));
        parse(CACHE_ENTRIES);
        assert_eq!(analysis.usage().cached_entries, CACHE_ENTRIES);
        assert!(Arc::ptr_eq(&first, &parse(0)));
        assert!(!Arc::ptr_eq(&held, &parse(1)));
        assert_eq!(held.declarations()[0].name, "item1");
    }
}
