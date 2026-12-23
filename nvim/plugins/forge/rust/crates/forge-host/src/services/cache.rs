use super::Services;

#[derive(serde::Serialize)]
pub(crate) struct CacheUsage {
    syntax: SyntaxEntries,
    diff: DiffEntries,
    git: GitEntries,
    plan: forge_harness::session::planning::PlanCacheCounts,
}

#[derive(serde::Serialize)]
struct SyntaxEntries {
    root_trees: usize,
    outlines: usize,
    highlights: usize,
    injected_trees: usize,
    repaired_trees: usize,
    captures: usize,
    evidence_sets: usize,
    signatures: usize,
    declarations: usize,
    declaration_indexes: usize,
    layouts: usize,
    protected_ranges: usize,
    overviews: usize,
    formatted: usize,
    validated: usize,
    callables: usize,
    comments: usize,
    contracts: usize,
}

#[derive(serde::Serialize)]
struct DiffEntries {
    analyses: usize,
}

#[derive(serde::Serialize)]
struct GitEntries {
    repositories: usize,
    line_counts: usize,
}

impl Services {
    /// Count resident entries without loading a repository or starting a session.
    pub(crate) async fn cache_usage(&self) -> CacheUsage {
        let plan = self.harness.sessions.plan_cache_counts().await;
        let syntax = self.syntax.usage();
        let (repositories, line_counts) = self.repositories.cache_counts();
        CacheUsage {
            syntax: SyntaxEntries {
                root_trees: syntax.root_trees,
                outlines: syntax.outlines,
                highlights: syntax.highlights,
                injected_trees: syntax.injected_trees,
                repaired_trees: syntax.repaired_trees,
                captures: syntax.captures,
                evidence_sets: syntax.evidence_sets,
                signatures: syntax.signatures,
                declarations: syntax.declarations,
                declaration_indexes: syntax.declaration_indexes,
                layouts: syntax.layouts,
                protected_ranges: syntax.protected_ranges,
                overviews: syntax.overviews,
                formatted: syntax.formatted,
                validated: syntax.validated,
                callables: syntax.callables,
                comments: syntax.comments,
                contracts: syntax.contracts,
            },
            diff: DiffEntries {
                analyses: self.repositories.analysis.usage().cached_entries,
            },
            git: GitEntries {
                repositories,
                line_counts,
            },
            plan,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn empty_cache_snapshot_matches_editor_recording() -> crate::error::Result<()> {
        let runtime = Services::new()?;
        forge_test_support::protocol::assert_matches_recording(
            "cache-usage.json",
            &runtime.cache_usage().await,
        );
        Ok(())
    }
}
