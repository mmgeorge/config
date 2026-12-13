use super::ForgeRuntime;

impl ForgeRuntime {
    /// Count resident entries without loading a repository or starting a session.
    pub(crate) async fn cache_usage(&self) -> serde_json::Value {
        let plan = self.harness.sessions.plan_cache_counts().await;
        let syntax = self.syntax.usage();
        let (repositories, line_counts) = self.repositories.cache_counts();
        serde_json::json!({
            "syntax": {
                "root_trees": syntax.root_trees,
                "outlines": syntax.outlines,
                "highlights": syntax.highlights,
                "injected_trees": syntax.injected_trees,
                "repaired_trees": syntax.repaired_trees,
                "captures": syntax.captures,
                "evidence_sets": syntax.evidence_sets,
                "signatures": syntax.signatures,
                "declarations": syntax.declarations,
                "declaration_indexes": syntax.declaration_indexes,
                "layouts": syntax.layouts,
                "protected_ranges": syntax.protected_ranges,
                "overviews": syntax.overviews,
                "formatted": syntax.formatted,
                "validated": syntax.validated,
                "callables": syntax.callables,
                "comments": syntax.comments,
                "contracts": syntax.contracts,
            },
            "diff": {
                "analyses": self.repositories.analysis.usage().cached_entries,
            },
            "git": {
                "repositories": repositories,
                "line_counts": line_counts,
            },
            "plan": {
                "presentations": plan.presentations,
                "resolvers": plan.resolvers,
                "analyses": plan.analyses,
                "inputs": plan.inputs,
                "drafts": plan.drafts,
                "objects": plan.objects,
            },
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn empty_cache_snapshot_matches_editor_recording() -> anyhow::Result<()> {
        let runtime = ForgeRuntime::new()?;
        forge_test_support::protocol::assert_matches_recording(
            "cache-usage.json",
            &runtime.cache_usage().await,
        );
        Ok(())
    }
}
