use forge_harness::error::Result;
use forge_harness::{
    Harness,
    agent::{AgentProfileAccess, ProfileHistory},
};

#[test]
fn native_child_uses_its_definition_on_the_current_provider() -> Result<()> {
    let providers = forge_test::provider::catalog();
    let harness = Harness::in_memory()
        .agent_profile("---\nname: audit\n---\nAudit the change.")
        .agent_profile(
            "---
name: explore
model: research
sandbox_mode: read-only
---
Inspect the workspace.",
        )
        .build()?;
    let profiles = harness.profiles();
    for parent in ["codex", "claude", "copilot", "antigravity"] {
        let root = providers.select(parent)?;
        let (name, selected) = profiles.resolve(providers, &root, None)?;
        assert_eq!(name, "explore");
        assert_eq!(selected.provider, root);
        assert_eq!(selected.model, "research");
        assert_eq!(selected.history, ProfileHistory::Fork);
        assert_eq!(selected.write_access, AgentProfileAccess::Read);
        assert!(profiles.resolve(providers,&root,Some("worker")).is_err());
    }
    Ok(())
}
