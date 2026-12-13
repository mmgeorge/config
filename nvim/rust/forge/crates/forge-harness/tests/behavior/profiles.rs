use forge_harness::error::Result;
use forge_harness::{
    Harness,
    agent::{AgentProfileAccess, ProfileHistory},
};

#[test]
fn default_child_uses_the_target_providers_settings_without_overriding_builtins() -> Result<()> {
    let providers = forge_test::provider::catalog();
    let harness = Harness::in_memory()
        .agent_profile("---\nname: audit\n---\nAudit the change.")
        .agent_profile(
            "---
name: explore
targets: [antigravity-cli]
forge:
  history: fresh
antigravity:
  model: research
codexcli:
  model: unrelated
---
Inspect the workspace.",
        )
        .build()?;
    let profiles = harness.profiles();
    for parent in ["codex", "claude", "copilot", "antigravity"] {
        let root = providers.select(parent)?;
        let (name, selected) = profiles.resolve(providers, &root, None)?;
        assert_eq!(name, "explore");
        assert_eq!(selected.provider.as_str(), "antigravity");
        assert_eq!(selected.model, "research");
        assert_eq!(selected.history, ProfileHistory::Fresh);
        assert_eq!(selected.write_access, AgentProfileAccess::Read);
        let (_, worker) = profiles.resolve(providers, &root, Some("worker"))?;
        assert_eq!(worker.provider, root);
        assert!(worker.inherit_model);
        assert_eq!(worker.write_access, AgentProfileAccess::Inherit);
    }
    Ok(())
}
