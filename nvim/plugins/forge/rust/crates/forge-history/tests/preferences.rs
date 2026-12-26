use forge_history::Result;
use forge_history::{
    model_jumplist::{Entry, ModelJumplist, Replacement},
    preferences::WorkspaceExclusion,
};
use forge_provider_api::ServiceTier;
use serde::Serialize;
use std::collections::BTreeSet;

/// Keep persisted choices isolated by worktree and resource kind.
#[test]
fn workspace_exclusions_are_persistent_and_scoped() -> Result<()> {
    let data = tempfile::tempdir()?;
    let first = tempfile::tempdir()?;
    let second = tempfile::tempdir()?;
    let instructions = WorkspaceExclusion::CopilotInstruction;
    let checks = WorkspaceExclusion::Check;
    let path = "/shared/rules.instructions.md";
    assert!(instructions.load(data.path(), first.path())?.is_empty());
    instructions.set(data.path(), first.path(), path, true)?;
    checks.set(data.path(), first.path(), "tests", true)?;
    assert_eq!(
        instructions.load(data.path(), first.path())?,
        BTreeSet::from([path.to_owned()])
    );
    assert!(instructions.load(data.path(), second.path())?.is_empty());
    assert!(checks.load(data.path(), second.path())?.is_empty());
    instructions.set(data.path(), first.path(), path, false)?;
    assert!(instructions.load(data.path(), first.path())?.is_empty());
    assert_eq!(
        checks.load(data.path(), first.path())?,
        BTreeSet::from(["tests".into()])
    );
    Ok(())
}

#[derive(Serialize)]
struct Shortcut {
    model: &'static str,
    effort: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    service_tier: Option<ServiceTier>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_window: Option<&'static str>,
}

#[derive(Serialize)]
struct Edit<'a> {
    expected: &'a [Entry],
    entries: Vec<Shortcut>,
}

impl Edit<'_> {
    /// Decode the picker request through the same boundary as a saved edit.
    fn replacement(&self) -> Result<Replacement> {
        Ok(serde_json::from_slice(&serde_json::to_vec(self)?)?)
    }
}

/// Preserve a standard entry when a faster variant is added.
#[test]
fn model_jumplist_preserves_order_and_rejects_stale_edits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let list = ModelJumplist::new(root.path(), "mock")?;
    let unmodified = || Shortcut {
        model: "sol",
        effort: "low",
        service_tier: None,
        context_window: None,
    };
    forge_history::history_file::History::update(root.path(), |history| {
        history.selections.insert(
            "model_jumplist/mock".into(),
            serde_json::to_value([unmodified()])?,
        );
        Ok(())
    })?;
    let original = list.load()?;
    let standard = Shortcut {
        service_tier: Some(ServiceTier::Standard),
        ..unmodified()
    };
    assert_eq!(
        original,
        serde_json::from_slice::<Vec<Entry>>(&serde_json::to_vec(&[standard])?)?
    );
    let change = Edit {
        expected: &original,
        entries: vec![
            unmodified(),
            Shortcut {
                effort: "xhigh",
                ..unmodified()
            },
            Shortcut {
                model: "astra",
                effort: "high",
                service_tier: Some(ServiceTier::Fast),
                context_window: Some("large"),
            },
        ],
    };
    let saved = list.replace(change.replacement()?)?;
    forge_test_support::protocol::assert_matches_recording("model-jumplist.json", &saved);
    assert!(list.replace(change.replacement()?).is_err());
    assert_eq!(list.load()?, saved);
    assert!(ModelJumplist::new(root.path(), "other")?.load()?.is_empty());
    let clear = Edit {
        expected: &saved,
        entries: Vec::new(),
    };
    assert!(list.replace(clear.replacement()?)?.is_empty());
    Ok(())
}
