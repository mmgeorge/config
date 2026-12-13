use anyhow::Result;
use forge_harness_storage::{
    model_jumplist::ModelJumplist,
    preferences::{WorkspaceExclusion, host_set},
};
use serde_json::json;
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

/// Load a legacy entry and preserve it when a faster variant is added.
#[test]
fn model_jumplist_preserves_order_and_rejects_stale_edits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let list = ModelJumplist::new(root.path(), "mock")?;
    host_set(
        root.path(),
        "model_jumplist/mock",
        &json!([{ "model": "sol", "effort": "low" }]),
    )?;
    let original = list.load()?;
    assert_eq!(
        serde_json::to_value(&original)?[0]["service_tier"],
        "default"
    );
    let change = json!({
        "expected":original,
        "entries":[
            {"model":"sol","effort":"low"},
            {"model":"sol","effort":"xhigh"},
            {"model":"astra","effort":"high","service_tier":"fast","context_window":"large"}
        ]
    });
    let saved = list.replace(serde_json::from_value(change.clone())?)?;
    forge_test_support::protocol::assert_matches_recording(
        "model-jumplist.json",
        &serde_json::to_value(&saved)?,
    );
    assert!(list.replace(serde_json::from_value(change)?).is_err());
    assert_eq!(list.load()?, saved);
    assert!(ModelJumplist::new(root.path(), "other")?.load()?.is_empty());
    assert!(
        list.replace(serde_json::from_value(
            json!({"expected":saved,"entries":[]})
        )?)?
        .is_empty()
    );
    Ok(())
}
