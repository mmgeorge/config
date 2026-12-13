use forge_plan_review::error::Result;
use forge_plan::{DeclarationDesign, FunctionBody, PlanDocument};
use forge_plan::{DeclarationFile, FunctionBehavior};
use forge_plan_review::revision::DeclarationDelta;
use std::collections::BTreeSet;

#[test]
fn revision_delta_pairs_renames_and_overlays_new_captures() -> Result<()> {
    let declaration = "fn save(value: u32);\n";
    let make_revision = |path: &str, behavior: &str| -> Result<DeclarationDesign> {
        let mut design = DeclarationDesign::default();
        design.baseline.insert(
            "original.rs".into(),
            DeclarationFile::new("original.rs", declaration.into(), "before".into(), &[])?,
        );
        design.moved.insert("original.rs".into(), path.into());
        design.parsed_insert(
            path,
            declaration.into(),
            vec![FunctionBody {
                owner: "save".into(),
                behavior: Some(FunctionBehavior::Change(behavior.into())),
            }],
        )?;
        Ok(design)
    };
    let before = make_revision("first.rs", "- return value\n+ return keep_old(value)")?;
    let before = PlanDocument {
        schema_version: 1,
        version: 1,
        plan_id: "plan".into(),
        title: "Revision".into(),
        overview: "Compare revisions".into(),
        design: Some(before),
        prompt: String::new(),
        usage: None,
        entity_changes: Vec::new(),
        dependencies: Vec::new(),
        flows: Vec::new(),
        stages: Vec::new(),
        assumptions: Vec::new(),
    };
    let mut after = make_revision("second.rs", "- return value\n+ return keep_new(value)")?;
    let captured = "fn untouched();\n";
    after.baseline.insert(
        "captured.rs".into(),
        DeclarationFile::new("captured.rs", captured.into(), "captured".into(), &[])?,
    );
    after.parsed_insert("captured.rs", captured.into(), Vec::new())?;

    let delta = DeclarationDelta::between(Some(&before), &after)?;
    assert_eq!(delta.baseline_paths, BTreeSet::from(["captured.rs".into()]));
    assert!(
        delta.files.contains("a/first.rs b/second.rs"),
        "{}",
        delta.files
    );
    assert!(delta.files.contains("keep_old(value)") && delta.files.contains("keep_new(value)"));
    assert!(!delta.files.contains("captured.rs"));
    Ok(())
}
