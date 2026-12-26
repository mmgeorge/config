use forge_plan::{DeclarationDesign, FunctionBody, PlanDocument};
use forge_plan::{DeclarationFile, FunctionBehavior};
use forge_plan_review::error::Result;
use forge_plan_review::revision::DeclarationDelta;
use std::collections::BTreeSet;

#[test]
fn revision_delta_compares_behavior_and_overlays_new_captures() -> Result<()> {
    let declaration = "fn save(value: u32);\n";
    let make_revision = |behavior: &str| -> Result<DeclarationDesign> {
        let mut design = DeclarationDesign::default();
        design.baseline.insert(
            "original.rs".into(),
            DeclarationFile {
                text: declaration.into(),
                source_digest: "before".into(),
            },
        );
        design.parsed_insert(
            "original.rs",
            declaration.into(),
            vec![FunctionBody {
                owner: "save".into(),
                behavior: FunctionBehavior::Change(behavior.into()),
            }],
        )?;
        Ok(design)
    };
    let before = make_revision("- return value\n+ return keep_old(value)")?;
    let before = PlanDocument {
        schema_version: 1,
        version: 1,
        plan_id: "plan".into(),
        title: "Revision".into(),
        design: before,
        prompt: "Compare revisions".into(),
    };
    let mut after = make_revision("- return value\n+ return keep_new(value)")?;
    let captured = "fn untouched();\n";
    after.baseline.insert(
        "captured.rs".into(),
        DeclarationFile {
            text: captured.into(),
            source_digest: "captured".into(),
        },
    );
    after.parsed_insert("captured.rs", captured.into(), Vec::new())?;

    let delta = DeclarationDelta::between(Some(&before), &after)?;
    assert_eq!(delta.baseline_paths, BTreeSet::from(["captured.rs".into()]));
    assert!(
        delta.files.contains("a/original.rs b/original.rs"),
        "{}",
        delta.files
    );
    assert!(delta.files.contains("keep_old(value)") && delta.files.contains("keep_new(value)"));
    assert!(!delta.files.contains("captured.rs"));
    Ok(())
}
