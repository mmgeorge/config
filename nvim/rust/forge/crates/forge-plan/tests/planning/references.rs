use forge_plan::references::{
    PlanReferenceIndex,
    fixtures::{existing_module_allocation_plan, scoring_plan},
};

fn score_identity(index: &PlanReferenceIndex) -> String {
    index
        .definition
        .iter()
        .find(|((path, line, _), _)| path == "Rounds.rs" && *line == 2)
        .map(|(_, (identity, _))| identity.clone())
        .unwrap()
}

#[test]
fn reviewer_renames_keep_walkthrough_type_and_method_anchors() -> anyhow::Result<()> {
    let mut plan = forge_plan::test_fixture("plan", "Worker");
    let mut design = forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from([(
        "worker.rs".into(),
        "pub struct Worker;\n\nimpl Worker {\n    pub fn start(&self);\n}\n".into(),
    )]))?;
    design.document.walkthrough = ["Worker", "Worker::start"]
        .map(|name| forge_plan::DesignWalkthroughComment {
            path: "worker.rs".into(),
            symbol: name.into(),
            title: Some("Acquire the lease".into()),
            comment: "Describe the lease.".into(),
        })
        .into();
    let artifact = forge_plan::PlanArtifact::Walkthrough;
    design.artifact_text.insert(
        artifact.path().into(),
        serde_json::to_string(&design.document.walkthrough)?,
    );
    plan.design = Some(design);
    let workspace = std::path::Path::new("");
    for (line, new_name, expected) in [
        (1, "Runner", ["Runner", "Runner::start"]),
        (4, "begin", ["Runner", "Runner::begin"]),
    ] {
        let index = PlanReferenceIndex::planned(&plan, workspace)?;
        let identity = index
            .definition
            .iter()
            .find(|((path, row, _), _)| path == "worker.rs" && *row == line)
            .map(|(_, (identity, _))| identity)
            .unwrap();
        plan = index.renamed(&plan, identity, new_name)?;
        let design = plan.design.as_ref().unwrap();
        assert!(!design.artifact_text.contains_key(artifact.path()));
        let text = forge_plan::design_artifact_text(artifact, &plan.title, design)?;
        let steps: Vec<forge_plan::DesignWalkthroughComment> = serde_json::from_str(&text)?;
        assert!(
            steps
                .iter()
                .all(|step| step.title.as_deref() == Some("Acquire the lease"))
        );
        assert_eq!(
            steps
                .iter()
                .map(|step| step.symbol.as_str())
                .collect::<Vec<_>>(),
            expected
        );
    }
    Ok(())
}

/// A TypeScript plan that names `moneyAllocate` the ways a planner writes it: a signature in
/// inline code, a Usage code block, a test description, and a planned barrel re-export.
fn allocate_identity(index: &PlanReferenceIndex) -> String {
    index
        .definition
        .iter()
        .find(|((path, line, _), _)| path == "src/money.ts" && *line == 2)
        .map(|(_, (identity, _))| identity.clone())
        .unwrap()
}

/// Renaming a planned declaration to a name its module already has is refused with only that
/// reason, whether the workspace file already declares the name or the plan adds it.
#[test]
fn rename_rejects_collisions_and_rewrites_only_whole_identifiers() {
    let workspace = tempfile::tempdir().unwrap();
    let document = existing_module_allocation_plan();
    let index = PlanReferenceIndex::planned(&document, workspace.path()).unwrap();
    let identity = allocate_identity(&index);
    let refusal = ["moneyShare", "moneySplit"].map(|name| {
        index
            .renamed(&document, &identity, name)
            .err()
            .map(|error| error.to_string())
    });
    assert_eq!(
        refusal,
        [
            Some("`moneyShare` already exists in this scope".to_owned()),
            Some("`moneySplit` already exists in this scope".to_owned()),
        ]
    );
    let renamed = index
        .renamed(&document, &identity, "moneyPortion")
        .unwrap()
        .design
        .unwrap();
    let narrative = &renamed.document;
    assert_eq!(
        (
            narrative.objective.as_str(),
            narrative.usage.as_deref().unwrap(),
            narrative.requirements[0].as_str(),
            narrative.tests[0].cases[0].description.as_str(),
        ),
        (
            "Add `moneyPortion(amount: Money, parts: number): Money[]` beside `moneySplit`.",
            "```ts
const shares = moneyPortion(total, 3);
```",
            "`moneyPortion` returns `parts` shares; `moneyAllocated` is unrelated.",
            "moneyPortion splits 9 into three shares of 3.",
        )
    );
    let parsed = renamed.parsed().unwrap();
    assert!(
        parsed.proposed["src/index.ts"].contains("moneyPortion,")
            && !parsed.proposed["src/index.ts"].contains("moneyAllocate"),
        "{}",
        parsed.proposed["src/index.ts"]
    );
}

#[test]
fn rename_rewrites_both_sides_and_shared_context_in_change_blocks() {
    use forge_plan::{FunctionBehavior, FunctionBody};

    let workspace = tempfile::tempdir().unwrap();
    let mut document = scoring_plan();
    let design = document.design.as_mut().unwrap();
    let declarations = "pub struct Counter;\nimpl Counter {\n  pub fn tally(&self);\n}\npub fn play(counter: Counter);\n";
    design.parsed_insert(
        "counters.rs",
        declarations.into(),
        vec![FunctionBody {
            owner: "play".into(),
            behavior: Some(FunctionBehavior::Change(
                "# Counter::tally\n- counter.tally()\n+ Counter::tally(counter)\n  counter.tally()".into(),
            )),
        }],
    ).unwrap();
    let index = PlanReferenceIndex::planned(&document, workspace.path()).unwrap();
    let identity = index
        .definition
        .iter()
        .find(|((path, line, _), _)| path == "counters.rs" && *line == 3)
        .map(|(_, (identity, _))| identity.clone())
        .unwrap();
    let renamed = index
        .renamed(&document, &identity, "count")
        .unwrap()
        .design
        .unwrap();
    let parsed = renamed.parsed().unwrap();
    assert_eq!(
        parsed.proposed_calls["counters.rs"][0].behavior,
        Some(FunctionBehavior::Change(
            "# Counter::tally\n- counter.count()\n+ Counter::count(counter)\n  counter.count()"
                .into(),
        )),
    );
}

/// Renaming a declaration no other one shares the name of rewrites its inline-code mentions,
/// qualified ones included, in prose, test descriptions, flow text, and Mermaid labels.
#[test]
fn rename_rewrites_unique_inline_code_mentions() {
    let workspace = tempfile::tempdir().unwrap();
    let document = scoring_plan();
    let index = PlanReferenceIndex::planned(&document, workspace.path()).unwrap();
    let renamed = index
        .renamed(&document, &score_identity(&index), "tally")
        .unwrap()
        .design
        .unwrap()
        .document;
    assert_eq!(
        (
            renamed.objective.as_str(),
            renamed.requirements[0].as_str(),
            renamed.design.as_str(),
            renamed.tests[0].cases[0].description.as_str(),
            renamed.flows.as_str(),
        ),
        (
            "Call `tally` once per round; `play` drives it.",
            "Keep `tally` pure and leave `scored` alone.",
            "`Rounds::tally` returns the round.",
            "`tally` returns its round.",
            "## Play\nEach round calls `tally`.\n\n```mermaid\nflowchart TD\n  \
                A[\"`play`\"] --> B[\"`tally`\"]\n```",
        )
    );
}
