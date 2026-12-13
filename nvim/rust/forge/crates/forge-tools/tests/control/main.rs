mod advertisement;
mod compact;
mod lsp;

use forge_tools::{ArgumentError, Catalog, Eligibility, decode_arguments, validate_arguments};
use serde_json::json;
use std::collections::BTreeSet;

/// Verify that dispatch-only fields cannot be supplied by the active agent.
#[test]
fn spawn_accepts_only_assignment_profile_and_access() {
    validate_arguments(
        "agent_spawn",
        &json!({"profile":"reader", "text":"Inspect", "access":"read"}),
    )
    .unwrap();
    let error = validate_arguments(
        "agent_spawn",
        &json!({"text":"Inspect", "history":"fork", "access":"all"}),
    )
    .unwrap_err();
    let ArgumentError::Invalid(error) = error else {
        panic!("expected schema diagnostics");
    };
    let paths = error
        .violation
        .iter()
        .map(|violation| violation.path.as_str())
        .collect::<Vec<_>>();
    assert_eq!(paths, ["access", "history"]);
    assert!(matches!(
        validate_arguments("unknown", &json!({})),
        Err(ArgumentError::Unknown(_))
    ));
    let error = decode_arguments::<Vec<u32>>(&json!([1, "bad"])).unwrap_err();
    assert!(error.to_string().ends_with("at JSON path [1]"));
}

/// Verify that every definition has one name and that read-only children see only their scoped tools.
#[test]
fn child_catalog_excludes_mutations_and_parent_controls() {
    let all = Catalog.definition_list();
    let names = all.iter().map(|tool| tool.name).collect::<BTreeSet<_>>();
    assert_eq!(names.len(), all.len());
    let child = Catalog.available(
        Eligibility {
            repository: true,
            lsp: true,
            ..Default::default()
        },
        |_| true,
    );
    assert!(child.iter().any(|tool| tool.name == "repository_status"));
    assert!(child.iter().any(|tool| tool.name == "lsp_definition"));
    assert!(child.iter().all(|tool| tool.name.starts_with("repository_")
        || (tool.name.starts_with("lsp_") && !tool.name.starts_with("lsp_rename_"))));
}

/// Keep profile-specific schemas and workflow authority local to one advertisement.
#[test]
fn root_catalog_preserves_task_and_profile_eligibility() {
    let profile = json!({"type":"string","enum":["reader"]});
    let root = Catalog.available(
        Eligibility {
            root: true,
            agents: true,
            profile_schema: Some(profile.clone()),
            checks: Some(false),
            session: Some(false),
            plan_authoring: true,
            ..Default::default()
        },
        |name| matches!(name, "plan_status" | "plan_submit"),
    );
    let names = root.iter().map(|tool| tool.name).collect::<BTreeSet<_>>();
    assert!(names.contains("check_run") && !names.contains("check_definition_edit"));
    assert!(
        names.contains("plan_status")
            && names.contains("plan_submit")
            && !names.contains("plan_complete")
    );
    assert!(names.contains("harness_config") && !names.contains("harness_session_list"));
    let spawn = root.iter().find(|tool| tool.name == "agent_spawn").unwrap();
    assert_eq!(spawn.input_schema["properties"]["profile"], profile);
    let original = Catalog
        .definition_list()
        .into_iter()
        .find(|tool| tool.name == "agent_spawn")
        .unwrap();
    assert_eq!(
        original.input_schema["properties"]["profile"],
        json!({"type":"string"})
    );
}
