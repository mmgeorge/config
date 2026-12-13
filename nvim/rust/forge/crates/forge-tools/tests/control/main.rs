mod advertisement;
mod compact;
mod lsp;

use forge_tools::{ArgumentError, Catalog, Eligibility, decode_arguments, validate_arguments};
use serde::Serialize;
use serde_json::to_value;
use std::collections::BTreeSet;

/// Verify that dispatch-only fields cannot be supplied by the active agent.
#[test]
fn spawn_accepts_only_assignment_profile_and_access() {
    #[derive(Serialize)]
    struct Assignment<'a> {
        text: &'a str,
        access: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        profile: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        history: Option<&'a str>,
    }
    let valid = Assignment {
        text: "Inspect",
        access: "read",
        profile: Some("reader"),
        history: None,
    };
    let invalid = Assignment {
        text: "Inspect",
        access: "all",
        profile: None,
        history: Some("fork"),
    };
    validate_arguments(forge_tools::agents::SPAWN, &to_value(valid).unwrap()).unwrap();
    let error =
        validate_arguments(forge_tools::agents::SPAWN, &to_value(invalid).unwrap()).unwrap_err();
    let ArgumentError::Invalid(error) = error else {
        panic!("expected schema diagnostics");
    };
    let paths = error
        .violation
        .iter()
        .map(|violation| violation.path.as_str())
        .collect::<Vec<_>>();
    assert_eq!(paths, ["access", "history"]);
}

#[test]
fn decoding_reports_the_invalid_array_index() {
    let error = decode_arguments::<Vec<u32>>(&to_value((1, "bad")).unwrap()).unwrap_err();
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
    #[derive(Serialize)]
    #[serde(tag = "type", rename = "string")]
    struct Profile {
        #[serde(rename = "enum")]
        choices: [&'static str; 1],
    }
    let profile = to_value(Profile {
        choices: ["reader"],
    })
    .unwrap();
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
    let original = &original.input_schema["properties"]["profile"];
    assert_eq!(original["type"], "string");
    assert!(original.get("enum").is_none());
}
