mod advertisement;
mod compact;
mod lsp;

use forge_provider_api::control::{ToolCall, ToolCallId};
use forge_tools::{ArgumentError, Catalog, Eligibility, ToolRequest, decode_arguments};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

fn tool_call(name: &str, arguments: impl Serialize) -> ToolCall {
    ToolCall::new(ToolCallId::new("test").unwrap(), name, arguments).unwrap()
}

#[derive(Deserialize)]
struct Schema<Properties> {
    properties: Properties,
}

#[derive(Deserialize)]
struct Property {
    r#type: String,
}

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
    let valid = tool_call(forge_tools::agents::SPAWN, valid);
    let invalid = tool_call(forge_tools::agents::SPAWN, invalid);
    ToolRequest::from(valid).validate().unwrap();
    let error = ToolRequest::from(invalid).validate().unwrap_err();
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
    let arguments = serde::de::value::SeqDeserializer::<_, serde::de::value::Error>::new(
        [1u16, 256].into_iter(),
    );
    let error = decode_arguments::<Vec<u8>>(arguments).unwrap_err();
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
    let profile = forge_tools::agents::ProfileSchema {
        r#type: "string",
        r#enum: vec!["reader".into()],
        description: "Read only".into(),
    };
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
    assert!(names.contains(forge_tools::report::CREATE));
    let spawn = root.iter().find(|tool| tool.name == "agent_spawn").unwrap();
    #[derive(Deserialize)]
    struct Spawn {
        profile: Profile,
    }

    #[derive(Deserialize)]
    struct Profile {
        r#type: String,
        r#enum: Option<Vec<String>>,
        description: Option<String>,
    }

    let scoped = Schema::<Spawn>::deserialize(spawn.input_schema.as_value())
        .unwrap()
        .properties
        .profile;
    assert_eq!(scoped.r#type, profile.r#type);
    assert_eq!(scoped.r#enum, Some(profile.r#enum));
    assert_eq!(scoped.description, Some(profile.description));
    let original = Catalog
        .definition_list()
        .into_iter()
        .find(|tool| tool.name == "agent_spawn")
        .unwrap();
    let original = Schema::<Spawn>::deserialize(original.input_schema.as_value())
        .unwrap()
        .properties
        .profile;
    assert_eq!(original.r#type, "string");
    assert!(original.r#enum.is_none());
}
