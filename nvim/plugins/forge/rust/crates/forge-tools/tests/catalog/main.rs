mod advertisement;
mod compact;
mod lsp;

use forge_provider_api::host_tools::{ToolCall, ToolCallId};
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

/// Report the invalid enum value and the unexpected field together.
#[test]
fn validation_collects_all_argument_violations_in_path_order() {
    #[derive(Serialize)]
    struct Message<'a> {
        message: &'a str,
        #[serde(rename = "delivery")]
        mode: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        recipient: Option<&'a str>,
    }
    let valid = tool_call(forge_tools::origin::NAME, Message {
        message: "Inspect",
        mode: "queue",
        recipient: None,
    });
    let invalid = tool_call(forge_tools::origin::NAME, Message {
        message: "Inspect",
        mode: "immediate",
        recipient: Some("other"),
    });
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
    assert_eq!(paths, ["delivery", "recipient"]);
}

#[test]
fn decoding_reports_the_invalid_array_index() {
    let arguments = serde::de::value::SeqDeserializer::<_, serde::de::value::Error>::new(
        [1u16, 256].into_iter(),
    );
    let error = decode_arguments::<Vec<u8>>(arguments).unwrap_err();
    assert!(error.to_string().ends_with("at JSON path [1]"));
}

#[test]
fn finish_plan_accepts_no_arguments() {
    use forge_tools::plan::{COMPLETE, Complete};

    ToolRequest::from(tool_call(COMPLETE, Complete {}))
        .validate()
        .unwrap();

    #[derive(Serialize)]
    struct RetiredArguments {
        explanations: [(); 0],
    }
    let call = tool_call(COMPLETE, RetiredArguments { explanations: [] });
    let error = ToolRequest::from(call).validate().unwrap_err();
    let ArgumentError::Invalid(error) = error else {
        panic!("expected schema diagnostics");
    };
    assert_eq!(error.violation[0].path, "<arguments>");
}

/// Without a plan, read-only children see only repository and LSP tools.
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

#[test]
fn child_plan_access_follows_parent_draft_permissions() {
    let registered = Catalog.registration_definitions(false);
    for name in ["plan_status", "plan_capture_file"] {
        assert!(registered.iter().any(|tool| tool.name == name));
    }
    let child = Catalog.available(
        Eligibility {
            plan_authoring: true,
            ..Default::default()
        },
        |_| true,
    );
    assert_eq!(
        child.iter().map(|tool| tool.name).collect::<Vec<_>>(),
        ["plan_status", "plan_capture_file"]
    );
    let discussion = Catalog.available(
        Eligibility {
            discussion: true,
            plan_authoring: true,
            ..Default::default()
        },
        |_| true,
    );
    assert_eq!(
        discussion.iter().map(|tool| tool.name).collect::<Vec<_>>(),
        ["plan_status"]
    );
}

/// The root can only use task operations authorized for this turn.
#[test]
fn root_catalog_preserves_task_eligibility() {
    let root = Catalog.available(
        Eligibility {
            root: true,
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
    for catalog in [
        root,
        Catalog.registration_definitions(true),
        Catalog.definition_list_for_owner(true, true),
        Catalog.mcp_tool_list(),
        Catalog.definition_list(),
    ] {
        assert!(!catalog.iter().any(|tool| tool.name.starts_with("agent_")));
    }
    assert!(matches!(
        ToolRequest::from(tool_call("agent_spawn", ())).validate(),
        Err(ArgumentError::Unknown(_))
    ));
}
