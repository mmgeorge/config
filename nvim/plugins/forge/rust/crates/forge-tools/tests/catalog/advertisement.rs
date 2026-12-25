use forge_tools::{
    Catalog,
    toolsets::{list, unavailable_reason, with_requirement},
};

/// Advertise availability once, using the same instruction as the rejection.
#[test]
fn advertisement_adds_the_unavailable_requirement_only_once() {
    let catalog = Catalog.definition_list();
    for name in [
        "lsp_definition",
        "harness_session_list",
        "check_definition_edit",
        "plan_capture_file",
        "plan_submit",
        "plan_status",
        "plan_complete",
        "goal_status",
        "goal_complete",
        "goal_blocked",
        "origin_message",
    ] {
        let definition = catalog
            .iter()
            .find(|tool| tool.name == name)
            .unwrap()
            .clone();
        let advertised = with_requirement(with_requirement(definition));
        let reason = unavailable_reason(name);
        let (_, requirement) = reason
            .split_once("in this turn. ")
            .unwrap_or_else(|| panic!("missing requirement for {name}"));
        assert!(advertised.description.ends_with(requirement), "{name}");
        assert_eq!(advertised.description.matches(requirement).count(), 1);
    }
}

#[test]
fn toolsets_follow_the_visible_catalog() {
    let catalog = Catalog.definition_list();
    assert!(!list(&catalog).iter().any(|set| set.name == "agent_*"));
    assert!(!unavailable_reason("agent_spawn").contains("agent_*"));
    assert!(list(&[]).iter().all(|toolset| !toolset.enabled));
    for (name, expected) in [
        ("lsp_definition", "lsp_*"),
        ("harness_session_list", "harness_session_*"),
        ("check_definition_edit", "check_definition_edit"),
        ("plan_submit", "plan_submit"),
        ("goal_status", "goal_status"),
    ] {
        let definition = catalog.iter().find(|tool| tool.name == name).unwrap();
        let sets = list(std::slice::from_ref(definition));
        let enabled: Vec<_> = sets
            .iter()
            .filter(|set| set.enabled)
            .map(|set| set.name.as_str())
            .collect();
        assert_eq!(enabled, [expected]);
    }
}

/// Accept only model-authored fields through the same contract that the provider sees.
#[test]
fn plan_submission_advertises_only_agent_authored_fields() {
    let entries = Catalog.registration_definitions(true);
    assert!(
        !entries
            .iter()
            .any(|tool| matches!(tool.name, "plan_read" | "plan_edit"))
    );
    let submit = entries
        .iter()
        .find(|tool| tool.name == "plan_submit")
        .unwrap();
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Submission {
        plan_id: super::Property,
        reason: super::Property,
    }
    let schema: super::Schema<Submission> =
        serde::Deserialize::deserialize(submit.input_schema.as_value()).unwrap();
    assert_eq!(schema.properties.plan_id.r#type, "string");
    assert_eq!(schema.properties.reason.r#type, "string");
    assert!(!submit.description.contains("expected_version"));
}

#[test]
fn plan_submission_rejects_harness_owned_metadata() {
    #[derive(serde::Serialize)]
    struct Submission<'a> {
        plan_id: &'a str,
        expected_version: u64,
    }
    let call = super::tool_call(
        forge_tools::plan::SUBMIT,
        Submission {
            plan_id: "fixture-plan",
            expected_version: 2,
        },
    );
    assert!(matches!(
        forge_tools::ToolRequest::from(call).validate(),
        Err(forge_tools::ArgumentError::Invalid(_))
    ));
}
