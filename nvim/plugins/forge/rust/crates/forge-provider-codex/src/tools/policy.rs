use serde::Serialize;

/// Configure host workflows without replacing native V2 tool schemas or model guidance.
#[derive(Serialize)]
pub(crate) struct ToolPolicy {
    #[serde(rename = "memories.use_memories")]
    use_memories: bool,
    #[serde(rename = "memories.generate_memories")]
    generate_memories: bool,
    #[serde(rename = "tools.experimental_request_user_input.enabled")]
    request_input: bool,
    #[serde(rename = "tools.update_plan.enabled")]
    update_plan: bool,
    #[serde(rename = "features.goals")]
    goals: bool,
    #[serde(
        rename = "features.multi_agent",
        skip_serializing_if = "Option::is_none"
    )]
    multi_agent: Option<bool>,
    #[serde(
        rename = "features.multi_agent_v2.disable_native_tools",
        skip_serializing_if = "Option::is_none"
    )]
    disable_native_tools: Option<bool>,
    #[serde(
        rename = "features.multi_agent_v2.multi_agent_mode_hint_text",
        skip_serializing_if = "Option::is_none"
    )]
    hint: Option<&'static str>,
    #[serde(
        rename = "features.multi_agent_v2_dynamic_tools",
        skip_serializing_if = "Option::is_none"
    )]
    dynamic_tools: Option<bool>,
    #[serde(rename = "features.send_message_to_user_async")]
    send_message: bool,
}

impl ToolPolicy {
    /// Use native defaults only on an eligible interactive model.
    pub(crate) fn new(native_agents: bool) -> Self {
        Self {
            use_memories: false,
            generate_memories: false,
            request_input: false,
            update_plan: false,
            goals: false,
            multi_agent: (!native_agents).then_some(false),
            disable_native_tools: (!native_agents).then_some(true),
            hint: (!native_agents).then_some(""),
            dynamic_tools: native_agents.then_some(true),
            // Catalog-advertised messaging can bypass this flag.
            send_message: false,
        }
    }
}
