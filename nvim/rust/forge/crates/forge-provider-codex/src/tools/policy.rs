use serde::Serialize;

/// Suppress native workflows whose state belongs to Harness on every thread and turn.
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
    #[serde(rename = "features.multi_agent")]
    multi_agent: bool,
    #[serde(rename = "features.multi_agent_v2.disable_native_tools")]
    disable_native_tools: bool,
    #[serde(rename = "features.multi_agent_v2.multi_agent_mode_hint_text")]
    hint: &'static str,
    #[serde(rename = "features.send_message_to_user_async")]
    send_message: bool,
}

impl ToolPolicy {
    /// Keep delegation guidance and control tools under Harness ownership.
    pub(crate) const HARNESS: Self = Self {
        use_memories: false,
        generate_memories: false,
        request_input: false,
        update_plan: false,
        goals: false,
        multi_agent: false,
        disable_native_tools: true,
        hint: "",
        // Catalog-advertised messaging can bypass this flag.
        send_message: false,
    };
}
