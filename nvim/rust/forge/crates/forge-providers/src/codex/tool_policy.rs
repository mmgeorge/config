use serde_json::{Value, json};

/// Suppress native workflows whose state belongs to Harness on every thread boundary.
pub(super) fn apply(parameters: &mut Value) {
    if !parameters["config"].is_object() {
        parameters["config"] = json!({});
    }
    let config = &mut parameters["config"];
    config["memories.use_memories"] = json!(false);
    config["memories.generate_memories"] = json!(false);
    config["tools.experimental_request_user_input.enabled"] = json!(false);
    config["tools.update_plan.enabled"] = json!(false);
    config["features.goals"] = json!(false);
    config["features.multi_agent"] = json!(false);
    config["features.multi_agent_v2.disable_native_tools"] = json!(true);
    // Avoid competing delegation guidance. The shared catalog supplies the required skill.
    config["features.multi_agent_v2.multi_agent_mode_hint_text"] = json!("");
    // Catalog-advertised messaging bypasses this flag in Codex; it is not a complete opt-out.
    config["features.send_message_to_user_async"] = json!(false);
}
