use forge_provider_api::permissions::PermissionTarget;
use forge_provider_runtime::permission_input::normalize_permission_payload;
use serde_json::json;

/// Preserve known operations and reject any malformed member of a permission set.
#[test]
fn structured_targets_preserve_complete_operations() {
    assert_eq!(
        normalize_permission_payload(&json!({
            "permissions":{"fileSystem":{"read":["one"],"write":["two",null]},"network":true}
        })),
        vec![
            PermissionTarget::Read { path: "one".into() },
            PermissionTarget::Write { path: "two".into() },
            PermissionTarget::Unknown,
            PermissionTarget::Network { target: "*".into() },
        ]
    );
    assert_eq!(
        normalize_permission_payload(&json!({
            "toolCall":{"kind":"execute","rawInput":{"command":"echo safe"}}
        })),
        vec![PermissionTarget::Command {
            command: "echo safe".into(),
            shell: None
        }]
    );
}
