use forge_provider_api::permissions::PermissionTarget;
use forge_provider_runtime::permission_input::normalize_permission_payload;
#[derive(serde::Serialize)]
struct AccessRequest {
    permissions: Permissions,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Permissions {
    file_system: FileSystem,
    network: bool,
}

#[derive(serde::Serialize)]
struct FileSystem {
    read: Vec<&'static str>,
    write: Vec<Option<&'static str>>,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolRequest {
    tool_call: ToolCall,
}

#[derive(serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum ToolCall {
    Execute {
        #[serde(rename = "rawInput")]
        raw_input: Command,
    },
}

#[derive(serde::Serialize)]
struct Command {
    command: &'static str,
}

/// Preserve known operations and reject any malformed member of a permission set.
#[test]
fn structured_targets_preserve_complete_operations() {
    assert_eq!(
        normalize_permission_payload(
            serde_json::to_value(AccessRequest {
                permissions: Permissions {
                    file_system: FileSystem {
                        read: vec!["one"],
                        write: vec![Some("two"), None]
                    },
                    network: true,
                }
            })
            .unwrap()
        )
        .unwrap(),
        vec![
            PermissionTarget::Read { path: "one".into() },
            PermissionTarget::Write { path: "two".into() },
            PermissionTarget::Unknown,
            PermissionTarget::Network { target: "*".into() },
        ]
    );
    assert_eq!(
        normalize_permission_payload(
            serde_json::to_value(ToolRequest {
                tool_call: ToolCall::Execute {
                    raw_input: Command {
                        command: "echo safe"
                    },
                }
            })
            .unwrap()
        )
        .unwrap(),
        vec![PermissionTarget::Command {
            command: "echo safe".into(),
            shell: None
        }]
    );
}

/// Keep malformed request data available to the provider boundary.
#[test]
fn malformed_permission_payload_retains_its_decode_source() {
    let error = normalize_permission_payload(serde_json::json!(null)).unwrap_err();
    assert!(
        std::error::Error::source(&error)
            .and_then(|source| source.downcast_ref::<serde_json::Error>())
            .is_some()
    );
    assert_eq!(
        error.to_string(),
        "provider permission data could not be decoded"
    );
}
