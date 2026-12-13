mod command;
mod rules;
mod shell;

use forge_permissions::matcher::{PermissionRequest, PermissionTarget};
use forge_shell::shell::CommandShell;

fn target_request(target: PermissionTarget) -> PermissionRequest {
    PermissionRequest {
        id: "policy".into(),
        provider: forge_provider_api::ProviderId::new("test").unwrap(),
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list: vec![target],
    }
}

fn command_request(command: &str, shell: CommandShell) -> PermissionRequest {
    target_request(PermissionTarget::Command {
        command: command.into(),
        shell: Some(shell),
    })
}
