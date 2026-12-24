use forge_harness::protocol::configuration::PermissionChange;
use forge_harness::session::{AccessPolicy, ApprovalMode, DirectoryScope, WriteScope};

#[test]
fn policy_transitions_preserve_independent_dimensions() {
    for approval in [ApprovalMode::Ask, ApprovalMode::Deny, ApprovalMode::Allow] {
        for read in [DirectoryScope::Workspace, DirectoryScope::Full] {
            for write in [WriteScope::Off, WriteScope::Workspace, WriteScope::Full] {
                let original = AccessPolicy {
                    read_access: read,
                    write_access: write,
                    ..Default::default()
                };
                for next_approval in [ApprovalMode::Ask, ApprovalMode::Deny, ApprovalMode::Allow] {
                    let mut access = original.clone();
                    let mut mode = approval;
                    PermissionChange::SetApproval {
                        mode: next_approval,
                    }
                    .apply(&mut access, &mut mode, true);
                    assert_eq!(access, original);
                    assert_eq!(mode, next_approval);
                }
                let mut access = original.clone();
                let mut mode = approval;
                PermissionChange::ToggleReadScope.apply(&mut access, &mut mode, true);
                assert_ne!(access.read_access, read);
                assert_eq!(access.write_access, write);
                assert_eq!(mode, approval);
                PermissionChange::ToggleReadScope.apply(&mut access, &mut mode, true);
                assert_eq!(access, original);

                PermissionChange::ToggleWriteEnabled.apply(&mut access, &mut mode, true);
                assert_eq!(access.read_access, read);
                assert_eq!(
                    access.write_access,
                    if write == WriteScope::Off {
                        WriteScope::Workspace
                    } else {
                        WriteScope::Off
                    }
                );
                PermissionChange::ToggleWriteEnabled.apply(&mut access, &mut mode, true);
                assert_eq!(
                    access.write_access,
                    if write == WriteScope::Off {
                        WriteScope::Off
                    } else {
                        WriteScope::Workspace
                    }
                );
                assert_eq!(mode, approval);

                access = original.clone();
                PermissionChange::ToggleWriteScope.apply(&mut access, &mut mode, true);
                assert_eq!(access.read_access, read);
                assert_eq!(
                    access.write_access,
                    if write == WriteScope::Full {
                        WriteScope::Workspace
                    } else {
                        WriteScope::Full
                    }
                );
                assert_eq!(mode, approval);
                PermissionChange::ToggleYolo.apply(&mut access, &mut mode, true);
                assert_eq!(access.abbreviation(), "rxwx");
                assert_eq!(mode, ApprovalMode::Allow);
                assert!(!access.sandbox);
                assert_eq!(access.isolation_mode, original.isolation_mode);
            }
        }
    }
}
