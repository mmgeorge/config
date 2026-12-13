pub use forge_exchange::HostFileChange;

impl forge_exchange::FileChangeReservation for crate::checks::MutationReservation {
    fn recorded(&self) -> anyhow::Result<()> {
        self.recorded()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve the lease across archive clones while omitting it from persisted facts.
    #[test]
    fn archived_changes_hold_reservation_until_durable_acknowledgment() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let change = HostFileChange {
            reservation: Some(std::sync::Arc::new(
                crate::checks::MutationReservation::acquire(
                    &(root.path()).join("harness-state"),
                    root.path(),
                )?,
            )),
            scope: crate::provider::InvocationScope::new(
                crate::provider::ThreadOwner::root("session"),
                "turn",
            ),
            call_id: forge_provider_api::control::ToolCallId::new("rename")?,
            native_item_id: None,
            changes: forge_provider_api::ProviderChangeSet::from(vec![
                forge_provider_api::ProviderFileChange {
                    path: "renamed.txt".into(),
                    move_path: None,
                    kind: forge_provider_api::ProviderChangeKind::Update,
                    diff: "@@ -1 +1 @@\n-before\n+after\n".into(),
                },
            ]),
        };
        let operations = change.changes.clone();
        let slot = crate::provider::CompletionSlot::default();
        slot.publish(crate::provider::ProviderCompletion {
            host_file_changes: vec![change.clone()],
            ..Default::default()
        })?;
        let restored: HostFileChange = serde_json::from_slice(&serde_json::to_vec(&change)?)?;
        assert_eq!(restored, change);
        assert!(restored.reservation.is_none());
        drop(change);
        assert!(
            crate::checks::CheckReservation::acquire(
                &(root.path()).join("harness-state"),
                root.path(),
                crate::checks::CheckPurpose::Verify
            )
            .is_err()
        );
        let archived = slot.collected_file_changes();
        assert!(std::ptr::eq(
            archived[0].changes.files(),
            operations.files()
        ));
        archived[0].recorded()?;
        archived[0].recorded()?;
        assert!(
            crate::checks::CheckReservation::acquire(
                &(root.path()).join("harness-state"),
                root.path(),
                crate::checks::CheckPurpose::Verify
            )
            .is_ok()
        );
        Ok(())
    }
}
