use crate::error::Result;
use forge_checkpoint::CheckpointRecord;
pub(super) use forge_harness_storage::artifact::*;

impl crate::storage::SqliteStore {
    pub(in crate::storage) fn save_event_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
    ) -> Result<String> {
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let checkpoint_id = checkpoint_put(&transaction, &self.objects, checkpoint)?;
        transaction.commit()?;
        Ok(checkpoint_id)
    }

    pub(in crate::storage) fn load_event_checkpoint(
        &self,
        id: &str,
    ) -> Result<Option<CheckpointRecord>> {
        self.read_snapshot(|| {
            let mut manifest = checkpoint_get(&self.connection, &self.objects, id)?;
            if let Some(manifest) = &mut manifest {
                manifest.id = id.to_owned();
            }
            Ok(manifest)
        })
    }
}
