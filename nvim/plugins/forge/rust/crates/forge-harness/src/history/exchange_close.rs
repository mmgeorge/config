use crate::error::Result;
use forge_checkpoint::CheckpointRecord;
use forge_exchange::Exchange;
use forge_history::exchange::agent::AgentRecord;
use rusqlite::Connection;

use super::{
    SettlementPayload,
    checkpoint::{ClosingCapture, capture_final},
};
use super::{ClosingCheckpoint, HistoryStore};

impl HistoryStore {
    /// Write the closing checkpoint and exchange through the caller's transaction.
    pub(super) fn write_checkpoint_and_exchange(
        connection: &Connection,
        session_caches: &crate::history::session_cache::SessionCacheRegistry,
        objects: &super::objects::ObjectStore,
        exchange: &Exchange,
        checkpoint: Option<&ClosingCheckpoint<'_>>,
        payload: &SettlementPayload<'_>,
    ) -> Result<()> {
        if let Some(closing) = checkpoint
            && matches!(
                capture_final(
                    connection,
                    objects,
                    exchange,
                    closing.checkpoint,
                    closing.previous_before,
                    closing.previous_after,
                )?,
                ClosingCapture::AlreadyCommitted
            )
        {
            return Ok(());
        }
        Self::write_exchange(
            connection, session_caches, objects, exchange, payload,
        )
    }

    /// Commit the closing checkpoint, exchange contents and child agents in one transaction.
    pub(crate) fn save_final_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        previous_before: Option<&str>,
        previous_after: Option<&str>,
        children: &[AgentRecord<'_>],
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let writer = self.writer()?;
        let payload = super::PendingSettlement::payload(
            self.pending_settlements.get(&exchange.id),
            children,
        );
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    Self::write_checkpoint_and_exchange(
                        transaction,
                        &self.session_caches,
                        &self.objects,
                        exchange,
                        Some(&ClosingCheckpoint {
                            checkpoint,
                            previous_before,
                            previous_after,
                        }),
                        &payload,
                    )
                    .map_err(forge_history::StorageError::from)
                },
            )
            .map_err(crate::HarnessError::from)?;
        self.pending_settlements.remove(&exchange.id);
        Ok(())
    }

    /// Recognize only the manifest write error returned directly by its transaction owner.
    pub(crate) fn closing_manifest_unavailable(error: &crate::HarnessError) -> bool {
        use forge_history::StorageError;

        matches!(
            error,
            crate::HarnessError::StorageError(error)
                if matches!(error.as_ref(), StorageError::Backend(source)
                    if source.is::<forge_history::checkpoint::ClosingManifestError>())
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::history::test::{running_exchange, session};
    use crate::session::{ExchangeOutcome, ExchangeState};

    #[test]
    fn closing_checkpoint_and_summary_rollback_together() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;
        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange("provisional");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let mut before = CheckpointRecord {
            id: String::new(),
            session_id: exchange.session_id.clone(),
            workspace: "D:/work".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 11,
        };
        before.id = store.save_initial_checkpoint(&before, &exchange, "check-owner")?;
        exchange.checkpoint_before = Some(before.id.clone());
        exchange.check_scope_id = Some("check-owner".into());
        exchange.begin_finalization(ExchangeOutcome::Complete, 20)?;
        store.begin_exchange_close(&exchange, 20)?;

        let after = CheckpointRecord {
            id: String::new(),
            head: "new-head".into(),
            created_at_ms: 21,
            ..before.clone()
        };
        let after_id = store.checkpoint_identity(&after)?;
        exchange.checkpoint_after = Some(after_id.clone());
        store.connection().execute_batch(
            "CREATE TRIGGER reject_summary BEFORE UPDATE ON exchange_summary
             BEGIN SELECT RAISE(ABORT, 'summary refused'); END;",
        )?;
        let error = exchange
            .commit_finish(ExchangeOutcome::Complete, 22, |staged| {
                store.save_final_checkpoint(
                    &after,
                    staged,
                    Some(&before.id),
                    None,
                    &[],
                )
            })
            .expect_err("summary failure must abort close");
        assert!(format!("{error:#}").contains("summary refused"));
        assert!(!HistoryStore::closing_manifest_unavailable(&error));
        assert_eq!(exchange.state(), ExchangeState::Finalizing);
        assert!(store.load_checkpoint(&after_id)?.is_none());
        assert!(!store.has_exchange_summary(&exchange.session_id, &exchange.id)?);
        assert!(store.connection().query_row(
            "SELECT close_intent_json IS NOT NULL AND closing_checkpoint_id IS NULL AND state = 1
             FROM exchange WHERE session_id = ?1 AND id = ?2",
            rusqlite::params![exchange.session_id, exchange.id],
            |row| row.get::<_, bool>(0),
        )?);

        store
            .connection()
            .execute_batch("DROP TRIGGER reject_summary;")?;
        exchange.commit_finish(ExchangeOutcome::Complete, 22, |staged| {
            store.save_final_checkpoint(
                &after,
                staged,
                Some(&before.id),
                None,
                &[],
            )
        })?;
        assert!(store.load_checkpoint(&after_id)?.is_some());
        assert!(store.has_exchange_summary(&exchange.session_id, &exchange.id)?);
        let (baseline, closing, intent): (String, String, Option<String>) =
            store.connection().query_row(
                "SELECT baseline_checkpoint_id, closing_checkpoint_id, close_intent_json
             FROM exchange WHERE session_id = ?1 AND id = ?2",
                rusqlite::params![exchange.session_id, exchange.id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?;
        assert_eq!((baseline, closing, intent), (before.id, after_id, None));
        Ok(())
    }
}
