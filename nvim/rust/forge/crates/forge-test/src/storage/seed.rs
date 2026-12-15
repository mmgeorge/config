//! Arrange recovery states in disposable history without running external commands.
use super::archive;
use crate::Test;
use forge_checks::CheckState;
use forge_harness::exchange::Exchange;
use forge_harness::{ensure, error::Result};
use forge_harness_storage::{
    check::{CheckOwner, record},
    exchange::ExchangeOwner,
    state_code::StateCode,
};
use rusqlite::Connection;

impl Test {
    /// Keep a saved fork boundary whose provider-side checkpoint has disappeared.
    pub fn seed_missing_native_checkpoint(&self) -> Result<()> {
        let database = archive(&self.state.path().join("data"))?;
        let changed = database.execute(
            "UPDATE turn SET provider_boundary_id = 'missing-native-checkpoint'
             WHERE provider_boundary_id IS NOT NULL AND exchange_id IN
                 (SELECT id FROM exchange WHERE session_id = ?1)",
            [&self.session],
        )?;
        ensure!(changed == 1, "expected exactly one saved checkpoint");
        Ok(())
    }

    /// Model a check that outlived its closed exchange and still blocks a handoff.
    pub fn seed_running_check(&self, exchange: &Exchange, name: &str) -> Result<RunningCheck> {
        ensure!(exchange.session_id == self.session, "foreign check owner");
        let mut database = archive(&self.state.path().join("data"))?;
        let id = uuid::Uuid::new_v4().to_string();
        let owner = CheckOwner {
            exchange: ExchangeOwner {
                session_id: &self.session,
                exchange_id: &exchange.id,
            },
            check_id: &id,
        };
        let transaction = database.transaction()?;
        record::admit(&transaction, owner, exchange.created_at_ms, name)?;
        owner.start(&transaction, exchange.created_at_ms)?;
        transaction.commit()?;
        Ok(RunningCheck { database, id })
    }
}

/// Holds the identity of one simulated run until the fixture releases the handoff.
pub struct RunningCheck {
    database: Connection,
    id: String,
}

impl RunningCheck {
    pub fn finish(self) -> Result<()> {
        let changed = self.database.execute(
            "UPDATE \"check\" SET state = ?1 WHERE id = ?2 AND state = ?3",
            (
                StateCode(CheckState::Passed),
                self.id,
                StateCode(CheckState::Running),
            ),
        )?;
        ensure!(changed == 1, "the simulated check is no longer running");
        Ok(())
    }
}

/// Prepare a damaged schema only inside a fresh disposable service root.
pub fn incomplete_history(root: &tempfile::TempDir) -> Result<()> {
    let data = root.path().join("data");
    std::fs::create_dir(&data)?;
    #[expect(
        clippy::disallowed_methods,
        reason = "create a disposable incomplete schema before service initialization"
    )]
    let database = forge_harness_storage::database::HistoryConnection::open(&data)?;
    database.execute_batch("DROP TABLE pending_messages")?;
    Ok(())
}
