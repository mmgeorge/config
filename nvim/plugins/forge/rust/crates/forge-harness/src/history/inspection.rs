use crate::error::{Context, Result};
use crate::session_info::SessionInfo;
use forge_exchange::Exchange;
use std::path::{Path, PathBuf};

/// Reads committed history without initializing schemas, hydrating output, or acquiring ownership.
pub(crate) struct SessionReader {
    connection: super::database::HistoryConnection,
    root: PathBuf,
}

impl SessionReader {
    #[expect(
        clippy::disallowed_methods,
        reason = "the inspection handle owns its independent history snapshot"
    )]
    pub(crate) fn open(root: &Path) -> Result<Self> {
        let connection = super::database::HistoryConnection::read_only(root)?;
        connection.execute_batch("BEGIN DEFERRED")?;
        Ok(Self {
            connection,
            root: root.to_path_buf(),
        })
    }

    pub(crate) fn sessions(
        &self,
        mut visit: impl FnMut(SessionInfo) -> Result<()>,
    ) -> Result<()> {
        for session in super::session::list_saved_sessions(&self.connection)? {
            visit(session)?;
        }
        Ok(())
    }

    pub(crate) fn session(&self, id: &str) -> Result<SessionInfo> {
        super::session::load(&self.connection, id, None)?
            .context("session does not exist")
    }

    /// Visit each exchange under its durable identity.
    pub(crate) fn exchanges(
        &self,
        session: &SessionInfo,
        mut visit: impl FnMut(&Exchange) -> Result<()>,
    ) -> Result<()> {
        forge_history::inspection::exchanges(
            &self.connection,
            &self.root,
            &session.id,
            |exchange| visit(exchange).map_err(forge_history::StorageError::from),
        )
        .map_err(crate::HarnessError::from)
    }

    pub(crate) fn exchange(&self, session: &str, id: &str) -> Result<Exchange> {
        forge_history::inspection::exchange(&self.connection, &self.root, session, id)?
            .context("exchange does not belong to the selected session")
    }
}
