use crate::error::{Context, Result};
use crate::{
    exchange::{ConversationSection, Exchange},
    session::HarnessSession,
};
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
        mut visit: impl FnMut(HarnessSession) -> Result<()>,
    ) -> Result<()> {
        for session in super::event_store::session::list_unowned(&self.connection)? {
            visit(session)?;
        }
        Ok(())
    }

    pub(crate) fn session(&self, id: &str) -> Result<HarnessSession> {
        super::event_store::session::load_projection(&self.connection, id, None)?
            .context("session does not exist")
    }

    /// Visit each exchange under its durable identity.
    pub(crate) fn exchanges(
        &self,
        session: &HarnessSession,
        mut visit: impl FnMut(ConversationSection<'_>) -> Result<()>,
    ) -> Result<()> {
        forge_harness_storage::inspection::exchanges(
            &self.connection,
            &self.root,
            &session.id,
            |exchange| {
                visit(ConversationSection::whole(exchange))
                    .map_err(forge_harness_storage::StorageError::from)
            },
        )
        .map_err(crate::HarnessError::from)
    }

    pub(crate) fn exchange(&self, session: &str, id: &str) -> Result<Exchange> {
        forge_harness_storage::inspection::exchange(&self.connection, &self.root, session, id)?
            .context("exchange does not belong to the selected session")
    }
}
