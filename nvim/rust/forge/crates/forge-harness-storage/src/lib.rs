//! Versioned Harness history, state leases and persistent preferences.

pub mod activity;
pub mod admission;
pub mod admitted_input;
pub mod artifact;
pub mod authored_prompt;
pub mod check;
pub mod checkpoint;
pub mod compaction;
pub mod content;
pub mod context_growth;
pub mod continuation;
pub mod database;
pub mod delegation;
pub mod exchange;
pub mod exchange_summary;
pub mod file_paths;
pub mod fork;
pub mod fork_lineage;
pub mod identity;
pub mod inspection;
pub mod layout;
pub mod message;
pub mod model_jumplist;
pub mod model_pin;
pub mod notice;
pub mod objects;
pub mod owner;
pub mod pending_messages;
pub mod performance;
pub mod plan;
pub mod preferences;
pub mod projection;
pub mod question;
pub mod reader;
pub mod recovery;
pub mod retention;
pub mod schema;
pub mod session;
pub mod state;
pub mod state_code;
pub mod steering;
pub mod task;
pub mod terminal;
pub mod thread;
pub mod tool;
pub mod tool_output;
pub mod transcript;
pub mod turn;
pub mod usage;
pub mod writer;

#[cfg(test)]
mod tests {
    use super::state::RetiredJournals;
    use super::{database::HistoryConnection, owner::HistoryOwner, writer::WriterRegistry};
    use anyhow::Result;
    use rusqlite::Connection;
    use std::{path::Path, sync::LazyLock};

    pub(super) const JOURNALS: RetiredJournals = RetiredJournals {
        preflight: || Ok(Vec::new()),
        remove: |_| unreachable!(),
    };

    #[derive(Clone, Default)]
    pub(super) struct FixtureOwner;

    impl HistoryOwner for FixtureOwner {
        type Store = HistoryConnection;

        fn registry() -> &'static WriterRegistry<Self> {
            static WRITERS: LazyLock<WriterRegistry<FixtureOwner>> =
                LazyLock::new(Default::default);
            &WRITERS
        }

        #[expect(
            clippy::disallowed_methods,
            reason = "the test writer and reader pool own this disposable history"
        )]
        fn open(root: &Path) -> Result<Self::Store> {
            Ok(HistoryConnection::open(root)?)
        }

        #[expect(
            clippy::disallowed_methods,
            reason = "the test writer and reader pool own this disposable history"
        )]
        fn read_only(root: &Path) -> Result<Self::Store> {
            Ok(HistoryConnection::read_only(root)?)
        }

        fn connection(store: &Self::Store) -> &Connection {
            store
        }

        fn connection_mut(store: &mut Self::Store) -> &mut Connection {
            store
        }
    }

    /// Isolate SQLite codec checks and schema fixtures from the history writer.
    pub(super) fn empty_database() -> Result<Connection> {
        #[expect(
            clippy::disallowed_methods,
            reason = "the fixture owns an in-memory database with no shared history or writer"
        )]
        let connection = Connection::open_in_memory()?;
        Ok(connection)
    }

    /// Install the real history schema in an isolated in-memory fixture.
    pub(super) fn history_database() -> Result<Connection> {
        let mut connection = empty_database()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        crate::schema::initialize_current(&mut connection)?;
        Ok(connection)
    }

    pub(super) fn seed_session(connection: &Connection, id: &str) -> Result<()> {
        connection.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES (?1, 'D:/work', ?1, 0, 'codex', '{}', 0, 0, 0)",
            [id],
        )?;
        Ok(())
    }
}
