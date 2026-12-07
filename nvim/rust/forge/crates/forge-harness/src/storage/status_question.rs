use anyhow::{Result, ensure};
use rusqlite::{Transaction, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use super::{SqliteStore, event_store::question};

/// Scope for links to a live worktree diff.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Scope {
    pub(super) workspace: String,
    pub(super) base: String,
}

/// A session input and the diff row where its question can appear.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Link {
    pub(super) scope: Scope,
    pub(super) input_id: String,
    path: String,
    anchor: String,
    body: String,
    context: String,
    excerpt: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    parent_id: Option<String>,
}

impl Link {
    pub(super) fn validate(&self) -> Result<()> {
        ensure!(
            !self.input_id.is_empty() && !self.path.is_empty() && !self.anchor.is_empty(),
            "incomplete Status question link"
        );
        Ok(())
    }
}

impl SqliteStore {
    /// Record an accepted input's inline presentation without duplicating its answer.
    pub(crate) fn status_question_save(
        &self,
        session: &str,
        link: Link,
        now_ms: i64,
    ) -> Result<()> {
        if self.uses_event_history() {
            let transaction =
                Transaction::new_unchecked(&self.connection, TransactionBehavior::Immediate)?;
            question::link_status_question(&transaction, session, &link, now_ms)?;
            transaction.commit()?;
            return Ok(());
        }
        link.validate()?;
        self.connection.execute(
            "INSERT INTO status_question(session_id,workspace,base,input_id,payload)
             VALUES(?1,?2,?3,?4,?5) ON CONFLICT DO NOTHING",
            params![
                session,
                link.scope.workspace,
                link.scope.base,
                link.input_id,
                serde_json::to_string(&link)?
            ],
        )?;
        Ok(())
    }

    /// List links scoped to one session, worktree and base, in submission order.
    pub(crate) fn status_question_list(&self, session: &str, scope: Scope) -> Result<Vec<Link>> {
        if self.uses_event_history() {
            return question::status_links(&self.connection, session, &scope);
        }
        self.list_payload(
            "SELECT payload FROM status_question WHERE session_id=?1 AND workspace=?2 AND base=?3
             ORDER BY rowid",
            params![session, scope.workspace, scope.base],
        )
    }
}
