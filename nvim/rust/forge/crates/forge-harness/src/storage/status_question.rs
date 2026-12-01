use anyhow::{Result, ensure};
use rusqlite::params;
use serde::{Deserialize, Serialize};

use super::SqliteStore;

/// Scope for links to a live worktree diff.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Scope {
    workspace: String,
    base: String,
}

/// A session input and the diff row where its question can appear.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Link {
    scope: Scope,
    input_id: String,
    path: String,
    anchor: String,
    body: String,
    context: String,
    excerpt: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    parent_id: Option<String>,
}

impl SqliteStore {
    /// Record an accepted input's inline presentation without duplicating its answer.
    pub(crate) fn status_question_save(&self, session: &str, link: Link) -> Result<()> {
        ensure!(
            !link.input_id.is_empty() && !link.path.is_empty() && !link.anchor.is_empty(),
            "incomplete Status question link"
        );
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
        self.list_payload(
            "SELECT payload FROM status_question WHERE session_id=?1 AND workspace=?2 AND base=?3
             ORDER BY rowid",
            params![session, scope.workspace, scope.base],
        )
    }
}
