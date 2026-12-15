use std::collections::HashSet;

use crate::error::{Result, ensure};
use rusqlite::Connection;

use crate::session::{AsideOrigin, AutoCompaction};

pub(in crate::storage) use forge_harness_storage::session::SessionParent;

use super::SessionSettings;
pub(in crate::storage::event_store) use forge_harness_storage::session::record::{
    release_automatic_name, session_parent, subagent_root,
};

/// Resolve the inherited runtime context separately from the session's creation type.
#[derive(Default)]
pub(in crate::storage::event_store) struct InheritedContext {
    pub(super) aside: Option<AsideOrigin>,
    pub(super) background: bool,
}

pub(in crate::storage::event_store) use forge_harness_storage::session::subagent::{
    SubagentSelection, create_subagent, decode_subagent, subagent,
};

/// Describe a saved Background conversation using only its session row.
#[derive(Clone, serde::Serialize)]
pub(crate) struct BackgroundSession {
    pub(crate) id: String,
    pub(crate) workspace: String,
    pub(crate) name: String,
    pub(crate) provider: String,
    pub(crate) model: String,
    pub(crate) auto_compaction: AutoCompaction,
    pub(crate) updated_at_ms: i64,
}

/// Resolve aside and Background context through the history-source links.
pub(super) fn inherited_context(
    connection: &Connection,
    session: &str,
) -> Result<InheritedContext> {
    let mut seen = HashSet::new();
    let mut current = session.to_owned();
    let mut context = InheritedContext::default();
    let mut resolve_aside = true;
    loop {
        ensure!(
            seen.insert(current.clone()),
            "session ancestry cycle at {current}"
        );
        let (parent, _) = session_parent(connection, &current)?;
        match parent {
            SessionParent::Background => {
                context.background = true;
                return Ok(context);
            }
            SessionParent::Aside(parent) => {
                if resolve_aside {
                    let (_, session_name) = session_parent(connection, &parent)?;
                    context.aside = Some(AsideOrigin {
                        session_id: parent.clone(),
                        session_name,
                    });
                    resolve_aside = false;
                }
                current = parent;
            }
            SessionParent::Fork(parent) => current = parent,
            SessionParent::InlineDiscussion(Some(parent)) => {
                resolve_aside = false;
                current = parent;
            }
            SessionParent::Conversation
            | SessionParent::Subagent(_)
            | SessionParent::InlineDiscussion(None) => return Ok(context),
        }
    }
}

/// List the active Background conversations saved in the workspace, newest activity first.
pub(super) fn background_catalog(
    connection: &Connection,
    workspace: &str,
) -> Result<Vec<BackgroundSession>> {
    Ok(
        forge_harness_storage::session::background::background_catalog::<SessionSettings>(
            connection, workspace,
        )?
        .into_iter()
        .map(|row| BackgroundSession {
            id: row.id,
            workspace: row.workspace,
            name: row.name,
            provider: row.provider,
            model: row.settings.applied.model,
            auto_compaction: row.settings.applied.auto_compaction,
            updated_at_ms: row.updated_at_ms,
        })
        .collect(),
    )
}
