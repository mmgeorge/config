use std::collections::HashSet;

#[cfg(test)]
use anyhow::Context;
use anyhow::{Result, ensure};
#[cfg(test)]
use forge_provider_api::{ProviderId, ServiceTier};
use rusqlite::Connection;
#[cfg(test)]
use rusqlite::params;

use crate::session::{AsideOrigin, AutoCompaction};
#[cfg(test)]
use crate::{
    agent::{AgentSelection, AgentSource},
    session::AccessPolicy,
};

pub(in crate::storage) use forge_harness_storage::session::SessionParent;

#[cfg(test)]
use super::SessionProjection as _;
#[cfg(test)]
use super::SessionRow;
use super::SessionSettings;
#[cfg(test)]
use crate::session::ProviderForkPoint;
#[cfg(test)]
use forge_harness_storage::session::record::{
    ForkRecord, create_fork, fork, subagent_tree, update_fork,
};
pub(in crate::storage::event_store) use forge_harness_storage::session::record::{
    change_automatic_name, session_parent, subagent_root,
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

#[cfg(test)]
pub(in crate::storage::event_store) mod tests {
    use super::*;

    /// Build a captured profile for a fixture child session.
    pub(in crate::storage::event_store) fn captured_profile(
        provider: &str,
    ) -> Result<SubagentSelection> {
        Ok(SubagentSelection {
            nickname: None,
            source: AgentSource::Model,
            selection: AgentSelection {
                profile: "worker".into(),
                model: "mock".into(),
                service_tier: ServiceTier::Standard,
                builtin: None,
                instructions: "Inspect the workspace.".into(),
                provider: ProviderId::new(provider)?,
                forked: false,
                reasoning_effort: "low".into(),
                context_window: None,
                access: AccessPolicy::default(),
                approval_mode: crate::session::ApprovalMode::Ask,
            },
        })
    }

    fn database() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(crate::storage::test::SCHEMA)?;
        Ok(connection)
    }

    fn insert_session(connection: &Connection, id: &str, parent: SessionParent) -> Result<()> {
        let (kind, parent) = parent.columns();
        connection.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES (?1, '.', ?1, ?2, ?3, 'mock', '{}', 0, 0, 0)",
            params![id, kind, parent],
        )?;
        Ok(())
    }

    #[test]
    fn aside_context_uses_current_origin_and_plan_view_clears_it() -> Result<()> {
        let connection = database()?;
        insert_session(&connection, "workspace", SessionParent::Background)?;
        insert_session(
            &connection,
            "aside",
            SessionParent::Aside("workspace".into()),
        )?;
        insert_session(&connection, "fork", SessionParent::Fork("aside".into()))?;
        insert_session(&connection, "nested", SessionParent::Aside("fork".into()))?;
        insert_session(
            &connection,
            "review",
            SessionParent::InlineDiscussion(Some("fork".into())),
        )?;
        connection.execute(
            "UPDATE session SET name = 'renamed' WHERE id = 'workspace'",
            [],
        )?;

        let fork_context = inherited_context(&connection, "fork")?;
        assert!(fork_context.background);
        assert_eq!(
            fork_context.aside,
            Some(AsideOrigin {
                session_id: "workspace".into(),
                session_name: "renamed".into(),
            })
        );
        let nested_context = inherited_context(&connection, "nested")?;
        assert!(nested_context.background);
        assert_eq!(
            nested_context
                .aside
                .context("missing nested origin")?
                .session_id,
            "fork"
        );
        let review_context = inherited_context(&connection, "review")?;
        assert!(review_context.background);
        assert!(review_context.aside.is_none());
        Ok(())
    }

    #[test]
    fn nested_subagent_stops_at_the_first_non_subagent() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        insert_session(&transaction, "source", SessionParent::Conversation)?;
        insert_session(&transaction, "fork", SessionParent::Fork("source".into()))?;
        insert_session(
            &transaction,
            "first",
            SessionParent::Subagent("fork".into()),
        )?;
        let mut child =
            SessionRow::from_session(&crate::storage::test::session("nested", "."), None);
        child.parent = SessionParent::Subagent("first".into());
        super::super::create(&transaction, &child)?;
        transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'first'", [])?;
        let captured = captured_profile(&child.provider)?;
        create_subagent(&transaction, &child, &captured)?;
        transaction.commit()?;

        assert_eq!(subagent_root(&connection, "nested")?, "fork");
        assert_eq!(subagent_tree(&connection, "fork")?, ["nested"]);
        assert!(subagent_tree(&connection, "source")?.is_empty());
        let loaded = subagent(&connection, "nested")?.context("nested profile was lost")?;
        assert_eq!(loaded.selection.profile, captured.selection.profile);
        assert!(
            session_parent(&connection, "nested")?
                .0
                .history_source()
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn background_catalog_selects_active_workspace_conversations_by_activity() -> Result<()> {
        let connection = database()?;
        insert_session(&connection, "first", SessionParent::Background)?;
        insert_session(&connection, "newest", SessionParent::Background)?;
        insert_session(&connection, "another-workspace", SessionParent::Background)?;
        insert_session(&connection, "deleted", SessionParent::Background)?;
        insert_session(&connection, "fork", SessionParent::Fork("first".into()))?;
        let session = crate::storage::test::session("first", ".");
        let settings = serde_json::to_string(&SessionSettings::from(&session))?;
        connection.execute("UPDATE session SET settings = ?1", [&settings])?;
        connection.execute_batch(
            "UPDATE session SET updated_at_ms = 5 WHERE id = 'newest';
             UPDATE session SET workspace_path = 'other' WHERE id = 'another-workspace';
             UPDATE session SET deleted = 1 WHERE id = 'deleted';",
        )?;

        let catalog = background_catalog(&connection, ".")?;
        let ids = catalog
            .iter()
            .map(|session| session.id.as_str())
            .collect::<Vec<_>>();
        assert_eq!(ids, ["newest", "first"]);
        assert_eq!(catalog[0].model, session.model);
        Ok(())
    }

    /// Keep a completed fork's source turn across a persisted state transition.
    #[test]
    fn fork_record_keeps_the_selected_turn_after_native_success() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        insert_session(&transaction, "source", SessionParent::Conversation)?;
        insert_session(&transaction, "fork", SessionParent::Fork("source".into()))?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 0, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (7, 1, 'mock', 0, 0);",
        )?;
        let waiting = ForkRecord::WaitingForTurn { source_turn_id: 7 };
        create_fork(&transaction, "fork", &waiting)?;
        assert_eq!(fork(&transaction, "fork")?, Some(waiting));
        let point = ProviderForkPoint {
            provider_session_id: Some("native-thread".into()),
            checkpoint_id: Some("native-checkpoint".into()),
        };
        let preparing = ForkRecord::Preparing {
            source_turn_id: Some(7),
            point: point.clone(),
        };
        update_fork(&transaction, "fork", &preparing)?;
        let failed = ForkRecord::Failed {
            source_turn_id: Some(7),
            point,
            error: "provider refused".into(),
        };
        update_fork(&transaction, "fork", &failed)?;
        assert_eq!(fork(&transaction, "fork")?, Some(failed));
        assert!(
            update_fork(
                &transaction,
                "fork",
                &ForkRecord::Ready {
                    source_turn_id: None
                }
            )
            .is_err()
        );
        assert!(
            update_fork(
                &transaction,
                "fork",
                &ForkRecord::ReadyCopied {
                    source_turn_id: None
                },
            )
            .is_err()
        );
        let copied = ForkRecord::ReadyCopied {
            source_turn_id: Some(7),
        };
        update_fork(&transaction, "fork", &copied)?;
        transaction.commit()?;
        assert_eq!(fork(&connection, "fork")?, Some(copied));
        assert_eq!(
            session_parent(&connection, "fork")?.0.history_source(),
            Some("source")
        );
        Ok(())
    }

    /// Read completed forks that never saved a source turn or previously cleared it.
    #[test]
    fn copied_fork_without_a_saved_turn_stays_readable() -> Result<()> {
        let connection = database()?;
        insert_session(&connection, "source", SessionParent::Conversation)?;
        insert_session(&connection, "fork", SessionParent::Fork("source".into()))?;
        connection.execute(
            "INSERT INTO fork (session_id, state) VALUES ('fork', 5)",
            [],
        )?;
        assert_eq!(
            fork(&connection, "fork")?,
            Some(ForkRecord::ReadyCopied {
                source_turn_id: None
            })
        );
        Ok(())
    }
}
