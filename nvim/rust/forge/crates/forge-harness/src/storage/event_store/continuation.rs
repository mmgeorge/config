//! Read a continued chat's source lineage into a `<handoff>`.
//!
//! A continued chat is a fork whose provider differs from its parent's, saved as a `Ready` fork
//! whose source turn bounds the history it inherits, like every other fork. The handoff stays
//! owed until the chat's own history holds a visible turn that started, which means the new
//! provider accepted a prompt that carried it. A rewind that removes every such turn makes it
//! owed again, matching the provider's rolled-back conversation.
//!
//! Every read here uses entity tables and never `session_event`, so building a handoff keeps the
//! saved-history hydration rule.
use super::{check::CheckOwner, fork_lineage};
#[cfg(test)]
use crate::storage::event_store::session::SessionProjection as _;
use forge_harness_storage::continuation::{
    ChildHistory, ContinuationSource, child_history, continuation_source, has_started_turn,
    read_exchange,
};
pub(super) use forge_harness_storage::continuation::{
    source_has_active_check, source_has_open_exchange,
};
#[cfg(test)]
use forge_provider_api::forge::HandoffOpening;
use rusqlite::Connection;
use std::collections::BTreeMap;

use crate::{
    agent::ManagedSpawnHistory,
    checks::{CheckRun, CheckState, completion},
    storage::{SqliteStore, objects::ObjectStore},
};
use anyhow::{Context, Result};
use forge_provider_api::forge::{
    HANDOFF_BYTE_BUDGET, Handoff, HandoffCheck, HandoffCheckState, HandoffEntry, HandoffExchange,
    HandoffRecipient,
};

/// Maximum diagnostics kept for one failed check.
const DIAGNOSTIC_LIMIT: usize = 5;

impl SqliteStore {
    /// Build the handoff a continued chat still owes its new conversation.
    ///
    /// `None` means the session is not a continued chat, or its conversation already received
    /// the handoff.
    pub(crate) fn event_continuation_handoff(&self, session_id: &str) -> Result<Option<Handoff>> {
        self.read_snapshot(|| build_handoff(&self.connection, &self.objects, session_id))
    }

    /// Freeze the visible parent conversation before the child provider starts.
    pub(crate) fn managed_spawn_history(
        &self,
        session_id: &str,
        assigning_exchange: &str,
    ) -> Result<Option<ManagedSpawnHistory>> {
        self.read_snapshot(|| {
            capture_history(
                &self.connection,
                &self.objects,
                session_id,
                assigning_exchange,
            )
        })
    }

    /// Report whether the interactive chat continues on a different provider.
    pub(crate) fn event_is_continuation(&self, session_id: &str) -> Result<bool> {
        Ok(continuation_source(&self.connection, session_id)?.is_some())
    }
}

/// Append only the immediate parent's closed exchanges to its pinned lineage.
fn capture_history(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    assigning_exchange: &str,
) -> Result<Option<ManagedSpawnHistory>> {
    let Some(ChildHistory {
        source,
        history,
        through_session_id,
        through_exchange_id,
    }) = child_history(connection, session_id, assigning_exchange)?
    else {
        return Ok(None);
    };
    Ok(Some(ManagedSpawnHistory {
        through_session_id,
        through_exchange_id,
        handoff: assemble(
            connection,
            objects,
            source,
            history,
            HandoffRecipient::Child,
        )?,
    }))
}

/// Build the handoff on one read snapshot.
fn build_handoff(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
) -> Result<Option<Handoff>> {
    let Some(source) = continuation_source(connection, session_id)? else {
        return Ok(None);
    };
    if has_started_turn(connection, session_id)? {
        return Ok(None);
    }
    let history = fork_lineage::inherited_exchanges(connection, session_id)?;
    assemble(connection, objects, source, history, HandoffRecipient::Chat).map(Some)
}

/// Read the selected entity records and fit them using the recipient's framing.
fn assemble(
    connection: &Connection,
    objects: &ObjectStore,
    source: ContinuationSource,
    history: Vec<(String, i64)>,
    recipient: HandoffRecipient,
) -> Result<Handoff> {
    let mut exchanges = history
        .into_iter()
        .map(|(owner, exchange_id)| read_exchange(connection, objects, &owner, exchange_id))
        .collect::<Result<Vec<_>>>()?;
    for (index, exchange) in exchanges.iter_mut().enumerate() {
        exchange.number = u32::try_from(index + 1).context("handoff has too many exchanges")?;
    }
    let checks = latest_checks(connection, objects, &source.source_session_id, &exchanges)?;
    let mut handoff = Handoff {
        source_session_id: source.source_session_id,
        source_name: source.source_name,
        from_provider: source.from_provider,
        from_model: source.from_model,
        exchanges,
        omitted: Vec::new(),
        checks,
    };
    handoff.fit_for(HANDOFF_BYTE_BUDGET, recipient);
    Ok(handoff)
}

/// Summarize the latest run of each check named in the handoff's exchanges.
///
/// A run is stale when a later exchange in the handoff changed files. Diagnostics come from the
/// run's saved result through `crate::checks::completion::result` and render only for a failed
/// latest run, at most [`DIAGNOSTIC_LIMIT`] of them.
fn latest_checks(
    connection: &Connection,
    objects: &ObjectStore,
    source_session_id: &str,
    exchanges: &[HandoffExchange],
) -> Result<Vec<HandoffCheck>> {
    Ok(summarize_checks(exchanges, |run_id| {
        // A saved run that cannot be read keeps its exchange line but gets no summary, so one
        // damaged result never blocks the handoff.
        match CheckOwner::saved_by_id(connection, objects, run_id, None) {
            Ok(Some(run)) => Some((handoff_state(run.state), diagnostic_lines(&run))),
            Ok(None) => None,
            Err(error) => {
                tracing::warn!(target: "forge::harness", event_name = "handoff.check_unreadable",
                    source_session_id, run_id, error = %format!("{error:#}"),
                    "a handed-off check result could not be read");
                None
            }
        }
    }))
}

/// Keep the latest run of each check name, mark it stale after later file changes, and keep
/// at most [`DIAGNOSTIC_LIMIT`] diagnostics, only for a failed run.
fn summarize_checks(
    exchanges: &[HandoffExchange],
    mut load: impl FnMut(&str) -> Option<(HandoffCheckState, Vec<String>)>,
) -> Vec<HandoffCheck> {
    let mut latest: BTreeMap<&str, (usize, &str)> = BTreeMap::new();
    for (index, exchange) in exchanges.iter().enumerate() {
        for entry in &exchange.entries {
            if let HandoffEntry::CheckResult { name, run_id, .. } = entry {
                latest.insert(name.as_str(), (index, run_id.as_str()));
            }
        }
    }
    let mut checks = Vec::new();
    for (name, (index, run_id)) in latest {
        let Some((state, diagnostics)) = load(run_id) else {
            continue;
        };
        let stale = exchanges[index + 1..]
            .iter()
            .any(|later| !later.changed_files.is_empty());
        let diagnostics = if state == HandoffCheckState::Failed {
            diagnostics.into_iter().take(DIAGNOSTIC_LIMIT).collect()
        } else {
            Vec::new()
        };
        checks.push(HandoffCheck {
            name: name.to_owned(),
            run_id: run_id.to_owned(),
            state,
            stale,
            diagnostics,
        });
    }
    checks
}

fn handoff_state(state: CheckState) -> HandoffCheckState {
    match state {
        CheckState::Passed => HandoffCheckState::Passed,
        CheckState::Failed => HandoffCheckState::Failed,
        CheckState::Interrupted | CheckState::Stopped => HandoffCheckState::Interrupted,
        _ => HandoffCheckState::Blocked,
    }
}

/// Render the first diagnostics of a saved run as `path:line: message` lines.
fn diagnostic_lines(run: &CheckRun) -> Vec<String> {
    let exchange_id = run.owner.exchange_id().unwrap_or_default();
    completion::result(run, exchange_id)
        .checks
        .iter()
        .flat_map(|outcome| outcome.diagnostics.iter())
        .map(|diagnostic| match (&diagnostic.path, diagnostic.line) {
            (Some(path), Some(line)) => format!("{path}:{line}: {}", diagnostic.message),
            (Some(path), None) => format!("{path}: {}", diagnostic.message),
            (None, _) => diagnostic.message.clone(),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use rusqlite::Connection;

    use super::super::{
        fork,
        session::{self, SessionParent},
    };
    use super::*;
    use crate::storage::test::session as fixture_session;

    /// Build a source with one finished exchange, then a continuation on another provider created
    /// after it. The session and fork rows come from the real admission path; the exchanges and
    /// their turns are inserted directly.
    fn continued() -> Result<(Connection, tempfile::TempDir, ObjectStore)> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let directory = tempfile::tempdir()?;
        let objects = crate::storage::objects::open(directory.path())?;
        let transaction = connection.transaction()?;
        let source =
            session::SessionRow::from_session(&fixture_session("source", "/workspace"), None);
        session::create(&transaction, &source)?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text)
             VALUES (1, 'source', 3, 10, 12, 0, 'first prompt');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, model_id)
             VALUES (10, 1, 'mock', 2, 10, 12, 'pinned-model');
             INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                        display_at_ms, kind, content_json, pending_check_ids_json,
                                        state, finished_at_ms, stream_id, body, text_end_byte)
             VALUES (1, 10, 'c', 'c', 11, 0, '{}', '[]', 1, 11, 's', 'working on it', 0);",
        )?;
        let mut child =
            session::SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.provider = "other-provider".to_owned();
        child.created_at_ms = 100;
        child.parent = session::SessionParent::Fork("source".to_owned());
        fork::admit(&transaction, "source", child, fork::Boundary::Continuation)?;
        transaction.commit()?;
        Ok((connection, directory, objects))
    }

    #[test]
    fn managed_history_respects_lineage_closed_rows_and_equal_clocks() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        assert!(capture_history(&connection, &objects, "source", "1")?.is_none());
        let inherited = capture_history(&connection, &objects, "child", "")?.unwrap();
        assert_eq!(inherited.through_session_id, "source");
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, opening_text)
             VALUES (2, 'child', 3, 101, 101, 0, 'second'),
                    (3, 'child', 3, 101, 101, 0, 'third'),
                    (4, 'child', 3, 101, 101, 0, 'removed'),
                    (5, 'child', 3, 101, 101, 0, 'rolled back'),
                    (6, 'child', 1, 101, NULL, 0, 'active');
             UPDATE exchange SET retracted_at_ms = 102 WHERE id = 4;
             UPDATE exchange SET history_disposition = 1 WHERE id = 5;",
        )?;
        let history = capture_history(&connection, &objects, "child", "")?.unwrap();
        assert_eq!(history.through_session_id, "child");
        assert_eq!(history.through_exchange_id, 3);
        assert_eq!(history.handoff.exchanges.len(), 3);
        assert_eq!(history.handoff.exchanges[0], inherited.handoff.exchanges[0]);
        Ok(())
    }

    /// The handoff is owed before any turn starts, stops once a visible turn starts, and is owed
    /// again after that exchange is rolled back.
    #[test]
    fn handoff_is_owed_until_a_visible_turn_starts() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        let owed = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        assert_eq!(owed.source_session_id, "source");
        assert_eq!(owed.exchanges.len(), 1);

        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   history_disposition)
             VALUES (2, 'child', 1, 200, 0, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (1, 2, 'other-provider', 1, 200, 201);",
        )?;
        assert!(build_handoff(&connection, &objects, "child")?.is_none());

        connection.execute("UPDATE exchange SET retracted_at_ms = 202 WHERE id = 2", [])?;
        assert!(build_handoff(&connection, &objects, "child")?.is_some());
        Ok(())
    }

    /// Only exchanges the source opened before the continuation was created are inherited.
    #[test]
    fn handoff_covers_source_history_before_creation_only() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_text)
             VALUES (3, 'source', 3, 500, 0, 'added later');",
        )?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        let prompts: Vec<&str> = handoff
            .exchanges
            .iter()
            .flat_map(|exchange| exchange.entries.iter())
            .filter_map(|entry| match entry {
                HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(prompts, ["first prompt"]);
        Ok(())
    }

    /// A continuation keeps its pinned turn's model and inherits source exchanges rolled back
    /// after the fork, while ignoring exchanges rolled back before the fork or opened after it.
    #[test]
    fn handoff_preserves_post_fork_rollback_and_pinned_model() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text, history_disposition, rolled_back_at_ms)
             VALUES (2, 'source', 3, 5, 6, 0, 'undone before fork', 1, 50),
                    (3, 'source', 3, 200, 210, 0, 'after fork', 0, NULL);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms,
                               model_id)
             VALUES (30, 3, 'mock', 2, 200, 210, 'later-model');
             UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 150 WHERE id = 1;",
        )?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        assert_eq!(handoff.from_model, "pinned-model");
        assert_eq!(handoff.exchanges.len(), 1);
        assert_eq!(
            handoff.exchanges[0].entries,
            [
                HandoffEntry::Prompt {
                    text: "first prompt".to_owned(),
                    attachments: Vec::new(),
                },
                HandoffEntry::Commentary {
                    text: "working on it".to_owned(),
                },
            ]
        );
        Ok(())
    }

    /// Commentary and responses are recorded by saved kind and state, and unfinished text is
    /// skipped.
    #[test]
    fn handoff_classifies_agent_text_by_saved_kind_and_state() -> Result<()> {
        let (connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                        display_at_ms, kind, content_json, pending_check_ids_json,
                                        state, finished_at_ms, stream_id, body, text_end_byte)
             VALUES (1, 10, 'r', 'r', 13, 1, '{}', '[]', 2, 13, 's2', 'stopped answer', 0),
                    (1, 10, 'u', 'u', 14, 0, '{}', '[]', 0, NULL, 's3', 'unfinished', 0),
                    (1, 10, 'n', 'n', 15, NULL, '{}', '[]', 1, 15, 's4', 'no role', 0);",
        )?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        let entries = &handoff.exchanges[0].entries;
        assert!(entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Commentary { text } if text == "working on it"
        )));
        assert!(entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Response { text, interrupted: true } if text == "stopped answer"
        )));
        assert!(entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Unclassified { text } if text == "no role"
        )));
        assert!(!entries.iter().any(|entry| matches!(
            entry,
            HandoffEntry::Commentary { text } | HandoffEntry::Response { text, .. } if text == "unfinished"
        )));
        Ok(())
    }

    /// A provider fork is refused while the source has an open exchange or an active check, and
    /// the refusal creates no session.
    #[test]
    fn continuation_requires_an_idle_source() -> Result<()> {
        use crate::session::SessionStore;

        let directory = tempfile::tempdir()?;
        let mut store = crate::storage::test::event_history(directory.path())?;
        store.save_session(&fixture_session("source", "/workspace"))?;
        let fork = |id: &str| {
            let mut child = fixture_session(id, "/workspace");
            child.provider = "other-provider".to_owned();
            child
        };
        store.connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 10, 0);",
        )?;
        let open = store
            .event_session_fork(
                "source",
                &fork("busy"),
                crate::session::ForkCreation::Continuation,
                None,
                || Ok(()),
            )
            .err()
            .context("a source with an open exchange was forked")?;
        assert!(format!("{open:#}").contains("working"), "{open:#}");

        store.connection.execute_batch(
            "UPDATE exchange SET closed_at_ms = 11 WHERE id = 1;
             INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
             VALUES ('running-check', 1, 'rust-test', 1, 10);",
        )?;
        let checking = store
            .event_session_fork(
                "source",
                &fork("checking"),
                crate::session::ForkCreation::Continuation,
                None,
                || Ok(()),
            )
            .err()
            .context("a source with a running check was forked")?;
        assert!(
            format!("{checking:#}").contains("checks are running"),
            "{checking:#}"
        );
        assert!(store.load_session("busy")?.is_none());
        assert!(store.load_session("checking")?.is_none());

        store.connection.execute(
            "UPDATE \"check\" SET state = 2 WHERE id = 'running-check'",
            [],
        )?;
        store.event_session_fork(
            "source",
            &fork("idle"),
            crate::session::ForkCreation::Continuation,
            None,
            || Ok(()),
        )?;
        assert!(store.load_session("idle")?.is_some());
        Ok(())
    }

    /// Record prompts, steers, commentary, answered questions, child results, check lines, and
    /// changed paths, without tool input, and without reading `session_event`.
    #[test]
    fn handoff_records_conversation_without_tools_or_event_reads() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let (connection, _directory, objects) = continued()?;
        // One transaction, because a question and its selected option reference each other.
        connection.execute_batch(
            "BEGIN;
             INSERT INTO prompt (id, recall_eligible, session_id, authored_text)
             VALUES (5, 1, 'source', 'also check the docs');
             INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, display_at_ms)
             VALUES ('source', 1, 10, 5, 'steer-1', 11);
             INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind,
                                    title, outcome, file_paths_json, input_text)
             VALUES ('source', 1, 10, 'tool', 11, 1, 'edit', 0, '[\"src/lib.rs\"]',
                     'secret tool input');
             INSERT INTO question (id, exchange_id, question_set_id, ordinal, display_at_ms, revision,
                                   header, stream_id, body, text_end_byte, requirement,
                                   allow_freeform, state, selected_option_id)
             VALUES ('q1', 1, 'set', 0, 11, 1, 'Scope', 'qs', 'Which scope?', 0, 1, 0, 1, 'o1');
             INSERT INTO question_option (id, question_id, ordinal, label, description, recommended)
             VALUES ('o1', 'q1', 0, 'Narrow', '', 1);
             INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
             VALUES ('run-1', 1, 'rust-test', 3, 11);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('kid', '/workspace', 'explorer', 4, 'source', 'mock', '{}', 0, 11, 11);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text, assigning_exchange_id, assigning_session_id)
             VALUES (7, 'kid', 3, 11, 12, 1, 'look around', 1, 'source');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (70, 7, 'mock', 1, 11);
             INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                        display_at_ms, kind, content_json, pending_check_ids_json,
                                        state, finished_at_ms, stream_id, body, text_end_byte)
             VALUES (7, 70, 'a', 'a', 12, 1, '{}', '[]', 1, 12, 'resp', 'found it', 0);
             INSERT INTO exchange_summary (exchange_id, thinking_has_detail, response_stream_id,
                 response_text_end_byte, response_at_ms, tool_count, tool_success_count,
                 tool_failure_count, tool_denial_count, check_has_detail, check_run_count,
                 check_definition_count, check_definition_passed_count, check_case_count,
                 check_case_passed_count, timeline_has_notices)
             VALUES (7, 0, 'resp', 0, 12, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
             COMMIT;",
        )?;
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "session_event",
                ..
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let handoff = build_handoff(&connection, &objects, "child")?.context("handoff is owed")?;
        let managed = capture_history(&connection, &objects, "child", "")?.unwrap();
        assert_eq!(managed.handoff.exchanges, handoff.exchanges);
        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let exchange = &handoff.exchanges[0];
        let has = |wanted: &dyn Fn(&HandoffEntry) -> bool| exchange.entries.iter().any(wanted);
        assert!(has(
            &|entry| matches!(entry, HandoffEntry::Prompt { text, .. } if text == "first prompt")
        ));
        assert!(has(
            &|entry| matches!(entry, HandoffEntry::Steer { text } if text == "also check the docs")
        ));
        assert!(has(
            &|entry| matches!(entry, HandoffEntry::Commentary { text } if text == "working on it")
        ));
        assert!(has(&|entry| matches!(
            entry,
            HandoffEntry::Question { header, answer: Some(answer), .. }
                if header == "Scope" && answer == "Narrow"
        )));
        assert!(has(&|entry| matches!(
            entry,
            HandoffEntry::AgentSpawned { name, task, .. } if name == "explorer" && task == "look around"
        )));
        assert!(has(
            &|entry| matches!(entry, HandoffEntry::AgentResult { text, .. } if text == "found it")
        ));
        assert!(has(&|entry| matches!(
            entry,
            HandoffEntry::CheckResult { name, outcome, run_id }
                if name == "rust-test" && outcome == "failed" && run_id == "run-1"
        )));
        assert_eq!(exchange.changed_files, ["src/lib.rs"]);
        let serialized = serde_json::to_string(&handoff)?;
        assert!(!serialized.contains("secret tool input"), "{serialized}");
        Ok(())
    }

    /// Follow a native fork's selected turn and an earlier continuation, oldest first.
    #[test]
    fn handoff_follows_fork_and_continuation_lineage() -> Result<()> {
        let (mut connection, _directory, objects) = continued()?;
        connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text)
             VALUES (2, 'child', 3, 150, 151, 0, 'child own'),
                    (4, 'child', 3, 220, 221, 0, 'child after the native fork');
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (20, 2, 'other-provider', 1, 150, 150),
                    (40, 4, 'other-provider', 1, 220, 220);",
        )?;
        let transaction = connection.transaction()?;
        let mut native =
            session::SessionRow::from_session(&fixture_session("native", "/workspace"), None);
        native.provider = "other-provider".to_owned();
        native.created_at_ms = 200;
        native.parent = SessionParent::Fork("child".to_owned());
        native.fork = Some(session::ForkLineage {
            parent_id: "child".to_owned(),
            source_turn_id: Some(20),
            copied_native_history: false,
            state: Some(session::ForkState::Preparing {
                point: crate::session::ProviderForkPoint {
                    provider_session_id: Some("native-child".to_owned()),
                    checkpoint_id: Some("checkpoint".to_owned()),
                },
            }),
        });
        session::create(&transaction, &native)?;
        // The native copy finished, so the fork keeps only its selected turn.
        transaction.execute_batch(
            "UPDATE fork SET state = 5, provider_session_id = NULL, provider_checkpoint_id = NULL
             WHERE session_id = 'native';
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                                   opening_text)
             VALUES (3, 'native', 3, 210, 211, 0, 'native own');",
        )?;
        let mut last =
            session::SessionRow::from_session(&fixture_session("last", "/workspace"), None);
        last.created_at_ms = 300;
        last.parent = SessionParent::Fork("native".to_owned());
        fork::admit(&transaction, "native", last, fork::Boundary::Continuation)?;
        transaction.commit()?;

        let handoff = build_handoff(&connection, &objects, "last")?.context("handoff is owed")?;
        let prompts: Vec<&str> = handoff
            .exchanges
            .iter()
            .flat_map(|exchange| exchange.entries.iter())
            .filter_map(|entry| match entry {
                HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(prompts, ["first prompt", "child own", "native own"]);
        let numbers: Vec<u32> = handoff
            .exchanges
            .iter()
            .map(|exchange| exchange.number)
            .collect();
        assert_eq!(numbers, [1, 2, 3]);
        Ok(())
    }

    /// Keep only the newest run per check, mark it stale after later file changes, and keep
    /// diagnostics only for a failure, at most five.
    #[test]
    fn handoff_summarizes_latest_checks() -> Result<()> {
        let exchange = |number: u32, run_id: &str, changed: &[&str]| HandoffExchange {
            number,
            opening: HandoffOpening::User,
            entries: vec![HandoffEntry::CheckResult {
                name: "rust-test".into(),
                outcome: "failed".into(),
                run_id: run_id.into(),
            }],
            changed_files: changed.iter().map(|path| (*path).to_owned()).collect(),
        };
        let mut lint = exchange(3, "lint-run", &[]);
        lint.entries = vec![HandoffEntry::CheckResult {
            name: "lint".into(),
            outcome: "passed".into(),
            run_id: "lint-run".into(),
        }];
        let exchanges = [
            exchange(1, "old-run", &[]),
            exchange(2, "new-run", &[]),
            lint,
            HandoffExchange {
                number: 4,
                opening: HandoffOpening::User,
                entries: Vec::new(),
                changed_files: vec!["src/lib.rs".into()],
            },
        ];
        let diagnostics: Vec<String> = (0..7)
            .map(|index| format!("src/lib.rs:{index}: e"))
            .collect();
        let checks = summarize_checks(&exchanges, |run_id| match run_id {
            "new-run" => Some((HandoffCheckState::Failed, diagnostics.clone())),
            "lint-run" => Some((HandoffCheckState::Passed, diagnostics.clone())),
            _ => panic!("loaded a superseded run: {run_id}"),
        });
        assert_eq!(checks.len(), 2);
        let test = checks
            .iter()
            .find(|check| check.name == "rust-test")
            .context("rust-test summary missing")?;
        assert_eq!(test.run_id, "new-run");
        assert!(test.stale);
        assert_eq!(test.diagnostics.len(), DIAGNOSTIC_LIMIT);
        let lint = checks
            .iter()
            .find(|check| check.name == "lint")
            .context("lint summary missing")?;
        assert!(lint.stale);
        assert!(lint.diagnostics.is_empty());
        Ok(())
    }
}
