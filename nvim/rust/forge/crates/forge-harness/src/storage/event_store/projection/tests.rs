use std::collections::HashSet;

use anyhow::{Context, Result};
use forge_buffer::{
    identity::{BlockId, FoldId, TargetId},
    width::WidthProfile,
};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use super::super::activity;
use super::{
    display::body_page,
    saved_transcript::{SavedTranscriptDetail, SavedTranscriptTarget},
};
use crate::buffer::projection::TranscriptAction;
use crate::storage::SqliteStore;
use forge_transcript::heading::HeadingDisplay;

const SHOWN: HeadingDisplay = HeadingDisplay {
    token_usage: true,
    context_growth: false,
};

/// An indexed transcript can expose a clipped response while omitting retracted rows.
/// A service-driven transcript cannot set independent display and content boundaries.
#[test]
fn collapsed_local_history_uses_indexed_rows_and_addressed_details() -> Result<()> {
    let (_history, store) = saved_history()?;
    let width = WidthProfile::default();
    let page = store
        .indexed_transcript_summaries_with_usage("session", &width, SHOWN)?
        .context("missing saved transcript")?;
    let preview = store.indexed_session_preview_with_usage("session", &width, SHOWN)?;
    assert_eq!(page.entries.len(), preview.entries.len());
    assert_eq!(
        page.entries
            .iter()
            .map(|entry| entry.entry.id.as_str())
            .collect::<Vec<_>>(),
        vec!["2", "compaction:4", "1"],
    );
    let interrupted = &page.entries[0];
    assert!(
        interrupted.entry.block[1]
            .text
            .wire_rows()
            .join(" ")
            .contains("Interrupted")
    );
    assert!(interrupted.text_body.is_empty());
    let complete = &page.entries[2];
    assert_eq!(
        complete
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "1:prompt")
            .and_then(|block| block.metadata.prompt_input_id.as_deref()),
        Some("user-input"),
    );
    assert_eq!(
        complete.text_body[&BlockId("1:prompt".into())].text()?,
        "hello"
    );
    assert_eq!(
        complete.text_body[&BlockId("1:response".into())].text()?,
        "world"
    );
    let thought = complete
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == "1:summary")
        .context("saved Thought heading is missing")?;
    assert_eq!(thought.metadata.fold[0].id, FoldId("1:exchange".into()));
    assert!(thought.metadata.fold[0].closed);
    for hidden in ["3", "4"] {
        assert!(
            store
                .indexed_transcript_summary_with_usage("session", hidden, &width, SHOWN)?
                .is_none()
        );
    }
    Ok(())
}

fn expanded(store: &SqliteStore, session: &str) -> Result<Option<super::ProjectedEntry>> {
    let folds = HashSet::from([
        FoldId("1:exchange".into()),
        FoldId("1:question-set:fixture-set".into()),
        FoldId("1:agents".into()),
    ]);
    store.indexed_transcript_expansion_with_usage(
        session,
        "1",
        &WidthProfile::default(),
        &folds,
        SHOWN,
    )
}

fn rows(expanded: &super::ProjectedEntry) -> Vec<&str> {
    expanded
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect()
}

fn ordered(rows: &[&str], expected: &[&str]) -> Result<()> {
    let mut remaining = rows.iter();
    for text in expected {
        remaining
            .find(|row| row.contains(text))
            .with_context(|| format!("missing or out of order: {text}"))?;
    }
    Ok(())
}

/// A late tool and revised question change the expanded view even when the summary is unchanged.
#[test]
fn expanded_history_interleaves_steers_and_refreshes_revised_rows() -> Result<()> {
    let (_history, store) = saved_history()?;
    let entry = expanded(&store, "session")?.context("missing saved exchange")?;
    let initial = rows(&entry);
    ordered(
        &initial,
        &[
            "earlier answer",
            "Steer text",
            "Fixture tool",
            "Which path?",
            "Steer later",
        ],
    )?;
    ordered(&initial, &["Plan submitted", "world", "Turn refused"])?;
    for label in [
        "fixture-model",
        "Fixture patch error",
        "No automatic checks ran",
    ] {
        assert!(
            initial.iter().any(|row| row.contains(label)),
            "missing {label}"
        );
    }
    store.connection.execute_batch(
        "UPDATE question SET revision = 1, stream_id = 'revised-question', text_end_byte = 13,
             body = 'Revised path?'
         WHERE id = '7:sessionfixture-question';
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title, outcome)
         VALUES (10, 'session', 1, 10, 'later-tool', 13, 0, 'Post-fork tool', 0);",
    )?;
    let entry = expanded(&store, "session")?.context("missing revised exchange")?;
    let revised = rows(&entry);
    for label in ["Revised path?", "Post-fork tool"] {
        assert!(
            revised.iter().any(|row| row.contains(label)),
            "missing {label}"
        );
    }
    Ok(())
}

/// A saved action must retain its original address even after the live plan advances.
#[test]
fn expanded_history_preserves_local_action_targets() -> Result<()> {
    let (_history, store) = saved_history()?;
    let expanded = expanded(&store, "session")?.context("missing saved exchange")?;
    assert!(matches!(
        expanded.action.get(&TargetId("notice:5".into())),
        Some(TranscriptAction::Plan { plan_id, revision: Some(2) }) if plan_id == "fixture-plan"
    ));
    assert!(matches!(
        expanded.action.get(&TargetId("1:agents:5".into())),
        Some(TranscriptAction::AgentExchange { session_id, exchange_id })
            if session_id == "child" && exchange_id == "5"
    ));
    assert_eq!(
        store
            .indexed_question_set("session", 1, "fixture-set")?
            .len(),
        1
    );
    assert!(matches!(
        expanded.action.get(&TargetId("notice:4".into())),
        Some(TranscriptAction::File { path, .. }) if path == "/fixture"
    ));
    let local_tool = activity::visible_local_tool_by_id(&store.connection, "session", 8)?
        .context("missing local tool")?;
    assert_eq!(local_tool.title, "Fixture tool");
    assert!(
        !expanded
            .action
            .values()
            .any(|action| matches!(action, TranscriptAction::Tool { .. }))
    );
    Ok(())
}

/// Decode only the saved wire identity. Keep the version and body address opaque.
fn target(targets: Vec<SavedTranscriptTarget>, block: &str) -> Result<SavedTranscriptTarget> {
    for target in targets {
        if serde_json::to_value(&target)?["block_id"] == block {
            return Ok(target);
        }
    }
    anyhow::bail!("missing target {block}")
}

/// Reading a tool must not hydrate the exchange bodies. The SQL guard makes hidden reads fail.
#[test]
fn tool_detail_skips_unrelated_prompt_response_and_notice_bodies() -> Result<()> {
    let (_history, store) = saved_history()?;
    let connection = &store.connection;
    let width = WidthProfile::default();
    let (saved, targets, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    assert!(
        !saved
            .block
            .iter()
            .any(|block| block.id.0 == "history-tools:8")
    );
    let thought = target(targets, "1:summary")?;
    let SavedTranscriptDetail::Ok {
        target: children, ..
    } = store.saved_transcript_detail("session", &width, SHOWN, thought)?
    else {
        anyhow::bail!("could not expand the thought section");
    };
    let tool = target(children, "history-tools:8")?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "exchange",
            column_name: "opening_text",
        }
        | AuthAction::Read {
            table_name: "exchange_text",
            column_name: "body",
        }
        | AuthAction::Read {
            table_name: "notice",
            column_name: "body_text",
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let SavedTranscriptDetail::Ok { block, .. } =
        store.saved_transcript_detail("session", &width, SHOWN, tool)?
    else {
        anyhow::bail!("could not expand the tool");
    };
    assert!(
        block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .any(|row| row.contains("Fixture tool"))
    );
    Ok(())
}

fn deny_event_replay(store: &SqliteStore) -> Result<()> {
    let connection = &store.connection;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    Ok(())
}

/// Addressed body pages and stream focus use the owner and offset without replay.
#[test]
fn saved_focus_and_compaction_pages_use_their_indexed_owner() -> Result<()> {
    let (_history, store) = saved_history()?;
    let width = WidthProfile::default();
    deny_event_replay(&store)?;
    let compaction = body_page(
        &store.connection,
        &store.objects,
        "session",
        &BlockId("compaction:4".into()),
        6,
        5,
    )?
    .context("missing standalone compaction body")?;
    assert_eq!(compaction.bytes, b"s\n\nsu");
    assert_eq!(compaction.next_offset, Some(11));
    for (stream, block) in [("opening", "1:prompt"), ("answer", "1:response")] {
        let (_, _, focus) =
            store.saved_transcript("session", &width, SHOWN, Some(("1", stream)))?;
        assert_eq!(focus, Some(BlockId(block.into())));
    }
    assert!(
        store
            .saved_transcript("session", &width, SHOWN, Some(("2", "answer")))
            .is_err()
    );
    Ok(())
}

/// Only mutations to this address invalidate the saved thought section.
#[test]
fn saved_detail_revalidates_its_own_version_and_visibility() -> Result<()> {
    let (_history, store) = saved_history()?;
    let connection = &store.connection;
    let width = WidthProfile::default();
    let (_, targets, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    let thought = target(targets, "1:summary")?;
    deny_event_replay(&store)?;
    let read = || store.saved_transcript_detail("session", &width, SHOWN, thought.clone());
    connection.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_stream_id,
              opening_text, opening_text_end_byte)
         VALUES (12, 'session', 1, 14, 0, 'running-opening', 'Still running', 13)",
        [],
    )?;
    let (running, _, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    assert_eq!(
        running
            .block
            .iter()
            .filter(|block| block.id.0 == "12:prompt")
            .count(),
        1
    );
    let heading = running
        .block
        .iter()
        .find(|block| block.id.0 == "12:summary")
        .context("running heading")?;
    assert!(heading.text.wire_rows().join(" ").contains("Thinking"));
    assert!(matches!(read()?, SavedTranscriptDetail::Ok { .. }));
    connection.execute(
        "UPDATE tool_call SET title = 'Revised tool' WHERE id = 8",
        [],
    )?;
    assert!(matches!(read()?, SavedTranscriptDetail::Changed { .. }));
    connection.execute(
        "UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 20 WHERE id = 1",
        [],
    )?;
    assert!(matches!(read()?, SavedTranscriptDetail::Missing { .. }));
    Ok(())
}

fn fork_at_last_turn(store: &SqliteStore) -> Result<()> {
    store.connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('fork-full', 'workspace', 'Fork full', 5, 'session', 'mock', '{}', 0, 15, 15);
         INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork-full', 5, 11);",
    )?;
    Ok(())
}

/// A fork can inherit only exchanges complete at its pinned turn. Local actions stay behind.
#[test]
fn fork_visibility_respects_the_last_turn_and_strips_source_actions() -> Result<()> {
    let (_history, store) = saved_history()?;
    let width = WidthProfile::default();
    fork_at_last_turn(&store)?;
    deny_event_replay(&store)?;
    let (partial, _, _) = store.saved_transcript("fork", &width, SHOWN, None)?;
    assert!(partial.block.iter().any(|block| block.id.0 == "2:prompt"));
    assert!(!partial.block.iter().any(|block| block.id.0 == "1:prompt"));
    let (inherited, _, _) = store.saved_transcript("fork-full", &width, SHOWN, None)?;
    assert!(inherited.block.iter().any(|block| block.id.0 == "2:prompt"));
    let prompt = inherited
        .block
        .iter()
        .find(|block| block.id.0 == "1:prompt")
        .context("missing inherited opening")?;
    assert!(prompt.metadata.prompt_input_id.is_none());
    assert_eq!(
        store
            .indexed_session_preview_with_usage("fork-full", &width, SHOWN)?
            .entries
            .len(),
        2
    );
    assert!(
        store
            .indexed_transcript_summary_with_usage("fork-full", "1", &width, SHOWN)?
            .is_some()
    );
    assert!(expanded(&store, "fork-full")?.is_some());
    Ok(())
}

/// A post-fork rollback changes only the source, while pre-fork rollback hides addressed details too.
#[test]
fn local_and_inherited_history_respect_the_rollback_time() -> Result<()> {
    let (_history, store) = saved_history()?;
    let width = WidthProfile::default();
    let connection = &store.connection;
    fork_at_last_turn(&store)?;
    deny_event_replay(&store)?;
    // A local opening with an earlier clock reading sorts before both inherited rows.
    connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
         VALUES (13, 'fork-full', 3, 8, 16, 0);
         INSERT INTO exchange_summary (
             exchange_id, thinking_has_detail,
             tool_count, tool_success_count, tool_failure_count, tool_denial_count,
             check_has_detail, check_run_count, check_definition_count,
             check_definition_passed_count, check_case_count, check_case_passed_count,
             timeline_has_notices
         ) VALUES (13, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);",
    )?;
    let mixed = store.indexed_session_preview_with_usage("fork-full", &width, SHOWN)?;
    assert_eq!(
        mixed
            .entries
            .iter()
            .map(|row| row.entry.id.as_str())
            .collect::<Vec<_>>(),
        ["13", "2", "1"],
    );
    connection.execute(
        "UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 20 WHERE id = 1",
        [],
    )?;
    let (inherited, _, _) = store.saved_transcript("fork-full", &width, SHOWN, None)?;
    assert!(inherited.block.iter().any(|block| block.id.0 == "1:prompt"));
    // A rollback recorded before the fork hides both exchanges from both forks.
    connection.execute(
        "UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 0 WHERE id IN (1, 2)",
        [],
    )?;
    assert!(
        store
            .saved_transcript("fork", &width, SHOWN, None)?
            .0
            .block
            .is_empty()
    );
    assert!(
        store
            .indexed_session_preview_with_usage("fork", &width, SHOWN)?
            .entries
            .is_empty()
    );
    assert!(
        store
            .indexed_transcript_summary_with_usage("fork", "1", &width, SHOWN)?
            .is_none()
    );
    assert!(expanded(&store, "fork")?.is_none());
    assert!(
        store
            .indexed_question_set("fork", 1, "fixture-set")
            .is_err()
    );
    assert!(activity::visible_local_tool_by_id(connection, "fork", 8)?.is_none());
    assert!(
        body_page(
            connection,
            &store.objects,
            "fork",
            &BlockId("notice:4".into()),
            0,
            8
        )?
        .is_none()
    );
    Ok(())
}

/// Seed immutable evidence that the editor cannot produce through public operations.
fn saved_history() -> Result<(tempfile::TempDir, SqliteStore)> {
    let history = tempfile::tempdir()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "open an isolated history fixture through the production store"
    )]
    let store = crate::storage::SqliteStore::open(history.path())?;
    let connection = &store.connection;
    connection.execute_batch(
        "PRAGMA foreign_keys = ON;
         BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('session', 'workspace', 'Conversation', 0, 'mock', '{}', 0, 1, 10);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                 settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('child', 'workspace', 'Research', 4, 'session', 'mock', '{}', 0, 1, 10);
             INSERT INTO subagent (session_id, profile, model_id, service_tier, source,
                 instructions, forked, reasoning_effort, approval_mode, write_access)
             VALUES ('child', 'research', 'fixture-model', 1, 'model', '', 0, 'medium', 'ask', 'read_only');
         INSERT INTO exchange (id, session_id, state, opened_at_ms,
             closed_at_ms, opening_kind, opening_input_id, opening_stream_id,
             history_disposition, retracted_at_ms)
         VALUES (1, 'session', 3, 10, 12, 0, 'user-input', 'opening', 0, NULL),
                (2, 'session', 6, 9, 12, 0, NULL, NULL, 0, NULL),
                (3, 'session', 3, 10, 12, 0, NULL, NULL, 1, NULL),
                (4, 'session', 5, 10, 12, 0, NULL, NULL, 0, 12);
             INSERT INTO exchange (id, session_id, state, opened_at_ms,
                 closed_at_ms, opening_kind, assigning_exchange_id)
             VALUES (5, 'child', 3, 10, 12, 1, 1);
         UPDATE exchange SET opening_text = 'hello' WHERE id = 1;
         INSERT INTO exchange_summary (
             exchange_id, thinking_has_detail,
             tool_count, tool_success_count, tool_failure_count, tool_denial_count,
             check_has_detail, check_run_count, check_definition_count,
             check_definition_passed_count, check_case_count, check_case_passed_count,
             timeline_has_notices
         )
         SELECT id, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
         FROM exchange;
         UPDATE exchange_summary SET opening_text_end_byte = 5,
             response_stream_id = 'answer', response_text_end_byte = 5,
             response_at_ms = 11, thinking_has_detail = 1,
             exchange_elapsed_ms = 4000, tool_count = 1, tool_success_count = 1,
             tool_duration_ms = 1900, token_input_count = 200,
             token_cached_input_count = 100, response_token_output_count = 60,
             response_duration_ms = 9000, response_timing_complete = 1,
             estimated_model_active_ms = 2000, token_output_count = 60,
             context_before = 0, context_after = 58700
         WHERE exchange_id = 1;
         UPDATE exchange_summary SET token_input_count = 200, token_cached_input_count = 100,
             token_output_count = 60, response_token_output_count = 60,
             estimated_model_active_ms = 2000, file_provider_changed_count = 1
         WHERE exchange_id = 5;
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('fork', 'workspace', 'Fork', 5, 'session', 'mock', '{}', 0, 1, 10);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, access_label)
         VALUES (10, 1, 'mock', 2, 10, 12, 'rx'),
                (11, 1, 'mock', 2, 13, 14, 'rxw');
         INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork', 0, 10);
             INSERT INTO prompt (id, session_id, recall_eligible, authored_stream_id, authored_text_end_byte, authored_text)
             VALUES (6, 'session', 1, 'prompt:6', 10, 'Steer text'), (7, 'session', 1, 'prompt:7', 11, 'Steer later');
             INSERT INTO steer (id, session_id, exchange_id, turn_id, prompt_id, display_at_ms, input_id, submission_id)
             VALUES (8, 'session', 1, 10, 6, 11, 'steer-one', 'steer-one'),
                    (9, 'session', 1, 11, 7, 13, 'steer-two', 'steer-two');
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
             outcome, duration_ms)
         VALUES (8, 'session', 1, 10, 'tool', 12, 0, 'Fixture tool', 0, 1900);
             INSERT INTO exchange_text (id, exchange_id, turn_id, item_id, native_item_id, display_at_ms,
                 kind, stream_id, content_json, pending_check_ids_json, state, finished_at_ms, text_end_byte, body)
             VALUES (3, 1, 10, 'earlier-answer', 'earlier-answer', 10, 1, 'earlier-answer',
                     'null', '[]', 1, 11, 14, 'earlier answer'),
                    (4, 1, 10, 'answer', 'answer', 11, 1, 'answer',
                     'null', '[]', 1, 11, 6, 'world!');
             INSERT INTO question (id, exchange_id, asking_tool_call_id, question_set_id, ordinal,
                 display_at_ms, revision, header, stream_id, text_end_byte, requirement, allow_freeform,
                 state, body)
             VALUES ('7:sessionfixture-question', 1, 8, 'fixture-set', 0, 10, 0, 'Choice',
                     'question-wording', 11, 0, 1, 0, 'Which path?');
             INSERT INTO question_option (id, question_id, ordinal, label, description, recommended)
             VALUES ('yes', '7:sessionfixture-question', 0, 'Yes', 'Use the saved path', 1);
             INSERT INTO compaction (id, session_id, item_id, provider_thread_id, provider_operation_id,
                 display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted,
                 detail_stream_id, detail_end_byte, summary_stream_id, summary_end_byte, detail_text, summary_text)
             VALUES (4, 'session', 'compaction', 'native', 'operation', 9, 9, '{}', 1, 1, 0,
                 'compact-detail', 7, 'compact-summary', 7, 'details', 'summary');
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, path, body_stream_id, body_end_byte, body_text)
         VALUES (4, 'session', 1, 10, 12, 9, 'Read fixture', '/fixture', 'notice-body', 6, 'detail');
         INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision)
         VALUES ('fixture-plan', 'session', 'Fixture plan', 3, 3, 2);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, plan_id, plan_revision)
         VALUES (5, 'session', 1, 10, 10, 10, 'Plan submitted', 'fixture-plan', 2);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading)
         VALUES (6, 'session', 1, 10, 12, 7, 'Turn refused');
             UPDATE exchange_summary SET timeline_has_notices = 1, check_latest_state = 5,
                 file_edits_unavailable_reason = 0, file_edits_diagnostic = 'Fixture patch error'
             WHERE exchange_id = 1;
         COMMIT;",
    )?;
    Ok((history, store))
}
