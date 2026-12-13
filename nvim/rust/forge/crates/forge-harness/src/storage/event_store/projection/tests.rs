use std::collections::HashSet;

use anyhow::{Context, Result};
use forge_buffer::{
    identity::{BlockId, FoldId, TargetId},
    width::WidthProfile,
};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use super::super::activity;
use super::display::body_page;
use crate::buffer::projection::TranscriptAction;
use forge_transcript::heading::HeadingDisplay;

const SHOWN: HeadingDisplay = HeadingDisplay {
    token_usage: true,
    context_growth: false,
};
const HIDDEN: HeadingDisplay = HeadingDisplay {
    token_usage: false,
    context_growth: false,
};

#[test]
fn collapsed_local_history_uses_indexed_rows_and_addressed_details() -> Result<()> {
    let history = tempfile::tempdir()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "open an isolated history fixture through the production store"
    )]
    let store = crate::storage::SqliteStore::open(history.path())?;
    let connection = &store.connection;
    let objects = &store.objects;
    connection.execute_batch(
        "PRAGMA foreign_keys = ON;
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
             WHERE exchange_id = 1;",
    )?;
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
    assert_eq!(interrupted.entry.id, "2");
    assert!(
        interrupted.entry.block[1]
            .text
            .wire_rows()
            .join(" ")
            .contains("Interrupted")
    );
    assert!(interrupted.text_body.is_empty());
    let complete = &page.entries[2];
    assert_eq!(complete.entry.id, "1");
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
    let heading = thought.text.wire_rows().join(" ");
    assert!(heading.contains("Thought"));
    assert!(heading.trim_start().starts_with('▸'));
    assert!(heading.contains("1/1 tools"));
    assert!(heading.contains("50% cached"));
    assert!(heading.contains("30 tps"));
    assert_eq!(thought.metadata.fold[0].id, FoldId("1:exchange".into()));
    assert!(thought.metadata.fold[0].closed);
    let without_tokens = store
        .indexed_transcript_summary_with_usage("session", "1", &width, HIDDEN)?
        .context("visible exchange missing")?;
    let heading = without_tokens
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == "1:summary")
        .context("saved Thought heading is missing")?
        .text
        .wire_rows()
        .join(" ");
    assert!(heading.contains("1/1 tools"));
    assert!(!heading.contains("cached"));
    assert!(!heading.contains("tps"));
    assert!(
        store
            .indexed_transcript_summary_with_usage("session", "3", &width, SHOWN)?
            .is_none()
    );
    assert!(
        store
            .indexed_transcript_summary_with_usage("session", "4", &width, SHOWN)?
            .is_none()
    );

    let folds = HashSet::from([
        FoldId("1:exchange".into()),
        FoldId("1:question-set:fixture-set".into()),
        FoldId("1:agents".into()),
    ]);
    for token_usage in [false, true] {
        for context_growth in [false, true] {
            let display = HeadingDisplay::from_settings(Some(token_usage), Some(context_growth));
            let reopened = store
                .indexed_transcript_expansion_with_usage("session", "1", &width, &folds, display)?
                .context("expanded saved exchange")?;
            for (id, root) in [("1:summary", true), ("1:agents:5", false)] {
                let block = reopened
                    .entry
                    .block
                    .iter()
                    .find(|block| block.id.0 == id)
                    .context("missing saved heading")?;
                // Wrapped continuation rows include the section's hanging indent.
                let row = block
                    .text
                    .wire_rows()
                    .iter()
                    .map(|line| line.trim())
                    .collect::<Vec<_>>()
                    .join(" ");
                assert_eq!(row.contains("30 tps"), token_usage, "{row}");
                assert_eq!(row.contains("cached"), token_usage, "{row}");
                assert_eq!(
                    row.contains("ctx 0 → 58.7k"),
                    root && context_growth,
                    "{row}"
                );
                if !root {
                    assert!(row.contains("fixture-model"), "{row}");
                    assert!(row.contains("1 file changed"), "{row}");
                }
            }
        }
    }
    let expanded = store
        .indexed_transcript_expansion_with_usage("session", "1", &width, &folds, SHOWN)?
        .context("missing expanded save")?;
    assert!(
        expanded.entry.block.iter().any(|block| block
            .text
            .wire_rows()
            .join(" ")
            .contains("Fixture tool"))
    );
    let rows = expanded
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    let earlier_answer = rows
        .iter()
        .position(|row| row.contains("earlier answer"))
        .context("missing EarlierAnswer")?;
    let steer = rows
        .iter()
        .position(|row| row.contains("Steer text"))
        .context("missing steer")?;
    let tool = rows
        .iter()
        .position(|row| row.contains("Fixture tool"))
        .context("missing tool")?;
    let question = rows
        .iter()
        .position(|row| row.contains("Which path?"))
        .context("missing question")?;
    let later_steer = rows
        .iter()
        .position(|row| row.contains("Steer later"))
        .context("missing later steer")?;
    assert!(earlier_answer < steer && steer < tool && tool < question && question < later_steer);
    for (id, highlight) in [
        ("steer:8", Some("ForgeHarnessReadOnlyPrompt")),
        ("steer:9", None),
    ] {
        let steer = expanded
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == id)
            .context("missing saved steer block")?;
        assert_eq!(steer.metadata.marker_highlight.as_deref(), highlight);
    }
    let compaction = body_page(
        connection,
        objects,
        "session",
        &BlockId("compaction:4".into()),
        6,
        5,
    )?
    .context("missing standalone compaction body")?;
    assert_eq!(compaction.bytes, b"s\n\nsu");
    assert_eq!(compaction.next_offset, Some(11));
    assert!(rows.iter().any(|row| row.contains("fixture-model")));
    assert!(rows.iter().any(|row| row.contains("Fixture patch error")));
    assert!(
        rows.iter()
            .any(|row| row.contains("No automatic checks ran"))
    );
    let submitted = rows
        .iter()
        .position(|row| row.contains("Plan submitted"))
        .context("missing Plan submission")?;
    let response = rows
        .iter()
        .position(|row| row.contains("world"))
        .context("missing selected response")?;
    let refused = rows
        .iter()
        .position(|row| row.contains("Turn refused"))
        .context("missing terminal refusal")?;
    assert!(submitted < response && response < refused);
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
    let local_tool = activity::visible_local_tool_by_id(connection, "session", 8)?
        .context("missing local tool")?;
    assert_eq!(local_tool.title, "Fixture tool");
    assert!(
        !expanded
            .action
            .values()
            .any(|action| matches!(action, TranscriptAction::Tool { .. }))
    );

    let (saved, target, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    let target = serde_json::to_value(target)?;
    let target = target.as_array().context("saved target list is missing")?;
    let thought = target
        .iter()
        .find(|target| target["block_id"] == "1:summary")
        .context("saved Thought target is missing")?;
    let read_detail = |target: &serde_json::Value| -> Result<serde_json::Value> {
        let detail = store.saved_transcript_detail(
            "session",
            &width,
            SHOWN,
            serde_json::from_value(target.clone())?,
        )?;
        Ok(serde_json::to_value(detail)?)
    };
    assert!(
        !saved
            .block
            .iter()
            .any(|block| block.id.0 == "history-tools:8")
    );
    let detail = read_detail(thought)?;
    assert_eq!(detail["status"], "ok");
    let tool = detail["target"]
        .as_array()
        .context("saved section target list is missing")?
        .iter()
        .find(|target| target["block_id"] == "history-tools:8")
        .context("saved Tools target is missing")?;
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
    assert!(
        read_detail(tool)?["block"]
            .to_string()
            .contains("Fixture tool")
    );
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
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
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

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
    let running_heading = running
        .block
        .iter()
        .find(|block| block.id.0 == "12:summary")
        .context("recorded running heading is missing")?;
    assert!(
        running_heading
            .text
            .wire_rows()
            .join(" ")
            .contains("Thinking")
    );
    assert_eq!(read_detail(thought)?["status"], "ok");
    connection.execute(
        "UPDATE tool_call SET title = 'Revised tool' WHERE id = 8",
        [],
    )?;
    assert_eq!(read_detail(thought)?["status"], "changed");

    connection.execute_batch(
        "UPDATE question SET revision = 1, stream_id = 'revised-question', text_end_byte = 13,
             body = 'Revised path?'
         WHERE id = '7:sessionfixture-question';
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title, outcome)
         VALUES (10, 'session', 1, 10, 'later-tool', 13, 0, 'Post-fork tool', 0);",
    )?;
    let revised = store
        .indexed_transcript_expansion_with_usage("session", "1", &width, &folds, SHOWN)?
        .context("missing revised exchange")?;
    let revised_rows = revised
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    assert!(revised_rows.iter().any(|row| row.contains("Revised path?")));
    assert!(
        revised_rows
            .iter()
            .any(|row| row.contains("Post-fork tool"))
    );
    // `fork` pinned turn 10, which has a later turn 11 on exchange 1, so exchange 1 is excluded
    // while earlier completed exchange 2 is inherited. A fork pinned at turn 11 (the final turn of
    // exchange 1) inherits both exchanges with session-local actions stripped and zero event reads.
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('fork-full', 'workspace', 'Fork full', 5, 'session', 'mock', '{}', 0, 15, 15);
         INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork-full', 5, 11);",
    )?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let (partial_fork, _, _) = store.saved_transcript("fork", &width, SHOWN, None)?;
    assert!(
        partial_fork
            .block
            .iter()
            .any(|block| block.id.0 == "2:prompt")
    );
    assert!(
        !partial_fork
            .block
            .iter()
            .any(|block| block.id.0 == "1:prompt")
    );

    let (inherited, _, _) = store.saved_transcript("fork-full", &width, SHOWN, None)?;
    assert!(inherited.block.iter().any(|block| block.id.0 == "2:prompt"));
    assert!(inherited.block.iter().any(|block| block.id.0 == "1:prompt"));
    assert!(
        inherited
            .block
            .iter()
            .find(|block| block.id.0 == "1:prompt")
            .and_then(|block| block.metadata.prompt_input_id.as_deref())
            .is_none()
    );
    let fork_preview = store.indexed_session_preview_with_usage("fork-full", &width, SHOWN)?;
    assert_eq!(fork_preview.entries.len(), 2);
    assert!(
        store
            .indexed_transcript_summary_with_usage("fork-full", "1", &width, SHOWN)?
            .is_some()
    );
    assert!(
        store
            .indexed_transcript_expansion_with_usage("fork-full", "1", &width, &folds, SHOWN)?
            .is_some()
    );
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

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

    // A rollback recorded after the fork keeps exchange 1 visible to `fork-full`, while hiding it
    // from the source session.
    connection.execute(
        "UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 20 WHERE id = 1",
        [],
    )?;
    assert_eq!(read_detail(thought)?["status"], "missing");
    assert!(
        store
            .saved_transcript("fork-full", &width, SHOWN, None)?
            .0
            .block
            .iter()
            .any(|block| block.id.0 == "1:prompt")
    );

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
    let fork = store.indexed_session_preview_with_usage("fork", &width, SHOWN)?;
    assert!(fork.entries.is_empty());
    assert!(
        store
            .indexed_transcript_summary_with_usage("fork", "1", &width, SHOWN)?
            .is_none()
    );
    assert!(
        store
            .indexed_transcript_expansion_with_usage("fork", "1", &width, &folds, SHOWN)?
            .is_none()
    );
    assert!(
        store
            .indexed_question_set("fork", 1, "fixture-set")
            .is_err()
    );
    assert!(activity::visible_local_tool_by_id(connection, "fork", 8)?.is_none());
    assert!(
        body_page(
            connection,
            objects,
            "fork",
            &BlockId("notice:4".into()),
            0,
            8
        )?
        .is_none()
    );
    Ok(())
}

#[test]
fn saved_body_pages_keep_markdown_prefixes_and_unopened_bodies_deferred() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "open an isolated history fixture through the production store"
    )]
    let store = crate::storage::SqliteStore::open(fixture.path())?;
    let connection = &store.connection;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('session', 'workspace', 'Conversation', 0, 'mock', '{}', 0, 1, 10);
         INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
             body_stream_id, body_end_byte, body_text)
         VALUES (2, 'session', 11, 9, 'Deferred notice', '/other',
             'deferred-notice', 1, CAST(X'FF' AS TEXT));",
    )?;
    let edge = crate::buffer::sections::PAGE_BYTES - 1;
    let prefix = format!("Beginning\n{}", "a".repeat(edge - "Beginning\n".len()));
    let source = format!("{prefix}💡\n\nlast line");
    connection.execute(
        "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
             body_stream_id, body_end_byte, body_text)
         VALUES (1, 'session', 10, 9, 'Paged notice', '/paged', 'paged-notice', ?1, ?2)",
        rusqlite::params![i64::try_from(source.len())?, source],
    )?;

    let width = WidthProfile::default();
    let (_, targets, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    let targets = serde_json::to_value(targets)?;
    let target = targets
        .as_array()
        .context("missing saved targets")?
        .iter()
        .find(|target| target["block_id"] == "notice:1")
        .context("missing paged notice target")?;
    let read = |target: &serde_json::Value| -> Result<serde_json::Value> {
        Ok(serde_json::to_value(store.saved_transcript_detail(
            "session",
            &width,
            SHOWN,
            serde_json::from_value(target.clone())?,
        )?)?)
    };
    let first = read(target)?;
    assert_eq!(first["status"], "ok");
    let next = &first["target"][0];
    assert_eq!(next["next_offset"], edge);
    assert_eq!(next["prefix"], prefix);
    let last = read(next)?;
    assert_eq!(last["status"], "ok");
    assert_eq!(last["target"], serde_json::json!([]));
    let rows = last["block"].to_string();
    assert!(rows.contains("Beginning"));
    assert!(rows.contains("💡"));
    assert!(rows.contains("last line"));
    Ok(())
}
