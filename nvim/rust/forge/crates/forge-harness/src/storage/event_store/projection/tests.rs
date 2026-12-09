use std::{
    collections::HashSet,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};

use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use anyhow::{Context, Result};
use forge_buffer::{
    identity::{BlockId, FoldId, TargetId},
    width::WidthProfile,
};

use super::super::{activity, content};
use super::display::body_page;
use crate::buffer::projection::TranscriptAction;

#[test]
fn collapsed_local_history_uses_saved_rows_without_reading_events() -> Result<()> {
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
         INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES ('opening', 0, 0, X'68656c6c6f'),
                ('answer', 0, 0, X'776f726c64'),
                ('answer', 5, 5, X'21');
         INSERT INTO exchange_summary (
             exchange_id, thinking_has_detail,
             tool_count, tool_success_count, tool_failure_count, tool_denial_count,
             check_has_detail, check_run_count, check_definition_count,
             check_definition_passed_count, check_case_count, check_case_passed_count,
             agent_count, agent_completed_count, agent_tool_count,
             agent_tool_success_count, agent_tool_denial_count,
             checklist_item_count, checklist_completed_count, checklist_superseded_count,
             timeline_has_notices
         )
         SELECT id, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
         FROM exchange;
         UPDATE exchange_summary SET opening_text_end_byte = 5,
             response_stream_id = 'answer', response_text_end_byte = 5,
             response_at_ms = 11, thinking_has_detail = 1,
             exchange_elapsed_ms = 4000, tool_count = 1, tool_success_count = 1,
             tool_duration_ms = 1900, token_input_count = 200,
             token_cached_input_count = 100, response_token_output_count = 60,
             response_duration_ms = 2000, response_timing_complete = 1
         WHERE exchange_id = 1;
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('fork', 'workspace', 'Fork', 5, 'session', 'mock', '{}', 0, 1, 10);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (10, 1, 'mock', 2, 10, 12);
         INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork', 0, 10);
         INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
             VALUES ('tool-output', 0, 0, X'6f6c64'), ('notice-body', 0, 0, X'64657461696c'),
                    ('earlier-answer', 0, 0, X'6561726c69657220616e73776572'),
                    ('question-wording', 0, 0, X'576869636820706174683f'),
                    ('prompt:6', 0, 0, X'53746565722074657874'),
                    ('prompt:7', 0, 0, X'5374656572206c61746572'),
                    ('compact-detail', 0, 0, X'64657461696c73'),
                    ('compact-summary', 0, 0, X'73756d6d617279');
             INSERT INTO prompt (id, session_id, recall_eligible, authored_stream_id, authored_text_end_byte)
             VALUES (6, 'session', 1, 'prompt:6', 10), (7, 'session', 1, 'prompt:7', 11);
             INSERT INTO steer (id, session_id, exchange_id, turn_id, prompt_id, display_at_ms, input_id, submission_id)
             VALUES (8, 'session', 1, 10, 6, 11, 'steer-one', 'steer-one'),
                    (9, 'session', 1, 10, 7, 13, 'steer-two', 'steer-two');
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
             outcome, duration_ms, output_stream_id, output_end_byte,
             completion_output_stream_id, completion_output_end_byte)
         VALUES (8, 'session', 1, 10, 'tool', 12, 0, 'Fixture tool', 0, 1900, 'tool-output', 3,
                 'tool-output', 3);
             INSERT INTO exchange_text (id, exchange_id, turn_id, item_id, native_item_id, display_at_ms,
                 kind, stream_id, content_json, pending_check_ids_json, state, finished_at_ms, text_end_byte,
                 text_end_character, append_sequence)
             VALUES (3, 1, 10, 'earlier-answer', 'earlier-answer', 10, 1, 'earlier-answer',
                     'null', '[]', 1, 11, 14, 14, 1);
             INSERT INTO question (id, exchange_id, asking_tool_call_id, question_set_id, ordinal,
                 display_at_ms, revision, header, stream_id, text_end_byte, requirement, allow_freeform,
                 state)
             VALUES ('7:sessionfixture-question', 1, 8, 'fixture-set', 0, 10, 0, 'Choice',
                     'question-wording', 11, 0, 1, 0);
             INSERT INTO question_option (id, question_id, ordinal, label, description, recommended)
             VALUES ('yes', '7:sessionfixture-question', 0, 'Yes', 'Use the saved path', 1);
             INSERT INTO checklist (id, exchange_id, scope_id, name, revision, complete)
             VALUES (1, 1, 'fixture', 'Fixture checklist', 1, 1);
             INSERT INTO checklist_item (checklist_id, item_id, ordinal, title, state,
                 provider_ordinal, attributed, superseded)
             VALUES (1, 'fixture-checklist-item', 0, 'Saved item', 2, 0, 0, 0);
             INSERT INTO compaction (id, session_id, item_id, provider_thread_id, provider_operation_id,
                 display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted,
                 detail_stream_id, detail_end_byte, summary_stream_id, summary_end_byte)
             VALUES (4, 'session', 'compaction', 'native', 'operation', 9, 9, '{}', 1, 1, 0,
                 'compact-detail', 7, 'compact-summary', 7);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, path, body_stream_id, body_end_byte)
         VALUES (4, 'session', 1, 10, 12, 9, 'Read fixture', '/fixture', 'notice-body', 6);
         INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision)
         VALUES ('fixture-plan', 'session', 'Fixture plan', 3, 3, 2);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, plan_id, plan_revision)
         VALUES (5, 'session', 1, 10, 10, 10, 'Plan submitted', 'fixture-plan', 2);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading)
         VALUES (6, 'session', 1, 10, 12, 7, 'Turn refused');
             UPDATE exchange_summary SET timeline_has_notices = 1, checklist_id = 1,
                 checklist_name = 'Fixture checklist', checklist_item_count = 1,
                 checklist_completed_count = 1, agent_count = 1, agent_completed_count = 1,
                 agent_elapsed_ms = 3000, check_latest_state = 5,
                 file_edits_unavailable_reason = 0, file_edits_diagnostic = 'Fixture patch error'
             WHERE exchange_id = 1;",
    )?;
    connection.execute_batch(
        "INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES ('tool-output', 3, 3, X'6e6577');
         UPDATE tool_call SET output_end_byte = 6 WHERE id = 8;",
    )?;

    let event_read_count = Arc::new(AtomicUsize::new(0));
    let attempts = Arc::clone(&event_read_count);
    connection.authorizer(Some(move |context: AuthContext<'_>| {
        if let AuthAction::Read { table_name, .. } = context.action
            && table_name == "session_event"
        {
            attempts.fetch_add(1, Ordering::Relaxed);
            return Authorization::Deny;
        }
        Authorization::Allow
    }))?;
    let width = WidthProfile::default();

    let page = store
        .indexed_transcript_summaries_with_usage("session", &width, true)?
        .context("missing saved transcript")?;
    let preview = store.indexed_session_preview_with_usage("session", &width, true)?;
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
        .indexed_transcript_summary_with_usage("session", "1", &width, false)?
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
            .indexed_transcript_summary_with_usage("session", "3", &width, true)?
            .is_none()
    );
    assert!(
        store
            .indexed_transcript_summary_with_usage("session", "4", &width, true)?
            .is_none()
    );

    let folds = HashSet::from([
        FoldId("1:exchange".into()),
        FoldId("1:provider-checklist".into()),
        FoldId("1:question-set:fixture-set".into()),
        FoldId("1:agents".into()),
    ]);
    let expanded = store
        .indexed_transcript_expansion_with_usage("session", "1", &width, &folds, true)?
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
    assert!(rows.iter().any(|row| row.contains("Saved item")));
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
    let output = local_tool.output.context("missing local output range")?;
    assert_eq!(
        content::read_bytes(connection, &output.stream_id, 0, output.end_byte)?.content,
        b"oldnew"
    );

    connection.execute_batch(
        "INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES ('revised-question', 0, 0, X'5265766973656420706174683f');
         UPDATE question SET revision = 1, stream_id = 'revised-question', text_end_byte = 13
         WHERE id = '7:sessionfixture-question';
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title, outcome)
         VALUES (10, 'session', 1, 10, 'later-tool', 13, 0, 'Post-fork tool', 0);
         UPDATE checklist SET name = 'Revised checklist', revision = 2 WHERE exchange_id = 1;
         UPDATE checklist_item SET title = 'Revised item' WHERE checklist_id = 1;
         UPDATE exchange_summary SET checklist_name = 'Revised checklist'
         WHERE exchange_id = 1;",
    )?;
    let revised = store
        .indexed_transcript_expansion_with_usage("session", "1", &width, &folds, true)?
        .context("missing revised exchange")?;
    let revised_rows = revised
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    assert!(revised_rows.iter().any(|row| row.contains("Revised path?")));
    assert!(revised_rows.iter().any(|row| row.contains("Revised item")));
    assert!(
        revised_rows
            .iter()
            .any(|row| row.contains("Post-fork tool"))
    );
    connection.execute(
        "UPDATE exchange SET history_disposition = 1 WHERE id = 1",
        [],
    )?;
    let fork = store.indexed_session_preview_with_usage("fork", &width, true)?;
    assert!(fork.entries.is_empty());
    assert!(
        store
            .indexed_transcript_summary_with_usage("fork", "1", &width, true)?
            .is_none()
    );
    assert!(
        store
            .indexed_transcript_expansion_with_usage("fork", "1", &width, &folds, true)?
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
    assert_eq!(event_read_count.load(Ordering::Relaxed), 0);
    Ok(())
}
