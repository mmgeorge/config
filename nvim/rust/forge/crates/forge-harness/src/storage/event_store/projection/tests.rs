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

use crate::buffer::projection::TranscriptAction;
use crate::storage::event_store::{
    artifact::record::artifact_put,
    timeline_manifest::{self, TimelineVersion},
};

use super::display::{body_page, capture_details, saved_exchange, tool_output};

#[test]
fn collapsed_local_history_uses_saved_rows_without_reading_events() -> Result<()> {
    let history = tempfile::tempdir()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "open an isolated history fixture through the production store"
    )]
    let store = crate::storage::SqliteStore::open(history.path())?;
    let connection = &store.connection;
    connection.execute_batch(
        "PRAGMA foreign_keys = ON;
         INSERT INTO session (id, workspace_path, name, session_type, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('session', 'workspace', 'Conversation', 0, 'mock', '{}', 0, 1, 10);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                 settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('child', 'workspace', 'Research', 4, 'session', 'mock', '{}', 0, 1, 10);
             INSERT INTO subagent (session_id, profile, model_id, service_tier)
             VALUES ('child', 'research', 'fixture-model', 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_source_event_id,
             closed_at_ms, opening_kind, opening_input_id, opening_stream_id,
             history_disposition, retracted_at_ms)
         VALUES (1, 'session', 3, 10, 31, 12, 0, 'user-input', 'opening', 0, NULL),
                (2, 'session', 6, 10, 29, 12, 0, NULL, NULL, 0, NULL),
                (3, 'session', 3, 10, 40, 12, 0, NULL, NULL, 1, NULL),
                (4, 'session', 5, 10, 41, 12, 0, NULL, NULL, 0, 12);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_source_event_id,
                 closed_at_ms, opening_kind, assigning_exchange_id)
             VALUES (5, 'child', 3, 10, 37, 12, 1, 1);
         INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES ('opening', 0, 0, X'68656c6c6f'),
                ('answer', 0, 0, X'776f726c64'),
                ('answer', 5, 5, X'21');
         INSERT INTO exchange_summary (
             exchange_id, exchange_outcome, thinking_has_detail,
             tool_count, tool_success_count, tool_failure_count, tool_denial_count,
             check_has_detail, check_run_count, check_definition_count,
             check_definition_passed_count, check_case_count, check_case_passed_count,
             agent_count, agent_completed_count, agent_tool_count,
             agent_tool_success_count, agent_tool_denial_count,
             checklist_item_count, checklist_completed_count, checklist_superseded_count,
             timeline_has_notices
         )
         SELECT id, state, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
         FROM exchange;
         UPDATE exchange_summary SET opening_text_end_byte = 5,
             response_stream_id = 'answer', response_text_end_byte = 5,
             response_at_ms = 11, response_source_event_id = 32, thinking_has_detail = 1,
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
             INSERT INTO prompt (id, session_id, recall_eligible)
             VALUES (6, 'session', 1), (7, 'session', 1);
             INSERT INTO steer (id, exchange_id, turn_id, prompt_id, display_at_ms, unconfirmed,
                 source_event_id, source_relative_position, introduction_event_id)
             VALUES (8, 1, 10, 6, 10, 0, 33, 0, 38), (9, 1, 10, 7, 10, 0, 33, 1, 39);
         INSERT INTO tool_call (id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
             outcome, duration_ms, output_stream_id, output_end_byte,
             source_event_id, source_relative_position, introduction_event_id)
         VALUES (8, 1, 10, 'tool', 10, 0, 'Fixture tool', 0, 1900, 'tool-output', 3, 33, 1, 33);
             INSERT INTO exchange_text (id, exchange_id, turn_id, item_id, display_at_ms, kind, stream_id,
                 text_end_byte, source_event_id, source_relative_position, introduction_event_id)
             VALUES (3, 1, 10, 'earlier-answer', 10, 1, 'earlier-answer', 14, 32, 0, 36);
             INSERT INTO question (id, exchange_id, asking_tool_call_id, question_set_id, ordinal,
                 display_at_ms, revision, header, stream_id, text_end_byte, requirement, allow_freeform,
                 state, source_event_id, source_relative_position, introduction_event_id)
             VALUES ('7:sessionfixture-question', 1, 8, 'fixture-set', 0, 10, 0, 'Choice',
                     'question-wording', 11, 0, 1, 0, 33, 1, 35);
             INSERT INTO question_option (id, question_id, ordinal, label, description, recommended)
             VALUES ('yes', '7:sessionfixture-question', 0, 'Yes', 'Use the saved path', 1);
             INSERT INTO checklist (id, exchange_id, name) VALUES (3, 1, 'Fixture checklist');
             INSERT INTO checklist_item (checklist_id, item_id, ordinal, title, state)
             VALUES (3, 'fixture-checklist-item', 0, 'Saved item', 2);
             INSERT INTO compaction (id, session_id, provider_thread_id, provider_operation_id,
                 display_at_ms, state, manual, turn_restarted, detail_stream_id, detail_end_byte,
                 summary_stream_id, summary_end_byte, source_event_id, source_relative_position,
                 introduction_event_id)
             VALUES (4, 'session', 'native', 'operation', 10, 1, 1, 0, 'compact-detail', 7,
                 'compact-summary', 7, 30, 1, 30);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, path, body_stream_id, body_end_byte,
             source_event_id, source_relative_position, introduction_event_id)
         VALUES (4, 'session', 1, 10, 12, 9, 'Read fixture', '/fixture', 'notice-body', 6, 34, 1, 34);
         INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision)
         VALUES ('fixture-plan', 'session', 'Fixture plan', 3, 3, 2);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, plan_id, plan_revision, source_event_id, source_relative_position,
             introduction_event_id)
         VALUES (5, 'session', 1, 10, 12, 10, 'Plan submitted', 'fixture-plan', 2, 32, 0, 42);
         INSERT INTO notice (id, session_id, exchange_id, turn_id, display_at_ms, kind,
             heading, source_event_id, source_relative_position, introduction_event_id)
         VALUES (6, 'session', 1, 10, 12, 7, 'Turn refused', 32, 0, 43);
             UPDATE exchange_summary SET timeline_has_notices = 1, checklist_id = 3,
                 checklist_name = 'Fixture checklist', checklist_item_count = 1,
                 checklist_completed_count = 1, agent_count = 1, agent_completed_count = 1,
                 agent_elapsed_ms = 3000, check_latest_state = 5,
                 file_edits_unavailable_reason = 0, file_edits_diagnostic = 'Fixture patch error'
             WHERE exchange_id = 1;",
    )?;
    let transaction = connection.unchecked_transaction()?;
    let saved = capture_details(&transaction, "session", 1)?;
    let objects = &store.objects;
    let detail = artifact_put(&transaction, objects, &serde_json::to_vec(&saved)?)?;
    let mut exchange =
        saved_exchange(&transaction, "session", 1)?.context("missing saved exchange")?;
    exchange.pin_details(detail.id);
    let exchange = artifact_put(&transaction, objects, &serde_json::to_vec(&exchange)?)?;
    timeline_manifest::seal(
        &transaction,
        objects,
        10,
        &timeline_manifest::TimelineManifest {
            entries: vec![TimelineVersion::Exchange {
                exchange_id: 1,
                artifact_id: exchange.id,
            }],
        },
    )?;
    transaction.commit()?;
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
        complete.text_body[&BlockId("history-event:32".into())].text()?,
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
    let local_tool = tool_output(connection, objects, "session", 8, 10)?;
    assert_eq!(local_tool.bytes, b"oldnew");

    connection.execute_batch(
        "INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES ('revised-question', 0, 0, X'5265766973656420706174683f');
         UPDATE question SET revision = 1, stream_id = 'revised-question', text_end_byte = 13
         WHERE id = '7:sessionfixture-question';
         INSERT INTO tool_call (id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
             outcome, source_event_id, source_relative_position, introduction_event_id)
         VALUES (10, 1, 10, 'later-tool', 13, 0, 'Post-fork tool', 0, 47, 1, 47);
         INSERT INTO checklist (id, exchange_id, name) VALUES (4, 1, 'Revised checklist');
         INSERT INTO checklist_item (checklist_id, item_id, ordinal, title, state)
         VALUES (4, 'fixture-checklist-item', 0, 'Revised item', 2);
         UPDATE exchange_summary SET checklist_id = 4, checklist_name = 'Revised checklist'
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
    let inherited = store.indexed_session_preview_with_usage("fork", &width, true)?;
    assert!(inherited.entries.iter().any(|entry| entry.entry.id == "1"));
    let inherited_details = store
        .indexed_transcript_expansion_with_usage("fork", "1", &width, &folds, true)?
        .context("missing inherited expansion")?;
    let inherited_rows = inherited_details
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    let inherited_tool_position = inherited_rows
        .iter()
        .position(|row| row.contains("Fixture tool"))
        .context("missing inherited tool")?;
    let inherited_question = inherited_rows
        .iter()
        .position(|row| row.contains("Which path?"))
        .context("missing inherited question")?;
    assert!(inherited_tool_position < inherited_question);
    assert!(
        !inherited_rows
            .iter()
            .any(|row| row.contains("Post-fork tool"))
    );
    assert!(inherited_rows.iter().any(|row| row.contains("Saved item")));
    assert_eq!(
        store.indexed_question_set("fork", 1, "fixture-set")?.len(),
        1
    );
    let inherited_tool = tool_output(connection, objects, "fork", 8, 10)?;
    assert_eq!(inherited_tool.bytes, b"old");
    let notice = body_page(
        connection,
        objects,
        "fork",
        &BlockId("notice:4".into()),
        0,
        8,
    )?
    .context("missing inherited notice body")?;
    assert_eq!(notice.bytes, b"detail");
    assert_eq!(event_read_count.load(Ordering::Relaxed), 0);
    Ok(())
}
