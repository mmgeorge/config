use std::{cell::Cell, collections::HashSet, time::Instant};

use crate::error::{Context, Result};
use forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, DocumentId, FoldId, TargetId, ViewId},
    node::NodeKind,
    width::WidthProfile,
};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
use rusqlite::trace::{TraceEvent, TraceEventCodes};

use super::super::activity;
use super::{
    DisplayView, HistorySource,
    display::body_page,
    saved_transcript::{SavedTranscriptDetail, SavedTranscriptTarget},
};
use crate::history::SqliteStore;
use crate::session::presentation::projection::TranscriptAction;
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
    let page = store.indexed_transcript_summaries_with_usage("session", &width, SHOWN)?;
    let preview = store.indexed_preview_window("session", &width, SHOWN, 8)?;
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

/// Opening the root's collapsed timeline needs no child, tool, question or body rows.
#[test]
fn collapsed_root_history_skips_detail_tables() -> Result<()> {
    let (_history, store) = saved_history()?;
    store.connection.execute(
        "UPDATE exchange_summary SET thinking_has_detail = 0 WHERE exchange_id = 1",
        [],
    )?;
    store.connection.flush_prepared_statement_cache();
    store.connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "agent" | "question" | "question_message" | "tool_call" | "exchange_text" | "turn" | "session",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let page = store.history_window(
        DisplayView {
            session_id: "session",
            width: &WidthProfile::default(),
            heading_display: SHOWN,
        },
        HistorySource::Root,
        None,
        None,
    )?;
    let entries = page
        .entries
        .iter()
        .flat_map(|entry| entry.entry.block.iter())
        .collect::<Vec<_>>();
    assert!(entries.iter().any(|block| block.id.0 == "1:questions"));
    assert!(entries.iter().any(|block| block.id.0 == "1:agents"));
    let thought = entries
        .iter()
        .find(|block| block.id.0 == "1:summary")
        .context("missing saved Thought heading")?;
    assert_eq!(thought.metadata.fold[0].id, FoldId("1:exchange".into()));
    assert!(
        entries
            .iter()
            .all(|block| !block.id.0.contains("question-set:"))
    );
    Ok(())
}

/// A one-row preview reads the newest indexed window rather than slicing a full transcript.
#[test]
fn saved_preview_loads_only_the_latest_window() -> Result<()> {
    let (_history, store) = saved_history()?;
    let page = store.indexed_preview_window("session", &WidthProfile::default(), SHOWN, 1)?;
    assert_eq!(
        page.entries
            .iter()
            .map(|entry| entry.entry.id.as_str())
            .collect::<Vec<_>>(),
        ["1"]
    );
    assert!(page.before.is_some());
    Ok(())
}

/// The complete history projection cannot reveal whether a page exposed or skipped a tied row.
#[test]
fn timeline_window_preserves_tied_standalone_rows_and_attached_headers() -> Result<()> {
    let (_history, store) = saved_history()?;
    store.connection.execute_batch(
        "INSERT INTO notice (id, session_id, display_at_ms, kind, heading)
         VALUES (20, 'session', 9, 7, 'Garden notice'), (21, 'session', 9, 7, 'Nursery notice');",
    )?;
    let width = WidthProfile::default();
    let mut before = None;
    let mut entries = Vec::new();
    loop {
        let page = store.history_window(
            DisplayView {
                session_id: "session",
                width: &width,
                heading_display: SHOWN,
            },
            HistorySource::Root,
            before,
            Some(1),
        )?;
        assert_eq!(page.entries.len(), 1);
        entries.splice(0..0, page.entries);
        before = page.before;
        if before.is_none() {
            break;
        }
    }
    assert_eq!(
        entries
            .iter()
            .map(|entry| entry.entry.id.as_str())
            .collect::<Vec<_>>(),
        ["2", "compaction:4", "notice:20", "notice:21", "1"]
    );
    let full = store.history_window(
        DisplayView {
            session_id: "session",
            width: &width,
            heading_display: SHOWN,
        },
        HistorySource::Root,
        None,
        None,
    )?;
    for (page, complete) in entries.iter().zip(full.entries) {
        assert_eq!(
            page.entry
                .block
                .iter()
                .map(|block| &block.id)
                .collect::<Vec<_>>(),
            complete
                .entry
                .block
                .iter()
                .map(|block| &block.id)
                .collect::<Vec<_>>()
        );
    }
    Ok(())
}

/// Opening a bounded view keeps the missing rows outside the resident document until demand.
#[test]
fn attachment_refills_older_history_without_replacing_visible_entries() -> Result<()> {
    use crate::session::presentation::session::{
        PresentationReply, PresentationRequest, SessionPresentation,
    };

    let (_history, store) = saved_history()?;
    store.connection.execute_batch(
        "INSERT INTO notice (id, session_id, display_at_ms, kind, heading)
         VALUES (20, 'session', 7, 7, 'Garden notice'), (21, 'session', 8, 7, 'Nursery notice');",
    )?;
    let mut session = SessionPresentation::new("session".into());
    session.mark_root_history();
    let document = DocumentId("transcript".into());
    let opened = session.open_attachment_window(
        &store,
        document.clone(),
        ViewId("view".into()),
        WidthProfile::default(),
        Some(3),
    )?;
    assert!(opened.history_pending);
    let visible = opened
        .transcript
        .block
        .iter()
        .map(|block| block.id.clone())
        .collect::<Vec<_>>();
    assert!(!visible.iter().any(|block| block.0 == "notice:20"));
    let PresentationReply::Sync(reply) = session.dispatch(PresentationRequest::HistoryBefore {
        document: document.clone(),
        revision: opened.transcript.revision,
    })?
    else {
        panic!("expected a history patch")
    };
    assert!(!reply.history_pending);
    assert!(reply.snapshot.is_none());
    let full = session.snapshot(&document)?;
    assert!(full.block.iter().any(|block| block.id.0 == "notice:20"));
    assert!(
        visible
            .iter()
            .all(|id| full.block.iter().any(|block| block.id == *id))
    );
    Ok(())
}

/// An already formatted compatible prefix opens without either timeline or lineage reads.
#[test]
fn warm_fork_reuses_committed_presentation_without_storage_reads() -> Result<()> {
    use crate::session::presentation::session::SessionPresentation;
    use forge_history::fork_lineage::ForkNotice;

    let (_history, store) = saved_history()?;
    let mut source = SessionPresentation::new("session".into());
    let width = WidthProfile::default();
    source.mark_root_history();
    source.open_with_history(
        &store,
        DocumentId("source".into()),
        ViewId("source-view".into()),
        width.clone(),
    )?;
    let prefix = source
        .capture_fork_prefix("1", false)
        .context("missing warm prefix")?;
    let mut fork = SessionPresentation::new("fork".into());
    let notice = ForkNotice {
        parent_id: "session".into(),
        parent_name: "Conversation".into(),
        created_at_ms: 15,
    };
    fork.stage_fork_prefix(prefix, Some(&notice))?;
    store.connection.flush_prepared_statement_cache();
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read { .. } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    let opened = fork.open_with_history(
        &store,
        DocumentId("fork".into()),
        ViewId("fork-view".into()),
        width,
    )?;
    let blocks = &opened.transcript.block;
    assert!(blocks.iter().any(|block| block.id.0 == "1:response"));
    assert!(blocks.iter().any(|block| block.id.0 == "2:prompt"));
    assert_eq!(
        blocks.last().context("missing fork notice")?.id.0,
        "fork-notice:fork"
    );
    assert!(
        !blocks
            .iter()
            .any(|block| block.id.0.starts_with("compaction:"))
    );
    assert!(
        blocks
            .iter()
            .all(|block| block.metadata.prompt_input_id.is_none())
    );
    let document = DocumentId("fork".into());
    for columns in [80, 12, 101] {
        let width = WidthProfile {
            columns,
            ..Default::default()
        };
        fork.dispatch(
            crate::session::presentation::session::PresentationRequest::Resize {
                document: document.clone(),
                view: ViewId("fork-view".into()),
                width: width.clone(),
            },
        )?;
        let snapshot = fork.snapshot(&document)?;
        let divider = snapshot
            .block
            .last()
            .context("missing resized fork notice")?;
        assert_eq!(divider.id.0, "fork-notice:fork");
        assert_eq!(divider.text.row_count(), 1);
        let line = divider.text.row(0).context("missing divider row")?;
        assert!(width.cells(line, 0)? <= columns);
        if columns >= 80 {
            assert!(line.contains("Forked from Conversation"));
            assert_eq!(width.cells(line, 0)?, columns);
            let left = line.chars().take_while(|&c| c == '─').count();
            let right = line.chars().rev().take_while(|&c| c == '─').count();
            assert!(left.abs_diff(right) <= 1);
        }
    }
    Ok(())
}

/// Saved views do not turn abandoned work into committed results when an owner attaches.
#[test]
fn abandoned_exchanges_stay_visible_and_settle_only_in_display() -> Result<()> {
    let (history, mut writer) = saved_history()?;
    writer.connection.execute_batch(
        r#"BEGIN;
           INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                  close_cause, close_intent_json, workspace_path)
           VALUES (12, 'session', 1, 8, 0, NULL, '{"outcome":"complete","occurred_at_ms":9}', 'workspace'),
                  (13, 'session', 1, 14, 0, 'stopped', NULL, 'workspace'),
                  (14, 'session', 0, 15, 0, NULL, NULL, 'workspace'),
                  (15, 'session', 1, 16, 0, NULL, NULL, 'workspace');
           INSERT INTO exchange_summary (exchange_id) VALUES (12), (13), (14), (15);
           UPDATE exchange SET retracted_at_ms = 16 WHERE id = 15;
           INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, observed_duration_ms)
           VALUES (12, 12, 'mock', 1, 8, 2100);
           INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title)
           VALUES (20, 'session', 12, 12, 'unfinished', 8, 0, 'Unfinished tool');
           INSERT INTO exchange_text (id, exchange_id, turn_id, item_id, native_item_id, display_at_ms,
                     kind, stream_id, content_json, pending_check_ids_json, state, finished_at_ms, text_end_byte, body)
           VALUES (20, 12, 12, 'answer', 'answer', 8, 1, 'uncommitted-answer',
                   'null', '[]', 1, 9, 13, 'Native answer');
           COMMIT;"#,
    )?;
    writer.lock_session("session", "replacement")?;
    let store = crate::history::HistoryReader::current(history.path())?;
    deny_event_replay(&store)?;
    let width = WidthProfile::default();
    let saved = store.indexed_transcript_summaries_with_usage("session", &width, SHOWN)?;
    let preview = store.indexed_preview_window("session", &width, SHOWN, 8)?;
    let (snapshot, _, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    assert_eq!(
        saved
            .entries
            .iter()
            .map(|entry| entry.entry.id.as_str())
            .collect::<Vec<_>>(),
        ["12", "2", "compaction:4", "1", "13", "14"],
    );
    for (id, label) in [(12, "Interrupted"), (13, "Cancelled"), (14, "Interrupted")] {
        let block = BlockId(format!("{id}:summary"));
        let preview_blocks = preview.entries.iter().flat_map(|entry| &entry.entry.block);
        for heading in [
            preview_blocks.into_iter().find(|item| item.id == block),
            snapshot.block.iter().find(|item| item.id == block),
        ] {
            let heading = heading.context("missing abandoned exchange heading")?;
            assert!(heading.text.wire_rows().join(" ").contains(label));
        }
    }
    let abandoned = &saved.entries[0];
    assert!(
        abandoned.text_body.is_empty(),
        "abandoned answer leaked into output"
    );
    assert!(abandoned.entry.block.iter().all(|block| {
        block
            .metadata
            .node
            .as_ref()
            .is_none_or(|node| node.kind != NodeKind::Tool)
    }));
    let persisted = writer.connection.query_row(
        "SELECT owner.state, owner.closed_at_ms, tool.outcome,
                EXISTS(SELECT 1 FROM exchange_summary WHERE exchange_id = owner.id)
         FROM exchange AS owner JOIN tool_call AS tool ON tool.exchange_id = owner.id
         WHERE owner.id = 12",
        [],
        |row| {
            Ok((
                row.get::<_, i64>(0)?,
                row.get::<_, Option<i64>>(1)?,
                row.get::<_, Option<i64>>(2)?,
                row.get::<_, bool>(3)?,
            ))
        },
    )?;
    assert_eq!(persisted, (1, None, None, true));
    Ok(())
}

fn expanded(store: &SqliteStore, session: &str) -> Result<Option<super::ProjectedEntry>> {
    let folds = HashSet::from([
        FoldId("1:exchange".into()),
        FoldId("1:questions".into()),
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
            "Steer later",
            "Which path?",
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

/// The indexed reader must keep the trailing steer under commentary without a later tool.
#[test]
fn saved_commentary_owns_its_trailing_steer() -> Result<()> {
    let (_history, store) = saved_history()?;
    store.connection.execute_batch(
        "UPDATE exchange_text SET kind = 0, turn_id = 11, display_at_ms = 14 WHERE id = 3;
         UPDATE steer SET display_at_ms = 15 WHERE id = 9;",
    )?;
    let entry = expanded(&store, "session")?.context("missing saved exchange")?;
    let node = |label: &str| {
        entry
            .entry
            .block
            .iter()
            .find(|block| block.text.rows().any(|row| row.contains(label)))
            .and_then(|block| block.metadata.node.as_ref())
    };
    let commentary = node("earlier answer").context("missing saved commentary")?;
    let steer = node("Steer later").context("missing saved steer")?;
    assert_eq!(steer.parent.as_ref(), Some(&commentary.id));
    Ok(())
}

#[test]
fn saved_agent_interaction_stays_in_commentary_after_the_response_timestamp() -> Result<()> {
    let (_history, store) = saved_history()?;
    let tx = store.connection.unchecked_transaction()?;
    tx.execute_batch("UPDATE exchange_text SET kind = 0, display_at_ms = 10 WHERE id = 3;")?;
    let id = insert_saved_interaction(&tx, "west-ridge")?;
    tx.commit()?;

    let entry = expanded(&store, "session")?.context("missing saved exchange")?;
    let commentary = block_containing(&entry, "earlier answer")?;
    let interaction = block_containing(&entry, "Sent note to Cartographer")?;
    let answer = block_containing(&entry, "world")?;
    let commentary_node = commentary
        .metadata
        .node
        .as_ref()
        .context("missing commentary node")?;
    let interaction_node = interaction
        .metadata
        .node
        .as_ref()
        .context("missing interaction node")?;
    assert_eq!(interaction_node.parent.as_ref(), Some(&commentary_node.id));
    assert_eq!(answer.id.0, "1:response");
    assert_eq!(answer.text.rows().collect::<Vec<_>>(), ["world"]);
    assert_eq!(interaction.id.0, format!("notice:{id}"));

    assert_saved_interaction_recording(commentary, interaction, answer);
    assert_eq!(
        body_page(
            &store.connection,
            &store.objects,
            "session",
            &interaction.id,
            0,
            64
        )?
        .context("missing interaction body")?
        .bytes,
        b"Check the west ridge.",
    );
    Ok(())
}

#[test]
fn saved_agent_activity_groups_keep_their_detail_targets() -> Result<()> {
    let (_history, store) = saved_history()?;
    let tx = store.connection.unchecked_transaction()?;
    tx.execute_batch(
        "UPDATE exchange_text SET kind = 0 WHERE id = 3;
         UPDATE exchange_summary SET agent_completed_count = 2, agent_revision = 2 WHERE exchange_id = 1;
         UPDATE agent SET definition = 'surveyor', started_at_ms = 10 WHERE id = 'fixture-child';
         INSERT INTO agent (exchange_id, id, origin_turn_id, invocation_key, native_id,
                            identity_json, nickname, state, started_at_ms)
         VALUES (1, 'cartography', 10, 'read-terrain', 'map', '{}', '/root/map', 'completed', 10);",
    )?;
    let note = insert_saved_interaction(&tx, "west-ridge")?;
    insert_saved_interaction(&tx, "east-ridge")?;
    tx.commit()?;

    let width = WidthProfile::default();
    let (_, targets, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    let (_, children) = open_saved_section(&store, targets, "1:summary")?;
    let (commentary, groups) = open_saved_section(&store, children, "exchange-text:3")?;
    let spawn = "1:activity-group:spawned-agents:1:spawn:cartography";
    let interaction = format!("1:activity-group:interacted-agents:notice:{note}");
    for id in [spawn, &interaction] {
        let heading = commentary
            .iter()
            .find(|block| block.id.0 == id)
            .with_context(|| format!("missing activity group {id}"))?;
        assert!(heading.metadata.section.iter().any(|section| !section.open));
    }

    let (spawns, _) = open_saved_section(&store, groups.clone(), spawn)?;
    let spawn_rows = spawns
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>();
    ordered(&spawn_rows, &["Spawned map", "Spawned Research · surveyor"])?;
    let (_, notices) = open_saved_section(&store, groups, &interaction)?;
    let (message, _) = open_saved_section(&store, notices, &format!("notice:{note}"))?;
    assert!(message.iter().any(|block| {
        block
            .text
            .rows()
            .any(|text| text.contains("Check the west ridge."))
    }));
    Ok(())
}

fn open_saved_section(
    store: &SqliteStore,
    targets: Vec<SavedTranscriptTarget>,
    id: &str,
) -> Result<(Vec<BufferBlock>, Vec<SavedTranscriptTarget>)> {
    match store.saved_transcript_detail(
        "session",
        &WidthProfile::default(),
        SHOWN,
        target(targets, id)?,
    )? {
        SavedTranscriptDetail::Ok { block, target, .. } => Ok((block, target)),
        _ => crate::error::bail!("could not open saved section {id}"),
    }
}

fn insert_saved_interaction(tx: &rusqlite::Connection, key: &str) -> Result<i64> {
    use forge_history::notice::{
        self, NoticeBody, NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice,
    };

    let detail = "Check the west ridge.";
    let body = NoticeBody {
        stream_id: key.into(),
        end_byte: detail.len() as u64,
    };
    Ok(notice::insert_row(
        tx,
        NoticeRowWrite {
            owner: NoticeOwner::Exchange {
                session_id: "session",
                exchange_id: 1,
                turn_id: Some(10),
            },
            item_id: Some(key),
            detail_json: None,
            display_at_ms: 12,
            heading: "Sent note to Cartographer",
            body: Some((&body, detail)),
            kind: NoticeKind::Status(StatusNotice::AgentInteraction),
        },
    )?)
}

fn block_containing<'entry>(
    entry: &'entry super::ProjectedEntry,
    text: &str,
) -> Result<&'entry BufferBlock> {
    entry
        .entry
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains(text)))
        .with_context(|| format!("missing saved block containing {text}"))
}

fn assert_saved_interaction_recording(
    commentary: &BufferBlock,
    interaction: &BufferBlock,
    answer: &BufferBlock,
) {
    let heading = |block: &BufferBlock| {
        let text = block.text.rows().collect::<Vec<_>>().join(" ");
        text.trim().trim_start_matches("◇ ").to_owned()
    };
    forge_test_support::protocol::assert_matches_recording(
        "agent-interaction-commentary.json",
        &serde_json::json!([
            { "id": "commentary", "text": heading(commentary) },
            { "id": "interaction", "text": heading(interaction), "parent": "commentary" },
            { "id": "answer", "text": heading(answer) }
        ]),
    );
}

/// Opening a retained revision loads its comment targets without the planner's handoff text.
#[test]
fn saved_revision_expands_into_addressed_comments() -> Result<()> {
    use forge_history::notice;
    use forge_plan::{
        ExchangeAnchor, PlanAnnotation, PlanLifecycleKind, PlanLifecycleRecord, PlanReviewComment,
    };

    let (history, store) = saved_history()?;
    let event = PlanLifecycleRecord {
        title: "Schedule".into(),
        anchor: Some(ExchangeAnchor {
            exchange_id: "1".into(),
            node_count: 0,
        }),
        id: "review-schedule".into(),
        session_id: "session".into(),
        plan_id: "fixture-plan".into(),
        kind: PlanLifecycleKind::ChangesRequested,
        model_revision: 2,
        user_revision: 3,
        overall_comment: None,
        annotation: vec![PlanAnnotation {
            subject: Vec::new(),
            label: "Calendar".into(),
            body: "Planner context".into(),
            review: Some(PlanReviewComment {
                body: "Move the rehearsal.".into(),
                annotation_id: Some("date".into()),
                thread_id: Some("schedule".into()),
                messages: vec![forge_plan::PlanReviewMessage {
                    kind: forge_plan::PlanReviewMessageKind::Prompt,
                    body: "Is the hall open?".into(),
                    reply_index: 0,
                }],
            }),
            diff: None,
        }],
        question: None,
        answer: None,
        created_at_ms: 12,
    };
    let transaction = store.connection.unchecked_transaction()?;
    notice::record_plan_row(
        &transaction,
        history.path(),
        Some(10),
        &event.title,
        &event,
        None,
    )?;
    transaction.commit()?;
    let initial = expanded(&store, "session")?.context("missing exchange")?;
    let heading = block_containing(&initial, "Plan revision requested")?;
    assert!(
        !rows(&initial)
            .iter()
            .any(|row| row.contains("Is the hall open?"))
    );
    let opened = store
        .indexed_transcript_expansion_with_usage(
            "session",
            "1",
            &WidthProfile::default(),
            &HashSet::from([FoldId(heading.id.0.clone())]),
            SHOWN,
        )?
        .context("missing expanded revision")?;
    let question = block_containing(&opened, "Is the hall open?")?;
    assert!(matches!(
        opened.action.get(&TargetId(question.id.0.clone())),
        Some(TranscriptAction::PlanReview {
            thread_id: Some(thread),
            reply_index: Some(0),
            ..
        }) if thread == "schedule"
    ));
    let request = block_containing(&opened, "Move the rehearsal.")?;
    let comment = block_containing(&opened, "Calendar")?;
    assert!(
        comment
            .metadata
            .fold
            .iter()
            .any(|fold| fold.closed && fold.end.block == request.id)
    );
    assert!(matches!(
        opened.action.get(&TargetId(request.id.0.clone())),
        Some(TranscriptAction::PlanReview { revision: 2, annotation_id: Some(id), .. }) if id == "date"
    ));
    assert!(
        !rows(&opened)
            .iter()
            .any(|row| row.contains("Planner context"))
    );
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
        expanded.action.get(&TargetId("1:agents:fixture-child".into())),
        Some(TranscriptAction::AgentExchange { session_id, exchange_id })
            if session_id == "fixture-child" && exchange_id == "1"
    ));
    assert!(matches!(
        expanded.action.get(&TargetId("1:spawn:fixture-child".into())),
        Some(TranscriptAction::AgentExchange { session_id, exchange_id })
            if session_id == "fixture-child" && exchange_id == "1"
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

/// Find the selected block. Keep the version and body address opaque.
fn target(targets: Vec<SavedTranscriptTarget>, block: &str) -> Result<SavedTranscriptTarget> {
    for target in targets {
        if target.block_id.0 == block {
            return Ok(target);
        }
    }
    crate::error::bail!("missing target {block}")
}

#[test]
fn saved_check_run_expands_under_its_category() -> Result<()> {
    use crate::session::checks::CheckState;
    let (_history, mut store) = saved_history()?;
    let mut run = forge_exchange::test_support::check_run("lint-run", "session", "1", 1);
    let mut command = forge_exchange::test_support::command_check("compiler");
    command.state = CheckState::Running;
    command.started_at_ms = Some(1);
    run.commands.push(command);
    run.state = CheckState::Running;
    store.admit_live_check(&run, None)?;
    run.commands[0].state = CheckState::Failed;
    run.commands[0].completed_at_ms = Some(11);
    run.state = CheckState::Failed;
    run.completed_at_ms = Some(11);
    store.finish_live_check(&run, false)?;
    store.connection.execute(
        "UPDATE exchange_summary SET check_has_detail=1, check_run_count=1,
            check_definition_count=1 WHERE exchange_id=1",
        [],
    )?;
    deny_event_replay(&store)?;
    let width = WidthProfile::default();
    let (_, mut targets, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    for id in ["1:results:checks", "1:results:category:typecheck"] {
        let SavedTranscriptDetail::Ok {
            target: children, ..
        } = store.saved_transcript_detail("session", &width, SHOWN, target(targets, id)?)?
        else {
            crate::error::bail!("could not expand {id}");
        };
        targets = children;
    }
    let attempt = targets
        .into_iter()
        .find(|target| target.block_id.0.contains(":run:"))
        .context("missing compiler run")?;
    let SavedTranscriptDetail::Ok { block, .. } =
        store.saved_transcript_detail("session", &width, SHOWN, attempt)?
    else {
        crate::error::bail!("could not expand the saved run");
    };
    assert!(
        block
            .iter()
            .any(|row| row.text.rows().any(|line| line.contains("Output")))
    );
    Ok(())
}

/// A rendered heading alone cannot reveal a hidden child query when issuing a fold target.
#[test]
fn measured_agent_target_defers_child_details_until_expansion() -> Result<()> {
    let (_history, store) = saved_history()?;
    let connection = &store.connection;
    connection.execute(
        "UPDATE exchange_summary SET agent_completed_count = 1, agent_failed_count = 0,
            agent_cancelled_count = 0, agent_interrupted_count = 0 WHERE exchange_id = 1",
        [],
    )?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "agent" | "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let width = WidthProfile::default();
    let (_, targets, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    let agents = target(targets, "1:agents")?;

    deny_event_replay(&store)?;
    let SavedTranscriptDetail::Ok { block, .. } =
        store.saved_transcript_detail("session", &width, SHOWN, agents)?
    else {
        crate::error::bail!("could not expand measured agents");
    };
    assert!(block.iter().any(|row| row.id.0 == "1:agents:fixture-child"));
    Ok(())
}

/// Saved agents expand their typed records rather than legacy notice bodies.
#[test]
fn saved_agents_expand_typed_outcomes() -> Result<()> {
    let (_history, store) = saved_history()?;
    store.connection.execute(
        "UPDATE agent SET state = 'closed', finished_at_ms = 15 WHERE id = 'fixture-child'",
        [],
    )?;
    let width = WidthProfile::default();
    let entry = store
        .indexed_transcript_expansion_with_usage(
            "session",
            "1",
            &width,
            &HashSet::from([FoldId("1:agents".into())]),
            SHOWN,
        )?
        .context("missing saved exchange")?;
    let agent = entry
        .entry
        .block
        .iter()
        .find(|row| row.id.0 == "1:agents:fixture-child")
        .context("missing saved agent")?;
    assert!(agent.text.wire_rows()[0].contains("closed"));
    Ok(())
}

/// Saved agent rows display their stored line counts when both values are available.
#[test]
fn saved_agents_show_only_complete_line_counts() -> Result<()> {
    let (_history, store) = saved_history()?;
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "tool_call",
                column_name:
                    "file_changes_json" | "file_added_line_count" | "file_deleted_line_count",
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    let width = WidthProfile::default();
    let expanded = HashSet::from([FoldId("1:agents".into())]);
    for (counts, expected) in [
        ((Some(8), Some(0)), "2 files +8 -0"),
        ((Some(8), None), "2 files"),
        ((None, None), "2 files"),
    ] {
        store.connection.execute(
            "UPDATE agent SET file_changed_count = 2, file_added_line_count = ?1,
                              file_deleted_line_count = ?2 WHERE id = 'fixture-child'",
            rusqlite::params![counts.0, counts.1],
        )?;
        let entry = store
            .indexed_transcript_expansion_with_usage("session", "1", &width, &expanded, SHOWN)?
            .context("missing saved exchange")?;
        let agent = entry
            .entry
            .block
            .iter()
            .find(|row| row.id.0 == "1:agents:fixture-child")
            .context("missing saved agent")?;
        assert!(
            agent.text.wire_rows()[0].ends_with(expected),
            "{:?}",
            agent.text
        );
    }
    Ok(())
}

/// Addressing a nested call must recover its ancestors without rereading their bodies.
/// Only the storage fixture can deny those reads while opening the tool.
#[test]
fn tool_detail_skips_unrelated_prompt_response_and_notice_bodies() -> Result<()> {
    let (_history, store) = saved_history()?;
    let connection = &store.connection;
    connection.execute("UPDATE exchange_text SET kind = 0 WHERE id = 3", [])?;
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
        crate::error::bail!("could not expand the thought section");
    };
    let commentary = target(children, "exchange-text:3")?;
    let SavedTranscriptDetail::Ok {
        block,
        target: children,
        ..
    } = store.saved_transcript_detail("session", &width, SHOWN, commentary)?
    else {
        crate::error::bail!("could not expand the saved commentary");
    };
    let heading = block[0]
        .metadata
        .node
        .as_ref()
        .context("missing commentary node")?;
    assert_eq!(heading.parent.as_ref(), Some(&FoldId("1:exchange".into())));
    assert!(
        block
            .iter()
            .any(|row| row.text.rows().any(|line| line.contains("Steer text")))
    );
    for child in ["steer:8", "history-tools:8"] {
        let row = block
            .iter()
            .find(|row| row.id.0 == child)
            .context("missing activity")?;
        let node = row
            .metadata
            .node
            .as_ref()
            .context("missing activity node")?;
        assert_eq!(node.parent.as_ref(), Some(&heading.id));
        assert_eq!(
            row.metadata.layout.as_ref().map(|layout| layout.indent),
            Some(6)
        );
        if child == "history-tools:8" {
            assert!(
                !row.metadata.conceal.is_empty(),
                "Tools shows its marker twice"
            );
        }
    }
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
        crate::error::bail!("could not expand the tool");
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

/// Collapsed edits are usable when the referenced patch object is missing.
#[test]
fn saved_edits_heading_needs_only_its_summary() -> Result<()> {
    let (_history, store) = saved_history()?;
    store.connection.execute(
        "UPDATE exchange_summary SET edit_file_count=2, edit_added_line_count=4,
            edit_deleted_line_count=1, edit_comparison='incomplete', edit_object_id=?1
         WHERE exchange_id=1",
        ["0".repeat(64)],
    )?;
    store.connection.flush_prepared_statement_cache();
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "session_event",
                ..
            }
            | AuthAction::Read {
                table_name: "tool_call",
                column_name: "file_changes_json",
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    // Inspect the interactive transcript. The read-only preview removes empty fold ranges.
    let saved = store.indexed_transcript_summaries_with_usage(
        "session",
        &WidthProfile::default(),
        SHOWN,
    )?;
    let blocks = saved.entries.iter().flat_map(|entry| &entry.entry.block);
    let heading = blocks
        .clone()
        .find(|block| block.id.0 == "1:results:edits")
        .context("missing net edits heading")?;
    assert!(
        heading
            .text
            .rows()
            .any(|row| row.contains("Edits · 2 files +4 -1 · incomplete"))
    );
    assert!(heading.metadata.fold.iter().any(|fold| fold.closed));
    assert!(
        !blocks
            .into_iter()
            .any(|block| block.id.0 == "2:results:edits")
    );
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
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_stream_id,
              opening_text, opening_text_end_byte, workspace_path)
         VALUES (12, 'session', 1, 14, 0, 'running-opening', 'Still running', 13, 'workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (12);
         COMMIT;",
    )?;
    let (interrupted, _, _) = store.saved_transcript("session", &width, SHOWN, None)?;
    assert_eq!(
        interrupted
            .block
            .iter()
            .filter(|block| block.id.0 == "12:prompt")
            .count(),
        1
    );
    let heading = interrupted
        .block
        .iter()
        .find(|block| block.id.0 == "12:summary")
        .context("interrupted heading")?;
    assert!(heading.text.wire_rows().join(" ").contains("Interrupted"));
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
         UPDATE session SET source_turn_id = 11 WHERE id = 'fork-full';",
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
            .indexed_preview_window("fork-full", &width, SHOWN, 8)?
            .entries
            .len(),
        3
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
    // An earlier local clock reading must still leave the local opening after the fork.
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
         VALUES (13, 'fork-full', 3, 8, 16, 0, 'workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (13);
         COMMIT;",
    )?;
    let mixed = store.indexed_preview_window("fork-full", &width, SHOWN, 8)?;
    assert_eq!(
        mixed
            .entries
            .iter()
            .map(|row| row.entry.id.as_str())
            .collect::<Vec<_>>(),
        ["2", "1", "fork-notice:fork-full", "13"],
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
    let (saved, _, _) = store.saved_transcript("fork", &width, SHOWN, None)?;
    assert_eq!(saved.block.len(), 1);
    assert_eq!(saved.block[0].id.0, "fork-notice:fork");
    let preview = store.indexed_preview_window("fork", &width, SHOWN, 8)?;
    assert_eq!(preview.entries.len(), 1);
    assert_eq!(preview.entries[0].entry.id, "fork-notice:fork");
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

/// A full transcript cannot expose duplicate or missing notices at page boundaries.
#[test]
fn fork_notice_survives_single_entry_pages() -> Result<()> {
    let (_history, store) = saved_history()?;
    fork_at_last_turn(&store)?;
    store.connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
         VALUES (13, 'fork-full', 3, 10, 16, 0, 'workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (13);
         COMMIT;",
    )?;
    let width = WidthProfile::default();
    let mut before = None;
    for expected in ["13", "fork-notice:fork-full", "1", "2"] {
        let page = store.history_window(
            DisplayView {
                session_id: "fork-full",
                width: &width,
                heading_display: SHOWN,
            },
            HistorySource::Recorded,
            before,
            Some(1),
        )?;
        assert_eq!(page.entries.len(), 1);
        assert_eq!(page.entries[0].entry.id, expected);
        before = page.before;
    }
    assert!(before.is_none());
    Ok(())
}

/// Read the resumed selection and check its immediate source after an offline rename.
#[test]
fn nested_fork_preview_links_to_the_renamed_immediate_source() -> Result<()> {
    let (_history, store) = saved_history()?;
    fork_at_last_turn(&store)?;
    store.connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms, source_turn_id)
         VALUES ('nested', 'workspace', 'Nursery', 5, 'fork-full', 'mock', '{}', 0, 20, 20, 11);
         UPDATE session SET name = 'Renamed garden' WHERE id = 'fork-full';",
    )?;
    let preview = store.indexed_preview_window("nested", &WidthProfile::default(), SHOWN, 1)?;
    let entry = &preview.entries[0];
    assert_eq!(entry.entry.id, "fork-notice:nested");
    let divider = entry.entry.block.last().context("missing divider")?;
    assert_eq!(divider.text.row_count(), 1);
    let line = divider.text.row(0).context("missing row")?;
    assert!(line.starts_with('─') && line.ends_with('─'));
    assert!(line.contains("Forked from Renamed garden · "));
    assert_eq!(divider.metadata.decoration[0].capture, "ForgeMuted");
    store.connection.execute(
        "UPDATE session SET name = ? WHERE id = 'fork-full'",
        ["界".repeat(60)],
    )?;
    for columns in [8, 48] {
        let width = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let narrow = store.indexed_preview_window("nested", &width, SHOWN, 1)?;
        let blocks = &narrow.entries[0].entry.block;
        let divider = blocks.last().context("missing divider")?;
        assert_eq!(divider.text.row_count(), 1);
        let line = divider.text.row(0).context("missing row")?;
        assert!(width.cells(line, 0)? <= columns);
        assert!(line.contains('…'));
        if columns == 48 {
            assert!(line.contains("… · "));
        }
    }
    assert!(matches!(
        entry.action.get(&TargetId("fork-source:fork-full".into())),
        Some(TranscriptAction::Session { session_id }) if session_id == "fork-full"
    ));
    Ok(())
}

/// Display output cannot reveal an extra SQL statement or write during a saved load.
#[test]
fn fork_notice_adds_no_sql_statements_on_saved_load() -> Result<()> {
    let (_history, store) = saved_history()?;
    fork_at_last_turn(&store)?;
    seed_long_saved_history(&store)?;
    let mut measurements = Vec::new();
    for session_id in ["aside-full", "fork-full", "session"] {
        let preview = measure_saved_read(&store, session_id, "preview", || {
            let page =
                store.indexed_preview_window(session_id, &WidthProfile::default(), SHOWN, 8)?;
            assert_eq!(page.entries.len(), 8);
            Ok(())
        })?;
        let resumed = measure_saved_read(&store, session_id, "resume", || {
            open_saved_window(&store, session_id)
        })?;
        measurements.push((preview, resumed));
    }
    assert_eq!(measurements[0].0, measurements[1].0, "preview statements");
    assert_eq!(measurements[0].1, measurements[1].1, "resume statements");
    Ok(())
}

fn seed_long_saved_history(store: &SqliteStore) -> Result<()> {
    store.connection.execute_batch(
        "BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms, source_turn_id)
         VALUES ('aside-full', 'workspace', 'Aside full', 1, 'session', 'mock', '{}', 0, 15, 15, 11);
         WITH RECURSIVE sequence(id) AS (VALUES(100) UNION ALL SELECT id+1 FROM sequence WHERE id<299)
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               workspace_path, opening_stream_id, opening_text, opening_text_end_byte)
         SELECT id, 'session', 3, 5, 6, 0, 'workspace', 'seed:' || id, 'Catalog the seeds', 17 FROM sequence;
         INSERT INTO exchange_summary (exchange_id, opening_text_end_byte)
         SELECT id, 17 FROM exchange WHERE id >= 100;
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         SELECT id, id, 'mock', 2, 5, 6 FROM exchange WHERE id >= 100;
         COMMIT;",
    )?;
    Ok(())
}

fn open_saved_window(store: &SqliteStore, session_id: &str) -> Result<()> {
    let mut presentation =
        crate::session::presentation::session::SessionPresentation::new(session_id.into());
    if session_id == "session" {
        presentation.mark_root_history();
    }
    let opened = presentation.open_attachment_window(
        store,
        DocumentId("transcript".into()),
        ViewId("view".into()),
        WidthProfile::default(),
        Some(8),
    )?;
    assert!(opened.history_pending);
    Ok(())
}

fn measure_saved_read(
    store: &SqliteStore,
    session_id: &str,
    operation: &str,
    read: impl FnOnce() -> Result<()>,
) -> Result<usize> {
    thread_local! {
        static STATEMENTS: Cell<usize> = const { Cell::new(0) };
    }
    let connection = &store.connection;
    let changes = connection.total_changes();
    STATEMENTS.set(0);
    connection.trace_v2(
        TraceEventCodes::SQLITE_TRACE_STMT,
        Some(|event| {
            if let TraceEvent::Stmt(..) = event {
                STATEMENTS.update(|count| count + 1);
            }
        }),
    );
    let start = Instant::now();
    let result = read();
    let elapsed = start.elapsed();
    connection.trace_v2(TraceEventCodes::empty(), None);
    assert_eq!(connection.total_changes(), changes, "saved timeline writes");
    result?;
    let statements = STATEMENTS.get();
    eprintln!("{session_id} {operation} took {elapsed:?} and executed {statements} statements");
    Ok(statements)
}

/// Seed immutable evidence that the editor cannot produce through public operations.
fn saved_history() -> Result<(tempfile::TempDir, SqliteStore)> {
    let history = tempfile::tempdir()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "open an isolated history fixture through the production store"
    )]
    let store = crate::history::SqliteStore::open(history.path())?;
    let connection = &store.connection;
    connection.execute_batch(
        "PRAGMA foreign_keys = ON;
         BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('session', 'workspace', 'Conversation', 0, 'mock', '{}', 0, 1, 10);
         INSERT INTO exchange (id, session_id, state, opened_at_ms,
             closed_at_ms, opening_kind, opening_input_id, opening_stream_id,
             history_disposition, retracted_at_ms, workspace_path)
         VALUES (1, 'session', 3, 10, 12, 0, 'user-input', 'opening', 0, NULL, 'workspace'),
                (2, 'session', 6, 9, 12, 0, NULL, NULL, 0, NULL, 'workspace'),
                (3, 'session', 3, 10, 12, 0, NULL, NULL, 1, NULL, 'workspace'),
                (4, 'session', 5, 10, 12, 0, NULL, NULL, 0, 12, 'workspace');
         UPDATE exchange SET opening_text = 'hello', opening_text_end_byte = 5 WHERE id = 1;
         INSERT INTO exchange_summary (exchange_id) SELECT id FROM exchange;
         UPDATE exchange_summary SET opening_text_end_byte = 5,
             response_stream_id = 'answer', response_text_end_byte = 5, response_text = 'world!',
             response_at_ms = 11, thinking_has_detail = 1,
             exchange_elapsed_ms = 4000, tool_count = 1, tool_success_count = 1,
             tool_duration_ms = 1900, token_input_count = 200,
             token_cached_input_count = 100, response_token_output_count = 60,
             response_duration_ms = 9000, response_timing_complete = 1,
             estimated_model_active_ms = 2000, token_output_count = 60,
             context_before = 0, context_after = 58700, agent_completed_count = 1,
             agent_revision = 1, question_pending_count = 1
         WHERE exchange_id = 1;
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
             settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('fork', 'workspace', 'Fork', 5, 'session', 'mock', '{}', 0, 12, 12);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, access_label)
         VALUES (10, 1, 'mock', 2, 10, 12, 'rx'),
                (11, 1, 'mock', 2, 13, 14, 'rxw');
         UPDATE session SET source_turn_id = 10 WHERE id = 'fork';
         INSERT INTO agent (exchange_id, id, origin_turn_id, invocation_key, native_id, identity_json,
                            nickname, model_id, state, started_at_ms, finished_at_ms)
         VALUES (1, 'fixture-child', 10, 'fixture-call', 'child', '{}',
                 'Research', 'fixture-model', 'completed', 11, 12);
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
                     'null', '[]', 1, 11, 6, NULL);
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
             UPDATE exchange_summary SET check_latest_state = 5,
                 file_edits_unavailable_reason = 0, file_edits_diagnostic = 'Fixture patch error'
             WHERE exchange_id = 1;
         COMMIT;",
    )?;
    Ok((history, store))
}
