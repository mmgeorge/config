use anyhow::{Context, Result};
use forge_buffer::width::WidthProfile;
use rusqlite::{Connection, params};

use super::{
    HistoryPresentation, SessionEntry, TextBlock, document_page, exchange_page, read_body,
    session_page,
};
use crate::buffer::transcript::TranscriptRenderer;
use crate::storage::event_store::{compaction, content, schema};
use crate::timeline::{SessionEventKind, TimelineEntry};

#[test]
fn indexed_reads_keep_file_actions_and_lazily_open_their_tools() -> Result<()> {
    use crate::{
        buffer::projection::TranscriptAction,
        exchange::{ExchangeOutcome, ExchangeState},
        storage::event_store::{
            exchange::{ExchangeOwner, PendingWork},
            message,
            tool::{ToolOpening, ToolOwner},
            turn::{TurnOwner, TurnTiming},
        },
        turn::{MessageKind, ToolKind},
    };
    use forge_buffer::identity::TargetId;
    use forge_provider_api::{
        AgentMessageRole, InspectableArguments, InstructionRead, ItemId, MessageClassification,
        ToolDescriptor,
    };

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0)",
        [],
    )?;
    let owner = ExchangeOwner {
        session_id: "source",
        exchange_id: "exchange",
    };
    owner.open(&transaction, 1, ExchangeState::Running)?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "exchange",
        turn_id: "turn",
    };
    turn.request(&transaction, 2)?;
    turn.observe_timing(
        &transaction,
        2,
        TurnTiming {
            native_started_at_ms: Some(2),
            observed_duration_ms: None,
            access_label: None,
        },
    )?;
    let commentary = message::MessageOwner {
        turn,
        item_id: "commentary",
    }
    .open(
        &transaction,
        3,
        message::Placement::Commentary,
        &message::Opening {
            native_item_id: ItemId::new("commentary")?,
            kind: MessageKind::Assistant,
            classification: MessageClassification::Known(AgentMessageRole::Commentary),
            pending_check_ids: Vec::new(),
            body: message::BodyVersion { byte_end: 14 },
        },
        "Read the setup",
    )?;
    let tool = |id, now| {
        ToolOwner { turn, item_id: id }.open(
            &transaction,
            now,
            &ToolOpening {
                native_item_id: ItemId::new(id)?,
                kind: ToolKind::ToolCall,
                descriptor: ToolDescriptor {
                    semantics: Default::default(),
                    name: "read".into(),
                    title: "Read file".into(),
                    arguments: InspectableArguments::new(serde_json::json!({})),
                },
                runtime: None,
            },
        )
    };
    let earlier_tool = tool("first", 4)?;
    let instruction = "exchange:turn:1:instruction:/workspace/AGENTS.md";
    let skill = "exchange:turn:1:skill:setup";
    for (kind, id, details) in [
        (
            "instruction_read",
            instruction,
            crate::codec::to_string(&InstructionRead {
                path: "/workspace/AGENTS.md".into(),
                file_name: "AGENTS.md".into(),
            })?,
        ),
        (
            "skill_read",
            skill,
            crate::codec::to_string(&crate::skill::SkillRead {
                resource_id: "setup".into(),
                name: "Setup".into(),
                path: "/workspace/setup/SKILL.md".into(),
                tool_id: "first".into(),
            })?,
        ),
    ] {
        transaction.execute(
            "INSERT INTO session_event(session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
             VALUES ('source', 'exchange', 'turn', ?1, ?2, 5, ?3)",
            params![id, kind, details],
        )?;
    }
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms, parent_id, fork_event_id)
         VALUES ('read-fork', '.', '', '{}', 'codex', '{}', 0, 0, 0, 'source', last_insert_rowid())",
        [],
    )?;
    let latest_tool = tool("second", 6)?;
    let remaining: Vec<_> = (0..70).map(|index| format!("remaining-{index}")).collect();
    for id in &remaining {
        tool(id, 6)?;
    }
    owner.close(
        &transaction,
        7,
        ExchangeOutcome::Complete,
        None,
        PendingWork::default(),
    )?;
    transaction.commit()?;

    let width = WidthProfile::default();
    let thought = format!("history-thought:{commentary}");
    let expanded = |fold: &[&str]| -> Result<_> {
        use forge_buffer::identity::FoldId;
        store
            .indexed_transcript_expansion(
                "source",
                "exchange",
                &width,
                &fold.iter().map(|id| FoldId((*id).into())).collect(),
            )?
            .context("missing addressed exchange")
    };
    let summary = store
        .indexed_transcript_summaries("source", &width)?
        .context("missing history")?;
    let [entry] = summary.entries.as_slice() else {
        panic!("expected one collapsed exchange");
    };
    assert!(entry.entry.block.iter().all(|block| block.id.0 != thought));
    let activity = "exchange:exchange";
    let activity_only = expanded(&[activity])?;
    assert!(
        activity_only
            .entry
            .block
            .iter()
            .any(|block| block.id.0 == thought)
    );
    assert!(
        activity_only
            .entry
            .block
            .iter()
            .any(|block| block.id.0 == skill)
    );
    for (id, expected_path) in [
        (instruction, "/workspace/AGENTS.md"),
        (skill, "/workspace/setup/SKILL.md"),
    ] {
        assert!(matches!(activity_only.action.get(&TargetId(id.into())),
            Some(TranscriptAction::File { path, line: 1, column: None }) if path == expected_path));
    }
    let tools = format!("history-tools:{commentary}");
    let thought_only = expanded(&[activity, &thought])?;
    assert!(
        thought_only
            .entry
            .block
            .iter()
            .any(|block| block.id.0 == tools)
    );
    assert!(thought_only.tool.is_empty());
    let tools_open = expanded(&[activity, &thought, &tools])?;
    assert_eq!(tools_open.tool.len(), 72);
    let first_tool = format!(
        "{}:tool",
        crate::buffer::identity::DisplayId::indexed(earlier_tool)
    );
    let second_tool = format!(
        "{}:tool",
        crate::buffer::identity::DisplayId::indexed(latest_tool)
    );
    let expected = [
        thought.as_str(),
        tools.as_str(),
        first_tool.as_str(),
        second_tool.as_str(),
        instruction,
        skill,
    ];
    let rows: Vec<_> = tools_open
        .entry
        .block
        .iter()
        .filter_map(|block| {
            expected
                .contains(&block.id.0.as_str())
                .then_some(block.id.0.as_str())
        })
        .collect();
    assert_eq!(rows, expected);

    let fork = store
        .indexed_transcript_summaries("read-fork", &width)?
        .context("missing fork")?;
    let [origin] = fork.entries.as_slice() else {
        panic!("fork transcript contains inherited activity");
    };
    assert_eq!(origin.entry.id, "read-fork:fork-origin");
    assert!(
        origin
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Forked from source"))
    );
    assert!(
        matches!(origin.action.get(&TargetId("read-fork:fork-origin".into())),
        Some(TranscriptAction::Session { session_id }) if session_id == "source")
    );
    assert!(
        store
            .indexed_transcript_summary("read-fork", "exchange", &width)?
            .is_none()
    );
    store.connection.execute(
        "UPDATE session SET name = 'Current parent name' WHERE id = 'source'",
        [],
    )?;
    let renamed = store
        .indexed_transcript_summaries("read-fork", &width)?
        .context("missing renamed parent")?;
    assert!(
        renamed.entries[0]
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Forked from Current parent name"))
    );
    Ok(())
}

#[test]
fn indexed_task_notices_page_visible_states_and_keep_the_live_identity() -> Result<()> {
    use crate::{
        buffer::session::SessionPresentation,
        storage::terminal::{TerminalCommit, commit_indexed},
        timeline::{SessionEventRecord, TimelineOwner},
    };
    use forge_buffer::identity::{DocumentId, ViewId};

    let data = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(data.path())?;
    store.connection().execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange(id, session_id, state) VALUES ('retired-owner', 'source', 'complete');",
    )?;
    let notice = |id: &str, message: &str, now_ms| SessionEventRecord {
        id: id.into(),
        session_id: "source".into(),
        owner: TimelineOwner::session("source"),
        created_at_ms: now_ms,
        detail: SessionEventKind::TaskAdvancement {
            message: message.into(),
        },
    };
    let retained = SessionEventRecord {
        detail: SessionEventKind::TaskFinished {
            outcome: crate::task::TaskOutcome {
                id: crate::task::TaskId::fresh(),
                kind: crate::task::TaskKind::Goal,
                title: "Task progress retained".into(),
                state: crate::task::TaskOutcomeState::Cancelled,
                summary: "Task cleared".into(),
            },
        },
        ..notice("source:progress", "", 1)
    };
    store.save_session_event(&retained)?;
    store.save_session_event(&notice(
        "source:retired-progress",
        "Task progress before rollback",
        2,
    ))?;
    let entered = "plan_acceptance:enter";
    let revision = "plan_acceptance:revision";
    let request =
        |id: &str, message: &str, time| notice(&format!("source:terminal:{id}"), message, time);
    store.record_task_terminal_request(
        "source",
        entered,
        None,
        &"enter",
        Some(request(entered, "Approval pending", 3)),
    )?;
    store.record_task_terminal_request(
        "source",
        revision,
        None,
        &"revision",
        Some(request(revision, "Revision pending", 4)),
    )?;

    let transaction = store.connection.transaction()?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms, parent_id, fork_event_id)
         VALUES ('child', '.', '', '{}', 'mock', '{}', 0, 0, 0, 'source',
           (SELECT max(event_id) FROM session_event WHERE session_id = 'source'))",
        [],
    )?;
    for (id, execution_started) in [(entered, true), (revision, false)] {
        commit_indexed(
            &transaction,
            "source",
            TerminalCommit {
                id: id.into(),
                result: serde_json::json!({ "execution_started": execution_started }),
            },
        )?;
    }
    transaction.execute(
        "INSERT INTO session_event(session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         SELECT session_id, 'retired-owner', item_id, 'task_timeline_retired', 7,
                json_object('source_event_id', event_id)
         FROM session_event WHERE session_id = 'source' AND item_id = 'source:retired-progress' AND kind = 'task_timeline'",
        [],
    )?;
    transaction.commit()?;

    let width = WidthProfile::default();
    let rows = |entries: &[crate::buffer::projection::ProjectedEntry]| {
        entries
            .iter()
            .flat_map(|entry| &entry.entry.block)
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n")
    };
    let first = store
        .indexed_transcript_page("source", None, 1, &width)?
        .context("missing indexed page")?;
    assert_eq!(first.entries.len(), 1);
    assert_eq!(
        first.entries[0].entry.id,
        format!("source:terminal:{entered}")
    );
    assert!(rows(&first.entries).contains("Approved plan entered execution"));
    let next = first
        .next
        .context("the older progress notice must have a cursor")?;
    let older = store
        .indexed_transcript_page("source", Some(next), 1, &width)?
        .context("missing older page")?;
    assert_eq!(older.entries[0].entry.id, retained.id);
    assert_eq!(older.next, None);
    let child = store
        .indexed_transcript_page("child", None, 8, &width)?
        .context("missing child page")?;
    let child = rows(&child.entries);
    assert!(child.contains("Approval pending"));
    assert!(child.contains("Revision pending"));
    assert!(child.contains("Task progress before rollback"));
    assert!(!child.contains("Approved plan entered execution"));

    let mut presentation = SessionPresentation::new("source".into());
    let document = DocumentId("task-notices".into());
    let opened = presentation.open_with_history(
        &store,
        document.clone(),
        ViewId("task-notice-view".into()),
        width.clone(),
    )?;
    assert!(
        opened
            .transcript
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .all(|row| !row.contains("Approved plan entered execution"))
    );
    presentation.reconcile(vec![TimelineEntry::SessionEvent {
        id: retained.id.clone(),
        created_at_ms: retained.created_at_ms,
        event: retained.clone(),
    }])?;
    presentation.sync(&document, opened.transcript.revision)?;
    let occurrences = presentation
        .snapshot(&document)?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .filter(|row| row.contains("Task progress retained"))
        .count();
    assert_eq!(occurrences, 1);
    Ok(())
}

#[test]
fn indexed_open_registers_all_collapsed_exchanges_in_the_document() -> Result<()> {
    use crate::exchange::{ExchangeOutcome, ExchangeState};
    use crate::storage::event_store::exchange::{ExchangeOwner, PendingWork};
    use forge_buffer::identity::{DocumentId, ViewId};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0)",
        [],
    )?;
    for index in 0..96 {
        let id = format!("exchange-{index}");
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: &id,
        };
        owner.open(&transaction, index, ExchangeState::Running)?;
        owner.close(
            &transaction,
            index,
            ExchangeOutcome::Complete,
            None,
            PendingWork::default(),
        )?;
    }
    transaction.commit()?;
    let mut presentation = crate::buffer::session::SessionPresentation::new("source".into());
    let opened = presentation.open_with_history(
        &store,
        DocumentId("indexed-document".into()),
        ViewId("indexed-view".into()),
        WidthProfile::default(),
    )?;
    assert_ne!(opened.history_has_older, Some(true));
    let exchanges: Vec<_> = opened
        .transcript
        .block
        .iter()
        .filter(|block| block.id.0.ends_with(":summary"))
        .collect();
    assert_eq!(exchanges.len(), 96);
    assert_eq!(exchanges[0].id.0, "exchange-0:summary");
    assert_eq!(exchanges[95].id.0, "exchange-95:summary");
    Ok(())
}

#[test]
fn indexed_pages_supply_stable_entries_to_the_transcript_document() -> Result<()> {
    use forge_buffer::identity::DocumentId;

    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'open');",
    )?;
    let opening = event(&transaction, "exchange_opened", None, Some("opening"))?;
    let older = event(&transaction, "steering_confirmed", None, Some("older"))?;
    let newer = event(&transaction, "steering_confirmed", None, Some("newer"))?;
    content::append(&transaction, "opening", 0, "Open this task.")?;
    content::append(&transaction, "older", 0, "First follow-up.")?;
    content::append(&transaction, "newer", 0, "Second follow-up.")?;

    let width = WidthProfile::default();
    let first = document_page(
        &transaction,
        std::path::Path::new("."),
        "source",
        None,
        2,
        &width,
        HistoryPresentation::Transcript,
    )?;
    assert_eq!(first.entries.len(), 1);
    assert_eq!(
        first.entries[0].entry.id,
        format!("history-event:{opening}")
    );
    assert_eq!(
        first.entries[0].entry.block[1].id.0,
        format!("history-event:{newer}")
    );
    let second = document_page(
        &transaction,
        std::path::Path::new("."),
        "source",
        first.next,
        2,
        &width,
        HistoryPresentation::Transcript,
    )?;
    assert_eq!(second.entries.len(), 1);
    assert_eq!(
        second.entries[0].entry.id,
        format!("history-event:{opening}")
    );
    assert_eq!(
        second.entries[0].entry.block[0].id.0,
        format!("history-event:{older}")
    );
    assert!(second.next.is_none());

    let document = crate::buffer::document::TranscriptDocument::initialize(
        DocumentId("indexed-transcript".into()),
        "source".into(),
        0,
        first.entries.into_iter().map(|entry| entry.entry).collect(),
    )?;
    document.snapshot()?;
    Ok(())
}

#[test]
fn indexed_authored_bodies_keep_their_nodes_and_page_past_unicode_boundaries() -> Result<()> {
    use crate::{
        buffer::{sections::PAGE_BYTES, session::SessionPresentation},
        exchange::{ExchangeOutcome, ExchangeState},
        storage::event_store::{
            exchange, message,
            turn::{TurnOwner, TurnTiming},
        },
        turn::MessageKind,
    };
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::node::NodeKind;
    use forge_provider_api::{AgentMessageRole, ItemId, MessageClassification};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0)",
        [],
    )?;
    let exchange = exchange::ExchangeOwner {
        session_id: "source",
        exchange_id: "exchange",
    };
    let large = |prefix: &str, padding: &str, before_unicode: &str, tail: &str| {
        let size = PAGE_BYTES - prefix.len() - before_unicode.len() - 2;
        let mut body = padding.repeat(size.div_ceil(padding.len()));
        body.truncate(size);
        format!("{prefix}{body}{before_unicode}Ã°Å¸â„¢â€š {tail}")
    };
    let prompt = large("prompt beginning\n", "placeholder ", "\n", "prompt end");
    exchange.open_with_prompt(
        &transaction,
        1,
        &exchange::Opening {
            ordinal: 1,
            state: ExchangeState::Running,
            prompt_id: None,
            approval_mode: None,
            access_label: Some("rx".into()),
            input: exchange::OpeningInput::UserText,
        },
        Some(exchange::OpeningText::Dispatched(&prompt)),
    )?;
    transaction.commit()?;

    let width = WidthProfile::default();
    let preview = store
        .indexed_session_preview("source", 8, &width)?
        .context("opening preview is missing")?;
    let opening_prompt = preview
        .entries
        .iter()
        .flat_map(|entry| &entry.entry.block)
        .find(|block| {
            block
                .text
                .rows()
                .any(|row| row.starts_with("● prompt beginning"))
        })
        .context("preview is missing the admitted prompt")?;
    assert_eq!(
        opening_prompt.metadata.marker_highlight.as_deref(),
        Some("ForgeHarnessReadOnlyPrompt")
    );

    let transaction = store.connection.transaction()?;
    event(
        &transaction,
        "steering_confirmed",
        Some("earlier"),
        Some("earlier"),
    )?;
    content::append(&transaction, "earlier", 0, "Earlier steering")?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "exchange",
        turn_id: "turn",
    };
    turn.request(&transaction, 2)?;
    turn.observe_timing(
        &transaction,
        2,
        TurnTiming {
            native_started_at_ms: Some(2),
            observed_duration_ms: None,
            access_label: Some("rx".into()),
        },
    )?;
    let message = message::MessageOwner {
        turn,
        item_id: "response",
    };
    let response = large("response beginning\n\n<!--", " ", "-->\n\n", "response end");
    let response_event = message.open(
        &transaction,
        3,
        message::Placement::Message,
        &message::Opening {
            native_item_id: ItemId::new("response")?,
            kind: MessageKind::Assistant,
            classification: MessageClassification::Known(AgentMessageRole::Response),
            pending_check_ids: Vec::new(),
            body: message::BodyVersion {
                byte_end: response.len(),
            },
        },
        &response,
    )?;
    exchange.close(
        &transaction,
        4,
        ExchangeOutcome::Complete,
        None,
        exchange::PendingWork::default(),
    )?;
    transaction.commit()?;

    let document = DocumentId("paged-authored".into());
    let view = ViewId("paged-authored-view".into());
    let mut presentation = SessionPresentation::new("source".into());
    let opened =
        presentation.open_with_history(&store, document.clone(), view.clone(), width.clone())?;
    let prompt_id = forge_buffer::identity::BlockId("exchange:prompt".into());
    let response_id = super::block_id(response_event);
    for (id, kind) in [
        (prompt_id.0.as_str(), NodeKind::Message),
        ("exchange:summary", NodeKind::Exchange),
    ] {
        let node = opened
            .transcript
            .block
            .iter()
            .find(|block| block.id.0 == id)
            .and_then(|block| block.metadata.node.as_ref())
            .context("authored node is missing")?;
        assert_eq!(node.kind, kind);
    }
    let merged = presentation.snapshot(&document)?;
    assert!(
        !merged
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Earlier steering"))
    );
    let prompt_block = merged
        .block
        .iter()
        .find(|block| block.id == prompt_id)
        .context("missing retained prompt")?;
    assert_eq!(prompt_block.metadata.fold[0].end.block, prompt_id);
    assert!(
        prompt_block
            .text
            .rows()
            .any(|row| row.starts_with("● prompt beginning"))
    );
    assert_eq!(
        prompt_block.metadata.marker_highlight.as_deref(),
        Some("ForgeHarnessReadOnlyPrompt")
    );
    assert!(
        !merged
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("response end"))
    );

    // A replacement after opening must not mix its bytes into the visible old prefix.
    let transaction = store.connection.transaction()?;
    let previous = message.body(&transaction, i64::MAX)?;
    message.replace(&transaction, 4, &previous, "replacement response")?;
    transaction.commit()?;

    for (sequence, identity, action) in [
        (1, &response_id, "load_more"),
        (2, &prompt_id, "set_expansion"),
        (3, &prompt_id, "load_more"),
    ] {
        let snapshot = presentation.snapshot(&document)?;
        let generation = snapshot
            .block
            .iter()
            .find(|block| block.id == *identity)
            .and_then(|block| block.metadata.node.as_ref())
            .context("current authored node is missing")?
            .generation;
        presentation.dispatch(serde_json::from_value(serde_json::json!({
            "operation": "node", "document": document, "view": view, "sequence": sequence,
            "node": identity.0, "generation": generation, "action": action,
            "expanded": true, "rows": 48, "width": width,
        }))?)?;
    }
    let complete = presentation.snapshot(&document)?;
    let contains = |id, text| {
        complete
            .block
            .iter()
            .any(|block| &block.id == id && block.text.rows().any(|row| row.contains(text)))
    };
    assert!(contains(&response_id, "Ã°Å¸â„¢â€š response end"));
    assert!(!contains(&response_id, "replacement response"));
    assert!(contains(&prompt_id, "Ã°Å¸â„¢â€š prompt end"));
    assert!(contains(&prompt_id, "● prompt beginning"));
    let prompt_block = complete
        .block
        .iter()
        .find(|block| block.id == prompt_id)
        .context("expanded prompt is missing")?;
    assert_eq!(
        prompt_block.metadata.marker_highlight.as_deref(),
        Some("ForgeHarnessReadOnlyPrompt")
    );
    Ok(())
}

#[test]
fn shares_one_budget_between_notice_and_exchange_continuations() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'open');",
    )?;
    let opening = event(&connection, "exchange_opened", None, None)?;
    let older = event(&connection, "steering_confirmed", None, None)?;
    let newer = event(&connection, "steering_confirmed", None, None)?;
    connection.execute(
        "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details)
         VALUES ('source', 'source:task', 'task_timeline', 0, ?1)",
        [crate::codec::to_string(
            &crate::timeline::SessionEventRecord {
                id: "source:task".into(),
                session_id: "source".into(),
                owner: crate::timeline::TimelineOwner::session("source"),
                created_at_ms: 0,
                detail: SessionEventKind::TaskAdvancement {
                    message: "Updated".into(),
                },
            },
        )?],
    )?;

    let first = session_page(&connection, "source", None, 2)?;
    let [
        SessionEntry::Exchange {
            root,
            continued: false,
            page,
        },
        SessionEntry::Notice {
            notice: TimelineEntry::SessionEvent { event, .. },
            has_summary: false,
        },
    ] = first.entries.as_slice()
    else {
        panic!("expected the exchange opening and task notice");
    };
    assert_eq!(root.event.event_id, opening);
    assert!(page.rows.is_empty());
    assert!(
        matches!(&event.detail, SessionEventKind::TaskAdvancement { message } if message == "Updated")
    );
    let second = session_page(&connection, "source", first.next, 1)?;
    let [
        SessionEntry::Exchange {
            continued: true,
            page,
            ..
        },
    ] = second.entries.as_slice()
    else {
        panic!("expected one continued exchange");
    };
    assert_eq!(page.rows[0].entry.introduction.event_id, newer);
    let third = session_page(&connection, "source", second.next, 1)?;
    let [
        SessionEntry::Exchange {
            continued: true,
            page,
            ..
        },
    ] = third.entries.as_slice()
    else {
        panic!("expected final continued exchange");
    };
    assert_eq!(page.rows[0].entry.introduction.event_id, older);
    assert_eq!(third.next, None);
    Ok(())
}

#[test]
fn session_compaction_keeps_its_opening_and_fetches_summary_on_demand() -> Result<()> {
    use crate::buffer::session::SessionPresentation;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_provider_api::{Compaction, CompactionState};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);",
    )?;
    let scope = compaction::Scope {
        session_id: "source",
        exchange_id: None,
        turn_id: None,
    };
    let started = Compaction {
        id: "operation".into(),
        thread_id: "thread".into(),
        state: CompactionState::Running,
        manual: true,
        started_at_ms: None,
        completed_at_ms: None,
        result: Default::default(),
    };
    let opening = compaction::retain(&transaction, scope, started.clone(), 1)?;
    let mut completed = started;
    completed.state = CompactionState::Completed;
    let prefix = "summary beginning\n\n<!--";
    let suffix = "-->\n\n";
    let padding = " ".repeat(64 * 1024 - prefix.len() - suffix.len() - 2);
    completed.result.summary_content =
        Some(format!("{prefix}{padding}{suffix}Ã°Å¸â„¢â€š summary end"));
    compaction::retain(&transaction, scope, completed, 2)?;

    let page = session_page(&transaction, "source", None, 1)?;
    let [
        SessionEntry::Notice {
            notice: TimelineEntry::SessionEvent { event, .. },
            has_summary: true,
        },
    ] = page.entries.as_slice()
    else {
        panic!("expected one compaction notice");
    };
    assert_eq!(event.id, format!("history-event:{}", opening.event_id));
    assert_eq!(event.created_at_ms, 1);
    let SessionEventKind::Compaction { compaction } = &event.detail else {
        panic!("expected compaction state");
    };
    assert_eq!(compaction.state, CompactionState::Completed);
    assert!(compaction.result.summary_content.is_none());
    assert_eq!(
        read_body(&transaction, "source", opening.event_id, 0, 7)?
            .unwrap()
            .content,
        b"summary"
    );
    assert_eq!(page.next, None);
    transaction.execute(
        "INSERT INTO session_event (session_id, kind, occurred_at_ms, details)
         VALUES ('source', 'session_renamed', 3, ?1)",
        [r#"{"name":"Moved"}"#],
    )?;
    transaction.commit()?;

    let document = DocumentId("indexed-compaction".into());
    let view = ViewId("compaction-view".into());
    let width = WidthProfile::default();
    let mut presentation = SessionPresentation::new("source".into());
    presentation.open_with_history(&store, document.clone(), view.clone(), width.clone())?;

    let node = format!("history-event:{}", opening.event_id);
    let expand = |presentation: &mut SessionPresentation, sequence, action| -> Result<()> {
        let snapshot = presentation.snapshot(&document)?;
        let heading = snapshot
            .block
            .iter()
            .find(|block| block.id.0 == node)
            .context("compaction heading is missing")?;
        let generation = heading
            .metadata
            .node
            .as_ref()
            .context("compaction node is missing")?
            .generation;
        presentation.dispatch(serde_json::from_value(serde_json::json!({
            "operation": "node", "document": document, "view": view, "sequence": sequence,
            "node": node, "generation": generation, "action": action, "expanded": true,
            "rows": 48, "width": width,
        }))?)?;
        Ok(())
    };
    let rows = |presentation: &SessionPresentation| -> Result<String> {
        Ok(presentation
            .snapshot(&document)?
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n"))
    };
    assert!(!rows(&presentation)?.contains("summary beginning"));
    expand(&mut presentation, 1, "set_expansion")?;
    let first = rows(&presentation)?;
    assert!(first.contains("summary beginning"), "{first}");
    assert!(!first.contains("summary end"));
    expand(&mut presentation, 2, "load_more")?;
    let complete = rows(&presentation)?;
    assert!(complete.contains("Ã°Å¸â„¢â€š summary end"), "{complete}");
    Ok(())
}

#[test]
fn projects_visible_prompt_and_fixed_tool_anchor_without_hydrating_bodies() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'open');",
    )?;
    let opening = event(&transaction, "exchange_opened", None, None)?;
    let commentary = event(&transaction, "commentary_opened", None, None)?;
    let first = event(&transaction, "tool_opened", Some("first"), None)?;
    event(&transaction, "turn_requested", None, None)?;
    let second = event(&transaction, "tool_opened", Some("second"), None)?;
    let steer = event(&transaction, "steering_confirmed", None, Some("prompt"))?;
    content::append(&transaction, "prompt", 0, "Please proceed.")?;
    event(&transaction, "tool_output", Some("first"), Some("output"))?;
    content::append(&transaction, "output", 0, "late bytes")?;

    let page = exchange_page(&transaction, "source", opening, None, 3)?;
    assert_eq!(
        page.next_before_event_id,
        Some(super::transcript::SourcePosition::at(first))
    );
    assert_eq!(page.rows[0].entry.introduction.event_id, first);
    assert_eq!(page.rows[0].commentary_event_id, Some(commentary));
    assert_eq!(page.rows[1].entry.introduction.event_id, second);
    assert_eq!(page.rows[1].commentary_event_id, None);
    assert_eq!(page.rows[2].entry.introduction.event_id, steer);
    let output = page.rows[0].body().unwrap().read(&transaction, 5, 5)?;
    assert_eq!(output.content, b"bytes");
    assert_eq!(
        read_body(&transaction, "source", first, 5, 5)?,
        Some(output)
    );
    assert!(read_body(&transaction, "source", second, 0, 5)?.is_none());

    let body = page.rows[2].body().unwrap().read(&transaction, 0, 15)?;
    let width = WidthProfile::default();
    let renderer = TranscriptRenderer::new(&width)?;
    let TextBlock::Prompt(block) = page.rows[2].text_role()?.render(
        &renderer,
        super::block_id(page.rows[2].entry.introduction.event_id),
        std::str::from_utf8(&body.content)?,
        None,
    )?
    else {
        panic!("confirmed steering uses prompt layout");
    };
    assert_eq!(block.id.0, format!("history-event:{steer}"));
    assert!(block.text.row_count() > 0);
    Ok(())
}

#[test]
fn restarted_steering_keeps_its_row_and_resolves_consumption_at_the_fork_cutoff() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'running');",
    )?;
    let opening = event(&transaction, "exchange_opened", None, None)?;
    let receipt = "accepted-steering";
    let steering = event(
        &transaction,
        "steering_unconfirmed",
        Some(receipt),
        Some("input"),
    )?;
    content::append(&transaction, "input", 0, "Keep the audit output.")?;
    let original_finish = event(&transaction, "turn_finished", None, None)?;
    let restart = event(&transaction, "turn_requested", None, None)?;
    let consumed = event(
        &transaction,
        "steering_restart_consumed",
        Some(receipt),
        None,
    )?;
    let tool = event(&transaction, "tool_opened", Some("restart-tool"), None)?;
    let restarted_finish = event(&transaction, "turn_finished", None, None)?;
    for (child, cutoff) in [("before", original_finish), ("after", restarted_finish)] {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'source', ?2)",
            params![child, cutoff],
        )?;
    }

    let width = WidthProfile::default();
    let renderer = TranscriptRenderer::new(&width)?;
    for (session, marker, revision) in [
        ("before", "ForgeHarnessUnconfirmedPrompt", None),
        ("after", "ForgeHarnessPrompt", Some(consumed)),
        ("source", "ForgeHarnessPrompt", Some(consumed)),
    ] {
        let page = exchange_page(&transaction, session, opening, Some(consumed), 1)?;
        let [row] = page.rows.as_slice() else {
            panic!("expected the original steering row");
        };
        assert_eq!(row.entry.introduction.event_id, steering);
        assert_eq!(
            row.entry.revision.as_ref().map(|event| event.event_id),
            revision
        );
        assert_eq!(
            super::transcript::entry(&transaction, session, steering)?.as_ref(),
            Some(&row.entry)
        );
        assert!(super::transcript::entry(&transaction, session, consumed)?.is_none());
        let body = row.body().unwrap().read(&transaction, 0, 30)?;
        assert_eq!(body.content, b"Keep the audit output.");
        let TextBlock::Prompt(block) = row.text_role()?.render(
            &renderer,
            super::block_id(row.entry.introduction.event_id),
            std::str::from_utf8(&body.content)?,
            None,
        )?
        else {
            panic!("expected prompt layout");
        };
        assert_eq!(block.id.0, format!("history-event:{steering}"));
        assert_eq!(
            block.metadata.layout.unwrap().marker.unwrap().capture,
            marker
        );
    }

    let latest = exchange_page(&transaction, "source", opening, None, 2)?;
    assert_eq!(
        latest
            .rows
            .iter()
            .map(|row| row.entry.introduction.event_id)
            .collect::<Vec<_>>(),
        [steering, tool],
    );
    assert_eq!(latest.rows[1].group_event_id, Some(restart));
    Ok(())
}

#[test]
fn open_fork_output_view_reads_late_output_and_replacement() -> Result<()> {
    use forge_buffer::identity::DocumentId;
    use forge_provider_api::{InspectableArguments, ItemId, ToolDescriptor, turn::TurnOutcome};

    use crate::{
        buffer::{identity::DisplayId, output::OutputDocument},
        storage::event_store::{
            tool::{ToolOpening, ToolOutput, ToolOwner},
            turn::{TurnFinish, TurnOwner},
        },
        turn::ToolKind,
    };

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'source', 'running');",
    )?;
    event(&transaction, "exchange_opened", None, None)?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "exchange",
        turn_id: "turn",
    };
    turn.request(&transaction, 1)?;
    let open_tool = |owner: ToolOwner<'_>| {
        owner.open(
            &transaction,
            2,
            &ToolOpening {
                native_item_id: ItemId::new(owner.item_id)?,
                kind: ToolKind::CommandExecution,
                descriptor: ToolDescriptor {
                    name: "exec".into(),
                    title: owner.item_id.into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(serde_json::Value::Null),
                },
                runtime: None,
            },
        )
    };
    let late = ToolOwner {
        turn,
        item_id: "late",
    };
    let replaced = ToolOwner {
        turn,
        item_id: "replaced",
    };
    let late_call = DisplayId::indexed(open_tool(late)?);
    let replaced_call = DisplayId::indexed(open_tool(replaced)?);
    replaced.output(
        &transaction,
        3,
        "initial",
        ToolOutput::Append {
            offset: 0,
            text: "obsolete\n",
        },
    )?;
    let cutoff = turn.finish(
        &transaction,
        3,
        &TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms, parent_id, fork_event_id)
         VALUES ('child', '.', '', '{}', 'codex', '{}', 0, 0, 0, 'source', ?1)",
        [cutoff],
    )?;
    transaction.commit()?;

    let page = store
        .indexed_transcript_page("child", None, 10, &WidthProfile::default())?
        .context("missing indexed transcript")?;
    let tools = &page.entries[0].tool;
    let transaction = store.connection.transaction()?;
    let tail = "x".repeat(65_536);
    let late_text = format!("late output\n{tail}\n");
    late.output(
        &transaction,
        4,
        "late",
        ToolOutput::Append {
            offset: 0,
            text: &late_text,
        },
    )?;
    replaced.output(
        &transaction,
        5,
        "replacement",
        ToolOutput::Replace {
            previous_stream_id: Some("initial"),
            text: "replacement output\n",
        },
    )?;
    transaction.commit()?;

    let open_output = |call: DisplayId| {
        let tool = tools
            .get(&call)
            .context("tool opening is outside the fork")?;
        OutputDocument::new(
            DocumentId(format!("output:{call}")),
            tool.complete_snapshot(),
        )
    };
    let mut replaced_output = open_output(replaced_call)?;
    assert!(
        !replaced_output
            .demand(replaced_output.snapshot().revision)?
            .more
    );
    assert_eq!(
        replaced_output.snapshot().block[0].text.row(0),
        Some("replacement output")
    );

    let mut late_output = open_output(late_call)?;
    assert!(late_output.demand(late_output.snapshot().revision)?.more);
    assert_eq!(
        late_output.snapshot().block[0].text.row(0),
        Some("late output")
    );
    let transaction = store.connection.transaction()?;
    late.output(
        &transaction,
        6,
        "empty",
        ToolOutput::Replace {
            previous_stream_id: Some("late"),
            text: "",
        },
    )?;
    transaction.commit()?;
    assert!(!late_output.demand(late_output.snapshot().revision)?.more);
    assert_eq!(
        late_output.snapshot().block[1].text.row(0),
        Some(tail.as_str())
    );
    let mut reopened_output = open_output(late_call)?;
    assert!(
        !reopened_output
            .demand(reopened_output.snapshot().revision)?
            .more
    );
    assert!(reopened_output.snapshot().block.is_empty());
    Ok(())
}

#[test]
fn indexed_history_projects_interrupted_exchange_and_exchange_compaction() -> Result<()> {
    use forge_provider_api::{Compaction, CompactionState};

    use crate::{
        exchange::{ExchangeOutcome, ExchangeState},
        storage::event_store::{
            exchange::{ExchangeOwner, PendingWork},
            turn::InterruptionCause,
        },
    };

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(directory.path())?;
    let transaction = store.connection.transaction()?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', '', '{}', 'codex', '{}', 0, 0, 0)",
        [],
    )?;
    let exchange = ExchangeOwner {
        session_id: "source",
        exchange_id: "exchange",
    };
    exchange.open(&transaction, 1, ExchangeState::Running)?;
    let compaction = compaction::retain(
        &transaction,
        compaction::Scope {
            session_id: "source",
            exchange_id: Some("exchange"),
            turn_id: None,
        },
        Compaction {
            id: "compact".into(),
            thread_id: "thread".into(),
            state: CompactionState::Completed,
            manual: true,
            started_at_ms: Some(1),
            completed_at_ms: Some(2),
            result: Default::default(),
        },
        2,
    )?;
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                              created_at_ms, updated_at_ms, parent_id, fork_event_id)
         VALUES ('child', '.', '', '{}', 'codex', '{}', 0, 0, 0, 'source', ?1)",
        [compaction.event_id],
    )?;
    exchange.close(
        &transaction,
        3,
        ExchangeOutcome::Interrupted,
        Some(InterruptionCause::OwnerLost),
        PendingWork::default(),
    )?;
    transaction.commit()?;

    let heading = |session_id: &str| -> Result<Vec<String>> {
        let page = store
            .indexed_transcript_page(session_id, None, 10, &WidthProfile::default())?
            .context("missing indexed transcript")?;
        Ok(page
            .entries
            .into_iter()
            .flat_map(|entry| entry.entry.block)
            .flat_map(|block| block.text.rows().map(str::to_owned).collect::<Vec<_>>())
            .collect())
    };
    let source = heading("source")?;
    assert!(source.iter().any(|row| row.contains("Interrupted")));
    assert!(source.iter().any(|row| row.contains("Context compacted")));
    let child = heading("child")?;
    assert!(child.iter().all(|row| !row.contains("Interrupted")));
    assert!(child.iter().any(|row| row.contains("Context compacted")));
    Ok(())
}

#[test]
fn indexed_restarted_turns_keep_the_prompt_and_activity_without_restart_rows() -> Result<()> {
    use forge_provider_api::{
        AgentMessageRole, ItemId, MessageClassification, ProviderEvent, TurnAddress, TurnEvent,
        TurnResult,
        turn::{TurnCompletionReason, TurnStarted},
    };

    use crate::{
        exchange::Exchange,
        session::SessionStore,
        storage::{
            SqliteStore,
            event_store::{message, turn::TurnOwner},
            test::{event_history, running_exchange, seed_event_turn_request, session},
        },
        turn::{MessageKind, TurnOutcome, test_support::address},
    };

    let directory = tempfile::tempdir()?;
    let mut store = event_history(directory.path())?;
    store.save_session(&session("session", "."))?;
    let mut exchange = running_exchange("restart-access");
    store.save_event_exchange_opening(&exchange)?;

    let start = |store: &mut SqliteStore,
                 exchange: &mut Exchange,
                 address: &TurnAddress,
                 label,
                 at|
     -> Result<()> {
        let started = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(at)),
        };
        let start = exchange
            .observe_provider_evidence(&address.scope.clone().into(), &started, at, Vec::new())?
            .turn_start
            .context("missing acknowledged turn start")?;
        exchange.turn_mut(address)?.record_access_label(Some(label));
        assert!(store.save_native_turn_start(exchange, &start)?);
        Ok(())
    };
    let fork = |store: &SqliteStore, id: &str| -> Result<()> {
        store.connection().execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'session',
                     (SELECT max(event_id) FROM session_event WHERE session_id = 'session'))",
            [id],
        )?;
        Ok(())
    };
    let finish = |store: &mut SqliteStore,
                  exchange: &mut Exchange,
                  address: &TurnAddress,
                  outcome,
                  at|
     -> Result<()> {
        let receipt = crate::provider::test_support::completed_turn(
            address.scope.clone(),
            TurnResult::new(outcome, at, None, Vec::new(), Vec::new(), None)?,
        )?;
        let terminal = exchange
            .prepare_terminal_turn(address, &receipt, at)?
            .context("missing terminal turn")?;
        store.save_terminal_turn(exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
        Ok(())
    };

    let original = address(&exchange, "original");
    seed_event_turn_request(&store, &original.scope, 19)?;
    start(&mut store, &mut exchange, &original, "rxw", 20)?;
    finish(
        &mut store,
        &mut exchange,
        &original,
        TurnOutcome::Interrupted,
        25,
    )?;

    let restart = address(&exchange, "restart");
    seed_event_turn_request(&store, &restart.scope, 29)?;
    fork(&store, "before-start")?;
    start(&mut store, &mut exchange, &restart, "rx", 30)?;
    fork(&store, "after-start")?;

    finish(
        &mut store,
        &mut exchange,
        &restart,
        TurnOutcome::Interrupted,
        35,
    )?;
    let unchanged = address(&exchange, "unchanged");
    seed_event_turn_request(&store, &unchanged.scope, 39)?;
    start(&mut store, &mut exchange, &unchanged, "rx", 40)?;
    finish(
        &mut store,
        &mut exchange,
        &unchanged,
        TurnOutcome::Interrupted,
        45,
    )?;
    let changed = address(&exchange, "changed");
    seed_event_turn_request(&store, &changed.scope, 49)?;
    start(&mut store, &mut exchange, &changed, "r", 50)?;
    finish(
        &mut store,
        &mut exchange,
        &changed,
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        55,
    )?;
    let continuation = address(&exchange, "continuation");
    seed_event_turn_request(&store, &continuation.scope, 59)?;
    start(&mut store, &mut exchange, &continuation, "rxw", 60)?;
    let transaction = store.connection.transaction()?;
    let turn = TurnOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
        turn_id: continuation.scope.turn_id.as_str(),
    };
    let text = "Working after the restart";
    let item = message::MessageOwner {
        turn,
        item_id: "activity",
    }
    .open(
        &transaction,
        61,
        message::Placement::Commentary,
        &message::Opening {
            native_item_id: ItemId::new("activity")?,
            kind: MessageKind::Assistant,
            classification: MessageClassification::Known(AgentMessageRole::Commentary),
            pending_check_ids: Vec::new(),
            body: message::BodyVersion {
                byte_end: text.len(),
            },
        },
        text,
    )?;
    transaction.commit()?;
    drop(store);

    let reopened = event_history(directory.path())?;
    let width = WidthProfile::default();
    for session_id in ["before-start", "after-start"] {
        let page = reopened
            .indexed_session_preview(session_id, 8, &width)?
            .context("indexed fork preview is unavailable")?;
        let [origin] = page.entries.as_slice() else {
            panic!("fork preview contains inherited exchanges");
        };
        assert_eq!(origin.entry.id, format!("{session_id}:fork-origin"));
        assert!(
            origin
                .entry
                .block
                .iter()
                .all(|block| !block.id.0.starts_with("restart-access:"))
        );
    }
    let local = reopened
        .indexed_session_preview("session", 8, &width)?
        .context("indexed local preview is unavailable")?;
    let [entry] = local.entries.as_slice() else {
        panic!("expected local exchange");
    };
    let blocks = &entry.entry.block;
    let opening = blocks
        .iter()
        .position(|block| block.text.rows().any(|row| row.starts_with("● work")))
        .context("missing opening prompt")?;
    let activity = blocks
        .iter()
        .position(|block| block.id.0.ends_with(":activity"))
        .context("missing exchange activity heading")?;
    assert!(opening < activity);
    assert!(
        blocks
            .iter()
            .all(|block| !block.id.0.starts_with("restart-access:restart:"))
    );

    let newest = reopened
        .indexed_transcript_page("session", None, 2, &width)?
        .context("missing initial page")?;
    let activity_id = super::block_id(item);
    assert!(
        newest
            .entries
            .iter()
            .flat_map(|entry| &entry.entry.block)
            .any(|block| block.id == activity_id)
    );

    Ok(())
}

#[test]
fn indexed_late_steering_acceptance_uses_the_follow_up_source_slot() -> Result<()> {
    indexed_steering_uses_the_observed_source_slot(NativeSteeringOrder::LateAcceptance)
}

#[test]
fn indexed_steering_hydrates_the_source_slot_before_late_response_completion() -> Result<()> {
    indexed_steering_uses_the_observed_source_slot(NativeSteeringOrder::LateResponseCompletion)
}

#[test]
fn indexed_acknowledged_steering_is_visible_at_the_first_native_echo() -> Result<()> {
    indexed_steering_uses_the_observed_source_slot(NativeSteeringOrder::AcceptedBeforeEcho)
}

#[derive(Clone, Copy)]
enum NativeSteeringOrder {
    LateAcceptance,
    LateResponseCompletion,
    AcceptedBeforeEcho,
}

fn indexed_steering_uses_the_observed_source_slot(order: NativeSteeringOrder) -> Result<()> {
    use std::{collections::HashMap, sync::Arc};

    use crate::{
        buffer::{
            identity::DisplayRegistry,
            projection::{self, ProjectionSource},
        },
        exchange::{Exchange, InputIntent, NativeInputSourceEdit, command::InputId},
        input::{InputIntent as QueueIntent, InputRoute},
        provider::{
            ProviderCatalogRequest, ProviderInput, SessionId,
            session_execution::AcceptedInputDelivery, submission::SubmissionStore,
        },
        session::SessionStore,
        storage::{
            SqliteStore,
            event_store::prompt::{Admission, Delivery, Draft, PromptKey, Submission, Transition},
            test::{event_history, running_exchange, seed_event_turn_request, session},
        },
        turn::test_support::address,
    };
    use forge_provider_api::{
        AgentMessageRole, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageClassification,
        MessageCompletion, MessageOutcome, ProviderEvent, TurnEvent, UserMessageStart,
        message::AgentMessageStart, turn::TurnStarted,
    };

    let response_completed_before_echo =
        !matches!(order, NativeSteeringOrder::LateResponseCompletion);
    let acknowledged_before_echo = matches!(order, NativeSteeringOrder::AcceptedBeforeEcho);
    let directory = tempfile::tempdir()?;
    let mut store = event_history(directory.path())?;
    store.save_session(&session("session", "."))?;
    let mut exchange = running_exchange("late-follow-up");
    store.save_event_exchange_opening(&exchange)?;
    let address = address(&exchange, "turn");
    let scope = address.scope.clone().into();
    seed_event_turn_request(&store, &address.scope, 9)?;
    let start = exchange
        .observe_provider_evidence(
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(10)),
            },
            10,
            Vec::new(),
        )?
        .turn_start
        .context("missing started turn")?;
    assert!(store.save_native_turn_start(&exchange, &start)?);

    let item = |id: &str, event| -> Result<_> {
        Ok(ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new(id)?,
            event,
        })
    };
    let start_response = |id, text: &str| {
        item(
            id,
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: text.to_owned().into(),
                classification: MessageClassification::Known(AgentMessageRole::Response),
            })),
        )
    };
    let finish_response = |id, text: &str| {
        item(
            id,
            ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                text: text.to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
        )
    };
    let write_response =
        |store: &mut SqliteStore, exchange: &mut Exchange, event: ProviderEvent, now| {
            let observed = exchange.observe_provider_evidence(&scope, &event, now, Vec::new())?;
            store.event_save_message(
                exchange,
                &observed.message.context("missing response evidence")?,
            )
        };
    let original = "Original answer before the native echo";
    let prompt = "Follow-up prompt acknowledged late";
    let later = "Answer recorded before the acknowledgement";
    write_response(
        &mut store,
        &mut exchange,
        start_response("original-answer", original)?,
        11,
    )?;
    if response_completed_before_echo {
        write_response(
            &mut store,
            &mut exchange,
            finish_response("original-answer", original)?,
            12,
        )?;
    }

    let id = InputId::new("steer")?;
    let submissions = SubmissionStore::open(
        directory.path(),
        Arc::new(crate::trace::TraceStore::open(directory.path())?),
    )?;
    let receipt = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: exchange.session_id.clone(),
            workspace: ".".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::from_user_text(prompt),
        forge_providers::registry::nonselectable_id().context("missing fixture provider")?,
        Some(id.as_str().to_owned()),
    )?;
    receipt.bind_steering_scope(receipt.record()?.attempt_id, address.scope.clone())?;
    let owner = SessionId::from("session");
    let key = PromptKey {
        session_id: &owner,
        id: &id,
    };
    let transaction = store.connection.transaction()?;
    key.admit(
        &transaction,
        &Draft {
            text: prompt.into(),
            attachments: Vec::new(),
        },
        Some(Admission {
            intent: QueueIntent::Auto,
            ordinal: 0,
            submission: &Submission::default(),
            delivery_attachments: None,
        }),
    )?;
    key.transition(
        &transaction,
        Transition::Send {
            exchange_id: &address.scope.exchange_id,
            delivery: Delivery {
                route: InputRoute::Steering,
                receipt: Some(receipt.receipt_id().clone()),
            },
        },
    )?;
    transaction.commit()?;
    receipt.sending(None)?;
    receipt.accepted(None)?;

    let acknowledge = |store: &mut SqliteStore, exchange: &mut Exchange, now| -> Result<_> {
        let prepared = exchange.prepare_accepted_input(
            &address.scope,
            id.as_str().into(),
            receipt.receipt_id().clone(),
            InputIntent::user_text(prompt.into()),
            prompt.into(),
            AcceptedInputDelivery::Steering,
            now,
        )?;
        let edit = exchange
            .accepted_input_source_edit(&prepared)
            .context("missing source placement")?;
        store.save_addressed_input_acceptance(
            exchange,
            &address.scope,
            receipt.receipt_id(),
            prepared.prompt(exchange),
            edit,
            now,
        )?;
        Ok(exchange.apply_prepared_input(prepared).clone())
    };
    let pin = |store: &SqliteStore, alias: &str| -> Result<()> {
        store.connection().execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'session',
                     (SELECT max(event_id) FROM session_event WHERE session_id = 'session'))",
            [alias],
        )?;
        Ok(())
    };
    if acknowledged_before_echo {
        assert!(acknowledge(&mut store, &mut exchange, 12)?.is_awaiting_consumption());
        pin(&store, "before-native-echo")?;
    }
    let early = item(
        "early-echo",
        ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
            text: prompt.into(),
            submission_id: Some(receipt.receipt_id().clone()),
        })),
    )?;
    let observed = exchange.observe_provider_evidence(&scope, &early, 13, Vec::new())?;
    let edit = observed
        .native_input
        .as_ref()
        .and_then(|edit| edit.source.as_ref());
    if acknowledged_before_echo {
        assert!(
            matches!(edit, Some(NativeInputSourceEdit::MoveConsumed { id: moved, .. }) if moved == id.as_str())
        );
    } else {
        assert!(
            matches!(edit, Some(NativeInputSourceEdit::Append { follows_response, .. })
            if *follows_response == response_completed_before_echo)
        );
    }
    let evidence = observed
        .message
        .as_ref()
        .zip(observed.native_input.as_ref());
    assert!(store.save_addressed_native_input(&exchange, evidence)?);
    if acknowledged_before_echo {
        assert!(store.save_addressed_native_input(&exchange, evidence)?);
        assert!(
            exchange
                .input_node(id.as_str())
                .context("missing consumed steer")?
                .consumption
                .is_consumed()
        );
        pin(&store, "after-native-echo")?;
        let complete = item(
            "early-echo",
            ItemEvent::Completed(ItemCompletion::UserMessage(MessageCompletion {
                text: prompt.to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
        )?;
        let observed = exchange.observe_provider_evidence(&scope, &complete, 14, Vec::new())?;
        assert!(
            store.save_addressed_native_input(
                &exchange,
                observed
                    .message
                    .as_ref()
                    .zip(observed.native_input.as_ref())
            )? || store.save_addressed_message_lifecycle(&exchange, observed.message.as_ref())?
        );

        let reopened = event_history(directory.path())?;
        let expected = format!("{}:follow-up:{}:prompt", exchange.id, id.as_str());
        for (session_id, visible) in [
            ("before-native-echo", false),
            ("after-native-echo", true),
            ("session", true),
        ] {
            let page = reopened
                .indexed_transcript_page(session_id, None, 10, &WidthProfile::default())?
                .context("missing indexed history at the native cutoff")?;
            let shown = page
                .entries
                .iter()
                .flat_map(|entry| &entry.entry.block)
                .filter(|block| block.id.0 == expected)
                .count();
            assert_eq!(
                shown,
                usize::from(visible),
                "unexpected steering visibility in {session_id}"
            );
        }
        return Ok(());
    }
    if !response_completed_before_echo {
        write_response(
            &mut store,
            &mut exchange,
            finish_response("original-answer", original)?,
            14,
        )?;
    }
    write_response(
        &mut store,
        &mut exchange,
        start_response("later-answer", later)?,
        14,
    )?;
    write_response(
        &mut store,
        &mut exchange,
        finish_response("later-answer", later)?,
        15,
    )?;
    pin(&store, "before-late-acceptance")?;

    let follow_up_at = response_completed_before_echo.then_some(13);
    assert_eq!(
        acknowledge(&mut store, &mut exchange, 16)?.follow_up_at_ms,
        follow_up_at
    );
    let reopened = event_history(directory.path())?;
    let restored = reopened
        .load_exchange(&exchange.id)?
        .context("missing exchange after reloading steering")?;
    assert_eq!(
        restored
            .input_node(id.as_str())
            .context("restored steer is missing")?
            .follow_up_at_ms,
        follow_up_at
    );
    assert_eq!(restored.has_follow_up(), response_completed_before_echo);
    if !response_completed_before_echo {
        let page = reopened
            .indexed_transcript_page("session", None, 10, &WidthProfile::default())?
            .context("missing indexed history after late response completion")?;
        let [entry] = page.entries.as_slice() else {
            panic!("expected one exchange");
        };
        assert!(
            entry
                .entry
                .block
                .iter()
                .any(|block| block.text.rows().any(|row| row.contains(prompt)))
        );
        assert!(
            entry
                .entry
                .block
                .iter()
                .all(|block| !block.id.0.contains(":follow-up:"))
        );
        return Ok(());
    }
    let section = format!("{}:follow-up:{}", exchange.id, id.as_str());
    let width = WidthProfile::default();
    let live = projection::project(
        ProjectionSource::Exchange(&exchange),
        &width,
        16,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut DisplayRegistry::default(),
    )?;
    let opening = format!("{section}:prompt");
    assert!(live.entry.block.iter().any(|block| block.id.0 == opening));
    let activity = format!("{section}:exchange");
    let text_order = |blocks: &[forge_buffer::block::BufferBlock], text: &str| {
        blocks
            .iter()
            .position(|block| block.text.rows().any(|row| row.contains(text)))
    };
    assert!(text_order(&live.entry.block, prompt) < text_order(&live.entry.block, later));

    let owner = super::exchange::ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let tail = exchange
        .source_node(exchange.source_node_count() - 1)
        .context("live exchange has no source tail")?;
    super::exchange::source::verify_tail(reopened.connection(), owner, Some(tail))?;
    let before = reopened
        .indexed_transcript_page("before-late-acceptance", None, 12, &width)?
        .context("missing history before the canonical acknowledgement")?;
    let [before] = before.entries.as_slice() else {
        panic!("expected one inherited execution");
    };
    assert!(text_order(&before.entry.block, prompt).is_none());
    assert!(text_order(&before.entry.block, later).is_some());

    let after = reopened
        .indexed_transcript_page("session", None, 12, &width)?
        .context("missing reopened execution")?;
    let indexed: Vec<_> = after
        .entries
        .into_iter()
        .flat_map(|entry| entry.entry.block)
        .collect();
    let first = text_order(&indexed, original).context("missing original answer")?;
    let follow_up = text_order(&indexed, prompt).context("missing confirmed follow-up")?;
    let next = text_order(&indexed, later).context("missing follow-up answer")?;
    assert!(
        first < follow_up && follow_up < next,
        "late acknowledgement displaced the follow-up source slot"
    );
    assert_eq!(indexed[follow_up].id.0, opening);
    assert!(indexed.iter().any(|block| {
        block
            .metadata
            .node
            .as_ref()
            .is_some_and(|node| node.id.0 == activity)
    }));

    Ok(())
}

#[test]
fn indexed_late_dispatched_prompt_precedes_its_first_native_content() -> Result<()> {
    indexed_dispatched_prompt_uses_its_native_boundary(false)
}

#[test]
fn indexed_recovered_dispatched_prompt_uses_its_original_native_boundary() -> Result<()> {
    indexed_dispatched_prompt_uses_its_native_boundary(true)
}

fn indexed_dispatched_prompt_uses_its_native_boundary(recover: bool) -> Result<()> {
    use std::{collections::HashMap, sync::Arc};

    use crate::{
        buffer::{
            identity::DisplayRegistry,
            projection::{self, ProjectionSource},
        },
        exchange::{
            AcceptedInputSourceEdit, Exchange, ExchangeNode, InputIntent, command::InputId,
        },
        input::{InputIntent as QueueIntent, InputRoute},
        provider::{
            ProviderCatalogRequest, ProviderInput, SessionId, events::HarnessEvent,
            session_execution::AcceptedInputDelivery, submission::SubmissionStore,
        },
        session::SessionStore,
        storage::{
            SqliteStore,
            event_store::prompt::{Admission, Delivery, Draft, PromptKey, Submission, Transition},
            test::{event_history, running_exchange, seed_event_turn_request, session},
        },
        turn::{
            TurnOutcome,
            test_support::{address, message, message_completed},
        },
    };
    use forge_provider_api::{
        AgentMessageRole, Compaction, CompactionState, ProviderEvent, TurnAddress, TurnEvent,
        TurnResult,
        turn::{TurnCompletionReason, TurnStarted},
    };

    let directory = tempfile::tempdir()?;
    let mut store = event_history(directory.path())?;
    store.save_session(&session("session", "."))?;
    let mut exchange = running_exchange("late-dispatch");
    store.save_event_exchange_opening(&exchange)?;

    let start =
        |store: &mut SqliteStore, exchange: &mut Exchange, turn: &TurnAddress, at| -> Result<()> {
            let event = ProviderEvent::Turn {
                thread_id: turn.thread_id.clone(),
                turn_id: turn.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(at)),
            };
            let observed = exchange.observe_provider_evidence(
                &turn.scope.clone().into(),
                &event,
                at,
                Vec::new(),
            )?;
            let start = observed.turn_start.context("native turn did not start")?;
            assert!(store.save_native_turn_start(exchange, &start)?);
            Ok(())
        };
    let observe = |store: &mut SqliteStore, exchange: &mut Exchange, event, at| -> Result<()> {
        let HarnessEvent::Native { scope, event, .. } = event else {
            unreachable!("native fixture")
        };
        let observed = exchange.observe_provider_evidence(&scope, &event, at, Vec::new())?;
        store.event_save_message(
            exchange,
            &observed.message.context("message was not observed")?,
        )
    };
    let pin = |store: &SqliteStore, alias: &str| -> Result<()> {
        store.connection().execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'session',
                     (SELECT max(event_id) FROM session_event WHERE session_id = 'session'))",
            [alias],
        )?;
        Ok(())
    };

    let original = address(&exchange, "original");
    seed_event_turn_request(&store, &original.scope, 9)?;
    start(&mut store, &mut exchange, &original, 10)?;
    let earlier = "Original response before dispatch";
    observe(
        &mut store,
        &mut exchange,
        message(
            &original,
            "original-answer",
            Some(AgentMessageRole::Response),
            earlier,
        ),
        11,
    )?;
    observe(
        &mut store,
        &mut exchange,
        message_completed(&original, "original-answer", earlier),
        12,
    )?;
    let completion = crate::provider::test_support::completed_turn(
        original.scope.clone(),
        TurnResult::new(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            13,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?,
    )?;
    let terminal = exchange
        .prepare_terminal_turn(&original, &completion, 13)?
        .context("turn did not finish")?;
    store.save_terminal_turn(&exchange, &terminal)?;
    exchange.apply_terminal_turn(&terminal);

    let successor = address(&exchange, "successor");
    seed_event_turn_request(&store, &successor.scope, 14)?;
    let compaction = Compaction {
        id: "context-before-native-content".into(),
        thread_id: original.thread_id.as_str().to_owned(),
        state: CompactionState::Completed,
        manual: true,
        started_at_ms: Some(15),
        completed_at_ms: Some(16),
        result: Default::default(),
    };
    store.open_indexed_restart_compaction(&exchange, &compaction, 16)?;
    let compaction_id = ExchangeNode::compaction_id(&exchange.id, &compaction);
    exchange.observe_compaction(compaction, 16);
    start(&mut store, &mut exchange, &successor, 17)?;
    let first_output = "Successor response before acceptance";
    observe(
        &mut store,
        &mut exchange,
        message(
            &successor,
            "successor-answer",
            Some(AgentMessageRole::Response),
            first_output,
        ),
        18,
    )?;
    observe(
        &mut store,
        &mut exchange,
        message_completed(&successor, "successor-answer", first_output),
        19,
    )?;

    let input = InputId::new("dispatched-steer")?;
    let prompt = "A dispatched prompt acknowledged after its answer";
    let journal = SubmissionStore::open(
        directory.path(),
        Arc::new(crate::trace::TraceStore::open(directory.path())?),
    )?;
    let receipt = journal.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: exchange.session_id.clone(),
            workspace: ".".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::from_user_text(prompt),
        forge_providers::registry::nonselectable_id().context("missing fixture provider")?,
        Some(input.as_str().to_owned()),
    )?;
    receipt.bind_steering_fallback(receipt.record()?.attempt_id, successor.scope.clone())?;
    let owner = SessionId::from("session");
    let key = PromptKey {
        session_id: &owner,
        id: &input,
    };
    let transaction = store.connection.transaction()?;
    key.admit(
        &transaction,
        &Draft {
            text: prompt.into(),
            attachments: Vec::new(),
        },
        Some(Admission {
            intent: QueueIntent::Auto,
            ordinal: 0,
            submission: &Submission::default(),
            delivery_attachments: None,
        }),
    )?;
    key.transition(
        &transaction,
        Transition::Send {
            exchange_id: &successor.scope.exchange_id,
            delivery: Delivery {
                route: InputRoute::Turn,
                receipt: Some(receipt.receipt_id().clone()),
            },
        },
    )?;
    transaction.commit()?;
    receipt.sending(None)?;
    pin(&store, "before-dispatch-acceptance")?;
    receipt.accepted(None)?;

    let prepared = exchange.prepare_accepted_input(
        &successor.scope,
        input.as_str().into(),
        receipt.receipt_id().clone(),
        InputIntent::user_text(prompt.into()),
        prompt.into(),
        AcceptedInputDelivery::TurnPrompt,
        20,
    )?;
    assert_eq!(prepared.prompt(&exchange).follow_up_at_ms, Some(20));
    let edit = exchange
        .accepted_input_source_edit(&prepared)
        .context("missing dispatch placement")?;
    let AcceptedInputSourceEdit::Insert(gap) = edit else {
        panic!("dispatch should insert before existing content");
    };
    assert_eq!(gap.previous, Some(compaction_id.as_str()));
    assert!(
        gap.next
            .is_some_and(|next| next.contains(":turn:2:content:"))
    );
    if recover {
        let transaction = store.connection.transaction()?;
        SqliteStore::retain_event_prompt_acceptance(
            &transaction,
            &successor.scope,
            &receipt.record()?,
            &input,
            false,
            20,
        )?;
        assert_eq!(
            key.get(&transaction)?
                .context("dispatch queue entry disappeared")?
                .state,
            super::super::prompt::State::Sending
        );
        transaction.commit()?;
        pin(&store, "before-recovered-source")?;
        let transaction = store.connection.transaction()?;
        SqliteStore::restore_event_prompt_acceptance(
            &transaction,
            directory.path(),
            &successor.scope,
            &receipt.record()?,
            &input,
            20,
        )?;
        transaction.commit()?;
    } else {
        store.save_addressed_input_acceptance(
            &exchange,
            &successor.scope,
            receipt.receipt_id(),
            prepared.prompt(&exchange),
            edit,
            20,
        )?;
        let replay = exchange.prepare_accepted_input(
            &successor.scope,
            input.as_str().into(),
            receipt.receipt_id().clone(),
            InputIntent::user_text(prompt.into()),
            prompt.into(),
            AcceptedInputDelivery::TurnPrompt,
            21,
        )?;
        let replay_edit = exchange
            .accepted_input_source_edit(&replay)
            .context("missing replay placement")?;
        store.save_addressed_input_acceptance(
            &exchange,
            &successor.scope,
            receipt.receipt_id(),
            replay.prompt(&exchange),
            replay_edit,
            21,
        )?;
    }
    exchange.apply_prepared_input(prepared);
    pin(&store, "after-dispatch-acceptance")?;

    let width = WidthProfile::default();
    let live = projection::project(
        ProjectionSource::Exchange(&exchange),
        &width,
        20,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut DisplayRegistry::default(),
    )?;
    let section = format!("{}:follow-up:{}", exchange.id, input.as_str());
    let opening = format!("{section}:prompt");
    let activity = format!("{section}:exchange");
    let position = |blocks: &[forge_buffer::block::BufferBlock], text: &str| {
        blocks
            .iter()
            .position(|block| block.text.rows().any(|row| row.contains(text)))
    };
    let before = position(&live.entry.block, prompt).context("missing live follow-up prompt")?;
    assert_eq!(live.entry.block[before].id.0, opening);
    assert!(
        before
            < position(&live.entry.block, first_output)
                .context("missing live successor response")?
    );

    let reopened = event_history(directory.path())?;
    let get_page = |session_id| -> Result<_> {
        let page = reopened
            .indexed_transcript_page(session_id, None, 12, &width)?
            .context("missing indexed history")?;
        Ok(page
            .entries
            .into_iter()
            .flat_map(|entry| entry.entry.block)
            .collect::<Vec<_>>())
    };
    let before = get_page("before-dispatch-acceptance")?;
    assert!(position(&before, prompt).is_none());
    if recover {
        let before_source = get_page("before-recovered-source")?;
        assert!(position(&before_source, prompt).is_none());
        assert!(position(&before_source, first_output).is_some());
    }
    let output = &before[position(&before, first_output)
        .context("pre-acceptance fork lost the successor response")?];
    let after = get_page("after-dispatch-acceptance")?;
    let dispatch =
        position(&after, prompt).context("post-acceptance fork lost the dispatched prompt")?;
    let successor = position(&after, first_output)
        .context("post-acceptance fork lost the successor response")?;
    assert!(
        dispatch < successor,
        "late dispatch acceptance displaced the original source gap"
    );
    assert!(
        position(&after, "Context compacted")
            .context("post-acceptance fork lost the intervening context row")?
            < dispatch
    );
    assert_eq!(after[dispatch].id.0, opening);
    assert_eq!(after[successor].id, output.id);
    assert_eq!(
        after[successor].metadata.transcript_exchange.as_deref(),
        Some(section.as_str())
    );

    let restored = reopened
        .load_exchange(&exchange.id)?
        .context("missing hydrated dispatch exchange")?;
    let restored_prompt = restored
        .input_node(input.as_str())
        .context("hydration omitted the dispatched prompt")?;
    assert!(restored_prompt.consumption.is_consumed());
    assert_eq!(restored_prompt.follow_up_at_ms, Some(20));
    Ok(())
}

#[test]
fn indexed_check_dependency_keeps_the_interim_answer_in_activity_after_delivery() -> Result<()> {
    use std::{collections::HashSet, sync::Arc};

    use crate::{
        buffer::session::SessionPresentation,
        exchange::ExchangeOutcome,
        input::{InputDelivery, InputDraft, InputIntent, InputMessage, InputPurpose, InputRoute},
        provider::{ProviderCatalogRequest, ProviderInput, submission::SubmissionStore},
        session::SessionStore,
        storage::{
            SqliteStore,
            event_store::{
                exchange::{ExchangeOwner, PendingWork},
                message,
                turn::{TurnFinish, TurnOwner, TurnTiming},
            },
            test::{event_history, running_exchange, seed_event_turn_request, session},
        },
        turn::{MessageKind, MessageState, test_support::address},
    };
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        node::NodeKind,
    };
    use forge_provider_api::{
        AgentMessageRole, ItemId, MessageClassification,
        forge::{CheckResult, CheckResultState, TurnInput, TurnKind},
        turn::{TurnCompletionReason, TurnOutcome},
    };

    let directory = tempfile::tempdir()?;
    let mut store = event_history(directory.path())?;
    store.save_session(&session("session", "."))?;
    let exchange = running_exchange("check-answer");
    store.save_event_exchange_opening(&exchange)?;
    let address = address(&exchange, "reply");
    seed_event_turn_request(&store, &address.scope, 2)?;
    let turn = TurnOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
        turn_id: address.scope.turn_id.as_str(),
    };
    let transaction = store.connection.transaction()?;
    turn.observe_timing(
        &transaction,
        3,
        TurnTiming {
            native_started_at_ms: Some(3),
            observed_duration_ms: None,
            access_label: None,
        },
    )?;
    let thought_text = "I will inspect the check evidence";
    let thought = message::MessageOwner {
        turn,
        item_id: "reasoning",
    };
    thought.open(
        &transaction,
        3,
        message::Placement::Commentary,
        &message::Opening {
            native_item_id: ItemId::new("reasoning")?,
            kind: MessageKind::ReasoningSummary,
            classification: MessageClassification::Unclassified,
            pending_check_ids: Vec::new(),
            body: message::BodyVersion {
                byte_end: thought_text.len(),
            },
        },
        thought_text,
    )?;
    transaction.commit()?;

    let response = |store: &mut SqliteStore, id, text: &str, now| -> Result<()> {
        let transaction = store.connection.transaction()?;
        let item = message::MessageOwner { turn, item_id: id };
        item.open(
            &transaction,
            now,
            message::Placement::Message,
            &message::Opening {
                native_item_id: ItemId::new(id)?,
                kind: MessageKind::Assistant,
                classification: MessageClassification::Known(AgentMessageRole::Response),
                pending_check_ids: vec!["check-run".into()],
                body: message::BodyVersion {
                    byte_end: text.len(),
                },
            },
            text,
        )?;
        item.finish(&transaction, now, MessageState::Completed)?;
        transaction.commit()?;
        Ok(())
    };
    let pin = |store: &SqliteStore, alias: &str| -> Result<()> {
        store.connection().execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted,
                                  created_at_ms, updated_at_ms, parent_id, fork_event_id)
             VALUES (?1, '.', '', '{}', 'codex', '{}', 0, 0, 0, 'session',
                     (SELECT max(event_id) FROM session_event WHERE session_id = 'session'))",
            [alias],
        )?;
        Ok(())
    };
    let interim = "The check results are still pending";
    let final_reply = "The checks finished and findings are resolved";
    response(&mut store, "before-checks", interim, 4)?;
    pin(&store, "before-check-delivery")?;

    let draft = InputDraft {
        id: "check-result:check-run".into(),
        text: "Checks finished".into(),
        purpose: InputPurpose::CheckResult {
            exchange_id: exchange.id.clone(),
            run_id: "check-run".into(),
        },
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    };
    let result = TurnInput::new(TurnKind::CheckResult {
        result: CheckResult {
            run_id: "check-run".into(),
            exchange_id: exchange.id.clone(),
            state: CheckResultState::Passed,
            complete: true,
            checks: Vec::new(),
        },
    });
    let queued = InputMessage::queued(draft.clone()).with_turn(result.clone());
    let delivering = InputMessage::restore_prompt(
        draft,
        1,
        Some(Box::new(result.clone())),
        InputDelivery::Delivering,
        Some(InputRoute::Steering),
        None,
        None,
    )?;
    let journal = SubmissionStore::open(
        directory.path(),
        Arc::new(crate::trace::TraceStore::open(directory.path())?),
    )?;
    let receipt = journal.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: exchange.session_id.clone(),
            workspace: ".".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::new(result),
        forge_providers::registry::nonselectable_id().context("missing fixture provider")?,
        Some(queued.id.clone()),
    )?;
    receipt.bind_steering_scope(receipt.record()?.attempt_id, address.scope.clone())?;
    let transaction = store.connection.transaction()?;
    for message in [queued, delivering] {
        SqliteStore::save_event_generated_queue(
            &transaction,
            directory.path(),
            &exchange.session_id,
            true,
            std::slice::from_ref(&message),
            None,
            &HashSet::new(),
        )?;
    }
    assert!(SqliteStore::bind_event_generated_dispatch(
        &transaction,
        &address.scope,
        &receipt.record()?,
        "check-result:check-run"
    )?);
    transaction.commit()?;

    receipt.sending(None)?;
    receipt.accepted(None)?;
    let transaction = store.connection.transaction()?;
    assert!(SqliteStore::retain_event_generated_acceptance(
        &transaction,
        &address.scope,
        &receipt.record()?,
        "check-result:check-run",
        false
    )?);
    transaction.commit()?;
    pin(&store, "after-check-delivery")?;

    response(&mut store, "after-checks", final_reply, 6)?;
    let transaction = store.connection.transaction()?;
    thought.finish(&transaction, 6, MessageState::Completed)?;
    let cutoff = turn.finish(
        &transaction,
        7,
        &TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    transaction.commit()?;
    pin(&store, "after-check-reply")?;
    let transaction = store.connection.transaction()?;
    let close = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    }
    .close(
        &transaction,
        8,
        ExchangeOutcome::Complete,
        None,
        PendingWork::default(),
    )?;
    assert!(cutoff < close);
    transaction.commit()?;
    let task_notice = "Task settled after its final response";
    store.save_session_event(&crate::timeline::SessionEventRecord {
        id: format!("{}:task-settled", exchange.id),
        session_id: exchange.session_id.clone(),
        owner: crate::timeline::TimelineOwner::exchange(&exchange),
        created_at_ms: 9,
        detail: SessionEventKind::TaskAdvancement {
            message: task_notice.into(),
        },
    })?;
    drop(store);
    let reopened = event_history(directory.path())?;
    for (session_id, final_visible) in [
        ("before-check-delivery", false),
        ("after-check-delivery", false),
        ("after-check-reply", true),
        ("session", true),
    ] {
        let page = reopened
            .indexed_transcript_page(session_id, None, 8, &WidthProfile::default())?
            .context("indexed check response history is unavailable")?;
        let [entry] = page.entries.as_slice() else {
            panic!("expected one exchange")
        };
        let rows = &entry.entry.block;
        let interim_block = rows
            .iter()
            .find(|block| block.text.rows().any(|row| row.contains(interim)))
            .context("indexed history lost the interim reply")?;
        assert_eq!(
            interim_block
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .map(|marker| marker.capture.as_str()),
            Some("ForgeHarnessCommentary"),
            "interim reply lost its activity placement in {session_id}"
        );
        let response = rows
            .iter()
            .filter(|block| {
                block
                    .metadata
                    .layout
                    .as_ref()
                    .and_then(|layout| layout.marker.as_ref())
                    .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
            })
            .collect::<Vec<_>>();
        assert_eq!(
            response.len(),
            usize::from(final_visible),
            "unexpected final response in {session_id}"
        );
        if final_visible {
            assert!(response[0].text.rows().any(|row| row.contains(final_reply)));
        }
        let mut presentation = SessionPresentation::new(session_id.into());
        let snapshot = presentation
            .open_with_history(
                &reopened,
                DocumentId(format!("{session_id}-document")),
                ViewId("initial-view".into()),
                WidthProfile::default(),
            )?
            .transcript;
        let visible = |text: &str| {
            snapshot
                .block
                .iter()
                .any(|block| block.text.rows().any(|row| row.contains(text)))
        };
        assert_eq!(
            visible(final_reply),
            session_id == "session",
            "unexpected first-paint reply in {session_id}"
        );
        assert!(!visible(interim), "{session_id} exposes interim commentary");
        assert!(
            !visible(thought_text),
            "{session_id} exposes collapsed reasoning"
        );
        if session_id == "session" {
            let position = |text: &str| {
                snapshot
                    .block
                    .iter()
                    .position(|block| block.text.rows().any(|row| row.contains(text)))
            };
            assert!(
                position(final_reply)
                    .zip(position(task_notice))
                    .is_some_and(|(reply, notice)| reply < notice)
            );
            assert!(
                snapshot.block.iter().any(|block| {
                    block
                        .metadata
                        .node
                        .as_ref()
                        .is_some_and(|node| node.kind == NodeKind::Exchange)
                        && block.metadata.section.iter().any(|section| !section.open)
                }),
                "{session_id} has no collapsed Activity heading"
            );
        }
    }
    Ok(())
}

fn event(
    connection: &Connection,
    kind: &str,
    item: Option<&str>,
    stream: Option<&str>,
) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, item_id, stream_id, occurred_at_ms)
         VALUES ('source', 'exchange', ?1, ?2, ?3, 0) RETURNING event_id",
        params![kind, item, stream],
        |row| row.get(0),
    )?)
}
