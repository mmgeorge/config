use forge_exchange::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};
use forge_harness_storage::{Context, Result};
use forge_harness_storage::{
    compaction::{self, DisplayFacts},
    content,
};
use forge_provider_api::{Compaction, CompactionState};

/// Retain the first timeline identity across provider retries and defer the summary until requested.
#[test]
fn session_compaction_keeps_the_original_thread_and_item() -> Result<()> {
    let mut connection = super::database(&["session"])?;
    let session = "session";
    let mut operation = Compaction {
        id: "native-operation".into(),
        thread_id: "thread".into(),
        state: CompactionState::Running,
        manual: true,
        started_at_ms: Some(4),
        completed_at_ms: None,
        result: Default::default(),
    };
    let save = |connection: &mut rusqlite::Connection, id: &str, compaction: &Compaction| {
        let event = SessionEventRecord {
            id: id.into(),
            session_id: session.into(),
            owner: TimelineOwner::session(session),
            created_at_ms: 4,
            detail: SessionEventKind::Compaction {
                compaction: Box::new(compaction.clone()),
            },
        };
        compaction::save_event_session_compaction(
            connection,
            |_| DisplayFacts {
                context_tokens: None,
                detail: None,
            },
            &event,
            compaction,
        )
    };
    save(
        &mut connection,
        "unrelated",
        &Compaction {
            thread_id: "other".into(),
            ..operation.clone()
        },
    )?;
    save(&mut connection, "retained", &operation)?;
    assert_eq!(
        compaction::latest_start(&connection, session, "thread")?,
        Some(4)
    );
    assert!(save(&mut connection, "replacement", &operation).is_err());
    operation.state = CompactionState::Completed;
    operation.completed_at_ms = Some(7);
    operation.result.summary_content = Some("compact summary".into());
    save(&mut connection, "retained", &operation)?;
    save(&mut connection, "retained", &operation)?;
    assert_eq!(
        compaction::latest_start(&connection, session, "thread")?,
        None
    );
    let found =
        compaction::load_event_session_compaction(&connection, session, "thread", &operation.id)?
            .context("missing original operation")?;
    assert_eq!(found.id, "retained");
    assert_eq!(found.created_at_ms, 4);
    assert!(
        compaction::load_event_session_compaction(
            &connection,
            "other-session",
            "thread",
            &operation.id
        )?
        .is_none()
    );
    let item = compaction::read_event_session_compaction_item(&connection, session, &found.id)?
        .context("missing saved item")?;
    assert!(
        matches!(item.detail,SessionEventKind::Compaction{compaction} if compaction.state == CompactionState::Completed && compaction.result.summary_content.is_none())
    );
    let stream: String = connection.query_row(
        "SELECT summary_stream_id FROM compaction WHERE session_id = ?1 AND item_id = ?2",
        [session, &found.id],
        |row| row.get(0),
    )?;
    assert_eq!(
        content::read_bytes(&connection, &stream, 0, 20)?.content,
        b"compact summary"
    );
    Ok(())
}
