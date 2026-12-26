use forge_exchange::timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement};
use forge_history::{Context, Result, compaction, content};
use forge_provider_api::compaction::{
    Compaction, CompactionContext, CompactionResult, CompactionState,
};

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
        result: CompactionResult {
            context_tokens_before: Some(920),
            before_context: Some(CompactionContext {
                current_tokens: Some(640),
                system_tokens: Some(81),
                ..Default::default()
            }),
            ..Default::default()
        },
    };
    let save = |connection: &mut rusqlite::Connection, id: &str, compaction: &Compaction| {
        let event = SessionEventRecord {
            id: id.into(),
            session_id: session.into(),
            placement: TimelinePlacement::session(session),
            created_at_ms: 4,
            detail: SessionEventKind::Compaction {
                compaction: Box::new(compaction.clone()),
            },
        };
        compaction::save_event_session_compaction(connection, &event, compaction)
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
    let running =
        compaction::load_event_session_compaction(&connection, session, "thread", &operation.id)?
            .context("missing running compaction")?;
    assert!(matches!(running.detail,
        SessionEventKind::Compaction { compaction }
            if compaction.state == CompactionState::Running && compaction.started_at_ms == Some(4)
    ));
    assert!(save(&mut connection, "replacement", &operation).is_err());
    operation.state = CompactionState::Completed;
    operation.completed_at_ms = Some(7);
    operation.result = CompactionResult {
        context_tokens_after: Some(510),
        context_window: Some(CompactionContext {
            current_tokens: Some(150),
            ..Default::default()
        }),
        summary_content: Some("compact summary".into()),
        ..Default::default()
    };
    save(&mut connection, "retained", &operation)?;
    save(&mut connection, "retained", &operation)?;
    let found =
        compaction::load_event_session_compaction(&connection, session, "thread", &operation.id)?
            .context("missing original operation")?;
    assert_eq!(found.id, "retained");
    assert_eq!(found.created_at_ms, 4);
    assert!(matches!(found.detail,
        SessionEventKind::Compaction { compaction }
            if compaction.state == CompactionState::Completed && compaction.completed_at_ms == Some(7)
    ));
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
    let (summary, detail, detail_end, before, after): (String, String, usize, u64, u64) =
        connection.query_row(
            "SELECT summary_stream_id, detail_stream_id, detail_end_byte,
                    context_tokens_before, context_tokens_after
             FROM compaction WHERE session_id = ?1 AND item_id = ?2",
            [session, &found.id],
            |row| {
                Ok((
                    row.get(0)?,
                    row.get(1)?,
                    row.get(2)?,
                    row.get(3)?,
                    row.get(4)?,
                ))
            },
        )?;
    assert_eq!((before, after), (640, 150));
    assert_eq!(
        content::read_bytes(&connection, &detail, 0, detail_end)?.content,
        b"System tokens before compaction: 81\n\nContext tokens: 150"
    );
    assert_eq!(
        content::read_bytes(&connection, &summary, 0, 20)?.content,
        b"compact summary"
    );
    Ok(())
}
