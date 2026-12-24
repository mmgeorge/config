use forge_history::Result;
use rusqlite::Connection;

#[test]
fn terminal_receipts_survive_reopen_and_reject_conflicting_intent() -> Result<()> {
    use forge_history::terminal::{self, TerminalCommit, TerminalDisposition};
    let root = tempfile::tempdir()?;
    let path = root.path().join("receipts.db");
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise receipt recovery on a disposable database"
    )]
    let mut db = Connection::open(&path)?;
    forge_history::schema::initialize_current(&mut db)?;
    let tx = db.transaction()?;
    tx.execute("INSERT INTO session (id,workspace_path,name,session_type,provider,settings,deleted,created_at_ms,updated_at_ms)
        VALUES ('session','.','name',0,'mock','{}',0,0,0)", [])?;
    let intent = r#"{"phase":"implement"}"#;
    assert!(terminal::record(
        &tx,
        "session",
        "request",
        None,
        intent,
        Some("selection")
    )?);
    assert!(!terminal::record(
        &tx,
        "session",
        "request",
        None,
        intent,
        Some("selection")
    )?);
    assert!(terminal::record(&tx, "session", "request", None, "{}", Some("selection")).is_err());
    assert!(terminal::record(
        &tx, "session", "rejected", None, intent, None
    )?);
    terminal::reject(&tx, "session", "rejected", "cancelled")?;
    #[derive(Clone, Debug, PartialEq, serde::Serialize, serde::Deserialize)]
    struct NextPhase {
        next: String,
    }
    let result = NextPhase {
        next: "checking".into(),
    };
    let receipt = |id: &str| TerminalCommit {
        id: id.into(),
        result: result.clone(),
    };
    assert!(terminal::commit(&tx, "session", receipt("rejected")).is_err());
    tx.commit()?;
    let tx = db.transaction()?;
    terminal::commit(&tx, "session", receipt("request"))?;
    tx.rollback()?;
    assert_eq!(
        terminal::disposition::<NextPhase>(&db, "session", "request")?,
        Some(TerminalDisposition::Pending)
    );
    assert_eq!(
        terminal::committed_plan_acceptance(&db, "session", "selection")?,
        None
    );
    let tx = db.transaction()?;
    terminal::commit(&tx, "session", receipt("request"))?;
    tx.commit()?;
    drop(db);
    #[expect(
        clippy::disallowed_methods,
        reason = "read the receipt independently after commit"
    )]
    let db = Connection::open(path)?;
    assert_eq!(
        terminal::committed_plan_acceptance(&db, "session", "selection")?.as_deref(),
        Some("request")
    );
    assert_eq!(
        terminal::disposition::<NextPhase>(&db, "session", "request")?,
        Some(TerminalDisposition::Committed {
            result: receipt("request").result
        })
    );
    Ok(())
}
