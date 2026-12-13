use anyhow::Result;
use forge_harness_storage::{
    notice::{
        NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice, current_for_session, insert_row,
    },
    state_code::UnknownStateCode,
};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

#[test]
fn keyed_notice_replays_without_selecting_and_reads_in_display_order() -> Result<()> {
    let mut connection = super::database(&["parent"])?;
    let owner = NoticeOwner::Session("parent");
    let notice = |item_id, heading, display_at_ms| NoticeRowWrite {
        owner,
        item_id: Some(item_id),
        detail_json: None,
        display_at_ms,
        heading,
        body: None,
        kind: NoticeKind::Status(StatusNotice::TaskCancelled),
    };
    connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let transaction = connection.transaction()?;
    let recent = insert_row(&transaction, notice("later", "Recent", 20))?;
    let first = insert_row(&transaction, notice("earlier", "First", 10))?;
    let second = insert_row(&transaction, notice("tie", "Second", 10))?;
    assert_eq!(
        insert_row(&transaction, notice("earlier", "First", 10))?,
        first
    );
    assert!(insert_row(&transaction, notice("earlier", "Changed", 10)).is_err());
    transaction.commit()?;
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let rows = current_for_session(&connection, "parent")?;
    assert_eq!(
        rows.iter().map(|row| row.id).collect::<Vec<_>>(),
        [first, second, recent]
    );
    connection.execute(
        "INSERT INTO notice (session_id, display_at_ms, kind, heading)
         VALUES ('parent', 1, 513, 'Future notice')",
        [],
    )?;
    let error = current_for_session(&connection, "parent").unwrap_err();
    assert_eq!(
        error.downcast_ref::<UnknownStateCode>(),
        Some(&UnknownStateCode::new("notice kind", 513)),
    );
    Ok(())
}
