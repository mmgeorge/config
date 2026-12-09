use anyhow::Result;
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
use rusqlite::{Connection, OpenFlags};

use super::{ContentPage, append_prepared, read_bytes, read_characters};
use crate::storage::event_store::schema;

#[test]
fn prepared_append_writes_without_selects_and_preserves_committed_bytes() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    assert!(append_prepared(&connection, "body", 0, 0, "outside transaction").is_err());
    let transaction = connection.transaction()?;
    assert!(append_prepared(&transaction, "body", 0, 0, "").is_err());
    append_prepared(&transaction, "body", 0, 0, "aé")?;
    assert!(append_prepared(&transaction, "body", 0, 0, "different").is_err());
    transaction.commit()?;

    let transaction = connection.transaction()?;
    append_prepared(&transaction, "body", 3, 2, "discarded")?;
    transaction.rollback()?;

    let transaction = connection.transaction()?;
    append_prepared(&transaction, "body", 3, 2, "🙂")?;
    transaction.commit()?;
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    assert_eq!(
        read_bytes(&connection, "body", 0, 7)?.content,
        "aé🙂".as_bytes()
    );
    assert_eq!(read_characters(&connection, "body", 2, 1)?.content, "🙂");
    Ok(())
}

#[test]
fn page_seeks_by_byte_and_unicode_scalar_offsets() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    let transaction = connection.transaction()?;
    append_prepared(&transaction, "body", 0, 0, "aé")?;
    append_prepared(&transaction, "body", 3, 2, "🙂\0e\u{301}")?;
    append_prepared(&transaction, "body", 11, 6, "終")?;
    append_prepared(&transaction, "other", 0, 0, "unrelated")?;

    assert_eq!(
        read_bytes(&transaction, "body", 2, 3)?,
        ContentPage {
            content: "aé🙂".as_bytes()[2..5].to_vec(),
            next_offset: Some(5),
            total: 14,
        }
    );
    assert_eq!(
        read_characters(&transaction, "body", 1, 3)?,
        ContentPage {
            content: "é🙂\0".into(),
            next_offset: Some(4),
            total: 7,
        }
    );
    assert_eq!(
        read_characters(&transaction, "body", 4, usize::MAX)?,
        ContentPage {
            content: "e\u{301}終".into(),
            next_offset: None,
            total: 7,
        }
    );
    assert_eq!(
        read_bytes(&transaction, "body", 14, 1)?,
        ContentPage {
            content: Vec::new(),
            next_offset: None,
            total: 14,
        }
    );
    assert_eq!(
        read_characters(&transaction, "empty", 0, 1)?,
        ContentPage {
            content: String::new(),
            next_offset: None,
            total: 0,
        }
    );
    assert!(read_characters(&transaction, "body", 8, 1).is_err());
    assert!(read_bytes(&transaction, "body", 15, 1).is_err());
    assert!(read_bytes(&transaction, "body", 0, 0).is_err());
    Ok(())
}

#[test]
fn byte_page_crosses_large_chunks_in_a_read_only_snapshot() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("content.sqlite3");
    let mut writer = Connection::open(&path)?;
    schema::initialize(&mut writer, 1)?;
    let chunk_size = 128 * 1024;
    let transaction = writer.transaction()?;
    append_prepared(&transaction, "body", 0, 0, &"a".repeat(chunk_size))?;
    append_prepared(
        &transaction,
        "body",
        i64::try_from(chunk_size)?,
        i64::try_from(chunk_size)?,
        &"b".repeat(chunk_size),
    )?;
    transaction.commit()?;

    let mut reader = Connection::open_with_flags(&path, OpenFlags::SQLITE_OPEN_READ_ONLY)?;
    let snapshot = reader.transaction()?;
    assert_eq!(
        read_bytes(&snapshot, "body", chunk_size - 2, 5)?,
        ContentPage {
            content: b"aabbb".to_vec(),
            next_offset: Some(chunk_size + 3),
            total: 2 * chunk_size,
        },
    );
    snapshot.commit()?;
    Ok(())
}

#[test]
fn byte_page_rejects_gaps_and_overlaps_in_its_range() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    let transaction = connection.transaction()?;
    transaction.execute(
        "INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES ('gap', 0, 0, x'6162'), ('gap', 3, 3, x'6364'),
                ('overlap', 0, 0, x'616263'), ('overlap', 2, 2, x'6364')",
        [],
    )?;
    assert!(read_bytes(&transaction, "gap", 1, 4).is_err());
    assert!(read_bytes(&transaction, "overlap", 1, 3).is_err());
    Ok(())
}
