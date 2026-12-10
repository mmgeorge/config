use super::*;

#[test]
fn saved_body_pages_preserve_utf8_and_embedded_nul() -> Result<()> {
    let connection = Connection::open_in_memory()?;
    connection.execute_batch(include_str!("../schema_v111.sql"))?;
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('session', '.', 'Session', 0, 'mock', '{}', 0, 1, 1)",
        [],
    )?;
    let body = "aé\0🙂";
    connection.execute(
        "INSERT INTO prompt (session_id, recall_eligible, authored_stream_id, authored_text_end_byte, authored_text)
         VALUES ('session', 1, 'prompt:1', ?1, ?2)",
        params![body.len(), body],
    )?;
    let page = read_bytes(&connection, "prompt:1", 1, 1)?;
    assert_eq!(page.content, &body.as_bytes()[1..2]);
    assert_eq!(page.next_offset, Some(2));
    assert_eq!(page.total, body.len());
    let page = read_characters(&connection, "prompt:1", 1, 2)?;
    assert_eq!(page.content, "é\0");
    assert_eq!(page.next_offset, Some(3));
    assert_eq!(page.total, 4);
    assert!(
        read_bytes(&connection, "prompt:1", body.len(), 1)?
            .content
            .is_empty()
    );
    assert!(read_bytes(&connection, "prompt:1", body.len() + 1, 1).is_err());
    Ok(())
}
