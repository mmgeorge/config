use anyhow::{Context, Result};
use forge_exchange::input::PromptDraft;
use forge_harness_storage::{
    authored_prompt::{insert, recall},
    content::read_bytes,
};
use std::path::PathBuf;

#[test]
fn recalls_missing_paths_in_submission_order_without_artifacts() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let mut connection = super::database(&["session"])?;
    let session_id = "session";
    let transaction = connection.transaction()?;
    let present = workspace.path().join("present.txt");
    std::fs::write(&present, "text")?;
    let draft = PromptDraft {
        text: "Review these files".to_owned(),
        attachments: vec![PathBuf::from("missing.txt"), present.clone()],
    };
    let first = insert(&transaction, session_id, workspace.path(), &draft)?;
    let hidden = insert(&transaction, session_id, workspace.path(), &draft)?;
    transaction.execute(
        "UPDATE prompt SET recall_eligible = 0 WHERE id = ?1",
        [hidden.get()],
    )?;
    let latest = insert(&transaction, session_id, workspace.path(), &draft)?;
    transaction.commit()?;

    let expected = PromptDraft {
        text: draft.text,
        attachments: vec![workspace.path().join("missing.txt"), present.clone()],
    };
    assert_eq!(recall(&connection, None)?, Some((latest, expected.clone())));
    assert_eq!(
        recall(&connection, Some(latest.get()))?,
        Some((first, expected.clone()))
    );
    assert_eq!(recall(&connection, Some(first.get()))?, None);
    let artifact_count: i64 =
        connection.query_row("SELECT count(*) FROM artifact", [], |row| row.get(0))?;
    assert_eq!(artifact_count, 0);
    connection.execute("DELETE FROM prompt WHERE id = ?1", [first.get()])?;
    let remaining_paths: i64 = connection.query_row(
        "SELECT count(*) FROM attachment WHERE prompt_id = ?1",
        [first.get()],
        |row| row.get(0),
    )?;
    assert_eq!(remaining_paths, 0);
    assert!(present.is_file());
    connection.execute("DELETE FROM prompt", [])?;
    let transaction = connection.transaction()?;
    let replacement = insert(&transaction, session_id, workspace.path(), &expected)?;
    assert!(replacement.get() > latest.get());
    transaction.commit()?;
    Ok(())
}

#[test]
fn recall_walks_past_one_hundred_submissions_across_sessions() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let first = "first";
    let other = "other";
    let mut connection = super::database(&[first, other])?;
    let transaction = connection.transaction()?;
    let submission_count = 103;
    for number in 0..submission_count {
        let session_id = if number % 2 == 0 { first } else { other };
        insert(
            &transaction,
            session_id,
            workspace.path(),
            &PromptDraft {
                text: number.to_string(),
                attachments: Vec::new(),
            },
        )?;
    }
    transaction.commit()?;

    let mut cursor = None;
    for number in (0..submission_count).rev() {
        let (id, remembered) = recall(&connection, cursor)?.context("missing history entry")?;
        assert_eq!(remembered.text, number.to_string());
        cursor = Some(id.get());
    }
    assert_eq!(recall(&connection, cursor)?, None);
    Ok(())
}

#[test]
fn saved_body_pages_preserve_utf8_and_embedded_nul() -> Result<()> {
    let mut connection = super::database(&["session"])?;
    let body = "aé\0🙂";
    let transaction = connection.transaction()?;
    let id = insert(
        &transaction,
        "session",
        std::path::Path::new("."),
        &PromptDraft {
            text: body.into(),
            attachments: Vec::new(),
        },
    )?;
    transaction.commit()?;
    let stream = format!("prompt:{}", id.get());
    let page = read_bytes(&connection, &stream, 1, 1)?;
    assert_eq!(page.content, &body.as_bytes()[1..2]);
    assert_eq!(page.next_offset, Some(2));
    assert_eq!(page.total, body.len());
    let page = read_bytes(&connection, &stream, 1, 3)?;
    assert_eq!(page.content, "é\0".as_bytes());
    assert_eq!(page.next_offset, Some(4));
    assert!(
        read_bytes(&connection, &stream, body.len(), 1)?
            .content
            .is_empty()
    );
    assert!(read_bytes(&connection, &stream, body.len() + 1, 1).is_err());
    Ok(())
}
