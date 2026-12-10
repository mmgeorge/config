use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

/// A page and its continuation in the offset unit used to request it.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct ContentPage<Content> {
    pub(super) content: Content,
    pub(super) next_offset: Option<usize>,
    pub(super) total: usize,
}

/// Read a byte page of the body selected by its owning row's stable identity.
pub(super) fn read_bytes(
    connection: &Connection,
    body_id: &str,
    offset: usize,
    limit: usize,
) -> Result<ContentPage<Vec<u8>>> {
    ensure!(limit > 0, "content page must contain at least one byte");
    let start = i64::try_from(offset)?
        .checked_add(1)
        .ok_or_else(|| anyhow::anyhow!("content offset exceeds SQLite integer range"))?;
    let (content, total) = connection
        .prepare_cached(
            "SELECT substr(CAST(body AS BLOB), ?2, ?3), length(CAST(body AS BLOB))
             FROM saved_body WHERE body_id = ?1",
        )?
        .query_row(
            params![body_id, start, i64::try_from(limit).unwrap_or(i64::MAX)],
            |row| {
                Ok((
                    row.get::<_, Option<Vec<u8>>>(0)?.unwrap_or_default(),
                    row.get::<_, usize>(1)?,
                ))
            },
        )
        .optional()?
        .unwrap_or_default();
    ensure!(offset <= total, "content offset exceeds saved body");
    let next_offset = offset + content.len();
    Ok(ContentPage {
        content,
        next_offset: (next_offset < total).then_some(next_offset),
        total,
    })
}

/// Read a Unicode scalar page, including embedded NUL characters.
#[cfg(test)]
pub(super) fn read_characters(
    connection: &Connection,
    body_id: &str,
    offset: usize,
    limit: usize,
) -> Result<ContentPage<String>> {
    ensure!(
        limit > 0,
        "content page must contain at least one character"
    );
    let body = connection
        .prepare_cached("SELECT body FROM saved_body WHERE body_id = ?1")?
        .query_row([body_id], |row| row.get::<_, String>(0))
        .optional()?
        .unwrap_or_default();
    let total = body.chars().count();
    ensure!(offset <= total, "content offset exceeds saved body");
    let count = limit.min(total - offset);
    let content = body.chars().skip(offset).take(count).collect();
    let next_offset = offset + count;
    Ok(ContentPage {
        content,
        next_offset: (next_offset < total).then_some(next_offset),
        total,
    })
}

#[cfg(test)]
mod tests;
