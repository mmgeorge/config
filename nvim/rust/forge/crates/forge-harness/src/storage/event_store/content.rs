use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

/// Whether the caller should record a new event for this append.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum AppendDisposition {
    /// The transaction now contains the new chunk.
    Written,
    /// The stored chunk matches. Reuse its referencing event.
    Replayed,
}

#[derive(Clone, Copy)]
enum OffsetUnit {
    Byte,
    Character,
}

/// A page and its continuation in the offset unit used to request it.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct ContentPage<Content> {
    /// Content selected by the requested offset and limit.
    pub(super) content: Content,
    /// Offset of the next page, or `None` at the stream end.
    pub(super) next_offset: Option<usize>,
    /// Stream length in the requested offset unit at the transaction snapshot.
    pub(super) total: usize,
}

/// Append nonempty UTF-8 text at the stream's committed byte end.
///
/// An exact replay at a stored chunk's starting offset reuses that chunk.
/// Gaps, overlaps, conflicting bytes, and offsets outside SQLite's integer
/// range fail before inserting a row. Commit a newly written chunk with its
/// referencing event in the supplied transaction.
pub(super) fn append(
    transaction: &Connection,
    stream_id: &str,
    byte_offset: usize,
    text: &str,
) -> Result<AppendDisposition> {
    ensure!(
        !transaction.is_autocommit(),
        "content append requires a write transaction"
    );
    ensure!(!text.is_empty(), "content chunk must contain text");
    let byte_offset = i64::try_from(byte_offset)?;
    let existing = transaction
        .query_row(
            "SELECT bytes FROM content_chunk WHERE stream_id = ?1 AND byte_offset = ?2",
            params![stream_id, byte_offset],
            |row| row.get::<_, Vec<u8>>(0),
        )
        .optional()?;
    if let Some(existing) = existing {
        ensure!(
            existing == text.as_bytes(),
            "content stream {stream_id} has conflicting bytes at offset {byte_offset}"
        );
        return Ok(AppendDisposition::Replayed);
    }

    let (byte_end, character_offset) = stream_end(transaction, stream_id)?;
    ensure!(
        byte_offset == byte_end,
        "content stream {stream_id} append starts at byte {byte_offset}, expected {byte_end}"
    );
    checked_end(byte_offset, text.len())?;
    checked_end(character_offset, text.chars().count())?;
    transaction.execute(
        "INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes)
         VALUES (?1, ?2, ?3, ?4)",
        params![stream_id, byte_offset, character_offset, text.as_bytes()],
    )?;
    Ok(AppendDisposition::Written)
}

/// Read up to `limit` bytes from `offset` in the caller’s SQLite snapshot.
///
/// Byte boundaries can split UTF-8 sequences. The offset may equal the stream
/// end, including zero for a stream without chunks. A zero limit or an offset
/// past the stream end fails.
pub(super) fn read_bytes(
    transaction: &Connection,
    stream_id: &str,
    offset: usize,
    limit: usize,
) -> Result<ContentPage<Vec<u8>>> {
    read_page(transaction, stream_id, offset, limit, OffsetUnit::Byte)
}

/// Read up to `limit` Unicode scalar values from `offset` in the caller’s SQLite snapshot.
///
/// The offset may equal the stream end, including zero for a stream without
/// chunks. A zero limit or an offset past the stream end fails.
pub(super) fn read_characters(
    transaction: &Connection,
    stream_id: &str,
    offset: usize,
    limit: usize,
) -> Result<ContentPage<String>> {
    let ContentPage {
        content,
        next_offset,
        total,
    } = read_page(transaction, stream_id, offset, limit, OffsetUnit::Character)?;
    Ok(ContentPage {
        content: String::from_utf8(content)?,
        next_offset,
        total,
    })
}

fn stream_end(transaction: &Connection, stream_id: &str) -> Result<(i64, i64)> {
    let last = transaction
        .query_row(
            "SELECT byte_offset, character_offset, bytes FROM content_chunk
             WHERE stream_id = ?1 ORDER BY byte_offset DESC LIMIT 1",
            [stream_id],
            |row| {
                Ok((
                    row.get::<_, i64>(0)?,
                    row.get::<_, i64>(1)?,
                    row.get::<_, Vec<u8>>(2)?,
                ))
            },
        )
        .optional()?;
    let Some((byte_offset, character_offset, bytes)) = last else {
        return Ok((0, 0));
    };
    let text = std::str::from_utf8(&bytes)?;
    Ok((
        checked_end(byte_offset, bytes.len())?,
        checked_end(character_offset, text.chars().count())?,
    ))
}

fn checked_end(offset: i64, length: usize) -> Result<i64> {
    offset
        .checked_add(i64::try_from(length)?)
        .context("content offset exceeds SQLite integer range")
}

fn read_page(
    transaction: &Connection,
    stream_id: &str,
    offset: usize,
    limit: usize,
    unit: OffsetUnit,
) -> Result<ContentPage<Vec<u8>>> {
    // Establish the page boundary before seeking the first overlapping chunk.
    ensure!(limit > 0, "content page limit must be greater than zero");
    let (total, column, payload) = match unit {
        OffsetUnit::Byte => {
            let last = transaction
                .query_row(
                    "SELECT byte_offset, length(bytes) FROM content_chunk
                     WHERE stream_id = ?1 ORDER BY byte_offset DESC LIMIT 1",
                    [stream_id],
                    |row| Ok((row.get::<_, i64>(0)?, row.get::<_, i64>(1)?)),
                )
                .optional()?;
            let (offset, length) = last.unwrap_or((0, 0));
            (
                checked_end(offset, usize::try_from(length)?)?,
                "byte_offset",
                "rowid",
            )
        }
        OffsetUnit::Character => (
            stream_end(transaction, stream_id)?.1,
            "character_offset",
            "bytes",
        ),
    };
    let total = usize::try_from(total)?;
    ensure!(
        offset <= total,
        "content page offset exceeds the stream end"
    );
    let end = offset.saturating_add(limit).min(total);
    let mut page = ContentPage {
        content: Vec::new(),
        next_offset: (end < total).then_some(end),
        total,
    };
    if offset == end {
        return Ok(page);
    }

    // Bound the indexed scan at the requested end in the same offset unit.
    let mut statement = transaction.prepare_cached(&format!(
        "SELECT {column}, {payload} FROM content_chunk WHERE stream_id = ?1
         AND {column} >= (
             SELECT {column} FROM content_chunk WHERE stream_id = ?1 AND {column} <= ?2
             ORDER BY {column} DESC LIMIT 1
         )
         AND {column} < ?3 ORDER BY {column}"
    ))?;
    let mut rows = statement.query(params![
        stream_id,
        i64::try_from(offset)?,
        i64::try_from(end)?
    ])?;
    let mut observed = offset;
    while let Some(row) = rows.next()? {
        let start = usize::try_from(row.get::<_, i64>(0)?)?;
        ensure!(
            start.max(offset) == observed,
            "content stream {stream_id} is discontinuous"
        );
        let local_start = offset.saturating_sub(start);
        let local_end = end - start;
        let copied = match unit {
            OffsetUnit::Byte => {
                // The indexed scan selects only row IDs. Read the intersecting bytes
                // from each BLOB without materializing that chunk.
                let row_id: i64 = row.get(1)?;
                let blob = transaction.blob_open("main", "content_chunk", "bytes", row_id, true)?;
                let count = local_end
                    .min(blob.len())
                    .checked_sub(local_start)
                    .context("invalid byte offset")?;
                let destination = page.content.len();
                page.content.resize(destination + count, 0);
                blob.read_at_exact(&mut page.content[destination..], local_start)?;
                count
            }
            OffsetUnit::Character => copy_characters(
                row.get_ref(1)?.as_blob()?,
                local_start,
                local_end,
                &mut page.content,
            )?,
        };
        observed += copied;
    }
    ensure!(
        observed == end,
        "content stream {stream_id} ended before its recorded length"
    );
    Ok(page)
}

fn copy_characters(bytes: &[u8], start: usize, end: usize, page: &mut Vec<u8>) -> Result<usize> {
    let text = std::str::from_utf8(bytes)?;
    let mut boundaries = text
        .char_indices()
        .map(|(byte, _)| byte)
        .chain([text.len()]);
    let first = boundaries.nth(start).context("invalid character offset")?;
    let mut count = 0;
    let mut last = first;
    for boundary in boundaries.take(end - start) {
        last = boundary;
        count += 1;
    }
    page.extend_from_slice(&bytes[first..last]);
    Ok(count)
}

#[cfg(test)]
mod tests;
