use crate::{Result, ensure, exchange::ExchangeOwner, identity::row_id};
use rusqlite::{Connection, OptionalExtension, params};

/// Get the bounded response selected by the saved child summary.
pub fn response(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<Option<String>> {
    let bounds = connection
        .query_row(
            "SELECT summary.response_stream_id, summary.response_text_end_byte
             FROM exchange_summary AS summary
             JOIN exchange AS work ON work.id = summary.exchange_id
             WHERE work.id = ?1 AND work.session_id = ?2",
            params![row_id(owner.exchange_id)?, owner.session_id],
            |row| {
                Ok((
                    row.get::<_, Option<String>>(0)?,
                    row.get::<_, Option<usize>>(1)?,
                ))
            },
        )
        .optional()?;
    match bounds {
        Some((Some(stream), Some(end))) if end > 0 => {
            let page = crate::content::read_bytes(connection, &stream, 0, end)?;
            ensure!(
                page.content.len() == end,
                "child response range is incomplete"
            );
            Ok(Some(String::from_utf8(page.content)?))
        }
        None | Some((None, None) | (Some(_), Some(0))) => Ok(None),
        Some(_) => crate::bail!("child response has no complete range"),
    }
}
