use anyhow::{Result, bail};
use forge_provider_api::ItemId;
use rusqlite::{Connection, OptionalExtension, params};

use super::turn::TurnOwner;

/// Read the original item class without inferring it from later provider events.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Class {
    Prose,
    Commentary,
    Tool,
}

/// Address one owned item for later appends and replayed lifecycle observations.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Item {
    pub(super) id: String,
    pub(super) class: Class,
}

/// Resolve a native item scoped to its original admitted turn and session.
pub(super) fn resolve(
    connection: &Connection,
    owner: TurnOwner<'_>,
    native_item: &ItemId,
) -> Result<Option<Item>> {
    let row: Option<(String, String)> = connection
        .query_row(
            "SELECT item_id, kind FROM session_event
         WHERE turn_id = ?1 AND json_extract(details, '$.native_item_id') = ?2
             AND session_id = ?3 AND exchange_id = ?4
             AND kind IN ('message_opened', 'commentary_opened', 'tool_opened')",
            params![
                owner.turn_id,
                native_item.as_str(),
                owner.session_id,
                owner.exchange_id
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    row.map(|(id, kind)| {
        let class = match kind.as_str() {
            "message_opened" => Class::Prose,
            "commentary_opened" => Class::Commentary,
            "tool_opened" => Class::Tool,
            _ => bail!("unsupported native item opening {kind}"),
        };
        Ok(Item { id, class })
    })
    .transpose()
}
