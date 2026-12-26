use std::collections::HashSet;

use crate::error::{Result, ensure};
use rusqlite::Connection;

use crate::session_info::AsideOrigin;

pub(in crate::history) use forge_history::session::SessionParent;

pub(in crate::history) use forge_history::session::record::{
    release_automatic_name, session_parent,
};

/// Find the session an aside started from, following forks back to it.
pub(super) fn aside_origin(
    connection: &Connection,
    session: &str,
    mut parent: SessionParent,
) -> Result<Option<AsideOrigin>> {
    let mut seen = HashSet::new();
    let mut current = session.to_owned();
    loop {
        ensure!(
            seen.insert(current.clone()),
            "session ancestry cycle at {current}"
        );
        match parent {
            SessionParent::Aside(session_id) => {
                let (_, session_name) = session_parent(connection, &session_id)?;
                return Ok(Some(AsideOrigin {
                    session_id,
                    session_name,
                }));
            }
            SessionParent::Fork(source) => current = source,
            SessionParent::Chat | SessionParent::InlineDiscussion(_) => return Ok(None),
        }
        (parent, _) = session_parent(connection, &current)?;
    }
}
