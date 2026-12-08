use anyhow::Result;
use rusqlite::Connection;

use super::super::delegation::Settlement;
use super::{Kind, Opening, RecipientDelivery, Source, Transition};

/// Retain the next turn's cancellation notice after the original parent stops.
pub(in crate::storage::event_store) fn retain(
    connection: &Connection,
    session_id: &str,
    child_exchange_id: &str,
    now_ms: i64,
) -> Result<()> {
    preserve(
        connection,
        session_id,
        child_exchange_id,
        now_ms,
        Source::ChildCancellation,
    )
}

/// Carry the original child result when its parent completes before it can receive it.
pub(in crate::storage::event_store) fn retain_report(
    connection: &Connection,
    session_id: &str,
    child_exchange_id: &str,
    now_ms: i64,
) -> Result<()> {
    preserve(
        connection,
        session_id,
        child_exchange_id,
        now_ms,
        Source::ChildReport {
            child_exchange_id: child_exchange_id.into(),
        },
    )
}

fn preserve(
    connection: &Connection,
    session_id: &str,
    child_exchange_id: &str,
    now_ms: i64,
    source: Source,
) -> Result<()> {
    let id = delivery_id(child_exchange_id);
    RecipientDelivery {
        session_id,
        delivery_id: &id,
    }
    .open(
        connection,
        now_ms,
        None,
        &Opening {
            operation_id: child_exchange_id.to_owned(),
            source,
        },
        None,
    )?;
    Ok(())
}

/// Check whether the exact stopped assignment still has a pending report or cancellation notice.
pub(in crate::storage::event_store) fn is_pending(
    connection: &Connection,
    session_id: &str,
    child_exchange_id: &str,
) -> Result<bool> {
    let id = delivery_id(child_exchange_id);
    let latest = RecipientDelivery {
        session_id,
        delivery_id: &id,
    }
    .latest_optional(connection, i64::MAX)?;
    Ok(latest
        .map(|event| event.route())
        .transpose()?
        .flatten()
        .is_some())
}

/// Identify a pending cancellation notice when recovering an unfinished child.
pub(in crate::storage::event_store) fn cancellation_pending(
    connection: &Connection,
    session_id: &str,
    child_exchange_id: &str,
) -> Result<bool> {
    let id = delivery_id(child_exchange_id);
    let latest = RecipientDelivery {
        session_id,
        delivery_id: &id,
    }
    .latest_optional(connection, i64::MAX)?;
    let Some(latest) = latest else {
        return Ok(false);
    };
    if Kind::parse(&latest.kind)? != Kind::Opened {
        return Ok(false);
    }
    let opening: Opening = serde_json::from_str(&latest.details)?;
    Ok(opening.operation_id == child_exchange_id && opening.source == Source::ChildCancellation)
}

/// Finish the detached report's delivery once it is sent or becomes inapplicable.
pub(in crate::storage::event_store) fn settle(
    connection: &Connection,
    session_id: &str,
    child_exchange_id: &str,
    now_ms: i64,
    settlement: Settlement,
) -> Result<()> {
    let id = delivery_id(child_exchange_id);
    let recipient = RecipientDelivery {
        session_id,
        delivery_id: &id,
    };
    if let Some(latest) = recipient.latest_optional(connection, i64::MAX)?
        && Kind::parse(&latest.kind)? == Kind::Opened
    {
        let transition = match settlement {
            Settlement::Delivered => Transition::Acknowledge,
            Settlement::Retired => Transition::Retire,
        };
        recipient.transition(connection, now_ms, latest.event_id, transition)?;
    }
    Ok(())
}

fn delivery_id(child_exchange_id: &str) -> String {
    format!("stopped-child:{child_exchange_id}")
}
