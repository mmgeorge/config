use std::collections::HashMap;

use anyhow::{Context, Result, bail, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};

pub(super) mod child_report;
pub(super) mod managed;
pub(super) mod stopped_child;

/// Source attribution that stays with an internal delivery across attachments.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum Source {
    ChildMessage {
        sender_session_id: String,
    },
    ChildCancellation,
    ChildReport {
        child_exchange_id: forge_provider_api::ExchangeId,
    },
    CheckResult {
        check_ids: Vec<String>,
    },
    Continuation,
    QuestionAnswer {
        question_ids: Vec<String>,
    },
}

/// Immutable operation identity and source facts stored on the opening.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct Opening {
    pub(super) operation_id: String,
    pub(super) source: Source,
}

/// Next step in the delivery lifecycle.
#[derive(Debug)]
pub(super) enum Transition<'exchange> {
    Attach(&'exchange str),
    AttachToTurn {
        exchange_id: &'exchange str,
        turn_id: i64,
    },
    Return,
    Acknowledge,
    Retire,
}

/// Route of an unsettled delivery at the current recovery cursor.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum Route {
    Inbox,
    Attached(String),
}

/// Recipient-local identity carried in an exchange-close boundary.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct PendingDelivery {
    pub(super) delivery_id: String,
    pub(super) opening_event_id: i64,
}

/// Inclusive local exchange-close cursor and the deliveries pending at that event.
pub(super) struct RecoveryBoundary<'pending> {
    pub(super) event_id: i64,
    pub(super) pending: &'pending [PendingDelivery],
}

/// Pending operation with its original attribution and current route.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Delivery {
    pub(super) identity: PendingDelivery,
    pub(super) latest_event_id: i64,
    pub(super) original_exchange_id: Option<String>,
    pub(super) stream_id: Option<String>,
    pub(super) opening: Opening,
    pub(super) route: Route,
}

/// Address one stable delivery ID under its original recipient.
#[derive(Clone, Copy)]
pub(super) struct RecipientDelivery<'delivery> {
    pub(super) session_id: &'delivery str,
    pub(super) delivery_id: &'delivery str,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Kind {
    Opened,
    Attached,
    Returned,
    Acknowledged,
    Retired,
}

impl Kind {
    fn key(self) -> &'static str {
        match self {
            Self::Opened => "delivery_opened",
            Self::Attached => "delivery_attached",
            Self::Returned => "delivery_returned",
            Self::Acknowledged => "delivery_acknowledged",
            Self::Retired => "delivery_retired",
        }
    }

    fn parse(kind: &str) -> Result<Self> {
        Ok(match kind {
            "delivery_opened" => Self::Opened,
            "delivery_attached" => Self::Attached,
            "delivery_returned" => Self::Returned,
            "delivery_acknowledged" => Self::Acknowledged,
            "delivery_retired" => Self::Retired,
            _ => bail!("unknown internal delivery event kind {kind}"),
        })
    }
}

#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
struct Predecessor {
    event_id: i64,
}

struct Event {
    event_id: i64,
    delivery_id: String,
    exchange_id: Option<String>,
    kind: String,
    details: String,
    stream_id: Option<String>,
    occurred_at_ms: i64,
    turn_id: Option<i64>,
}

impl RecipientDelivery<'_> {
    /// Record immutable admission before routing the delivery.
    ///
    /// A matching replay reuses the opening, even if delivery has since settled.
    /// A conflicting reuse of this recipient's delivery ID fails.
    pub(super) fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        exchange_id: Option<&str>,
        opening: &Opening,
        stream_id: Option<&str>,
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "delivery writes require a transaction"
        );
        ensure!(
            !self.delivery_id.trim().is_empty(),
            "delivery identity is empty"
        );
        ensure!(
            !opening.operation_id.trim().is_empty(),
            "delivery operation identity is empty"
        );
        let previous = connection
            .prepare_cached(
                "SELECT event_id, item_id, exchange_id, kind, details, stream_id, occurred_at_ms, turn_id FROM session_event
                 WHERE session_id = ?1 AND item_id = ?2 AND kind GLOB 'delivery_*'
                 ORDER BY event_id LIMIT 1",
            )?
            .query_row(params![self.session_id, self.delivery_id], read_event)
            .optional()?;
        if let Some(previous) = previous {
            let delivery = Delivery::from_opening(previous)?;
            ensure!(
                delivery.original_exchange_id.as_deref() == exchange_id
                    && delivery.stream_id.as_deref() == stream_id
                    && delivery.opening == *opening,
                "conflicting admission of delivery {}",
                self.delivery_id,
            );
            return Ok(delivery.identity.opening_event_id);
        }
        self.append(
            connection,
            occurred_at_ms,
            exchange_id,
            None,
            Kind::Opened,
            &serde_json::to_string(opening)?,
            stream_id,
        )
    }

    /// Advance the exact observed delivery revision in the caller's write transaction.
    ///
    /// An exact retry of the latest edge reuses its event. Stale revisions and
    /// transitions from terminal state fail before writing.
    pub(super) fn transition(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        previous_event_id: i64,
        transition: Transition<'_>,
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "delivery writes require a transaction"
        );
        let previous = self.latest(connection, i64::MAX)?;
        let previous_kind = Kind::parse(&previous.kind)?;
        let active_exchange = if previous_kind == Kind::Returned {
            None
        } else {
            previous.exchange_id.as_deref()
        };
        let active_turn = active_exchange.and(previous.turn_id);
        let (kind, exchange_id, turn_id) = match transition {
            Transition::Attach(exchange_id) => (Kind::Attached, Some(exchange_id), None),
            Transition::AttachToTurn {
                exchange_id,
                turn_id,
            } => (Kind::Attached, Some(exchange_id), Some(turn_id)),
            Transition::Return => (
                Kind::Returned,
                previous.exchange_id.as_deref(),
                previous.turn_id,
            ),
            Transition::Acknowledge => (Kind::Acknowledged, active_exchange, active_turn),
            Transition::Retire => (Kind::Retired, active_exchange, active_turn),
        };
        let predecessor = Predecessor {
            event_id: previous_event_id,
        };
        if previous.event_id != previous_event_id {
            ensure!(
                previous_kind == kind
                    && previous.exchange_id.as_deref() == exchange_id
                    && previous.turn_id == turn_id
                    && serde_json::from_str::<Predecessor>(&previous.details)? == predecessor,
                "stale revision for delivery {}",
                self.delivery_id,
            );
            return Ok(previous.event_id);
        }
        let route = previous.route()?.context("delivery already settled")?;
        validate_transition(&route, kind, exchange_id)?;
        self.append(
            connection,
            occurred_at_ms,
            exchange_id,
            turn_id,
            kind,
            &serde_json::to_string(&predecessor)?,
            None,
        )
    }

    fn latest(self, connection: &Connection, through: i64) -> Result<Event> {
        self.latest_optional(connection, through)?
            .with_context(|| format!("read delivery {} for {}", self.delivery_id, self.session_id))
    }

    fn latest_optional(self, connection: &Connection, through: i64) -> Result<Option<Event>> {
        Ok(connection
            .prepare_cached(
                "SELECT event_id, item_id, exchange_id, kind, details, stream_id, occurred_at_ms, turn_id FROM session_event
                 WHERE session_id = ?1 AND item_id = ?2 AND kind GLOB 'delivery_*' AND event_id <= ?3
                 ORDER BY event_id DESC LIMIT 1",
            )?
            .query_row(params![self.session_id, self.delivery_id, through], read_event)
            .optional()?)
    }

    fn append(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        exchange_id: Option<&str>,
        turn_id: Option<i64>,
        kind: Kind,
        details: &str,
        stream_id: Option<&str>,
    ) -> Result<i64> {
        connection
            .query_row(
                "INSERT INTO session_event (
                 session_id, item_id, exchange_id, turn_id, kind, occurred_at_ms, details, stream_id
             )
             SELECT id, ?2, ?3, ?4, ?5, ?6, ?7, ?8 FROM session
             WHERE id = ?1 AND deleted = 0 AND (
                 ?3 IS NULL OR EXISTS (SELECT 1 FROM exchange WHERE id = ?3 AND session_id = ?1)
             )
             RETURNING event_id",
                params![
                    self.session_id,
                    self.delivery_id,
                    exchange_id,
                    turn_id,
                    kind.key(),
                    occurred_at_ms,
                    details,
                    stream_id
                ],
                |row| row.get(0),
            )
            .with_context(|| {
                format!(
                    "append {} for delivery {} under {}",
                    kind.key(),
                    self.delivery_id,
                    self.session_id
                )
            })
    }
}

impl Delivery {
    fn from_opening(event: Event) -> Result<Self> {
        ensure!(
            Kind::parse(&event.kind)? == Kind::Opened,
            "delivery {} has no opening",
            event.delivery_id
        );
        Ok(Self {
            identity: PendingDelivery {
                delivery_id: event.delivery_id,
                opening_event_id: event.event_id,
            },
            latest_event_id: event.event_id,
            route: route_for_exchange(event.exchange_id.clone()),
            original_exchange_id: event.exchange_id,
            stream_id: event.stream_id,
            opening: serde_json::from_str(&event.details)?,
        })
    }
}

impl Event {
    fn route(&self) -> Result<Option<Route>> {
        Ok(match Kind::parse(&self.kind)? {
            Kind::Opened => Some(route_for_exchange(self.exchange_id.clone())),
            Kind::Attached => Some(Route::Attached(
                self.exchange_id
                    .clone()
                    .context("attachment has no exchange")?,
            )),
            Kind::Returned => Some(Route::Inbox),
            Kind::Acknowledged | Kind::Retired => None,
        })
    }
}

/// Reconstruct pending deliveries in original admission order using the caller's snapshot.
///
/// A supplied close boundary must belong to the recipient and list every delivery
/// pending at that event. Recovery seeks those openings and their latest state there,
/// then reads only later recipient-local transitions. Pass `None` before the first close.
pub(super) fn recover(
    connection: &Connection,
    session_id: &str,
    boundary: Option<RecoveryBoundary<'_>>,
) -> Result<Vec<Delivery>> {
    let mut pending = HashMap::new();
    let after = if let Some(boundary) = boundary {
        seed_pending(connection, session_id, boundary, &mut pending)?
    } else {
        0
    };

    let mut statement = connection.prepare_cached(
        "SELECT event_id, item_id, exchange_id, kind, details, stream_id, occurred_at_ms, turn_id FROM session_event
         WHERE session_id = ?1 AND kind GLOB 'delivery_*' AND event_id > ?2
         ORDER BY event_id",
    )?;
    let events = statement.query_map(params![session_id, after], read_event)?;
    for event in events {
        let event = event?;
        let kind = Kind::parse(&event.kind)?;
        if kind == Kind::Opened {
            insert_pending(&mut pending, Delivery::from_opening(event)?)?;
            continue;
        }
        let delivery = pending.get_mut(&event.delivery_id).with_context(|| {
            format!(
                "event {} has no pending delivery {}",
                event.event_id, event.delivery_id
            )
        })?;
        let predecessor: Predecessor = serde_json::from_str(&event.details)?;
        ensure!(
            predecessor.event_id == delivery.latest_event_id,
            "delivery transition skipped its predecessor"
        );
        validate_transition(&delivery.route, kind, event.exchange_id.as_deref())?;
        if let Some(route) = event.route()? {
            delivery.latest_event_id = event.event_id;
            delivery.route = route;
        } else {
            pending.remove(&event.delivery_id);
        }
    }
    let mut pending: Vec<_> = pending.into_values().collect();
    pending.sort_unstable_by_key(|delivery| delivery.identity.opening_event_id);
    Ok(pending)
}

fn seed_pending(
    connection: &Connection,
    session_id: &str,
    boundary: RecoveryBoundary<'_>,
    deliveries: &mut HashMap<String, Delivery>,
) -> Result<i64> {
    let local: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event
         WHERE event_id = ?1 AND session_id = ?2 AND kind = 'exchange_closed')",
        params![boundary.event_id, session_id],
        |row| row.get(0),
    )?;
    ensure!(
        local,
        "delivery recovery boundary is outside recipient {session_id}"
    );
    let mut opening = connection.prepare_cached(
        "SELECT event_id, item_id, exchange_id, kind, details, stream_id, occurred_at_ms, turn_id FROM session_event
         WHERE event_id = ?1 AND session_id = ?2 AND item_id = ?3 AND kind = 'delivery_opened'",
    )?;
    for identity in boundary.pending {
        ensure!(
            identity.opening_event_id < boundary.event_id,
            "delivery opening follows recovery boundary"
        );
        let event = opening
            .query_row(
                params![identity.opening_event_id, session_id, identity.delivery_id],
                read_event,
            )
            .with_context(|| {
                format!(
                    "read carried delivery {} for {session_id}",
                    identity.delivery_id
                )
            })?;
        let mut delivery = Delivery::from_opening(event)?;
        let latest = RecipientDelivery {
            session_id,
            delivery_id: &identity.delivery_id,
        }
        .latest(connection, boundary.event_id)?;
        delivery.route = latest
            .route()?
            .context("recovery boundary carried a settled delivery")?;
        delivery.latest_event_id = latest.event_id;
        insert_pending(deliveries, delivery)?;
    }
    Ok(boundary.event_id)
}

fn insert_pending(pending: &mut HashMap<String, Delivery>, delivery: Delivery) -> Result<()> {
    let delivery_id = delivery.identity.delivery_id.clone();
    ensure!(
        !pending.contains_key(&delivery_id),
        "duplicate delivery opening {delivery_id}"
    );
    pending.insert(delivery_id, delivery);
    Ok(())
}

fn validate_transition(route: &Route, kind: Kind, exchange_id: Option<&str>) -> Result<()> {
    let valid = match (route, kind) {
        (Route::Inbox, Kind::Attached) => exchange_id.is_some(),
        (Route::Inbox, Kind::Acknowledged | Kind::Retired) => exchange_id.is_none(),
        (Route::Attached(previous), Kind::Returned | Kind::Acknowledged | Kind::Retired) => {
            exchange_id == Some(previous.as_str())
        }
        _ => false,
    };
    ensure!(valid, "invalid {} edge from {route:?}", kind.key());
    Ok(())
}

fn route_for_exchange(exchange_id: Option<String>) -> Route {
    match exchange_id {
        Some(exchange_id) => Route::Attached(exchange_id),
        None => Route::Inbox,
    }
}

fn read_event(row: &Row<'_>) -> rusqlite::Result<Event> {
    Ok(Event {
        event_id: row.get(0)?,
        delivery_id: row.get(1)?,
        exchange_id: super::admission::read_optional_id(row, 2)?,
        kind: row.get(3)?,
        details: row.get(4)?,
        stream_id: row.get(5)?,
        occurred_at_ms: row.get(6)?,
        turn_id: row.get(7)?,
    })
}

#[cfg(test)]
mod tests;
