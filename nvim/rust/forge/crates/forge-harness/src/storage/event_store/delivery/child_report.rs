//! Record and route reports from completed child exchanges.

use anyhow::{Context, Result, ensure};
use forge_provider_api::ExchangeId;
use rusqlite::{Connection, params};

use super::{Delivery, Kind, Opening, RecipientDelivery, Route, Source, Transition, read_event};
use crate::storage::{
    SqliteStore,
    event_store::{admission::row_id, admitted_input, exchange::ExchangeOwner},
};

/// Address a report by its child exchange and recipient session.
#[derive(Debug)]
pub(in crate::storage::event_store) struct Report {
    pub(in crate::storage::event_store) child_exchange_id: ExchangeId,
    pub(in crate::storage::event_store) delivery_id: String,
}

/// Publish a child report in the transaction that closes its exchange.
///
/// The child's assigning exchange identifies the recipient. Replaying the same
/// completion preserves its inbox position and any later delivery state.
pub(in crate::storage::event_store) fn publish(
    transaction: &Connection,
    child_exchange_id: &ExchangeId,
    occurred_at_ms: i64,
) -> Result<()> {
    let (recipient, retired): (String, bool) = transaction
        .query_row(
            "SELECT parent.session_id,
                    EXISTS (
                        SELECT 1 FROM session_event AS retired
                        WHERE retired.session_id = parent.session_id
                          AND retired.exchange_id = parent.id
                          AND retired.item_id = CAST(child.id AS TEXT)
                          AND retired.kind = 'delegation_retired'
                    )
             FROM exchange AS child
             JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
             JOIN exchange_summary AS summary ON summary.exchange_id = child.id
             WHERE child.id = ?1 AND child.closed_at_ms IS NOT NULL
               AND child.state = summary.exchange_outcome",
            [child_exchange_id.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .context("child report requires a settled assignment")?;
    if retired {
        return Ok(());
    }
    RecipientDelivery {
        session_id: &recipient,
        delivery_id: &delivery_id(child_exchange_id),
    }
    .open(
        transaction,
        occurred_at_ms,
        None,
        &Opening {
            operation_id: child_exchange_id.as_str().to_owned(),
            source: Source::ChildReport {
                child_exchange_id: child_exchange_id.clone(),
            },
        },
        None,
    )?;
    Ok(())
}

/// Read ready reports in recipient inbox order for their original parent exchange.
pub(in crate::storage::event_store) fn ready(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
) -> Result<Vec<Report>> {
    pending(connection, parent)?
        .into_iter()
        .filter_map(|delivery| (delivery.route == Route::Inbox).then_some(delivery))
        .map(report)
        .collect()
}

/// Attach the requests selected by the parent to the exact admitted turn.
///
/// Use the same transaction as `turn_requested`. The caller rolls it back
/// if a captured report is missing or belongs to another assignment.
pub(in crate::storage::event_store) fn attach(
    transaction: &Connection,
    parent: ExchangeOwner<'_>,
    turn_id: i64,
    delivery_ids: &[String],
    occurred_at_ms: i64,
) -> Result<()> {
    if delivery_ids.is_empty() {
        return Ok(());
    }
    let explicit_user_input = admitted_input::read(
        transaction,
        parent.session_id,
        parent.exchange_id,
        &turn_id.to_string(),
    )?
    .is_some_and(|request| request.has_user_input());
    for delivery_id in delivery_ids {
        let child_exchange_id = child_from_delivery(delivery_id)?;
        let recipient = RecipientDelivery {
            session_id: parent.session_id,
            delivery_id,
        };
        let previous = recipient.latest(transaction, i64::MAX)?;
        if Kind::parse(&previous.kind)? == Kind::Attached
            && previous.turn_id == Some(turn_id)
            && previous.exchange_id.as_deref() == Some(parent.exchange_id)
        {
            continue;
        }
        require_parent(transaction, parent, child_exchange_id, explicit_user_input)?;
        recipient.transition(
            transaction,
            occurred_at_ms,
            previous.event_id,
            Transition::AttachToTurn {
                exchange_id: parent.exchange_id,
                turn_id,
            },
        )?;
    }
    Ok(())
}

/// Acknowledge only the captured reports still attached to this turn.
pub(in crate::storage::event_store) fn acknowledge(
    transaction: &Connection,
    parent: ExchangeOwner<'_>,
    turn_id: i64,
    delivery_ids: &[String],
    occurred_at_ms: i64,
) -> Result<()> {
    for delivery_id in delivery_ids {
        let recipient = RecipientDelivery {
            session_id: parent.session_id,
            delivery_id,
        };
        let previous = recipient.latest(transaction, i64::MAX)?;
        if previous.turn_id == Some(turn_id)
            && previous.exchange_id.as_deref() == Some(parent.exchange_id)
            && Kind::parse(&previous.kind)? == Kind::Attached
        {
            recipient.transition(
                transaction,
                occurred_at_ms,
                previous.event_id,
                Transition::Acknowledge,
            )?;
        }
    }
    Ok(())
}

/// Settle the inbox attachments recorded with the accepted turn.
pub(in crate::storage) fn acknowledge_turn(
    transaction: &Connection,
    parent: ExchangeOwner<'_>,
    turn_id: &str,
    occurred_at_ms: i64,
) -> Result<()> {
    let has_attached_reports: bool = transaction.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND kind = 'delivery_attached'
                 AND item_id GLOB 'child-report:*'
         )",
        params![parent.session_id, parent.exchange_id, turn_id],
        |row| row.get(0),
    )?;
    if !has_attached_reports {
        return Ok(());
    }
    let request =
        admitted_input::read(transaction, parent.session_id, parent.exchange_id, turn_id)?
            .context("acknowledging child reports requires an admitted turn")?;
    acknowledge(
        transaction,
        parent,
        row_id(turn_id)?,
        request.child_report_delivery_ids(),
        occurred_at_ms,
    )
}

impl SqliteStore {
    /// Capture durable inbox IDs for the exact child results selected for a user turn.
    pub(crate) fn capture_child_report_ids<'child>(
        &self,
        session_id: &str,
        children: impl IntoIterator<Item = &'child str>,
    ) -> Result<Vec<String>> {
        self.read_snapshot(|| {
            let mut captured = Vec::new();
            for child in children {
                let id = delivery_id(&ExchangeId::from(child));
                let recipient = RecipientDelivery {
                    session_id,
                    delivery_id: &id,
                };
                if let Some(event) = recipient.latest_optional(&self.connection, i64::MAX)?
                    && event.route()? == Some(Route::Inbox)
                {
                    captured.push(id);
                }
            }
            Ok(captured)
        })
    }

    /// Check whether this child result still belongs to the recipient inbox.
    pub(crate) fn child_report_is_pending(
        &self,
        session_id: &str,
        child_exchange_id: &str,
    ) -> Result<bool> {
        self.read_snapshot(|| {
            let id = delivery_id(&ExchangeId::from(child_exchange_id));
            let recipient = RecipientDelivery {
                session_id,
                delivery_id: &id,
            };
            if let Some(event) = recipient.latest_optional(&self.connection, i64::MAX)?
                && event.route()? == Some(Route::Inbox)
            {
                return Ok(true);
            }
            super::stopped_child::is_pending(&self.connection, session_id, child_exchange_id)
        })
    }

    /// Check whether the original parent carried a stopped-child notice forward.
    pub(crate) fn carried_child_report_is_pending(
        &self,
        session_id: &str,
        child_exchange_id: &str,
    ) -> Result<bool> {
        super::stopped_child::is_pending(&self.connection, session_id, child_exchange_id)
    }

    /// Read whether the recipient accepted this report on its admitted turn.
    pub(crate) fn child_report_is_acknowledged(
        &self,
        session_id: &str,
        child_exchange_id: &str,
    ) -> Result<bool> {
        self.read_snapshot(|| {
            Ok(matches!(
                settlement(&self.connection, session_id, child_exchange_id)?,
                Some(super::super::delegation::Settlement::Delivered)
            ))
        })
    }

    /// Load the response selected when this child exchange settled.
    pub(crate) fn child_report_response(
        &self,
        child_session_id: &str,
        child_exchange_id: &str,
    ) -> Result<Option<String>> {
        self.read_snapshot(|| {
            let body = self.connection.query_row(
                "SELECT response_stream_id, response_text_end_byte FROM exchange_summary
                 JOIN exchange ON exchange.id = exchange_summary.exchange_id
                 WHERE exchange.session_id = ?1 AND exchange.id = ?2",
                params![child_session_id, child_exchange_id],
                |row| {
                    Ok((
                        row.get::<_, Option<String>>(0)?,
                        row.get::<_, Option<usize>>(1)?,
                    ))
                },
            )?;
            match body {
                (Some(stream), Some(end)) if end > 0 => {
                    let page =
                        super::super::content::read_bytes(&self.connection, &stream, 0, end)?;
                    ensure!(
                        page.content.len() == end,
                        "child report response stream is incomplete"
                    );
                    Ok(Some(String::from_utf8(page.content)?))
                }
                (None, None) | (Some(_), Some(0)) => Ok(None),
                _ => anyhow::bail!("child report response range is incomplete"),
            }
        })
    }

    /// Read the child exchanges with results currently queued for their original parent.
    pub(crate) fn ready_child_reports(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<(ExchangeId, String)>> {
        self.read_snapshot(|| {
            Ok(ready(
                &self.connection,
                ExchangeOwner {
                    session_id,
                    exchange_id,
                },
            )?
            .into_iter()
            .map(|report| (report.child_exchange_id, report.delivery_id))
            .collect())
        })
    }

    /// Check whether a child assignment or queued child result keeps the parent exchange open.
    pub(crate) fn has_open_child_work(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        self.read_snapshot(|| {
            has_open(
                &self.connection,
                ExchangeOwner {
                    session_id,
                    exchange_id,
                },
                None,
            )
        })
    }
}

/// Check unfinished work for the parent, excluding its independent manual admission if any.
pub(in crate::storage::event_store) fn has_open(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    independent_child: Option<&str>,
) -> Result<bool> {
    let active: bool = connection.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM exchange AS child
             JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
             WHERE parent.id = ?2 AND parent.session_id = ?1 AND child.state IN (0, 1, 2)
               AND CAST(child.id AS TEXT) IS NOT ?3
               AND NOT EXISTS (
                   SELECT 1 FROM session_event AS retired
                   WHERE retired.session_id = ?1 AND retired.exchange_id = ?2
                     AND retired.item_id = CAST(child.id AS TEXT) AND retired.kind = 'delegation_retired'
               )
         )",
        params![parent.session_id, parent.exchange_id, independent_child],
        |row| row.get(0),
    )?;
    Ok(active || !pending(connection, parent)?.is_empty())
}

/// Restore reports left attached to a turn after owner loss.
pub(in crate::storage::event_store) fn recover(
    transaction: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    let mut query = transaction.prepare_cached(
        "SELECT attached.item_id, attached.event_id
         FROM session_event AS attached
         WHERE attached.session_id = ?1 AND attached.exchange_id = ?2
           AND attached.kind = 'delivery_attached' AND attached.item_id GLOB 'child-report:*'
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS later
               WHERE later.session_id = attached.session_id AND later.item_id = attached.item_id
                 AND later.kind GLOB 'delivery_*' AND later.event_id > attached.event_id
           )
         ORDER BY attached.event_id",
    )?;
    let pending = query
        .query_map(params![parent.session_id, parent.exchange_id], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, i64>(1)?))
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (delivery_id, previous) in pending {
        RecipientDelivery {
            session_id: parent.session_id,
            delivery_id: &delivery_id,
        }
        .transition(transaction, occurred_at_ms, previous, Transition::Return)?;
    }
    Ok(())
}

/// Retire pending reports for the stopped parent exchange.
pub(in crate::storage::event_store) fn retire(
    transaction: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    for delivery in pending(transaction, parent)? {
        RecipientDelivery {
            session_id: parent.session_id,
            delivery_id: &delivery.identity.delivery_id,
        }
        .transition(
            transaction,
            occurred_at_ms,
            delivery.latest_event_id,
            Transition::Retire,
        )?;
    }
    recover(transaction, parent, occurred_at_ms)
}

/// Preserve retirement for assignments whose results have yet to be published.
pub(in crate::storage::event_store) fn retire_unfinished(
    transaction: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "retiring assignments requires a transaction"
    );
    transaction.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms)
         SELECT parent.session_id, parent.id, CAST(child.id AS TEXT), 'delegation_retired', ?3
         FROM exchange AS parent
         JOIN exchange AS child ON child.assigning_exchange_id = parent.id
         WHERE parent.session_id = ?1 AND parent.id = ?2 AND child.state IN (0, 1, 2)
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS retired
               WHERE retired.session_id = parent.session_id AND retired.exchange_id = parent.id
                 AND retired.item_id = CAST(child.id AS TEXT) AND retired.kind = 'delegation_retired'
           )",
        params![parent.session_id, parent.exchange_id, occurred_at_ms],
    )?;
    Ok(())
}

/// Identify the latest recipient transition for operational assignment restoration.
pub(in crate::storage::event_store) fn settlement(
    connection: &Connection,
    parent_session_id: &str,
    child_exchange_id: &str,
) -> Result<Option<super::super::delegation::Settlement>> {
    use super::super::delegation::Settlement;

    let id = delivery_id(&ExchangeId::from(child_exchange_id));
    let latest = RecipientDelivery {
        session_id: parent_session_id,
        delivery_id: &id,
    }
    .latest_optional(connection, i64::MAX)?;
    match latest.map(|event| Kind::parse(&event.kind)).transpose()? {
        Some(Kind::Acknowledged) => Ok(Some(Settlement::Delivered)),
        Some(Kind::Retired) => Ok(Some(Settlement::Retired)),
        Some(Kind::Opened | Kind::Attached | Kind::Returned) | None => Ok(None),
    }
}

/// Settle a report from an explicit authorization or parent retirement.
pub(in crate::storage::event_store) fn settle(
    connection: &Connection,
    parent_session_id: &str,
    child_exchange_id: &str,
    outcome: super::super::delegation::Settlement,
    occurred_at_ms: i64,
) -> Result<bool> {
    use super::super::delegation::Settlement;

    let id = delivery_id(&ExchangeId::from(child_exchange_id));
    let recipient = RecipientDelivery {
        session_id: parent_session_id,
        delivery_id: &id,
    };
    let Some(latest) = recipient.latest_optional(connection, i64::MAX)? else {
        return Ok(false);
    };
    if latest.route()?.is_some() {
        recipient.transition(
            connection,
            occurred_at_ms,
            latest.event_id,
            match outcome {
                Settlement::Delivered => Transition::Acknowledge,
                Settlement::Retired => Transition::Retire,
            },
        )?;
    }
    Ok(true)
}

fn pending(connection: &Connection, parent: ExchangeOwner<'_>) -> Result<Vec<Delivery>> {
    let mut statement = connection.prepare_cached(
        "SELECT opening.event_id, opening.item_id, opening.exchange_id,
                opening.kind, opening.details, opening.stream_id, opening.occurred_at_ms,
                opening.turn_id
         FROM session_event AS opening
         JOIN exchange AS child ON child.id = json_extract(opening.details, '$.source.child_exchange_id')
         WHERE opening.session_id = ?1 AND opening.kind = 'delivery_opened'
           AND opening.kind GLOB 'delivery_*'
           AND opening.item_id = 'child-report:' || child.id
           AND child.assigning_exchange_id = ?2
         ORDER BY opening.event_id",
    )?;
    let mut rows = statement.query(params![parent.session_id, parent.exchange_id])?;
    let mut deliveries = Vec::new();
    while let Some(row) = rows.next()? {
        let mut delivery = Delivery::from_opening(read_event(row)?)?;
        let latest = RecipientDelivery {
            session_id: parent.session_id,
            delivery_id: &delivery.identity.delivery_id,
        }
        .latest(connection, i64::MAX)?;
        if let Some(route) = latest.route()? {
            delivery.route = route;
            delivery.latest_event_id = latest.event_id;
            deliveries.push(delivery);
        }
    }
    Ok(deliveries)
}

fn require_parent(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    child_exchange_id: i64,
    explicit_user_input: bool,
) -> Result<()> {
    let owns: bool = connection.query_row(
        "SELECT EXISTS (
            SELECT 1 FROM exchange AS child
            JOIN exchange AS original ON original.id = child.assigning_exchange_id
            WHERE child.id = ?3 AND original.session_id = ?1 AND (
                original.id = ?2 OR (?4 AND original.state = 3 AND EXISTS (
                    SELECT 1 FROM session_event AS admitted
                    WHERE admitted.session_id = ?1 AND admitted.exchange_id = original.id
                      AND admitted.item_id = CAST(child.id AS TEXT) AND admitted.kind = 'delegation'
                      AND json_extract(admitted.details, '$.source') = 'user'
                ))
            )
        )",
        params![
            parent.session_id,
            parent.exchange_id,
            child_exchange_id,
            explicit_user_input
        ],
        |row| row.get(0),
    )?;
    ensure!(owns, "child report belongs to another parent exchange");
    Ok(())
}

fn report(delivery: Delivery) -> Result<Report> {
    let Source::ChildReport { child_exchange_id } = delivery.opening.source else {
        anyhow::bail!("invalid child report {}", delivery.identity.delivery_id);
    };
    Ok(Report {
        child_exchange_id,
        delivery_id: delivery.identity.delivery_id,
    })
}

/// Derive the stable recipient-local delivery address for a child exchange.
pub(in crate::storage::event_store) fn delivery_id(child_exchange_id: &ExchangeId) -> String {
    format!("child-report:{child_exchange_id}")
}

fn child_from_delivery(delivery_id: &str) -> Result<i64> {
    row_id(
        delivery_id
            .strip_prefix("child-report:")
            .context("invalid child report delivery identity")?,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn child_reports_recover_in_inbox_order_and_settle_only_the_captured_turn() -> Result<()> {
        let mut connection = in_memory()?;
        let parent = ExchangeOwner {
            session_id: "parent",
            exchange_id: "1",
        };
        let sibling = ExchangeOwner {
            session_id: "parent",
            exchange_id: "2",
        };
        let first = ExchangeId::from("3");
        let second = ExchangeId::from("4");
        let transaction = connection.transaction()?;
        transaction.execute(
            "UPDATE exchange SET state = 1, closed_at_ms = NULL WHERE id = 3",
            [],
        )?;
        publish(&transaction, &second, 5)?;
        let captured = &[delivery_id(&second)];
        assert_eq!(ready(&transaction, parent)?[0].child_exchange_id, second);
        assert!(has_open(&transaction, parent, None)?);
        attach(&transaction, parent, 1, captured, 5)?;
        assert!(ready(&transaction, parent)?.is_empty());
        transaction.execute(
            "UPDATE exchange SET state = 3, closed_at_ms = 6 WHERE id = 3",
            [],
        )?;
        publish(&transaction, &first, 6)?;
        publish(&transaction, &first, 7)?;
        assert_eq!(ready(&transaction, parent)?[0].child_exchange_id, first);
        recover(&transaction, parent, 7)?;
        let reports = ready(&transaction, parent)?;
        assert_eq!(
            reports
                .iter()
                .map(|report| &report.child_exchange_id)
                .collect::<Vec<_>>(),
            [&second, &first]
        );
        assert!(ready(&transaction, sibling)?.is_empty());
        assert!(attach(&transaction, sibling, 3, &[delivery_id(&first)], 8).is_err());
        attach(&transaction, parent, 1, captured, 8)?;
        assert_eq!(ready(&transaction, parent)?[0].child_exchange_id, first);
        recover(&transaction, parent, 9)?;
        assert_eq!(ready(&transaction, parent)?[0].child_exchange_id, second);
        attach(&transaction, parent, 2, captured, 10)?;
        acknowledge(&transaction, parent, 1, captured, 11)?;
        recover(&transaction, parent, 12)?;
        assert_eq!(ready(&transaction, parent)?[0].child_exchange_id, second);
        attach(&transaction, parent, 2, captured, 13)?;
        acknowledge(&transaction, parent, 2, captured, 14)?;
        retire(&transaction, parent, 15)?;
        publish(&transaction, &first, 16)?;
        recover(&transaction, parent, 17)?;
        assert!(ready(&transaction, parent)?.is_empty());
        let kinds = transaction
            .prepare(
                "SELECT kind FROM session_event
                 WHERE session_id = 'parent' AND item_id = 'child-report:4'
                 ORDER BY event_id",
            )?
            .query_map([], |row| row.get::<_, String>(0))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(
            kinds,
            [
                "delivery_opened",
                "delivery_attached",
                "delivery_returned",
                "delivery_attached",
                "delivery_returned",
                "delivery_attached",
                "delivery_returned",
                "delivery_attached",
                "delivery_acknowledged",
            ],
        );
        assert_eq!(reports[0].delivery_id, "child-report:4");
        transaction.commit()?;
        Ok(())
    }

    #[test]
    fn explicit_turn_captures_manual_child_result_without_reopening_its_parent() -> Result<()> {
        let mut connection = in_memory()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "UPDATE exchange SET state = 3, closed_at_ms = 4 WHERE id = 2;
             UPDATE exchange SET assigning_exchange_id = 2 WHERE id = 3;
             INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
             VALUES ('parent', 2, '3', 'delegation', 2, '{\"source\":\"user\"}');",
        )?;
        let id = ExchangeId::from("3");
        publish(&transaction, &id, 6)?;
        let original = ExchangeOwner {
            session_id: "parent",
            exchange_id: "2",
        };
        let receiving = ExchangeOwner {
            session_id: "parent",
            exchange_id: "1",
        };
        let captured = vec![delivery_id(&id)];
        assert!(attach(&transaction, receiving, 1, &captured, 7).is_err());
        let input = admitted_input::AdmittedTurnInput::new(
            crate::provider::ProviderInput::from_user_text("What did my child find?"),
            Vec::new(),
            captured.clone(),
        );
        let stream = admitted_input::write(&transaction, "1", &input)?;
        transaction.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, stream_id)
             VALUES ('parent', 1, 1, 'turn_requested', 8, ?1)",
            [stream],
        )?;
        attach(&transaction, receiving, 1, &captured, 8)?;
        assert!(ready(&transaction, original)?.is_empty());
        recover(&transaction, receiving, 9)?;
        assert_eq!(ready(&transaction, original)?[0].child_exchange_id, id);
        attach(&transaction, receiving, 1, &captured, 10)?;
        acknowledge_turn(&transaction, receiving, "1", 11)?;
        assert!(ready(&transaction, original)?.is_empty());
        assert!(matches!(
            settlement(&transaction, "parent", id.as_str())?,
            Some(super::super::super::delegation::Settlement::Delivered)
        ));
        transaction.commit()?;
        Ok(())
    }

    #[test]
    fn child_finishing_after_stop_cannot_publish_a_report() -> Result<()> {
        let mut connection = in_memory()?;
        let transaction = connection.transaction()?;
        transaction.execute(
            "UPDATE exchange SET state = 1, closed_at_ms = NULL WHERE id = 3",
            [],
        )?;
        let parent = ExchangeOwner {
            session_id: "parent",
            exchange_id: "1",
        };
        retire_unfinished(&transaction, parent, 6)?;
        transaction.execute(
            "UPDATE exchange SET state = 3, closed_at_ms = 7 WHERE id = 3",
            [],
        )?;
        publish(&transaction, &ExchangeId::from("3"), 7)?;
        assert!(ready(&transaction, parent)?.is_empty());
        transaction.commit()?;
        Ok(())
    }

    fn in_memory() -> Result<Connection> {
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise the recipient ledger against a disposable schema"
        )]
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("../schema_v109.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                   settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('parent', '.', 'Parent', 0, NULL, 'mock', '{}', 0, 1, 1),
                    ('child', '.', 'Child', 4, 'parent', 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_source_event_id, assigning_exchange_id, closed_at_ms)
             VALUES (1, 'parent', 1, 1, 0, 1, NULL, NULL),
                    (2, 'parent', 1, 1, 0, 2, NULL, NULL),
                    (3, 'child', 3, 1, 1, 3, 1, 5),
                    (4, 'child', 3, 1, 1, 4, 1, 5);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'mock', 1, 1), (2, 1, 'mock', 1, 1), (3, 2, 'mock', 1, 1);
             INSERT INTO exchange_summary (
                 exchange_id, exchange_outcome, thinking_has_detail,
                 tool_count, tool_success_count, tool_failure_count, tool_denial_count,
                 check_has_detail, check_run_count, check_definition_count,
                 check_definition_passed_count, check_case_count, check_case_passed_count,
                 agent_count, agent_completed_count, agent_tool_count,
                 agent_tool_success_count, agent_tool_denial_count,
                 checklist_item_count, checklist_completed_count, checklist_superseded_count,
                 timeline_has_notices
             )
             SELECT id, state, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
             FROM exchange WHERE id IN (3, 4);",
        )?;
        Ok(connection)
    }
}
