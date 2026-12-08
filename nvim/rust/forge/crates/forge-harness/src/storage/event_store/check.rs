use anyhow::{Context, Result, bail, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use super::{artifact::record::ArtifactId, exchange::ExchangeOwner, state_code::StateCode};
use crate::{checks::CheckState, exchange::ExchangeState};

pub(super) mod record;
pub(super) use record::{SavedCheck as CheckRecord, outstanding, runs_in_order};
mod runtime;
pub(super) use runtime::{retained_run, visit_record_artifacts};
pub(super) mod result;

const INVOCATION: &str = "invocation";
const PROGRESS: &str = "progress";

/// Address one execution of a saved check under its owning exchange.
///
/// Writes require a caller-owned transaction. Roll back the enclosing operation
/// on error so a lifecycle event and its row or artifact references commit together.
#[derive(Clone, Copy, Debug)]
pub(super) struct CheckOwner<'check> {
    pub(super) exchange: ExchangeOwner<'check>,
    pub(super) check_id: &'check str,
}

/// Track command state and the separate collection phase after process exit.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum CheckRunState {
    Command(CheckState),
    Collecting,
}

/// Describe the result committed with a check's terminal transition.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct CheckFinish {
    pub(super) outcome: CheckState,
    pub(super) exit_code: Option<i32>,
    pub(super) diagnostic: Option<String>,
    /// Compact evidence used while committing the exchange's Checks heading.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) facts: Option<crate::buffer::projection::CheckRunFacts>,
    /// Whether the worker collected the result or recovery synthesized interruption.
    #[serde(default, skip_serializing_if = "CheckFinishOrigin::is_collected")]
    pub(super) origin: CheckFinishOrigin,
}

/// Distinguish a collected result from a diagnostic created during recovery.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum CheckFinishOrigin {
    #[default]
    Collected,
    OwnerLost,
}

impl CheckFinishOrigin {
    fn is_collected(&self) -> bool {
        *self == Self::Collected
    }
}

/// Describe one durable step in a check run.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum CheckEvent {
    Admitted { name: String },
    Started,
    Collecting { exit_code: Option<i32> },
    Retired,
    Finished(CheckFinish),
}

/// Locate a check event and its timestamp in retained history.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct CheckHistoryEntry {
    pub(super) event_id: i64,
    pub(super) occurred_at_ms: i64,
    pub(super) event: CheckEvent,
}

#[derive(Deserialize, Serialize)]
struct Admission {
    name: String,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    after_close: bool,
}

#[derive(Deserialize, Serialize)]
struct Collection {
    exit_code: Option<i32>,
}

impl CheckOwner<'_> {
    /// Admit one saved-check execution. Exact retries reuse the opening event.
    pub(super) fn admit(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        name: &str,
    ) -> Result<i64> {
        self.admit_with_policy(connection, occurred_at_ms, name, false)
    }

    fn admit_with_policy(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        name: &str,
        automatic: bool,
    ) -> Result<i64> {
        self.require_transaction(connection)?;
        ensure!(!name.trim().is_empty(), "check definition name is empty");
        let state = self.exchange.state(connection)?;
        let after_close = automatic
            && if self.current(connection)?.is_some() {
                self.admitted_after_close(connection)?
            } else {
                state == ExchangeState::Complete
            };
        let details = serde_json::to_string(&Admission {
            name: name.into(),
            after_close,
        })?;
        if let Some(event_id) = self.replay(connection, "check_admitted", Some(&details))? {
            return Ok(event_id);
        }
        let finishing = automatic
            && state == ExchangeState::Finalizing
            && connection.query_row(
                "SELECT COALESCE((
                 SELECT json_extract(details, '$.outcome') = 'complete' FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_finalizing'
                 ORDER BY event_id DESC LIMIT 1
             ), 0)",
                params![self.exchange.session_id, self.exchange.exchange_id],
                |row| row.get::<_, bool>(0),
            )?;
        ensure!(
            matches!(state, ExchangeState::Queued | ExchangeState::Running)
                || finishing
                || after_close && state == ExchangeState::Complete,
            "exchange {} cannot admit a new check",
            self.exchange.exchange_id
        );
        record::admit(connection, self, occurred_at_ms, name)?;
        self.append(connection, occurred_at_ms, "check_admitted", Some(&details))
    }

    /// Mark a pending check running and record its start.
    pub(super) fn start(self, connection: &Connection, occurred_at_ms: i64) -> Result<i64> {
        self.transition(connection, occurred_at_ms, CheckEvent::Started, None)
    }

    /// Record the observed process exit while the result still needs collection.
    pub(super) fn collect(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        exit_code: Option<i32>,
    ) -> Result<i64> {
        self.transition(
            connection,
            occurred_at_ms,
            CheckEvent::Collecting { exit_code },
            None,
        )
    }

    /// Commit a terminal outcome with the result references written by the caller.
    ///
    /// An exact retry returns the original event even if the retry timestamp differs.
    pub(super) fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finish: CheckFinish,
        artifact_id: ArtifactId,
    ) -> Result<i64> {
        self.transition(
            connection,
            occurred_at_ms,
            CheckEvent::Finished(finish),
            Some(record::FinishedCheck {
                finished_at_ms: occurred_at_ms,
                artifact_id,
            }),
        )
    }

    /// Read the execution owned by this exact session and exchange.
    pub(super) fn current(self, connection: &Connection) -> Result<Option<CheckRecord>> {
        record::current(connection, self)
    }

    /// Read the run's lifecycle steps in event order from the supplied snapshot.
    pub(super) fn history(self, connection: &Connection) -> Result<Vec<CheckHistoryEntry>> {
        let mut statement = connection.prepare_cached(
            "SELECT event_id, occurred_at_ms, kind, details FROM session_event
             WHERE item_id = ?1 AND exchange_id = ?2 AND session_id = ?3
               AND kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')
             ORDER BY event_id",
        )?;
        statement
            .query_map(
                params![
                    self.check_id,
                    self.exchange.exchange_id,
                    self.exchange.session_id
                ],
                |row| {
                    Ok((
                        row.get(0)?,
                        row.get(1)?,
                        row.get::<_, String>(2)?,
                        row.get::<_, Option<String>>(3)?,
                    ))
                },
            )?
            .map(|row| {
                let (event_id, occurred_at_ms, kind, details) = row?;
                Ok(CheckHistoryEntry {
                    event_id,
                    occurred_at_ms,
                    event: read_event(&kind, details.as_deref())?,
                })
            })
            .collect()
    }

    fn transition(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        event: CheckEvent,
        result: Option<record::FinishedCheck>,
    ) -> Result<i64> {
        use CheckRunState::{Collecting, Command};
        self.require_transaction(connection)?;
        let (kind, details, next) = match &event {
            CheckEvent::Started => ("check_started", None, Command(CheckState::Running)),
            CheckEvent::Collecting { exit_code } => (
                "check_collecting",
                Some(serde_json::to_string(&Collection {
                    exit_code: *exit_code,
                })?),
                Collecting,
            ),
            CheckEvent::Finished(finish) => (
                "check_finished",
                Some(serde_json::to_string(finish)?),
                Command(finish.outcome),
            ),
            CheckEvent::Admitted { .. } => bail!("check admission inserts a new execution"),
            CheckEvent::Retired => bail!("check retirement leaves execution state unchanged"),
        };
        if let Some(event_id) = self.replay(connection, kind, details.as_deref())? {
            if let Some(result) = result {
                ensure!(
                    self.current(connection)?
                        .and_then(|record| record.result)
                        .is_some_and(|saved| saved.artifact_id == result.artifact_id),
                    "check {} retry changed its result artifact",
                    self.check_id
                );
            }
            return Ok(event_id);
        }
        let current = self
            .current(connection)?
            .context("check has no admitted owner")?;
        let exchange_state = self.exchange.state(connection)?;
        ensure!(
            matches!(
                exchange_state,
                ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing
            ) || exchange_state == ExchangeState::Complete
                && self.admitted_after_close(connection)?
                || exchange_state == ExchangeState::Cancelled
                    && matches!(
                        &event,
                        CheckEvent::Collecting { .. } | CheckEvent::Finished(_)
                    )
                    && self.replay(connection, "check_retired", None)?.is_some(),
            "exchange {} has already settled",
            self.exchange.exchange_id
        );
        match (current.state, event) {
            (Command(CheckState::Pending), CheckEvent::Started) => {}
            (Command(CheckState::Running), CheckEvent::Collecting { .. }) => {}
            (
                state @ (Command(CheckState::Pending | CheckState::Running) | Collecting),
                CheckEvent::Finished(finish),
            ) => {
                ensure!(
                    !matches!(finish.outcome, CheckState::Pending | CheckState::Running),
                    "check finish requires a terminal outcome"
                );
                if state == Collecting {
                    let history = self.history(connection)?;
                    let collected = history
                        .iter()
                        .find_map(|entry| match &entry.event {
                            CheckEvent::Collecting { exit_code } => Some(*exit_code),
                            _ => None,
                        })
                        .context("collecting check has no process exit event")?;
                    ensure!(
                        collected == finish.exit_code,
                        "check result conflicts with collected exit code"
                    );
                }
            }
            _ => bail!(
                "check {} cannot record {kind} from {:?}",
                self.check_id,
                current.state
            ),
        }
        record::transition(connection, self, current.state, next, result.as_ref())?;
        self.append(connection, occurred_at_ms, kind, details.as_deref())
    }

    fn replay(
        self,
        connection: &Connection,
        kind: &str,
        details: Option<&str>,
    ) -> Result<Option<i64>> {
        let previous: Option<(i64, String, String, Option<String>)> = connection
            .query_row(
                "SELECT event_id, session_id, exchange_id, details FROM session_event
                 WHERE item_id = ?1 AND kind = ?2
                   AND kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')",
                params![self.check_id, kind],
                |row| Ok((row.get(0)?, row.get(1)?, super::admission::read_id(row, 2)?, row.get(3)?)),
            )
            .optional()?;
        let Some((event_id, session_id, exchange_id, previous_details)) = previous else {
            return Ok(None);
        };
        ensure!(
            session_id == self.exchange.session_id
                && exchange_id == self.exchange.exchange_id
                && previous_details.as_deref() == details,
            "conflicting {kind} evidence for check {}",
            self.check_id
        );
        Ok(Some(event_id))
    }

    fn admitted_after_close(self, connection: &Connection) -> Result<bool> {
        Ok(connection.query_row(
            "SELECT COALESCE(json_extract(details, '$.after_close'), 0)
             FROM session_event WHERE item_id = ?1 AND session_id = ?2
               AND exchange_id = ?3 AND kind = 'check_admitted'",
            params![
                self.check_id,
                self.exchange.session_id,
                self.exchange.exchange_id
            ],
            |row| row.get(0),
        )?)
    }

    fn append(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        kind: &str,
        details: Option<&str>,
    ) -> Result<i64> {
        Ok(connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6) RETURNING event_id",
            params![self.exchange.session_id, self.exchange.exchange_id, self.check_id, kind, occurred_at_ms, details],
            |row| row.get(0),
        )?)
    }

    fn require_transaction(self, connection: &Connection) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "check events require a write transaction"
        );
        ensure!(
            !self.check_id.trim().is_empty(),
            "check execution identity is empty"
        );
        Ok(())
    }
}

/// Release the stopped exchange's checks while their workers still own collection.
pub(super) fn retire_outstanding(
    connection: &Connection,
    exchange: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "retiring checks requires a write transaction"
    );
    let mut retired: std::collections::BTreeSet<_> = pending_result_ids(connection, exchange)?
        .into_iter()
        .collect();
    retired.extend(record::replayable_results(connection, exchange)?);
    retired.extend(
        outstanding(connection, exchange)?
            .into_iter()
            .map(|check| check.id),
    );
    for check_id in retired {
        let owner = CheckOwner {
            exchange,
            check_id: &check_id,
        };
        owner.append(connection, occurred_at_ms, "check_retired", None)?;
    }
    Ok(())
}

/// List original tool runs still owed to this exchange, independently of process collection.
pub(super) fn pending_result_ids(
    connection: &Connection,
    exchange: ExchangeOwner<'_>,
) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(
        "SELECT run.id FROM \"check\" AS run
         JOIN exchange ON exchange.id = run.exchange_id
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
           AND run.state BETWEEN ?3 AND ?4
           AND EXISTS (SELECT 1 FROM artifact_reference AS receipt
             WHERE receipt.owner_kind = 'check' AND receipt.owner_id = run.id AND receipt.role = 'tool_receipt')
           AND NOT EXISTS (SELECT 1 FROM session_event AS retired WHERE retired.item_id = run.id
             AND retired.session_id = ?2 AND retired.exchange_id = ?1 AND retired.kind = 'check_retired'
             AND retired.kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished'))
           AND NOT EXISTS (SELECT 1 FROM session_event AS finished WHERE finished.item_id = run.id
             AND finished.session_id = ?2 AND finished.exchange_id = ?1 AND finished.kind = 'check_finished'
             AND json_extract(finished.details, '$.origin') = 'owner_lost')
           AND NOT EXISTS (SELECT 1 FROM session_event AS delivered WHERE delivered.item_id = run.id
             AND delivered.session_id = ?2 AND delivered.exchange_id = ?1 AND delivered.kind = 'check_result_delivered'
             AND delivered.event_id > COALESCE((
                 SELECT max(replay.event_id) FROM session_event AS replay
                 WHERE replay.session_id = ?2 AND replay.exchange_id = ?1
                   AND replay.item_id = run.id AND replay.kind = 'check_replay_requested'
             ), 0))
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    Ok(statement
        .query_map(
            params![
                exchange.exchange_id,
                exchange.session_id,
                StateCode(CheckRunState::Command(CheckState::Pending)),
                StateCode(CheckRunState::Collecting),
            ],
            |row| row.get(0),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

fn read_event(kind: &str, details: Option<&str>) -> Result<CheckEvent> {
    Ok(match kind {
        "check_admitted" => {
            let admission: Admission =
                serde_json::from_str(details.context("missing check admission")?)?;
            CheckEvent::Admitted {
                name: admission.name,
            }
        }
        "check_started" => CheckEvent::Started,
        "check_collecting" => {
            let collection: Collection =
                serde_json::from_str(details.context("missing check collection")?)?;
            CheckEvent::Collecting {
                exit_code: collection.exit_code,
            }
        }
        "check_retired" => CheckEvent::Retired,
        "check_finished" => CheckEvent::Finished(serde_json::from_str(
            details.context("missing check result")?,
        )?),
        _ => bail!("unknown check event kind {kind}"),
    })
}

#[cfg(test)]
mod tests;
