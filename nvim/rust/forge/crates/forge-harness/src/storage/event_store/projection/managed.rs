use std::{collections::HashMap, ops::RangeInclusive};

use anyhow::{Context, Result};
use forge_buffer::width::WidthProfile;
use rusqlite::{Connection, OptionalExtension, params};

use crate::{
    agent::{Agent, Delegation},
    buffer::{
        identity::DisplayRegistry,
        projection::{
            self, ProjectedEntry, ProjectionSource, RetainedAgentDisplay, RetainedAgentRun,
        },
    },
    exchange::{
        Exchange, ExchangeClock, ExchangeOpening, ExchangeOutcome, ExchangeState, ToolCounter,
    },
};

use super::super::{
    delegation,
    exchange::{self, ExchangeOwner},
    file_paths, lineage, usage,
};
use super::transcript;

/// Assignments and immutable profiles selected for this parent transcript fragment.
pub(super) struct ManagedSection {
    reference: Vec<(i64, Delegation)>,
    profile: HashMap<String, Option<Agent>>,
}

impl ManagedSection {
    pub(super) fn read(
        connection: &Connection,
        owner: ExchangeOwner<'_>,
        cutoff: i64,
        positions: RangeInclusive<i64>,
    ) -> Result<Self> {
        let reference: Vec<_> = delegation::parent_references_between(
            connection,
            owner,
            *positions.start(),
            *positions.end(),
            false,
        )?
        .into_iter()
        .map(|reference| (reference.position, reference.display(owner.exchange_id)))
        .collect();
        let mut profile = HashMap::new();
        for (_, reference) in &reference {
            if let std::collections::hash_map::Entry::Vacant(entry) =
                profile.entry(reference.child_agent_id.clone())
            {
                entry.insert(delegation::read_display_agent(
                    connection,
                    owner.session_id,
                    &reference.child_agent_id,
                    cutoff,
                )?);
            }
        }
        Ok(Self { reference, profile })
    }

    pub(super) fn spawn(
        &self,
        event_id: i64,
        width: &WidthProfile,
        display: &mut DisplayRegistry,
    ) -> Result<ProjectedEntry> {
        let index = self
            .reference
            .binary_search_by_key(&event_id, |(position, _)| *position)
            .ok()
            .context("indexed delegation has no original assignment")?;
        let delegation = &self.reference[index].1;
        let run = self
            .profile
            .get(&delegation.child_agent_id)
            .and_then(Option::as_ref);
        projection::project(
            ProjectionSource::RetainedAgentSpawn { delegation, run },
            width,
            0,
            false,
            &HashMap::new(),
            &HashMap::new(),
            display,
        )
    }

    pub(super) fn summary(
        &self,
        connection: &Connection,
        owner: ExchangeOwner<'_>,
        root: &transcript::Root,
        width: &WidthProfile,
        display: &mut DisplayRegistry,
    ) -> Result<Option<ProjectedEntry>> {
        if self.reference.is_empty() {
            return Ok(None);
        }
        let cutoff = root.cutoff;
        let opening: exchange::Opening = super::decode(&root.event)?;
        let phase = owner.phase_through(connection, cutoff, &opening)?;
        let closed = phase.completed_at_ms().is_some();
        let clock = exchange::runtime::clock_observation(connection, owner, cutoff)?;
        let stop_started_ms = if !closed
            && (phase.outcome() == Some(ExchangeOutcome::Cancelled)
                || clock.is_some_and(|clock| clock.cancellation_requested))
        {
            let started: Option<i64> = connection.query_row(
                "SELECT json_extract(details, '$.native_started_at_ms') FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND event_id <= ?3
                   AND kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL
                 ORDER BY event_id DESC LIMIT 1",
                params![owner.session_id, owner.exchange_id, cutoff],
                |row| row.get(0),
            ).optional()?;
            Some(started.unwrap_or(i64::MIN))
        } else {
            None
        };
        let runs = self.runs(connection, cutoff)?;
        if !runs.iter().any(|run| {
            run.exchange.is_finished()
                && !stop_started_ms.is_some_and(|start| {
                    run.exchange.state() == ExchangeState::Cancelled
                        && run
                            .exchange
                            .completed_at_ms()
                            .is_none_or(|end| end >= start)
                })
        }) {
            return Ok(None);
        }
        let identity = format!("{}:agents", owner.exchange_id);
        projection::project(
            ProjectionSource::RetainedAgentSummary {
                exchange_id: owner.exchange_id,
                identity: &identity,
                runs: &runs,
                closed,
                stop_started_ms,
            },
            width,
            0,
            false,
            &HashMap::new(),
            &HashMap::new(),
            display,
        )
        .map(Some)
    }

    /// Capture the completed results visible on a settled parent without retaining child exchanges.
    pub(super) fn settled_display(
        connection: &Connection,
        owner: ExchangeOwner<'_>,
        cutoff: i64,
    ) -> Result<Option<RetainedAgentDisplay>> {
        let section = Self::read(connection, owner, cutoff, i64::MIN..=cutoff)?;
        Ok(RetainedAgentDisplay::capture(
            &section.runs(connection, cutoff)?,
        ))
    }

    fn runs(&self, connection: &Connection, cutoff: i64) -> Result<Vec<RetainedAgentRun<'_>>> {
        let mut latest = Vec::<&Delegation>::new();
        let mut index = HashMap::<&str, usize>::new();
        for (_, reference) in &self.reference {
            match index.entry(reference.child_agent_id.as_str()) {
                std::collections::hash_map::Entry::Vacant(entry) => {
                    entry.insert(latest.len());
                    latest.push(reference);
                }
                std::collections::hash_map::Entry::Occupied(entry) => {
                    let previous = &mut latest[*entry.get()];
                    if reference.created_at_ms >= previous.created_at_ms {
                        *previous = reference;
                    }
                }
            }
        }
        let mut runs = Vec::with_capacity(latest.len());
        for delegation in latest {
            let Some(run) = self
                .profile
                .get(&delegation.child_agent_id)
                .and_then(Option::as_ref)
            else {
                continue;
            };
            if let Some(exchange) = child_summary(connection, delegation, cutoff)? {
                let files = if exchange.is_finished() {
                    let child = ExchangeOwner {
                        session_id: &exchange.session_id,
                        exchange_id: &exchange.id,
                    };
                    file_paths::count(connection, child, cutoff)?
                } else {
                    None
                };
                runs.push(RetainedAgentRun {
                    delegation,
                    run,
                    exchange,
                    files,
                });
            }
        }
        Ok(runs)
    }
}

fn child_summary(
    connection: &Connection,
    delegation: &Delegation,
    cutoff: i64,
) -> Result<Option<Exchange>> {
    let owner = ExchangeOwner {
        session_id: &delegation.child_agent_id,
        exchange_id: &delegation.child_exchange_id,
    };
    if lineage::exchange_retracted(connection, owner.exchange_id, cutoff)? {
        return Ok(None);
    }
    let (created_at_ms, opening): (i64, String) = connection.query_row(
        "SELECT occurred_at_ms, details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_opened' AND event_id <= ?3",
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| Ok((row.get(0)?, row.get(1)?)),
    ).context("indexed child summary has no original exchange")?;
    let opening: exchange::Opening = serde_json::from_str(&opening)?;
    // The child summary only uses lifecycle, timing and accounting facts.
    let mut child = Exchange::retained_root(
        owner.exchange_id.to_owned(),
        owner.session_id.to_owned(),
        opening.ordinal,
        String::new(),
        ExchangeOpening::user_text(String::new()),
        opening.state,
        created_at_ms,
    )?;
    child.phase = owner.phase_through(connection, cutoff, &opening)?;
    if let Some(completed_at_ms) = child.completed_at_ms() {
        child.metrics = usage::ledger(connection, owner.session_id, owner.exchange_id, cutoff)?;
        let (started_at_ms, error, finalizing_at_ms): (Option<i64>, Option<String>, Option<i64>) =
            connection.query_row(
                "SELECT (
                 SELECT occurred_at_ms FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                  AND kind = 'exchange_started' AND event_id <= ?3 ORDER BY event_id LIMIT 1
             ), (
                 SELECT json_extract(details, '$.finalization_error') FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_closed'
                   AND event_id <= ?3 ORDER BY event_id DESC LIMIT 1
             ), (
                 SELECT occurred_at_ms FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                   AND kind = 'exchange_finalizing' AND event_id <= ?3 ORDER BY event_id LIMIT 1
             )",
                params![owner.session_id, owner.exchange_id, cutoff],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?;
        let stopped_at_ms = finalizing_at_ms.unwrap_or(completed_at_ms);
        let elapsed_ms = started_at_ms
            .and_then(|start| u64::try_from(stopped_at_ms.saturating_sub(start)).ok())
            .unwrap_or_default();
        child.clock = ExchangeClock::Paused { elapsed_ms };
        exchange::runtime::restore_clock(connection, &mut child, cutoff)?;
        child.pause(stopped_at_ms);
        child.finalization_error = error;
        child.tool_counter = tool_counts(connection, owner, cutoff)?;
    }
    Ok(Some(child))
}

pub(super) fn tool_counts(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<ToolCounter> {
    let (total, completed, failed, denied): (i64, i64, i64, i64) = connection.query_row(
        "SELECT count(opened.event_id),
                count(CASE WHEN json_extract(finished.details, '$.outcome.kind') = 'succeeded' THEN 1 END),
                count(CASE WHEN json_extract(finished.details, '$.outcome.kind') = 'failed' THEN 1 END),
                count(CASE WHEN json_extract(finished.details, '$.outcome.kind') = 'denied' THEN 1 END)
         FROM session_event AS opened
         LEFT JOIN session_event AS finished ON finished.session_id = opened.session_id
           AND finished.exchange_id = opened.exchange_id AND finished.turn_id = opened.turn_id
           AND finished.item_id = opened.item_id AND finished.kind = 'tool_finished'
           AND finished.event_id <= ?3
         WHERE opened.session_id = ?1 AND opened.exchange_id = ?2 AND opened.kind = 'tool_opened'
            AND opened.event_id <= ?3",
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
    )?;
    Ok(ToolCounter {
        total: usize::try_from(total)?,
        completed: usize::try_from(completed)?,
        failed: usize::try_from(failed)?,
        denied: usize::try_from(denied)?,
        running: 0,
    })
}
