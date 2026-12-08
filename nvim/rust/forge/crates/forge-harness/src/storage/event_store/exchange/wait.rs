use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{
        ApprovalObservationEdit, Exchange, ExchangeClock, ExchangeMetrics, UserWait,
        WaitBlockerState,
    },
    provider::PermissionApprovalEvent,
    storage::SqliteStore,
};

use super::{ExchangeOwner, runtime};

const QUESTION: &str = "questions";
const CHILD: &str = "agent_wait";
const RESTART: &str = "restart";

/// Record active elapsed coordinates alongside the clock that measured them.
#[derive(Deserialize, Serialize)]
pub(super) struct Occupancy {
    elapsed_ms: u64,
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    timing_complete: bool,
    pub(super) user_wait_resume: bool,
    active_tools: usize,
    blockers: usize,
    #[serde(default)]
    tool_generation: u64,
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum WaitChange {
    Questions { ids: Vec<String> },
    ApprovalRequested,
    ApprovalEnded { event: Box<PermissionApprovalEvent> },
    Child { waiting: bool },
    Reset,
}

impl From<&ExchangeMetrics> for Occupancy {
    fn from(metrics: &ExchangeMetrics) -> Self {
        let (active_tools, blockers) = metrics.activity_counts();
        Self {
            elapsed_ms: metrics.observed_elapsed_ms,
            blocked_duration_ms: metrics.blocked_duration_ms,
            blocked_started_ms: metrics.blocked_started_ms,
            tool_duration_ms: metrics.tool_duration_ms,
            tool_started_ms: metrics.tool_started_ms,
            timing_complete: metrics.timing_complete,
            user_wait_resume: metrics.user_wait_resume,
            active_tools,
            blockers,
            tool_generation: 0,
        }
    }
}

impl Occupancy {
    pub(super) fn observed_elapsed_ms(&self) -> u64 {
        self.elapsed_ms
    }

    pub(super) fn observe_elapsed(&mut self, elapsed_ms: u64) {
        self.elapsed_ms = self.elapsed_ms.max(elapsed_ms);
    }

    pub(super) fn contains_background_tool(&self, generation: Option<u64>) -> bool {
        generation == Some(self.tool_generation)
    }

    /// Preserve the interval identity across clock writes that do not clear tools.
    pub(super) fn preserve_tool_generation(&mut self, previous: &Self) {
        self.tool_generation = previous.tool_generation;
        if previous.active_tools != 0 && self.active_tools == 0 {
            self.tool_generation += 1;
        }
    }

    /// Measure an accepted background update within the current occupancy interval.
    pub(super) fn observe_background_tool(
        &mut self,
        previous_generation: Option<u64>,
        running: bool,
        elapsed_ms: u64,
    ) -> Result<Option<u64>> {
        let was_active = self.contains_background_tool(previous_generation);
        if !running {
            self.release_tools(usize::from(was_active), elapsed_ms)?;
            return Ok(None);
        }
        self.observe_elapsed(elapsed_ms);
        if !was_active {
            self.active_tools = self
                .active_tools
                .checked_add(1)
                .context("too many active tools")?;
            self.blockers = self
                .blockers
                .checked_add(1)
                .context("too many active blockers")?;
            self.tool_started_ms.get_or_insert(elapsed_ms);
            self.blocked_started_ms.get_or_insert(elapsed_ms);
        }
        Ok(Some(self.tool_generation))
    }

    /// End observed waits at a restart boundary without discarding approval decisions.
    pub(super) fn record_restart(
        &self,
        connection: &Connection,
        owner: ExchangeOwner<'_>,
        now_ms: i64,
    ) -> Result<()> {
        if self.blockers > self.active_tools {
            append(connection, owner, RESTART, now_ms, &WaitChange::Reset)?;
        }
        Ok(())
    }

    /// Restore scalar measurements after rebuilding their addressed memberships.
    pub(super) fn restore(&self, metrics: &mut ExchangeMetrics) {
        metrics.observe_elapsed(self.elapsed_ms);
        metrics.blocked_duration_ms = self.blocked_duration_ms;
        metrics.blocked_started_ms = self.blocked_started_ms;
        metrics.tool_duration_ms = self.tool_duration_ms;
        metrics.tool_started_ms = self.tool_started_ms;
        metrics.timing_complete = self.timing_complete;
        metrics.user_wait_resume = self.user_wait_resume;
    }

    /// End the active intervals for the tools settled by a terminal turn.
    pub(super) fn release_tools(&mut self, count: usize, elapsed_ms: u64) -> Result<()> {
        self.observe_elapsed(elapsed_ms);
        if count == 0 {
            return Ok(());
        }
        self.active_tools = self
            .active_tools
            .checked_sub(count)
            .context("terminal tool occupancy changed")?;
        self.blockers = self
            .blockers
            .checked_sub(count)
            .context("terminal blocker occupancy changed")?;
        if self.active_tools == 0 {
            self.tool_generation += 1;
            crate::exchange::close_activity_interval(
                &mut self.tool_started_ms,
                &mut self.tool_duration_ms,
                elapsed_ms,
            );
        }
        if self.blockers == 0 {
            crate::exchange::close_activity_interval(
                &mut self.blocked_started_ms,
                &mut self.blocked_duration_ms,
                elapsed_ms,
            );
        }
        Ok(())
    }

    fn release_child(&mut self, waiting: bool, elapsed_ms: u64) -> Result<()> {
        self.observe_elapsed(elapsed_ms);
        if waiting {
            ensure!(
                self.blockers > self.active_tools,
                "accepted input has no child occupancy to release"
            );
            self.blockers -= 1;
            if self.blockers == 0 {
                crate::exchange::close_activity_interval(
                    &mut self.blocked_started_ms,
                    &mut self.blocked_duration_ms,
                    elapsed_ms,
                );
            }
        }
        Ok(())
    }
}

impl SqliteStore {
    /// Commit the complete set of questions the owner currently waits for.
    pub(in crate::storage) fn save_event_question_waits(
        &mut self,
        exchange: &Exchange,
        clock: ExchangeClock,
        previous: &[String],
        blockers: usize,
    ) -> Result<()> {
        self.commit_event_wait(
            exchange,
            QUESTION,
            clock,
            blockers,
            None,
            WaitChange::Questions {
                ids: exchange
                    .metrics
                    .awaited_questions()
                    .map(str::to_owned)
                    .collect(),
            },
            |connection, owner| {
                let ids = match latest(connection, owner, QUESTION)? {
                    Some(WaitChange::Questions { ids }) => ids,
                    None => Vec::new(),
                    Some(_) => anyhow::bail!("question wait has a different kind"),
                };
                ensure!(ids == previous, "durable question wait membership changed");
                Ok(())
            },
        )
    }

    /// Commit one authenticated approval observation with its elapsed coordinates.
    pub(in crate::storage) fn save_event_approval_wait(
        &mut self,
        exchange: &Exchange,
        event: &PermissionApprovalEvent,
        previous: &ApprovalObservationEdit,
    ) -> Result<()> {
        let blocker = UserWait::Approval.blocker(event.request_id().as_str());
        let change = if event.is_requested() {
            WaitChange::ApprovalRequested
        } else {
            WaitChange::ApprovalEnded {
                event: Box::new(event.clone()),
            }
        };
        self.commit_event_wait(
            exchange,
            &blocker,
            previous.clock,
            previous.wait.blocker_count,
            Some(previous.wait),
            change,
            |connection, owner| {
                let waiting = match latest(connection, owner, &blocker)? {
                    Some(WaitChange::ApprovalRequested) => true,
                    None => false,
                    Some(WaitChange::ApprovalEnded { .. }) => {
                        anyhow::bail!("approval decision is already committed");
                    }
                    Some(_) => anyhow::bail!("approval wait has a different kind"),
                };
                ensure!(
                    waiting == previous.wait.waiting,
                    "durable approval wait membership changed"
                );
                verify_terminal(connection, owner, exchange, previous.terminal_count)
            },
        )
    }

    /// Commit the parent exchange's observation of delegated activity.
    pub(in crate::storage) fn save_event_agent_wait(
        &mut self,
        exchange: &Exchange,
        previous: WaitBlockerState,
    ) -> Result<()> {
        self.commit_event_wait(
            exchange,
            CHILD,
            exchange.clock,
            previous.blocker_count,
            Some(previous),
            WaitChange::Child {
                waiting: exchange.metrics.waiting_for_agent(),
            },
            |connection, owner| {
                let waiting = match latest(connection, owner, CHILD)? {
                    Some(WaitChange::Child { waiting }) => waiting,
                    None => false,
                    Some(_) => anyhow::bail!("child wait has a different kind"),
                };
                ensure!(
                    waiting == previous.waiting,
                    "durable child wait membership changed"
                );
                Ok(())
            },
        )
    }

    fn commit_event_wait(
        &mut self,
        exchange: &Exchange,
        item: &str,
        clock: ExchangeClock,
        blockers: usize,
        previous: Option<WaitBlockerState>,
        change: WaitChange,
        verify_membership: impl FnOnce(&Connection, ExchangeOwner<'_>) -> Result<()>,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        ensure!(
            owner.state(&transaction)? == exchange.state()
                && owner.disposition(&transaction, i64::MAX)?
                    == crate::exchange::HistoryDisposition::Current,
            "wait transition lost its durable exchange"
        );
        let retained = runtime::clock_observation(&transaction, owner, i64::MAX)?
            .context("wait transition has no durable clock")?;
        ensure!(
            retained.clock == clock
                && retained.collection == exchange.collection
                && retained.cancellation_requested == exchange.cancellation_requested
                && retained.occupancy.blockers == blockers
                && retained.occupancy.active_tools == exchange.metrics.activity_counts().0
                && retained.occupancy.elapsed_ms <= exchange.metrics.observed_elapsed_ms
                && previous.is_none_or(|previous| {
                    retained.occupancy.blocked_duration_ms == previous.blocked_duration_ms
                        && retained.occupancy.blocked_started_ms == previous.blocked_started_ms
                        && retained.occupancy.user_wait_resume == previous.user_wait_resume
                }),
            "durable wait transition lost its clock predecessor"
        );
        verify_membership(&transaction, owner)?;

        // Commit the observation and its measured interval together.
        let now_ms = crate::provider::retry::now_ms();
        let event_id = append(&transaction, owner, item, now_ms, &change)?;
        if let WaitChange::ApprovalEnded { event } = &change {
            retain_approval_timeout(&transaction, exchange, event, event_id, now_ms)?;
        }
        Self::write_event_exchange_clock(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(())
    }
}

/// Record the accepted input's child wait release and interval before publishing it.
pub(in crate::storage) fn release_accepted_input_wait(
    connection: &Connection,
    exchange: &Exchange,
    now_ms: i64,
) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let waiting = match latest(connection, owner, CHILD)? {
        Some(WaitChange::Child { waiting }) => waiting,
        None => false,
        Some(_) => anyhow::bail!("accepted input found a different child wait kind"),
    };
    let (active_tools, blockers) = exchange.metrics.activity_counts();
    let mut retained = runtime::clock_observation(connection, owner, i64::MAX)?
        .context("accepted input has no durable clock")?;
    ensure!(
        waiting == exchange.metrics.waiting_for_agent()
            && retained.clock == exchange.clock
            && retained.collection == exchange.collection
            && retained.cancellation_requested == exchange.cancellation_requested
            && retained.occupancy.active_tools == active_tools
            && retained.occupancy.blockers == blockers
            && retained.occupancy.blocked_started_ms == exchange.metrics.blocked_started_ms
            && retained.occupancy.blocked_duration_ms == exchange.metrics.blocked_duration_ms,
        "accepted input lost its child wait predecessor"
    );
    if waiting {
        append(
            connection,
            owner,
            CHILD,
            now_ms,
            &WaitChange::Child { waiting: false },
        )?;
    }
    retained.occupancy.release_child(
        waiting,
        exchange
            .elapsed(now_ms)
            .max(exchange.metrics.observed_elapsed_ms),
    )?;
    runtime::retain_clock_observation(connection, owner, now_ms, &retained)
}

fn append(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    item: &str,
    now_ms: i64,
    change: &WaitChange,
) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, 'exchange_wait_changed', ?4, ?5) RETURNING event_id",
        params![owner.session_id, owner.exchange_id, item, now_ms, crate::codec::to_string(change)?],
        |row| row.get(0),
    )?)
}

fn retain_approval_timeout(
    connection: &Connection,
    exchange: &Exchange,
    event: &PermissionApprovalEvent,
    event_id: i64,
    occurred_at_ms: i64,
) -> Result<()> {
    use super::super::{activity, admission::row_id, content, notice};
    use crate::{buffer::tool_outcome, exchange::ThoughtCall, provider::PermissionDecision};

    let PermissionApprovalEvent::Resolved(resolution) = event else {
        return Ok(());
    };
    if !resolution
        .targets
        .iter()
        .any(|target| matches!(target.decision, PermissionDecision::TimedOut))
    {
        return Ok(());
    }
    let Some((turn, tool)) = exchange.tools().find(|(turn, tool)| {
        tool_outcome::matches_item(
            event,
            &turn.provider().thread_id,
            turn.provider().turn_id.as_str(),
            &tool.id,
        )
    }) else {
        return Ok(());
    };
    let turn_id = turn.provider().scope.turn_id.as_str();
    let Some(saved) = activity::tool(connection, row_id(turn_id)?, &tool.id)? else {
        return Ok(());
    };
    let detail = tool_outcome::approval_timeout_body(
        exchange,
        &ThoughtCall {
            id: &tool.id,
            turn,
            tool,
        },
    )?;
    let stream_id = format!("approval-timeout:{event_id}");
    content::append(connection, &stream_id, 0, &detail)?;
    notice::insert(
        connection,
        notice::NoticeWrite {
            owner: notice::NoticeOwner::invocation(&exchange.session_id, &exchange.id, turn_id)?,
            position: notice::NoticePosition {
                source_event_id: saved.position.introduction_id(),
                relative: notice::RelativePosition::AtAnchor,
                introduction_event_id: event_id,
            },
            display_at_ms: occurred_at_ms,
            heading: tool_outcome::APPROVAL_TIMEOUT_HEADING,
            body: Some(&notice::NoticeBody {
                stream_id,
                end_byte: u64::try_from(detail.len())?,
            }),
            kind: notice::NoticeKind::Status(notice::StatusNotice::ApprovalTimeout),
        },
    )?;
    Ok(())
}

/// Restore wait memberships and terminal approval reasons through an inclusive history cutoff.
pub(super) fn restore(connection: &Connection, exchange: &mut Exchange, cutoff: i64) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT item_id, details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = 'exchange_wait_changed' AND event_id <= ?3 ORDER BY event_id",
    )?;
    let mut rows = statement.query(params![exchange.session_id, exchange.id, cutoff])?;
    let mut questions = Vec::<String>::new();
    let mut approvals = BTreeSet::new();
    let mut child_waiting = false;
    while let Some(row) = rows.next()? {
        let item: String = row.get(0)?;
        let change: WaitChange = crate::codec::from_str(&row.get::<_, String>(1)?)?;
        match change {
            WaitChange::Questions { ids } => questions = ids,
            WaitChange::ApprovalRequested => {
                approvals.insert(item);
            }
            WaitChange::ApprovalEnded { event } => {
                approvals.remove(&item);
                exchange.retain_approval_terminal(&event)?;
            }
            WaitChange::Child { waiting } => child_waiting = waiting,
            WaitChange::Reset => {
                questions.clear();
                approvals.clear();
                child_waiting = false;
            }
        }
    }
    let elapsed_ms = exchange.metrics.observed_elapsed_ms;
    for blocker in approvals
        .into_iter()
        .chain(questions.iter().map(|id| UserWait::Answer.blocker(id)))
    {
        exchange.metrics.block(blocker, true, elapsed_ms);
    }
    if child_waiting {
        exchange.metrics.block(CHILD.to_owned(), true, elapsed_ms);
    }
    Ok(())
}

/// Read terminal approval decisions without loading any tool or message bodies.
pub(in crate::storage::event_store) fn approval_decisions(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Vec<PermissionApprovalEvent>> {
    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = 'exchange_wait_changed' AND json_extract(details, '$.kind') = 'approval_ended'
         AND event_id <= ?3 ORDER BY event_id",
    )?;
    let rows = statement.query_map(
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| row.get::<_, String>(0),
    )?;
    rows.map(|details| {
        let WaitChange::ApprovalEnded { event } = crate::codec::from_str(&details?)? else {
            anyhow::bail!("retained approval has the wrong wait transition");
        };
        Ok(*event)
    })
    .collect()
}

fn latest(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    item: &str,
) -> Result<Option<WaitChange>> {
    let details: Option<(i64, String)> = connection
        .query_row(
            "SELECT event_id, details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND item_id = ?3 AND kind = 'exchange_wait_changed' ORDER BY event_id DESC LIMIT 1",
            params![owner.session_id, owner.exchange_id, item],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    let Some((event_id, details)) = details else {
        return Ok(None);
    };
    let change = crate::codec::from_str(&details)?;
    if matches!(change, WaitChange::ApprovalEnded { .. }) {
        return Ok(Some(change));
    }
    let reset_since: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
           AND item_id = ?3 AND kind = 'exchange_wait_changed' AND event_id > ?4)",
        params![owner.session_id, owner.exchange_id, RESTART, event_id],
        |row| row.get(0),
    )?;
    Ok((!reset_since).then_some(change))
}

fn verify_terminal(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    exchange: &Exchange,
    expected_count: usize,
) -> Result<()> {
    let (count, last): (i64, Option<String>) = connection.query_row(
        "WITH terminal AS (
             SELECT event_id, details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                AND kind = 'exchange_wait_changed' AND json_extract(details, '$.kind') = 'approval_ended'
         )
         SELECT (SELECT count(*) FROM terminal),
                (SELECT details FROM terminal ORDER BY event_id DESC LIMIT 1)",
        params![owner.session_id, owner.exchange_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    let last = last
        .as_deref()
        .map(crate::codec::from_str)
        .transpose()?
        .map(|change| match change {
            WaitChange::ApprovalEnded { event } => Ok(event),
            _ => anyhow::bail!("approval terminal record has a different kind"),
        })
        .transpose()?;
    let expected = expected_count
        .checked_sub(1)
        .and_then(|index| exchange.approval_resolution.get(index));
    ensure!(
        usize::try_from(count)? == expected_count
            && last.as_deref().map(crate::codec::to_vec).transpose()?
                == expected.map(crate::codec::to_vec).transpose()?,
        "approval wait lost its durable decision predecessor"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    #[test]
    fn reload_preserves_overlapping_waits_and_rejects_stale_predecessors() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = crate::storage::test::event_history(directory.path())?;
        store.save_session(&crate::storage::test::session("session", "."))?;
        let mut exchange = crate::storage::test::running_exchange("waits");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;

        exchange.commit_agent_wait(true, 35, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        let questions = BTreeSet::from(["answer".into()]);
        exchange.commit_question_waits(&questions, 40, |staged, clock, previous, blockers| {
            store.save_question_waits(staged, clock, previous, blockers)
        })?;
        let mut restored = store
            .load_exchange(&exchange.id)?
            .context("wait exchange is missing")?;
        assert!(restored.metrics.waiting_for_agent());
        assert_eq!(
            restored.metrics.awaited_questions().collect::<Vec<_>>(),
            ["answer"]
        );
        assert_eq!(restored.clock, exchange.clock);
        assert_eq!(
            restored.metrics.blocked_started_ms,
            exchange.metrics.blocked_started_ms
        );
        assert!(
            store
                .save_question_waits(&exchange, exchange.clock, &[], 2)
                .is_err()
        );

        restored.commit_agent_wait(false, 50, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        restored.commit_question_waits(
            &BTreeSet::new(),
            60,
            |staged, clock, previous, blockers| {
                store.save_question_waits(staged, clock, previous, blockers)
            },
        )?;
        assert_eq!(restored.execution_started_at_ms(), Some(60));
        let reloaded = store
            .load_exchange(&exchange.id)?
            .context("wait exchange is missing")?;
        assert_eq!(reloaded.metrics.activity_counts(), (0, 0));
        assert_eq!(reloaded.metrics.blocked_duration_ms, 5);
        assert_eq!(reloaded.clock, restored.clock);
        Ok(())
    }

    #[test]
    fn restart_pause_retires_wait_membership_before_a_new_wait() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = crate::storage::test::event_history(directory.path())?;
        store.save_session(&crate::storage::test::session("session", "."))?;
        let mut exchange = crate::storage::test::running_exchange("restart-waits");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        exchange.commit_agent_wait(true, 35, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        let questions = BTreeSet::from(["answer".into()]);
        exchange.commit_question_waits(&questions, 40, |staged, clock, previous, blockers| {
            store.save_question_waits(staged, clock, previous, blockers)
        })?;

        use crate::exchange::ExchangeCollection;
        store.save_event_exchange_collection(&exchange, Some(ExchangeCollection::Pending), 45)?;
        exchange.collection = Some(ExchangeCollection::Settling);
        let previous_clock = exchange.clock;
        exchange.pause_for_restart(50)?;
        store.save_event_restart_pause(&exchange, previous_clock, 50)?;

        let mut restored = store
            .load_exchange(&exchange.id)?
            .context("wait exchange is missing")?;
        assert_eq!(restored.state(), crate::exchange::ExchangeState::Running);
        assert_eq!(restored.collection, Some(ExchangeCollection::Settling));
        assert_eq!(restored.metrics.activity_counts(), (0, 0));
        assert_eq!(restored.clock, exchange.clock);
        assert!(restored.commit_question_waits(
            &questions,
            55,
            |staged, clock, previous, blockers| {
                store.save_question_waits(staged, clock, previous, blockers)
            }
        )?);
        Ok(())
    }
}
