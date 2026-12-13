//! Measure how much context each provider turn adds.
//!
//! A turn's growth is `after - before + compacted`: the context it started from, the last
//! measured context inside it, and the tokens compaction removed while it ran. Compaction is
//! the only thing that shrinks a context, so a measured drop between two readings counts as
//! compacted tokens rather than negative growth. A value that cannot be measured stays absent
//! instead of falling back to an older reading, so analytics can exclude the turn.

/// The context measurements saved with one turn.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct TurnContext {
    /// Last measured context before the turn started.
    pub before: Option<u64>,
    /// Last measured context inside the turn; absent while a compaction awaits a measurement.
    pub after: Option<u64>,
    /// Tokens compaction removed during the turn; absent when a compaction's size is unknown.
    pub compacted: Option<u64>,
}

/// The measurements of an exchange's turns, saved with its close transaction.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ExchangeContext {
    /// Each measured turn's identity and measurements, in observation order.
    turns: Vec<(String, TurnContext)>,
}

impl ExchangeContext {
    pub fn turn(&self, turn_id: &str) -> Option<TurnContext> {
        self.turns
            .iter()
            .rev()
            .find(|(id, _)| id == turn_id)
            .map(|(_, context)| *context)
    }

    /// Replace the measurement under its original native turn identity.
    pub fn apply(&mut self, turn_id: &str, turn: TurnContext) {
        match self.turns.iter_mut().find(|(id, _)| id == turn_id) {
            Some((_, saved)) => *saved = turn,
            None => self.turns.push((turn_id.to_owned(), turn)),
        }
    }

    /// Each measured turn's identity and measurements.
    pub fn turns(&self) -> impl Iterator<Item = (&str, TurnContext)> {
        self.turns.iter().map(|(id, turn)| (id.as_str(), *turn))
    }

    /// Tokens compaction removed across the measured turns, unknown when any turn's is.
    pub fn compacted(&self) -> Option<u64> {
        self.turns
            .iter()
            .try_fold(0_u64, |total, (_, turn)| total.checked_add(turn.compacted?))
            .filter(|_| !self.turns.is_empty())
    }
}

/// Identify the root turn whose context is being measured.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ContextTurn {
    pub exchange_id: String,
    pub turn_id: String,
}

/// One observation that changes a turn's context measurements.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ContextObservation {
    /// A provider measured the context of a model request.
    Measured(u64),
    /// A provider compacted the turn's context; `pre` is its own pre-compaction count.
    Compacted { pre: Option<u64> },
}

/// Track the measurements of the root turn that is currently reporting context.
///
/// The tracker lives in memory with the session owner, so observing context reads and writes
/// no history; the exchange saves its turns' measurements when it closes.
#[derive(Debug, Default)]
pub struct ContextGrowth {
    tracked: Option<TrackedTurn>,
    /// The last tracked turn's final measurement, which starts its successor.
    carried: Option<(ContextTurn, u64)>,
}

#[derive(Debug)]
struct TrackedTurn {
    turn: ContextTurn,
    context: TurnContext,
    /// The context a compaction started from while it awaits the next measurement, and
    /// whether the provider reported that count itself.
    compacting_from: Option<(Option<u64>, bool)>,
}

impl ContextGrowth {
    /// Apply one observation to `turn` and return its measurements.
    ///
    /// A newly tracked turn starts from the previous tracked turn's final measurement only
    /// when that turn directly precedes it: `predecessor` names the preceding turn in the same
    /// exchange, or is `None` for an exchange's first turn, which follows the last turn of an
    /// earlier exchange.
    pub fn observe(
        &mut self,
        turn: ContextTurn,
        predecessor: Option<&str>,
        observation: ContextObservation,
    ) -> TurnContext {
        self.begin_turn(turn, predecessor);
        let tracked = self
            .tracked
            .as_mut()
            .expect("tracked turn was just ensured");
        tracked.observe(observation);
        tracked.context
    }

    pub fn start_exchange_turn(&mut self, exchange_id: &str, turns: &[crate::turn::Turn]) {
        if let Some((turn, prior)) = turns.split_last() {
            self.begin_turn(
                ContextTurn {
                    exchange_id: exchange_id.to_owned(),
                    turn_id: turn.provider().turn_id.as_str().to_owned(),
                },
                prior
                    .last()
                    .map(|previous| previous.provider().turn_id.as_str()),
            );
        }
    }

    fn begin_turn(&mut self, turn: ContextTurn, predecessor: Option<&str>) {
        if self
            .tracked
            .as_ref()
            .is_none_or(|tracked| tracked.turn != turn)
        {
            if let Some(previous) = self.tracked.take() {
                self.carried = previous.context.after.map(|after| (previous.turn, after));
            }
            let before = self.carried.take().and_then(|(previous, after)| {
                let follows = match predecessor {
                    Some(predecessor) => {
                        previous.exchange_id == turn.exchange_id && previous.turn_id == predecessor
                    }
                    None => previous.exchange_id != turn.exchange_id,
                };
                follows.then_some(after)
            });
            self.tracked = Some(TrackedTurn {
                turn,
                context: TurnContext {
                    before,
                    after: None,
                    compacted: Some(0),
                },
                compacting_from: None,
            });
        }
    }

    /// Forget the last measurement after the context changed outside any turn, such as a
    /// compaction between turns, a model change, or a rewind, so the next turn has no start.
    pub fn invalidate(&mut self) {
        self.tracked = None;
        self.carried = None;
    }
}

impl TrackedTurn {
    fn observe(&mut self, observation: ContextObservation) {
        let context = &mut self.context;
        match observation {
            ContextObservation::Measured(used) => {
                let compacting = self.compacting_from.take();
                let previous = match compacting {
                    Some((from, _)) => from,
                    None => context.after.or(context.before),
                };
                match previous {
                    Some(previous) => {
                        let removed = previous.saturating_sub(used);
                        context.compacted = context
                            .compacted
                            .and_then(|compacted| compacted.checked_add(removed));
                    }
                    // A compaction whose starting size is unknown leaves the removal unknown.
                    None if compacting.is_some() => context.compacted = None,
                    None => {}
                }
                context.after = Some(used);
            }
            ContextObservation::Compacted { pre } => {
                match self.compacting_from {
                    // A provider reports one compaction through several updates. Its own
                    // pre-compaction count replaces the fallback taken from the last reading.
                    Some((_, true)) => {}
                    Some((_, false)) if pre.is_none() => {}
                    _ => {
                        let from = pre.or(context.after).or(context.before);
                        self.compacting_from = Some((from, pre.is_some()));
                    }
                }
                // The last reading predates the compaction, so the turn has no current
                // measurement until the provider reports one.
                context.after = None;
            }
        }
    }
}

use crate::Exchange;
use crate::RunningTurn;
use forge_provider_api::TurnAddress;

impl RunningTurn<'_> {
    pub fn observe_context(
        self,
        tracker: &mut ContextGrowth,
        observation: ContextObservation,
    ) -> Option<ContextChange> {
        let address = self.record.turn[self.position].provider();
        let id = address.turn_id.as_str();
        let previous = self.record.metrics.context.turn(id);
        let current = tracker.observe(
            ContextTurn {
                exchange_id: self.record.id.clone(),
                turn_id: id.to_owned(),
            },
            self.position
                .checked_sub(1)
                .map(|index| self.record.turn[index].provider().turn_id.as_str()),
            observation,
        );
        if previous == Some(current) {
            return None;
        }
        self.record.metrics.context.apply(id, current);
        Some(ContextChange {
            address: address.clone(),
            turn_count: self.record.turn.len(),
            previous,
            current,
        })
    }
}

#[derive(Debug)]
pub struct ContextChange {
    pub address: TurnAddress,
    pub turn_count: usize,
    previous: Option<TurnContext>,
    current: TurnContext,
}

impl ContextChange {
    pub fn matches(&self, record: &Exchange) -> bool {
        record.id == self.address.scope.exchange_id.as_str()
            && record.turn.len() == self.turn_count
            && record
                .turn
                .last()
                .is_some_and(|turn| turn.provider() == &self.address)
            && record.metrics.context.turn(self.address.turn_id.as_str()) == self.previous
    }
}

impl Exchange {
    /// Install a measurement only on the matching projection of its predecessor.
    pub fn project_context(&mut self, change: &ContextChange) -> bool {
        if !change.matches(self) {
            return false;
        }
        self.metrics
            .context
            .apply(change.address.turn_id.as_str(), change.current);
        true
    }

    pub fn context_endpoints(&self) -> (Option<u64>, Option<u64>) {
        let context = &self.metrics.context;
        let before = context
            .turns()
            .next()
            .filter(|(id, _)| {
                self.turn
                    .first()
                    .is_some_and(|turn| turn.provider().turn_id.as_str() == *id)
            })
            .and_then(|(_, turn)| turn.before);
        let after = context
            .turns()
            .last()
            .filter(|(id, _)| {
                self.turn
                    .last()
                    .is_some_and(|turn| turn.provider().turn_id.as_str() == *id)
            })
            .and_then(|(_, turn)| turn.after);
        (before, after)
    }
}
