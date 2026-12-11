//! Measure how much context each provider turn adds.
//!
//! A turn's growth is `after - before + compacted`: the context it started from, the last
//! measured context inside it, and the tokens compaction removed while it ran. Compaction is
//! the only thing that shrinks a context, so a measured drop between two readings counts as
//! compacted tokens rather than negative growth. A value that cannot be measured stays absent
//! instead of falling back to an older reading, so analytics can exclude the turn.

/// The context measurements saved with one turn.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub(crate) struct TurnContext {
    /// Last measured context before the turn started.
    pub(crate) before: Option<u64>,
    /// Last measured context inside the turn; absent while a compaction awaits a measurement.
    pub(crate) after: Option<u64>,
    /// Tokens compaction removed during the turn; absent when a compaction's size is unknown.
    pub(crate) compacted: Option<u64>,
}

/// The measurements of an exchange's turns, saved with its close transaction.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(crate) struct ExchangeContext {
    /// Context before the exchange's first measured turn.
    pub(crate) before: Option<u64>,
    /// Context after the exchange's latest measured turn.
    pub(crate) after: Option<u64>,
    /// Each measured turn's identity and measurements, in observation order.
    turns: Vec<(String, TurnContext)>,
}

impl ExchangeContext {
    /// Replace one turn's measurements and refresh the exchange totals.
    pub(crate) fn apply(&mut self, turn_id: &str, turn: TurnContext) {
        match self.turns.iter_mut().find(|(id, _)| id == turn_id) {
            Some((_, saved)) => *saved = turn,
            None => self.turns.push((turn_id.to_owned(), turn)),
        }
        self.before = self.turns.first().and_then(|(_, first)| first.before);
        self.after = turn.after;
    }

    /// Each measured turn's identity and measurements.
    pub(crate) fn turns(&self) -> impl Iterator<Item = (&str, TurnContext)> {
        self.turns.iter().map(|(id, turn)| (id.as_str(), *turn))
    }

    /// Tokens compaction removed across the measured turns, unknown when any turn's is.
    pub(crate) fn compacted(&self) -> Option<u64> {
        self.turns
            .iter()
            .try_fold(0_u64, |total, (_, turn)| total.checked_add(turn.compacted?))
            .filter(|_| !self.turns.is_empty())
    }
}

/// Identify the root turn whose context is being measured.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct ContextTurn {
    pub(crate) exchange_id: String,
    pub(crate) turn_id: String,
}

/// One observation that changes a turn's context measurements.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum ContextObservation {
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
pub(crate) struct ContextGrowth {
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
    pub(crate) fn observe(
        &mut self,
        turn: ContextTurn,
        predecessor: Option<&str>,
        observation: ContextObservation,
    ) -> TurnContext {
        if self
            .tracked
            .as_ref()
            .is_none_or(|tracked| tracked.turn != turn)
        {
            if let Some(previous) = self.tracked.take() {
                self.carried = previous
                    .context
                    .after
                    .map(|after| (previous.turn, after));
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
        let tracked = self.tracked.as_mut().expect("tracked turn was just ensured");
        tracked.observe(observation);
        tracked.context
    }

    /// Forget the last measurement after the context changed outside any turn, such as a
    /// compaction between turns, a model change, or a rewind, so the next turn has no start.
    pub(crate) fn invalidate(&mut self) {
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

#[cfg(test)]
mod tests {
    use super::*;

    impl TurnContext {
        /// Growth when every measurement is known.
        fn growth(&self) -> Option<i128> {
            Some(
                i128::from(self.after?) - i128::from(self.before?)
                    + i128::from(self.compacted?),
            )
        }
    }

    fn turn(id: &str) -> ContextTurn {
        ContextTurn {
            exchange_id: "1".into(),
            turn_id: id.into(),
        }
    }

    /// Measure turn 1 of exchange 1 after an earlier exchange's turn ended at `before`.
    fn run(
        before: Option<u64>,
        observations: &[ContextObservation],
    ) -> anyhow::Result<TurnContext> {
        let mut growth = ContextGrowth::default();
        if let Some(before) = before {
            let earlier = ContextTurn {
                exchange_id: "0".into(),
                turn_id: "0".into(),
            };
            growth.observe(earlier, None, ContextObservation::Measured(before));
        }
        let mut context = TurnContext::default();
        for observation in observations {
            context = growth.observe(turn("1"), None, *observation);
        }
        Ok(context)
    }

    #[test]
    fn readings_without_compaction_measure_plain_growth() -> anyhow::Result<()> {
        use ContextObservation::Measured;
        let context = run(Some(40_000), &[Measured(42_000), Measured(58_700)])?;
        assert_eq!(context.after, Some(58_700));
        assert_eq!(context.compacted, Some(0));
        assert_eq!(context.growth(), Some(18_700));
        Ok(())
    }

    /// Codex: the drop runs from the last measured request to the first one after compaction.
    #[test]
    fn compaction_between_readings_counts_removed_tokens() -> anyhow::Result<()> {
        use ContextObservation::{Compacted, Measured};
        let context = run(
            Some(438_274),
            &[
                Measured(450_198),
                Compacted { pre: None },
                Compacted { pre: None },
                Measured(34_181),
                Measured(54_911),
            ],
        )?;
        assert_eq!(context.compacted, Some(450_198 - 34_181));
        assert_eq!(
            context.growth(),
            Some((450_198 - 438_274) + (54_911 - 34_181))
        );
        Ok(())
    }

    /// Claude: the provider's own pre-compaction count replaces the stale turn-start reading.
    #[test]
    fn provider_pre_compaction_count_replaces_the_fallback() -> anyhow::Result<()> {
        use ContextObservation::{Compacted, Measured};
        let context = run(
            Some(150_000),
            &[
                Compacted { pre: None },
                Compacted { pre: Some(180_000) },
                Compacted { pre: None },
                Measured(55_000),
            ],
        )?;
        assert_eq!(context.compacted, Some(125_000));
        assert_eq!(context.growth(), Some(30_000));
        Ok(())
    }

    #[test]
    fn a_turn_that_ends_mid_compaction_has_no_after() -> anyhow::Result<()> {
        use ContextObservation::{Compacted, Measured};
        let context = run(Some(10), &[Measured(20), Compacted { pre: None }])?;
        assert_eq!(context.after, None);
        assert_eq!(context.growth(), None);
        Ok(())
    }

    #[test]
    fn an_unmeasured_compaction_start_leaves_removal_unknown() -> anyhow::Result<()> {
        use ContextObservation::{Compacted, Measured};
        let context = run(None, &[Compacted { pre: None }, Measured(30)])?;
        assert_eq!(context.before, None);
        assert_eq!(context.after, Some(30));
        assert_eq!(context.growth(), None);
        Ok(())
    }

    #[test]
    fn a_turn_starts_only_from_its_direct_predecessor() {
        use ContextObservation::Measured;
        let mut growth = ContextGrowth::default();
        growth.observe(turn("1"), None, Measured(9));
        let next = growth.observe(turn("2"), Some("1"), Measured(12));
        assert_eq!(next.before, Some(9));
        // Turn 3 measured nothing, so turn 4 cannot start from turn 2's measurement.
        let skipped = growth.observe(turn("4"), Some("3"), Measured(20));
        assert_eq!(skipped.before, None);
        growth.invalidate();
        let after_rewind = growth.observe(turn("5"), Some("4"), Measured(25));
        assert_eq!(after_rewind.before, None);
    }

    #[test]
    fn exchange_totals_follow_their_turns() {
        let mut exchange = ExchangeContext::default();
        assert_eq!(exchange.compacted(), None);
        let turn = |before, after, compacted| TurnContext {
            before,
            after,
            compacted,
        };
        exchange.apply("1", turn(Some(100), Some(140), Some(0)));
        exchange.apply("2", turn(Some(140), Some(60), Some(90)));
        assert_eq!((exchange.before, exchange.after), (Some(100), Some(60)));
        assert_eq!(exchange.compacted(), Some(90));
        exchange.apply("2", turn(Some(140), None, None));
        assert_eq!(exchange.compacted(), None);
        assert_eq!(exchange.turns().count(), 2);
    }
}
