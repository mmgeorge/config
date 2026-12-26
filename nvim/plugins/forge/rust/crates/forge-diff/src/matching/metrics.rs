//! A synchronous comparison runs on one worker. Keep counters local to its
//! stack scope and publish after scoring, including on early returns.
use super::{Decision, MatchingRule};
use forge_syntax::profile::Profile;
use std::{
    cell::RefCell,
    collections::BTreeMap,
    time::{Duration, Instant},
};

#[derive(Default)]
struct Counts {
    calls: u64,
    weighted: u64,
    rejected: u64,
    elapsed: Duration,
}

struct Counters {
    timed: bool,
    rules: BTreeMap<[&'static str; 3], Counts>,
}

thread_local! {
    static ACTIVE: RefCell<Option<Counters>> = const { RefCell::new(None) };
}

/// Restore the previous collector before invoking any external sink.
pub(crate) struct Scope<'a> {
    profile: &'a Profile,
    previous: Option<Counters>,
    local: std::marker::PhantomData<*const ()>,
}

pub(crate) fn collect(profile: &Profile) -> Option<Scope<'_>> {
    if !profile.enabled() {
        return None;
    }
    let counters = Counters {
        timed: profile.time_rules(),
        rules: BTreeMap::new(),
    };
    Some(Scope {
        profile,
        previous: ACTIVE.replace(Some(counters)),
        local: std::marker::PhantomData,
    })
}

impl Drop for Scope<'_> {
    fn drop(&mut self) {
        if let Some(counters) = ACTIVE.replace(self.previous.take()) {
            for ([calls, weights, vetoes], totals) in counters.rules {
                self.profile.aggregate(calls, totals.calls, totals.elapsed);
                self.profile
                    .aggregate(weights, totals.weighted, Duration::ZERO);
                self.profile
                    .aggregate(vetoes, totals.rejected, Duration::ZERO);
            }
        }
    }
}

pub(super) fn score<Input>(input: &Input, rules: &[&dyn MatchingRule<Input>]) -> Option<i64> {
    ACTIVE.with_borrow_mut(|active| {
        let mut total = 0_i64;
        for rule in rules {
            let decision = if let Some(counters) = active {
                let start = counters.timed.then(Instant::now);
                let decision = rule.evaluate(input);
                let elapsed = start.map(|start| start.elapsed()).unwrap_or_default();
                let counts = counters.rules.entry(rule.labels()).or_default();
                counts.calls += 1;
                counts.elapsed += elapsed;
                counts.weighted += u64::from(matches!(decision, Decision::Weight(n) if n > 0));
                counts.rejected += u64::from(matches!(decision, Decision::Reject));
                decision
            } else {
                rule.evaluate(input)
            };
            match decision {
                Decision::Neutral => {}
                Decision::Weight(delta) => total = total.checked_add(delta)?,
                Decision::Reject => return None,
            }
        }
        Some(total)
    })
}
