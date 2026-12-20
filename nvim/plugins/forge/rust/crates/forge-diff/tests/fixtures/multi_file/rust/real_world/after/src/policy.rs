use crate::{Call, Span, network::Stop};

pub trait TransferPolicy {
    fn minimum(&self, stop: &Stop, arrival: &Call, departure: &Call) -> Option<Span>;

    fn permits(&self, stop: &Stop, arrival: &Call, departure: &Call) -> bool {
        let Some(required) = self.minimum(stop, arrival, departure) else {
            return false;
        };
        let available = departure.departure - arrival.arrival;
        available.is_some_and(|wait| wait >= required)
    }
}

pub trait Ranked: TransferPolicy {
    type Rank: Ord;

    const MAX_CHANGES: usize = 1;

    fn rank(&self, journey: Span, changes: usize, walk: Span) -> Self::Rank;
}

#[derive(Default)]
pub struct Fastest;

impl TransferPolicy for Fastest {
    fn minimum(&self, stop: &Stop, arrival: &Call, departure: &Call) -> Option<Span> {
        match (arrival.platform, departure.platform) {
            (Some(a), Some(b)) if a == b => Some(Span(2)),
            (Some(a), Some(b)) if a.get().abs_diff(b.get()) == 1 => Some(Span(4)),
            _ => Some(stop.transfer),
        }
    }
}

impl Ranked for Fastest {
    type Rank = (Span, usize, Span);

    fn rank(&self, journey: Span, changes: usize, walk: Span) -> Self::Rank {
        (journey, changes, walk)
    }
}

pub struct StepFree<P> {
    pub inner: P,
    pub lift_wait: Span,
}

impl<P: TransferPolicy> TransferPolicy for StepFree<P> {
    fn minimum(&self, stop: &Stop, arrival: &Call, departure: &Call) -> Option<Span> {
        if !stop.step_free {
            return None;
        }

        let minimum = self.inner.minimum(stop, arrival, departure)?;
        if arrival.platform.is_some() && arrival.platform == departure.platform {
            return Some(minimum);
        }
        minimum.0.checked_add(self.lift_wait.0).map(Span)
    }
}

impl<P> Ranked for StepFree<P>
where
    P: Ranked,
{
    type Rank = (usize, P::Rank);

    fn rank(&self, journey: Span, changes: usize, walk: Span) -> Self::Rank {
        (changes, self.inner.rank(journey, changes, walk))
    }
}

/// Extra station rules can be supplied by a caller without a named policy.
impl<F> TransferPolicy for F
where
    F: Fn(&Stop, &Call, &Call) -> Option<Span>,
{
    fn minimum(&self, stop: &Stop, arrival: &Call, departure: &Call) -> Option<Span> {
        self(stop, arrival, departure)
    }
}
