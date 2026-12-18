use std::marker::PhantomData;
use std::num::NonZeroU8;

use crate::{Minute, Span, Station};

pub type Platform = NonZeroU8;

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub enum Category {
    Express,
    Regional,
    Sleeper,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Access {
    Open,
    PickupOnly,
    DropOffOnly,
    Pass,
}

impl Access {
    pub fn boards(self) -> bool {
        matches!(self, Self::Open | Self::PickupOnly)
    }

    pub fn alights(self) -> bool {
        matches!(self, Self::Open | Self::DropOffOnly)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ScheduleError {
    MissingTerminus,
    InvalidEndpoint(Station),
    DepartureBeforeArrival { station: Station, arrival: Minute },
    Overlap { previous: Station, next: Station },
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct ServiceId(pub u32);

#[derive(Clone, Copy, Debug)]
pub struct Call {
    pub station: Station,
    pub arrival: Minute,
    pub departure: Minute,
    pub platform: Option<Platform>,
    pub access: Access,
}

impl Call {
    pub fn dwell(&self) -> Option<Span> {
        self.departure - self.arrival
    }
}

#[derive(Debug)]
pub struct Draft;

#[derive(Debug)]
pub struct Published;

#[derive(Debug)]
pub struct Service<State = Published> {
    pub id: ServiceId,
    pub category: Category,
    calls: Vec<Call>,
    state: PhantomData<State>,
}

impl Service<Draft> {
    pub fn new(id: ServiceId, category: Category) -> Self {
        Self { id, category, calls: Vec::new(), state: PhantomData }
    }

    pub fn append(&mut self, call: Call) -> Result<(), ScheduleError> {
        if call.dwell().is_none() {
            return Err(ScheduleError::DepartureBeforeArrival {
                station: call.station,
                arrival: call.arrival,
            });
        }

        if let Some(previous) = self.calls.last() {
            if call.arrival < previous.departure {
                return Err(ScheduleError::Overlap {
                    previous: previous.station,
                    next: call.station,
                });
            }
        }

        self.calls.push(call);
        Ok(())
    }

    pub fn publish(self) -> Result<Service<Published>, ScheduleError> {
        match self.calls.as_slice() {
            [] | [_] => Err(ScheduleError::MissingTerminus),
            [first, ..] if !first.access.boards() => Err(ScheduleError::InvalidEndpoint(first.station)),
            [.., last] if !last.access.alights() => Err(ScheduleError::InvalidEndpoint(last.station)),
            _ => Ok(Service {
                id: self.id,
                category: self.category,
                calls: self.calls,
                state: PhantomData,
            }),
        }
    }
}

impl<State> Service<State> {
    pub fn calls(&self) -> &[Call] {
        &self.calls
    }
}

impl Service<Published> {
    pub fn origin(&self) -> Station {
        self.calls[0].station
    }

    pub fn destination(&self) -> Station {
        self.calls.last().expect("published terminus").station
    }

    pub fn legs(&self) -> impl Iterator<Item = (&Call, &Call)> {
        self.calls.windows(2).map(|pair| (&pair[0], &pair[1]))
    }
}

impl<'a, State> IntoIterator for &'a Service<State> {
    type Item = &'a Call;
    type IntoIter = std::slice::Iter<'a, Call>;

    fn into_iter(self) -> Self::IntoIter {
        self.calls.iter()
    }
}
