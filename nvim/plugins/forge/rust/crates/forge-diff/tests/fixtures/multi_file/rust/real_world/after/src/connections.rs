use crate::{Call, Minute, Network, Service, ServiceId, Span, Station};
use crate::policy::Ranked;

pub trait Timetable {
    type Services<'a>: Iterator<Item = &'a Service>
    where
        Self: 'a;

    fn services(&self) -> Self::Services<'_>;

    fn service(&self, id: ServiceId) -> Option<&Service> {
        self.services().find(|service| service.id == id)
    }
}

impl Timetable for [Service] {
    type Services<'a> = std::slice::Iter<'a, Service>;

    fn services(&self) -> Self::Services<'_> {
        self.iter()
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Search {
    pub origin: Station,
    pub destination: Station,
    pub earliest: Minute,
    pub maximum_wait: Span,
}

#[derive(Clone, Copy, Debug)]
pub struct Ride<'a> {
    pub service: ServiceId,
    pub board: &'a Call,
    pub leave: &'a Call,
}

#[derive(Clone, Copy, Debug)]
pub struct Journey<'a> {
    pub first: Ride<'a>,
    pub onward: Option<Ride<'a>>,
    pub transfer: Span,
}

impl Journey<'_> {
    pub fn arrival(&self) -> Minute {
        self.onward.unwrap_or(self.first).leave.arrival
    }

    pub fn changes(&self) -> usize {
        usize::from(self.onward.is_some())
    }
}

pub struct Planner<'a, P> {
    pub network: &'a Network,
    pub policy: P,
}

impl<P: Ranked> Planner<'_, P> {
    /// Rank direct journeys and single transfers together. Include the
    /// initial platform wait so a later express can beat a stopping train.
    pub fn search<'a, T>(&self, timetable: &'a T, request: Search) -> Vec<Journey<'a>>
    where
        T: Timetable + ?Sized,
    {
        let Search { origin, destination, earliest, maximum_wait } = request;
        let mut journeys = Vec::new();

        for service in timetable.services() {
            for first in rides(service, origin, earliest) {
                let station = first.leave.station;
                if station == destination {
                    journeys.push(Journey { first, onward: None, transfer: Span(0) });
                    continue;
                }

                if P::MAX_CHANGES == 0 || station == origin {
                    continue;
                }

                let stop = &self.network[station];
                for next in timetable.services().filter(|other| other.id != first.service) {
                    for second in rides(next, station, first.leave.arrival) {
                        if second.leave.station != destination {
                            continue;
                        }

                        let Some(wait) = second.board.departure - first.leave.arrival else {
                            continue;
                        };
                        let Some(transfer) = self.policy.minimum(stop, first.leave, second.board) else {
                            continue;
                        };
                        if wait >= transfer && wait <= maximum_wait {
                            journeys.push(Journey { first, onward: Some(second), transfer });
                        }
                    }
                }
            }
        }

        journeys.sort_by_key(|journey| {
            let elapsed = (journey.arrival() - earliest).expect("chronological service");
            let score = self.policy.rank(elapsed, journey.changes(), journey.transfer);
            (score, journey.first.service, journey.onward.map(|ride| ride.service))
        });
        journeys
    }
}

fn rides(service: &Service, origin: Station, earliest: Minute) -> impl Iterator<Item = Ride<'_>> {
    let calls = service.calls();
    calls.iter().enumerate().filter_map(move |(index, board)| {
        let eligible = board.station == origin && board.access.boards() && board.departure >= earliest;
        eligible.then_some((index, board))
    }).flat_map(move |(index, board)| {
        calls[index + 1..].iter()
            .filter(|leave| leave.access.alights())
            .map(move |leave| Ride { service: service.id, board, leave })
    })
}
