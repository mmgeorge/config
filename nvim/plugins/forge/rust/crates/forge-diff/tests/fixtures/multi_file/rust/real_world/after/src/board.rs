use std::borrow::Cow;
use std::fmt::{self, Write};

use crate::connections::Timetable;
use crate::service::Platform;
use crate::{Minute, Network, ServiceId, Span, Station};

pub type RowFilter = dyn for<'a> Fn(&Departure<'a>) -> bool;

#[derive(Clone, Debug, Default)]
pub enum Notice<'a> {
    #[default]
    Scheduled,
    Delayed(Span),
    Relocated { platform: Platform, reason: Cow<'a, str> },
    Cancelled { reason: Cow<'a, str> },
}

#[derive(Clone, Debug)]
pub struct Departure<'a> {
    pub id: ServiceId,
    pub scheduled: Minute,
    pub destination: &'a str,
    pub platform: Option<Platform>,
    pub notice: Notice<'a>,
}

impl Departure<'_> {
    pub fn expected(&self) -> Option<Minute> {
        match &self.notice {
            Notice::Cancelled { .. } => None,
            Notice::Delayed(delay) => self.scheduled + *delay,
            _ => Some(self.scheduled),
        }
    }

    pub fn platform(&self) -> Option<Platform> {
        match &self.notice {
            Notice::Cancelled { .. } => None,
            Notice::Relocated { platform, .. } => Some(*platform),
            _ => self.platform,
        }
    }
}

impl fmt::Display for Departure<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}  N{:03}  {}", self.scheduled, self.id.0, self.destination)?;
        if let Some(platform) = self.platform() {
            write!(f, "  ·  Track {platform}")?;
        }
        match &self.notice {
            Notice::Scheduled => Ok(()),
            Notice::Delayed(delay) => write!(f, "  ·  +{delay}"),
            Notice::Relocated { reason, .. } => write!(f, "  ·  {reason}"),
            Notice::Cancelled { reason } => write!(f, "  ·  Service cancelled — {reason}"),
        }
    }
}

pub struct Board<'a, const ROWS: usize> {
    station: Station,
    departures: Vec<Departure<'a>>,
}

impl<'a, const ROWS: usize> Board<'a, ROWS> {
    /// A cancellation remains visible until its advertised departure time.
    pub fn visible(&self, now: Minute) -> impl Iterator<Item = &Departure<'a>> {
        self.departures.iter()
            .filter(move |row| row.expected().unwrap_or(row.scheduled) >= now)
            .take(ROWS)
    }

    pub fn load(
        network: &'a Network,
        station: Station,
        timetable: &(impl Timetable + ?Sized),
    ) -> Self {
        let mut departures = Vec::new();
        for service in timetable.services() {
            for call in service {
                if call.station != station || !call.access.boards() {
                    continue;
                }
                departures.push(Departure {
                    id: service.id,
                    scheduled: call.departure,
                    destination: network[service.destination()].name,
                    platform: call.platform,
                    notice: Notice::Scheduled,
                });
            }
        }
        departures.sort_by_key(|row| (row.scheduled, row.id));
        Self { station, departures }
    }

    pub fn update(&mut self, id: ServiceId, notice: Notice<'a>) -> usize {
        let mut updated_rows = 0;
        for row in &mut self.departures {
            if row.id == id {
                row.notice.clone_from(&notice);
                updated_rows += 1;
            }
        }
        updated_rows
    }

    pub fn announce(&self, now: Minute, output: &mut dyn Announcement) -> fmt::Result {
        output.heading(self.station)?;
        for row in self.visible(now) {
            output.departure(row)?;
        }
        Ok(())
    }
}

pub trait Announcement {
    fn heading(&mut self, station: Station) -> fmt::Result;
    fn departure(&mut self, row: &Departure<'_>) -> fmt::Result;
}

pub mod passenger {
    use super::*;

    pub struct Screen<W>(pub W);

    impl<W: Write> Announcement for Screen<W> {
        fn heading(&mut self, station: Station) -> fmt::Result {
            writeln!(self.0, "Departures · {station}")
        }

        fn departure(&mut self, row: &Departure<'_>) -> fmt::Result {
            writeln!(self.0, "{row}")
        }
    }
}

pub mod control {
    use super::*;

    pub struct Screen<W> {
        pub output: W,
        pub accepts: Box<RowFilter>,
    }

    impl<W: Write> Announcement for Screen<W> {
        fn heading(&mut self, station: Station) -> fmt::Result {
            writeln!(self.output, "[{station}] service exceptions")
        }

        fn departure(&mut self, row: &Departure<'_>) -> fmt::Result {
            if !(self.accepts)(row) {
                return Ok(());
            }
            writeln!(self.output, "{:04} | {} | {:?}", row.id.0, row.scheduled, row.notice)
        }
    }
}
