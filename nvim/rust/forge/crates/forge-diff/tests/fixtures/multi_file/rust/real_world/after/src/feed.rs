//! Import one service from a pipe-separated station log.

use std::borrow::Cow;
use std::fmt;

use crate::service::{Access, Category, Draft, ScheduleError};
use crate::time::TimeError;
use crate::{Call, Network, Service, ServiceId};

pub const NIGHT_FERRY: &str = r#"
# The ferry connection runs past midnight.
BAY | 23:10 | 23:10 | 1 | pickup
MKT | 23:22 | 23:23 | 2 | open
中央 | 23:40 | 23:44 | 3 | open
HBR | 24:02 | 24:05 | 2 | open
Porto | 24:19 | 24:19 | - | drop
"#;

pub const HILL_LOCAL: &str = r#"
WST | 23:02 | 23:02 | 3 | pickup
Glen | 23:18 | 23:20 | 1 | open
CTR | 23:32 | 23:34 | 4 | open
ISL | 23:51 | 23:51 | 1 | drop
"#;

pub const BAY_EXPRESS: &str = r#"
BAY | 23:22 | 23:22 | 1 | pickup
MKT | 23:30 | 23:30 | - | pass
CTR | 23:37 | 23:38 | 3 | open
ISL | 23:52 | 23:52 | 1 | drop
"#;

#[derive(Debug)]
pub enum Problem<'a> {
    ColumnCount,
    UnknownStation(&'a str),
    InvalidTime(TimeError),
    InvalidPlatform(&'a str),
    InvalidAccess(&'a str),
    Schedule(ScheduleError),
}

impl From<TimeError> for Problem<'_> {
    fn from(value: TimeError) -> Self {
        Self::InvalidTime(value)
    }
}

#[derive(Debug)]
pub struct FeedError<'a> {
    pub line: usize,
    pub problem: Problem<'a>,
}

impl fmt::Display for FeedError<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "line {}: ", self.line)?;
        match &self.problem {
            Problem::ColumnCount => f.write_str("expected five columns"),
            Problem::UnknownStation(name) => write!(f, "unknown station {name:?}"),
            Problem::InvalidTime(error) => error.fmt(f),
            Problem::InvalidPlatform(value) => write!(f, "invalid platform {value:?}"),
            Problem::InvalidAccess(value) => write!(f, "invalid access {value:?}"),
            Problem::Schedule(error) => write!(f, "invalid schedule {error:?}"),
        }
    }
}

impl std::error::Error for FeedError<'_> {}

pub trait Feed {
    type Error;

    fn fetch(&self, id: ServiceId) -> impl Future<Output = Result<Cow<'_, str>, Self::Error>>;
}

pub struct Archive<'a>(pub &'a [(ServiceId, &'a str)]);

impl Feed for Archive<'_> {
    type Error = ServiceId;

    async fn fetch(&self, id: ServiceId) -> Result<Cow<'_, str>, Self::Error> {
        self.0.iter()
            .find(|(key, _)| *key == id)
            .map(|(_, text)| Cow::Borrowed(*text))
            .ok_or(id)
    }
}

pub fn import<'a>(
    network: &Network,
    id: ServiceId,
    category: Category,
    source: &'a str,
) -> Result<Service, FeedError<'a>> {
    let mut draft = Service::<Draft>::new(id, category);
    let mut last = 0;
    for (index, row) in source.lines().enumerate() {
        let row = row.trim();
        if row.is_empty() || row.starts_with('#') {
            continue;
        }

        let line = index + 1;
        let call = parse_call(network, row).map_err(|problem| FeedError { line, problem })?;
        draft.append(call).map_err(|error| FeedError {
            line,
            problem: Problem::Schedule(error),
        })?;
        last = line;
    }

    draft.publish().map_err(|error| FeedError {
        line: last,
        problem: Problem::Schedule(error),
    })
}

fn parse_call<'a>(network: &Network, row: &'a str) -> Result<Call, Problem<'a>> {
    let mut fields = row.split('|').map(str::trim);
    let mut field = || fields.next().ok_or(Problem::ColumnCount);
    let name = field()?;
    let station = network.resolve(name).ok_or(Problem::UnknownStation(name))?;
    let arrival = field()?.parse()?;
    let departure = field()?.parse()?;
    let platform = match field()? {
        "-" => None,
        value => Some(value.parse().map_err(|_| Problem::InvalidPlatform(value))?),
    };
    let access = match field()? {
        "open" => Access::Open,
        "pickup" => Access::PickupOnly,
        "drop" => Access::DropOffOnly,
        "pass" => Access::Pass,
        value => return Err(Problem::InvalidAccess(value)),
    };
    if fields.next().is_some() {
        return Err(Problem::ColumnCount);
    }

    Ok(Call { station, arrival, departure, platform, access })
}
