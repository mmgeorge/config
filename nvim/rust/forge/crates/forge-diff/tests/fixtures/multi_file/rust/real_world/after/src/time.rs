use std::fmt;
use std::ops::{Add, Sub};
use std::str::FromStr;
use std::time::Duration;

const DAY: u16 = 24 * 60;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TimeError {
    MissingSeparator,
    InvalidHour,
    InvalidMinute,
    OutsideServiceDay,
}

impl fmt::Display for TimeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::MissingSeparator => "expected hour:minute",
            Self::InvalidHour => "invalid hour",
            Self::InvalidMinute => "minutes must be between 00 and 59",
            Self::OutsideServiceDay => "time exceeds the two-day service window",
        })
    }
}

impl std::error::Error for TimeError {}

#[derive(Clone, Copy, Debug, Default, Eq, Ord, PartialEq, PartialOrd)]
pub struct Minute(u16);

impl Minute {
    pub const MIDNIGHT: Self = Self(0);

    pub const fn new(hour: u16, minute: u16) -> Result<Self, TimeError> {
        match (hour, minute) {
            (48.., _) => Err(TimeError::OutsideServiceDay),
            (_, 60..) => Err(TimeError::InvalidMinute),
            _ => Ok(Self(hour * 60 + minute)),
        }
    }

    pub fn clock(self) -> (u16, u16) {
        (self.0 % DAY / 60, self.0 % 60)
    }

    pub fn is_overnight(self) -> bool {
        self.0 >= DAY
    }
}

impl FromStr for Minute {
    type Err = TimeError;

    fn from_str(value: &str) -> Result<Self, Self::Err> {
        let (hour, minute) = value.trim().split_once(':').ok_or(TimeError::MissingSeparator)?;
        let hour = hour.parse().map_err(|_| TimeError::InvalidHour)?;
        let minute = minute.parse().map_err(|_| TimeError::InvalidMinute)?;
        Self::new(hour, minute)
    }
}

impl Add<Span> for Minute {
    type Output = Option<Self>;

    fn add(self, rhs: Span) -> Self::Output {
        let total = self.0.checked_add(rhs.0)?;
        (total < 2 * DAY).then_some(Self(total))
    }
}

impl Sub for Minute {
    type Output = Option<Span>;

    fn sub(self, rhs: Self) -> Self::Output {
        self.0.checked_sub(rhs.0).map(Span)
    }
}

impl fmt::Display for Minute {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (hour, minute) = self.clock();
        write!(f, "{hour:02}:{minute:02}")?;
        if self.is_overnight() {
            f.write_str(" +1")?;
        }
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Ord, PartialEq, PartialOrd)]
pub struct Span(pub u16);

impl From<Span> for Duration {
    fn from(span: Span) -> Self {
        Duration::from_secs(u64::from(span.0) * 60)
    }
}

impl fmt::Display for Span {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            0 => f.write_str("now"),
            1 => f.write_str("1 minute"),
            minutes @ 2..=59 => write!(f, "{minutes} minutes"),
            minutes if minutes % 60 == 0 => write!(f, "{} h", minutes / 60),
            minutes => write!(f, "{} h {:02} min", minutes / 60, minutes % 60),
        }
    }
}
