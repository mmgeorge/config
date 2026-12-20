//! Messages exchanged between station controllers and the departure board.

use std::borrow::Cow;
use std::num::NonZeroU8;

use serde::{Deserialize, Serialize};
use tracing::{debug, instrument};

use crate::{Minute, ServiceId, Span, board::Notice};

pub const PROTOCOL: u8 = 2;

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum Priority {
    Background,
    #[default]
    Normal,
    #[serde(rename = "urgent", alias = "high", alias = "express")]
    Immediate,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "type", content = "payload", rename_all = "snake_case")]
pub enum Advisory<'a> {
    Clear,
    #[serde(alias = "late")]
    Delay {
        #[serde(with = "minutes")]
        duration: Span,
    },
    #[serde(rename = "track_change", alias = "platform_change")]
    Relocate {
        #[serde(rename = "to")]
        platform: NonZeroU8,
        #[serde(borrow, default, skip_serializing_if = "str::is_empty")]
        reason: Cow<'a, str>,
    },
    Cancel {
        #[serde(borrow, alias = "message")]
        reason: Cow<'a, str>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        replacement: Option<u32>,
    },
}

impl<'a> Advisory<'a> {
    #[must_use]
    pub fn into_notice(self) -> Notice<'a> {
        match self {
            Self::Clear => Notice::Scheduled,
            Self::Delay { duration } => Notice::Delayed(duration),
            Self::Relocate { platform, reason } => Notice::Relocated { platform, reason },
            Self::Cancel { reason, .. } => Notice::Cancelled { reason },
        }
    }
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(untagged)]
pub enum Destination<'a> {
    #[serde(borrow)]
    Station(Cow<'a, str>),
    Group {
        #[serde(borrow)]
        region: Cow<'a, str>,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        except: Vec<String>,
    },
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(transparent)]
pub struct Sequence(pub u64);

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Header<'a> {
    #[serde(borrow, alias = "sender")]
    pub source_id: Cow<'a, str>,
    pub sequence: Sequence,
    #[serde(default = "protocol_version")]
    pub version: u8,
    #[serde(default, skip_serializing_if = "is_normal")]
    pub priority: Priority,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Message<'a> {
    #[serde(borrow)]
    pub header: Header<'a>,
    #[serde(borrow, rename = "to")]
    pub destination: Destination<'a>,
    #[serde(with = "service_id", alias = "train", alias = "run")]
    pub service_id: ServiceId,
    #[serde(with = "clock")]
    pub effective_at: Minute,
    #[serde(flatten, borrow)]
    pub advisory: Advisory<'a>,
    #[serde(skip)]
    pub received_locally: bool,
}

impl Message<'_> {
    #[inline]
    #[must_use]
    pub fn is_current(&self, last: Option<Sequence>, now: Minute) -> bool {
        self.header.version == PROTOCOL
            && self.effective_at <= now
            && last.is_none_or(|value| self.header.sequence.0 > value.0)
    }

    #[instrument(
        name = "station.encode",
        level = "debug",
        skip(self),
        fields(sequence = self.header.sequence.0, train = self.service_id.0),
        err
    )]
    pub fn encode(&self) -> serde_json::Result<String> {
        serde_json::to_string(self)
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(bound(deserialize = "T: Deserialize<'de>"), rename_all = "camelCase")]
pub struct Batch<T> {
    pub batch_id: Sequence,
    #[serde(rename = "items")]
    pub records: Vec<T>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub next_cursor: Option<String>,
}

macro_rules! integer_codec {
    ($($module:ident => $wrapper:ident($raw:ty)),+ $(,)?) => {
        $(
            mod $module {
                use super::$wrapper;
                use serde::{Deserialize, Deserializer, Serialize, Serializer};

                pub fn serialize<S: Serializer>(
                    value: &$wrapper,
                    serializer: S,
                ) -> Result<S::Ok, S::Error> {
                    value.0.serialize(serializer)
                }

                pub fn deserialize<'de, D: Deserializer<'de>>(
                    deserializer: D,
                ) -> Result<$wrapper, D::Error> {
                    <$raw>::deserialize(deserializer).map($wrapper)
                }
            }
        )+
    };
}

integer_codec! {
    minutes => Span(u16),
    service_id => ServiceId(u32),
}

mod clock {
    use super::Minute;
    use serde::{Deserialize, Deserializer, Serializer, de::Error};

    pub fn serialize<S: Serializer>(value: &Minute, serializer: S) -> Result<S::Ok, S::Error> {
        let (hour, minute) = value.clock();
        let hour = if value.is_overnight() { hour + 24 } else { hour };
        serializer.collect_str(&format_args!("{hour:02}:{minute:02}"))
    }

    pub fn deserialize<'de, D>(deserializer: D) -> Result<Minute, D::Error>
    where
        D: Deserializer<'de>,
    {
        let text = String::deserialize(deserializer)?;
        text.parse().map_err(D::Error::custom)
    }
}

#[inline]
#[instrument(
    name = "station.decode",
    level = "debug",
    skip(input),
    fields(bytes = input.len()),
    err
)]
pub fn decode(input: &str) -> serde_json::Result<Message<'_>> {
    let message: Message<'_> = serde_json::from_str(input)?;
    debug!(
        station = %message.header.source_id,
        sequence = message.header.sequence.0,
        "received board update"
    );
    Ok(message)
}

const fn protocol_version() -> u8 {
    PROTOCOL
}

fn is_normal(priority: &Priority) -> bool {
    matches!(priority, Priority::Normal)
}
