//! Decode retained diagnostics into the public session inspection projection.
use crate::policy::{DIAGNOSTIC_TEXT, diagnostic_field};
use serde::de::{IgnoredAny, MapAccess, SeqAccess, Visitor};
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::fmt;

/// A physical line may be a chunk. Only logical records reach the inspection response.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
pub struct InspectionRecord {
    pub timestamp_ms: Option<i64>,
    session_id: Option<String>,
    pub event: Option<String>,
    payload: Metadata<true>,
    #[serde(skip_serializing, deserialize_with = "read_chunk")]
    pub trace_chunk: Option<TraceChunk>,
}

/// Reassemble retained parts in sequence before inspecting their payload.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TraceChunk {
    pub id: String,
    pub sequence: usize,
    pub part_count: usize,
    pub payload_hex: String,
}

// An absent chunk marks a logical record. Explicit null is malformed.
fn read_chunk<'de, D: Deserializer<'de>>(field: D) -> Result<Option<TraceChunk>, D::Error> {
    TraceChunk::deserialize(field).map(Some)
}

impl InspectionRecord {
    /// Check every location that can scope a diagnostic to an exchange.
    pub fn belongs_to(&self, exchange_id: &str) -> bool {
        self.payload
            .fields
            .iter()
            .all(|field| field.belongs_to(exchange_id))
            && self
                .payload
                .data
                .iter()
                .chain(&self.payload.params)
                .flat_map(|nested| &nested.fields)
                .all(|field| field.belongs_to(exchange_id))
    }
}

/// Only the outer payload may carry the two historical metadata locations.
#[derive(Default)]
struct Metadata<const OUTER: bool> {
    fields: Vec<Diagnostic>,
    data: Option<Box<Metadata<false>>>,
    params: Option<Box<Metadata<false>>>,
}

struct Diagnostic {
    name: String,
    value: Scalar,
}

impl Diagnostic {
    fn belongs_to(&self, exchange_id: &str) -> bool {
        self.name != "exchange_id" || !matches!(&self.value, Scalar::Text(id) if id != exchange_id)
    }
}

/// Diagnostic names are allowlisted, and only scalar values cross the inspection boundary.
#[derive(Serialize, Deserialize)]
#[serde(untagged)]
enum Scalar {
    Text(String),
    Boolean(bool),
    Unsigned(u64),
    Signed(i64),
    Float(f64),
    Null,
    #[serde(skip_serializing)]
    Unsupported(IgnoredAny),
}

impl<const OUTER: bool> Serialize for Metadata<OUTER> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        use serde::ser::SerializeMap;
        let mut output = serializer.serialize_map(None)?;
        for diagnostic in &self.fields {
            output.serialize_entry(&diagnostic.name, &diagnostic.value)?;
        }
        if let Some(data) = &self.data {
            output.serialize_entry("data", data)?;
        }
        if let Some(params) = &self.params {
            output.serialize_entry("params", params)?;
        }
        output.end()
    }
}

impl<'de, const OUTER: bool> Deserialize<'de> for Metadata<OUTER> {
    fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        input.deserialize_any(Self::default())
    }
}

impl<'de, const OUTER: bool> Visitor<'de> for Metadata<OUTER> {
    type Value = Self;

    fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("diagnostic metadata")
    }

    fn visit_map<M: MapAccess<'de>>(mut self, mut map: M) -> Result<Self, M::Error> {
        while let Some(name) = map.next_key::<String>()? {
            if OUTER && matches!(name.as_str(), "data" | "params") {
                let nested = map.next_value::<Metadata<false>>()?;
                if !nested.fields.is_empty() {
                    let target = if name == "data" {
                        &mut self.data
                    } else {
                        &mut self.params
                    };
                    *target = Some(Box::new(nested));
                }
            } else if diagnostic_field(&name) || DIAGNOSTIC_TEXT.contains(&name.as_str()) {
                let value = map.next_value()?;
                if !matches!(value, Scalar::Unsupported(_)) {
                    self.fields.push(Diagnostic { name, value });
                }
            } else {
                map.next_value::<IgnoredAny>()?;
            }
        }
        Ok(self)
    }

    fn visit_seq<S: SeqAccess<'de>>(self, mut items: S) -> Result<Self, S::Error> {
        while items.next_element::<IgnoredAny>()?.is_some() {}
        Ok(self)
    }

    fn visit_unit<E>(self) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_str<E>(self, _: &str) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_bool<E>(self, _: bool) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_i64<E>(self, _: i64) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_u64<E>(self, _: u64) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_f64<E>(self, _: f64) -> Result<Self, E> {
        Ok(self)
    }
}
