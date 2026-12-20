use std::fmt;
use std::num::NonZeroU64;
use std::sync::Arc;

use serde::{
    Deserialize, Deserializer, Serialize, Serializer, de,
    ser::SerializeStruct,
};
use serde_json::{Value, value::RawValue};

const PUBLICATION_FIELD: &str = "_publication";

fn splice_object_field(
    raw: &RawValue,
    key: &str,
    value_json: &str,
) -> serde_json::Result<Box<RawValue>> {
    let trimmed = raw.get().trim();
    let needle = format!("\"{key}\"");
    if trimmed.starts_with('{') && trimmed.ends_with('}') && !trimmed.contains(&needle) {
        let inner = trimmed[1..trimmed.len() - 1].trim();
        let mut combined = String::with_capacity(trimmed.len() + needle.len() + value_json.len() + 3);
        combined.push('{');
        if !inner.is_empty() {
            combined.push_str(inner);
            combined.push(',');
        }
        combined.push_str(&needle);
        combined.push(':');
        combined.push_str(value_json);
        combined.push('}');
        return RawValue::from_string(combined);
    }
    let mut parsed: Value = serde_json::from_str(trimmed)?;
    parsed[key] = serde_json::from_str(value_json)?;
    serde_json::value::to_raw_value(&parsed)
}

/// Carries a method and payload without importing the owning feature.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Request {
    pub id: u64,
    pub method: String,
    #[serde(default)]
    pub params: Value,
}

/// Carries exactly one successful result or structured failure for a request.
///
/// Clones share the outcome. Each response carries its own request ID.
#[derive(Clone, Debug)]
pub struct Response {
    pub id: u64,
    outcome: Arc<Result<Box<RawValue>, ProtocolError>>,
}

/// Preserves a stable failure code and optional recovery metadata.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProtocolError {
    pub code: String,
    pub message: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    data: Option<Value>,
}

/// Associates an asynchronous feature event with its owning session.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SessionEvent {
    pub session_id: String,
    pub event: String,
    pub(crate) payload: Box<RawValue>,
}

impl PartialEq for SessionEvent {
    fn eq(&self, other: &Self) -> bool {
        self.session_id == other.session_id
            && self.event == other.event
            && (self.payload.get() == other.payload.get()
                || serde_json::from_str::<Value>(self.payload.get()).ok()
                    == serde_json::from_str::<Value>(other.payload.get()).ok())
    }
}

impl Eq for SessionEvent {}

/// Borrow a validated session event with its durable delivery stamp.
#[derive(Serialize)]
pub(crate) struct SessionPublication<'event> {
    session_id: &'event str,
    event: &'event str,
    payload: PublishedPayload<'event>,
}

#[derive(Serialize)]
struct PublicationStamp {
    sequence: NonZeroU64,
}

struct PublishedPayload<'event> {
    raw: &'event RawValue,
    stamp: PublicationStamp,
}

/// Correlates host feature progress with its active request without requiring a Harness session.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct RequestEvent {
    pub request_id: u64,
    pub event: String,
    pub(crate) payload: Box<RawValue>,
}

/// Routes document updates independently of request completion and Harness sessions.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DocumentEvent {
    pub document: String,
    pub event: String,
    pub(crate) payload: Box<RawValue>,
}

/// Distinguishes correlated responses from unsolicited session events.
#[derive(Clone, Debug)]
pub enum Message {
    Response(Response),
    Event(SessionEvent),
    RequestEvent(RequestEvent),
    DocumentEvent(DocumentEvent),
}

impl<'de> Deserialize<'de> for Message {
    fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        // Serde's untagged enum buffer discards the JSON slices needed by RawValue.
        let frame = MessageFields::deserialize(input)?;
        match (frame.id, frame.session_id, frame.request_id, frame.document) {
            (Some(id), None, None, None) if frame.event.is_none() && frame.payload.is_none() => {
                let outcome = match (frame.result, frame.error) {
                    (Some(result), None) => Ok(result),
                    (None, Some(error)) => Err(error),
                    _ => return Err(de::Error::custom("expected exactly one response outcome")),
                };
                Ok(Self::Response(Response {
                    id,
                    outcome: Arc::new(outcome),
                }))
            }
            route if frame.result.is_none() && frame.error.is_none() => {
                let event = frame.event.ok_or_else(|| de::Error::missing_field("event"))?;
                let payload = frame
                    .payload
                    .ok_or_else(|| de::Error::missing_field("payload"))?;
                match route {
                    (None, Some(session_id), None, None) => Ok(Self::Event(SessionEvent {
                        session_id,
                        event,
                        payload,
                    })),
                    (None, None, Some(request_id), None) => Ok(Self::RequestEvent(RequestEvent {
                        request_id,
                        event,
                        payload,
                    })),
                    (None, None, None, Some(document)) => Ok(Self::DocumentEvent(DocumentEvent {
                        document,
                        event,
                        payload,
                    })),
                    _ => Err(de::Error::custom("expected exactly one event owner")),
                }
            }
            _ => Err(de::Error::custom("invalid message fields")),
        }
    }
}

#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct MessageFields {
    #[serde(deserialize_with = "present")]
    id: Option<u64>,
    #[serde(deserialize_with = "present")]
    result: Option<Box<RawValue>>,
    #[serde(deserialize_with = "present")]
    error: Option<ProtocolError>,
    #[serde(deserialize_with = "present")]
    session_id: Option<String>,
    #[serde(deserialize_with = "present")]
    request_id: Option<u64>,
    #[serde(deserialize_with = "present")]
    document: Option<String>,
    #[serde(deserialize_with = "present")]
    event: Option<String>,
    #[serde(deserialize_with = "present")]
    payload: Option<Box<RawValue>>,
}

// A JSON null is a valid result or payload, distinct from a missing field.
fn present<'de, D: Deserializer<'de>, T: Deserialize<'de>>(input: D) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

impl Serialize for Message {
    fn serialize<Serialization: Serializer>(
        &self,
        serializer: Serialization,
    ) -> Result<Serialization::Ok, Serialization::Error> {
        match self {
            Self::Response(response) => response.serialize(serializer),
            Self::Event(event) => {
                event.validate().map_err(serde::ser::Error::custom)?;
                event.serialize(serializer)
            }
            Self::RequestEvent(event) => {
                crate::contract::validate_raw("request", &event.event, &event.payload)
                    .map_err(serde::ser::Error::custom)?;
                event.serialize(serializer)
            }
            Self::DocumentEvent(event) => {
                crate::contract::validate_raw("document", &event.event, &event.payload)
                    .map_err(serde::ser::Error::custom)?;
                event.serialize(serializer)
            }
        }
    }
}

pub enum ReviewSource {
    Editor,
    Retained,
}

impl Request {
    /// Strip routing metadata before the method owner validates its arguments.
    pub fn take_command<T: serde::de::DeserializeOwned>(
        &mut self,
    ) -> serde_json::Result<Option<T>> {
        self.params
            .as_object_mut()
            .and_then(|fields| fields.remove("_command"))
            .map(serde_json::from_value)
            .transpose()
    }

    /// Leave an explicitly supplied identity, including an invalid one, for owner validation.
    pub fn supply_operation_id(&mut self, id: &str) -> serde_json::Result<()> {
        let fields = self.params.as_object_mut().ok_or_else(|| {
            <serde_json::Error as serde::de::Error>::custom("command parameters must be an object")
        })?;
        fields.entry("operation_id").or_insert_with(|| id.into());
        Ok(())
    }

    /// Open editor state never belongs to the normalized command.
    pub fn detach_review(&mut self) {
        if let Some(fields) = self.params.as_object_mut() {
            fields.remove("review");
            fields.remove("review_document");
        }
    }

    /// Discard annotations only after saving them or finding an existing admission.
    pub fn discard_review_draft(&mut self) {
        if let Some(fields) = self.params.as_object_mut() {
            fields.remove("draft_annotation");
            fields.remove("draft_source_digest");
        }
    }

    /// A fresh editor selection supersedes caller hints. On retry explicit arguments
    /// take precedence so the owner can reject conflicts with the retained selection.
    pub fn bind_review(
        &mut self,
        selection: impl Serialize,
        source: ReviewSource,
    ) -> serde_json::Result<()> {
        let Value::Object(mut captured) = serde_json::to_value(selection)? else {
            return Err(serde::de::Error::custom(
                "review selection must be an object",
            ));
        };
        let fields = self.params.as_object_mut().ok_or_else(|| {
            <serde_json::Error as serde::de::Error>::custom("review request requires an object")
        })?;
        match source {
            ReviewSource::Editor => fields.append(&mut captured),
            ReviewSource::Retained => {
                captured.append(fields);
                *fields = captured;
            }
        }
        Ok(())
    }

    /// Encode parameters once when a caller selects the method at runtime.
    pub fn new(
        id: u64,
        method: impl Into<String>,
        params: impl Serialize,
    ) -> serde_json::Result<Self> {
        Ok(Self {
            id,
            method: method.into(),
            params: serde_json::to_value(params)?,
        })
    }

    /// Borrow the request while projecting a method-specific input.
    pub fn decode_params<'a, T: Deserialize<'a>>(&'a self) -> serde_json::Result<T> {
        T::deserialize(&self.params)
    }

    /// Move owned parameters out while retaining request metadata for routing.
    pub fn take_params<T: serde::de::DeserializeOwned>(&mut self) -> serde_json::Result<T> {
        serde_json::from_value(self.params.take())
    }
}

impl RequestEvent {
    pub fn decode_payload<'a, T: Deserialize<'a>>(&'a self) -> serde_json::Result<T> {
        serde_json::from_str(self.payload.get())
    }

    /// Encode the payload once for the named request event.
    pub fn new(
        request_id: u64,
        event: crate::contract::RequestEventName,
        payload: impl Serialize,
    ) -> serde_json::Result<Self> {
        Ok(Self {
            request_id,
            event: event.as_str().into(),
            payload: serde_json::value::to_raw_value(&payload)?,
        })
    }
}

impl DocumentEvent {
    pub fn decode_payload<'a, T: Deserialize<'a>>(&'a self) -> serde_json::Result<T> {
        serde_json::from_str(self.payload.get())
    }

    /// Encode the payload once for the named document event.
    pub fn new(
        document: String,
        event: crate::contract::DocumentEventName,
        payload: impl Serialize,
    ) -> serde_json::Result<Self> {
        Ok(Self {
            document,
            event: event.as_str().into(),
            payload: serde_json::value::to_raw_value(&payload)?,
        })
    }
}

impl SessionEvent {
    pub fn validate(&self) -> Result<(), String> {
        crate::contract::validate_raw("session", &self.event, &self.payload)
    }

    pub fn decode_payload<'a, T: Deserialize<'a>>(&'a self) -> serde_json::Result<T> {
        serde_json::from_str(self.payload.get())
    }

    /// Encode the payload once for the named session event.
    pub fn new(
        session_id: String,
        event: crate::contract::SessionEventName,
        payload: impl Serialize,
    ) -> serde_json::Result<Self> {
        Ok(Self {
            session_id,
            event: event.as_str().into(),
            payload: serde_json::value::to_raw_value(&payload)?,
        })
    }

    pub fn stamp_live_publication(&mut self, stamp: impl Serialize) -> serde_json::Result<()> {
        let encoded = serde_json::to_string(&stamp)?;
        self.payload = splice_object_field(&self.payload, "_live_publication", &encoded)?;
        Ok(())
    }

    pub fn stamp_live_owner_epoch(&mut self, epoch: impl Serialize) -> serde_json::Result<()> {
        let encoded = serde_json::to_string(&epoch)?;
        self.payload = splice_object_field(&self.payload, "_live_owner_epoch", &encoded)?;
        Ok(())
    }

    /// Stamp an owned delivery event with a validated object payload.
    /// Retain the original producer content before assigning this delivery identity.
    pub fn stamp_publication(&mut self, sequence: NonZeroU64) {
        let encoded = serde_json::to_string(&PublicationStamp { sequence })
            .expect("publication stamp is serializable");
        self.payload = splice_object_field(&self.payload, PUBLICATION_FIELD, &encoded)
            .expect("validated event payload is an object");
    }

    /// Borrow a stamp overlay after the event contract has validated the payload.
    pub(crate) fn publication(&self, sequence: NonZeroU64) -> SessionPublication<'_> {
        SessionPublication {
            session_id: &self.session_id,
            event: &self.event,
            payload: PublishedPayload {
                raw: &self.payload,
                stamp: PublicationStamp { sequence },
            },
        }
    }
}

impl Serialize for PublishedPayload<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let stamp_json = serde_json::to_string(&self.stamp).map_err(serde::ser::Error::custom)?;
        let stamped = splice_object_field(self.raw, PUBLICATION_FIELD, &stamp_json)
            .map_err(serde::ser::Error::custom)?;
        stamped.serialize(serializer)
    }
}

impl ProtocolError {
    /// Decode the recovery details associated with this error code.
    pub fn details<'a, T: Deserialize<'a>>(&'a self) -> serde_json::Result<Option<T>> {
        self.data.as_ref().map(T::deserialize).transpose()
    }
}

impl Response {
    /// Encode a successful payload, including an explicit JSON null result.
    pub fn success<Payload: Serialize>(id: u64, result: Payload) -> serde_json::Result<Self> {
        Ok(Self {
            id,
            outcome: Arc::new(Ok(serde_json::value::to_raw_value(&result)?)),
        })
    }

    /// Create a terminal failure without recovery metadata.
    pub fn failure(id: u64, code: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            id,
            outcome: Arc::new(Err(ProtocolError {
                code: code.into(),
                message: message.into(),
                data: None,
            })),
        }
    }

    /// Encode typed recovery details at the RPC boundary.
    pub fn failure_with_details(
        id: u64,
        code: impl Into<String>,
        message: impl Into<String>,
        details: impl Serialize,
    ) -> serde_json::Result<Self> {
        Ok(Self {
            id,
            outcome: Arc::new(Err(ProtocolError {
                code: code.into(),
                message: message.into(),
                data: Some(serde_json::to_value(details)?),
            })),
        })
    }

    /// Create a response for another request using this response's immutable outcome.
    pub fn for_request(&self, id: u64) -> Self {
        Self {
            id,
            outcome: Arc::clone(&self.outcome),
        }
    }

    pub fn is_success(&self) -> bool {
        self.outcome.is_ok()
    }

    /// Borrow the successful payload without consuming the response.
    pub(crate) fn result(&self) -> Option<&RawValue> {
        self.outcome.as_ref().as_ref().ok().map(|raw| raw.as_ref())
    }

    /// Decode the success payload, preserving a successful unit reply.
    pub fn decode_result<'a, T: Deserialize<'a>>(&'a self) -> serde_json::Result<Option<T>> {
        self.result()
            .map(|raw| serde_json::from_str(raw.get()))
            .transpose()
    }

    /// Borrow the structured failure without consuming the response.
    pub fn error(&self) -> Option<&ProtocolError> {
        self.outcome.as_ref().as_ref().err()
    }
}

impl Serialize for Response {
    fn serialize<Serialization: Serializer>(
        &self,
        serializer: Serialization,
    ) -> Result<Serialization::Ok, Serialization::Error> {
        let mut record = serializer.serialize_struct("Response", 2)?;
        record.serialize_field("id", &self.id)?;
        match self.outcome.as_ref() {
            Ok(result) => record.serialize_field("result", result)?,
            Err(error) => record.serialize_field("error", error)?,
        }
        record.end()
    }
}

impl<'input> Deserialize<'input> for Response {
    fn deserialize<Deserialization: Deserializer<'input>>(
        deserializer: Deserialization,
    ) -> Result<Self, Deserialization::Error> {
        deserializer.deserialize_struct("Response", &["id", "result", "error"], ResponseVisitor)
    }
}

struct ResponseVisitor;

impl<'input> de::Visitor<'input> for ResponseVisitor {
    type Value = Response;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a request id and exactly one result or structured error")
    }

    fn visit_map<Mapping: de::MapAccess<'input>>(
        self,
        mut mapping: Mapping,
    ) -> Result<Response, Mapping::Error> {
        let mut id = None;
        let mut outcome = None;
        while let Some(field) = mapping.next_key::<String>()? {
            match field.as_str() {
                "id" => {
                    if id.is_some() {
                        return Err(de::Error::duplicate_field("id"));
                    }
                    id = Some(mapping.next_value()?);
                }
                "result" | "error" => {
                    if outcome.is_some() {
                        return Err(de::Error::custom("response contains multiple outcomes"));
                    }
                    outcome = Some(if field == "result" {
                        Ok(mapping.next_value()?)
                    } else {
                        Err(mapping.next_value()?)
                    });
                }
                _ => return Err(de::Error::unknown_field(&field, &["id", "result", "error"])),
            }
        }
        Ok(Response {
            id: id.ok_or_else(|| de::Error::missing_field("id"))?,
            outcome: Arc::new(outcome.ok_or_else(|| de::Error::custom("response has no outcome"))?),
        })
    }
}
