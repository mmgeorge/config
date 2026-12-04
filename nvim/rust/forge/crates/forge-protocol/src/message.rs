use std::fmt;
use std::num::NonZeroU64;
use std::sync::Arc;

use serde::{
    Deserialize, Deserializer, Serialize, Serializer, de,
    ser::{SerializeMap, SerializeStruct},
};
use serde_json::Value;

const PUBLICATION_FIELD: &str = "_publication";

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
    outcome: Arc<Result<Value, ProtocolError>>,
}

/// Preserves a stable failure code and optional recovery metadata.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProtocolError {
    pub code: String,
    pub message: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub data: Option<Value>,
}

/// Associates an asynchronous feature event with its owning session.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SessionEvent {
    pub session_id: String,
    pub event: String,
    pub payload: Value,
}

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
    fields: &'event serde_json::Map<String, Value>,
    stamp: PublicationStamp,
}

/// Correlates host feature progress with its active request without requiring a Harness session.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct RequestEvent {
    pub request_id: u64,
    pub event: String,
    pub payload: Value,
}

/// Routes document updates independently of request completion and Harness sessions.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DocumentEvent {
    pub document: String,
    pub event: String,
    pub payload: Value,
}

/// Distinguishes correlated responses from unsolicited session events.
#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
pub enum Message {
    Response(Response),
    Event(SessionEvent),
    RequestEvent(RequestEvent),
    DocumentEvent(DocumentEvent),
}

impl Serialize for Message {
    fn serialize<Serialization: Serializer>(
        &self,
        serializer: Serialization,
    ) -> Result<Serialization::Ok, Serialization::Error> {
        match self {
            Self::Response(response) => response.serialize(serializer),
            Self::Event(event) => {
                crate::contract::validate("session", &event.event, &event.payload)
                    .map_err(serde::ser::Error::custom)?;
                event.serialize(serializer)
            }
            Self::RequestEvent(event) => {
                crate::contract::validate("request", &event.event, &event.payload)
                    .map_err(serde::ser::Error::custom)?;
                event.serialize(serializer)
            }
            Self::DocumentEvent(event) => {
                crate::contract::validate("document", &event.event, &event.payload)
                    .map_err(serde::ser::Error::custom)?;
                event.serialize(serializer)
            }
        }
    }
}

impl SessionEvent {
    /// Stamp an owned delivery event with a validated object payload.
    /// Retain the original producer content before assigning this delivery identity.
    pub fn stamp_publication(&mut self, sequence: NonZeroU64) {
        self.payload[PUBLICATION_FIELD] = serde_json::json!(PublicationStamp { sequence });
    }

    /// Borrow a stamp overlay after the event contract has validated the payload.
    pub(crate) fn publication(&self, sequence: NonZeroU64) -> SessionPublication<'_> {
        SessionPublication {
            session_id: &self.session_id,
            event: &self.event,
            payload: PublishedPayload {
                fields: self.payload.as_object().expect("validated event payload"),
                stamp: PublicationStamp { sequence },
            },
        }
    }
}

impl Serialize for PublishedPayload<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let has_stamp = self.fields.contains_key(PUBLICATION_FIELD);
        let mut payload =
            serializer.serialize_map(Some(self.fields.len() + usize::from(!has_stamp)))?;
        for (key, value) in self.fields {
            if key == PUBLICATION_FIELD {
                payload.serialize_entry(key, &self.stamp)?;
            } else {
                payload.serialize_entry(key, value)?;
            }
        }
        if !has_stamp {
            payload.serialize_entry(PUBLICATION_FIELD, &self.stamp)?;
        }
        payload.end()
    }
}

impl Response {
    /// Encode a successful payload, including an explicit JSON null result.
    pub fn success<Payload: Serialize>(id: u64, result: Payload) -> serde_json::Result<Self> {
        Ok(Self {
            id,
            outcome: Arc::new(Ok(serde_json::to_value(result)?)),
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

    /// Create a terminal failure with structured recovery metadata.
    pub fn failure_with_data(
        id: u64,
        code: impl Into<String>,
        message: impl Into<String>,
        data: Value,
    ) -> Self {
        Self {
            id,
            outcome: Arc::new(Err(ProtocolError {
                code: code.into(),
                message: message.into(),
                data: Some(data),
            })),
        }
    }

    /// Create a response for another request using this response's immutable outcome.
    pub fn for_request(&self, id: u64) -> Self {
        Self {
            id,
            outcome: Arc::clone(&self.outcome),
        }
    }

    /// Borrow the successful payload without consuming the response.
    pub fn result(&self) -> Option<&Value> {
        self.outcome.as_ref().as_ref().ok()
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
            outcome: Arc::new(
                outcome.ok_or_else(|| de::Error::custom("response has no outcome"))?,
            ),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::{Message, Response};
    use serde_json::{Value, json};

    #[test]
    fn null_results_and_structured_failures_remain_distinct() {
        let success = Response::success(7, Value::Null).unwrap();
        let encoded = serde_json::to_string(&success).unwrap();
        assert_eq!(encoded, r#"{"id":7,"result":null}"#);
        let decoded: Response = serde_json::from_str(&encoded).unwrap();
        assert_eq!(decoded.result(), Some(&Value::Null));
        assert!(decoded.error().is_none());
        let replay = success.for_request(9);
        assert!(std::ptr::eq(
            success.result().unwrap(),
            replay.result().unwrap(),
        ));
        assert_eq!(
            serde_json::to_string(&replay).unwrap(),
            r#"{"id":9,"result":null}"#,
        );

        let failure =
            Response::failure_with_data(8, "conflict", "lease held", json!({"owner":"a"}));
        let encoded = serde_json::to_string(&failure).unwrap();
        let decoded: Response = serde_json::from_str(&encoded).unwrap();
        assert!(decoded.result().is_none());
        let error = decoded.error().unwrap();
        assert_eq!(error.code, "conflict");
        assert_eq!(error.data.as_ref().unwrap()["owner"], "a");
        let replay = failure.for_request(10);
        assert!(std::ptr::eq(
            failure.error().unwrap(),
            replay.error().unwrap(),
        ));
        assert_eq!(
            serde_json::to_value(&replay).unwrap(),
            json!({"id":10,"error":{"code":"conflict","message":"lease held","data":{"owner":"a"}}}),
        );
        assert_eq!(failure.id, 8);
        assert!(matches!(
            serde_json::from_str::<Message>(&encoded).unwrap(),
            Message::Response(_)
        ));
    }
}
