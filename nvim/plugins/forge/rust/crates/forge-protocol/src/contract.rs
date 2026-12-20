//! Shared event vocabulary and payload requirements for host and editor.

use serde_json::Value;

struct Event {
    name: &'static str,
    required: &'static [RequiredField],
}

struct RequiredField {
    path: &'static [&'static str],
    label: &'static str,
    accepts: fn(&Value) -> bool,
    description: &'static str,
}

include!(concat!(env!("OUT_DIR"), "/event_contract.rs"));

/// Return the transport policy of an exact accepted wire name.
pub fn method_policy(name: &str) -> Option<&'static crate::method_policy::MethodPolicy> {
    METHODS
        .binary_search_by_key(&name, |(name, _)| name)
        .ok()
        .map(|index| &METHODS[index].1)
}

/// Selects only normalized provider events consumed by the editor.
pub fn provider_visible(kind: &str) -> bool {
    PROVIDER.iter().any(|event| event.name == kind)
}

/// Rejects unknown event variants and missing fields before serialization.
pub fn validate(channel: &str, name: &str, payload: impl serde::Serialize) -> Result<(), String> {
    let raw = serde_json::value::to_raw_value(&payload).map_err(|error| error.to_string())?;
    validate_raw(channel, name, &raw)
}

pub(crate) fn validate_raw(
    channel: &str,
    name: &str,
    raw: &serde_json::value::RawValue,
) -> Result<(), String> {
    let events = match channel {
        "session" => SESSION,
        "provider" => PROVIDER,
        "request" => REQUEST,
        "document" => DOCUMENT,
        _ => return Err(format!("unknown event channel: {channel}")),
    };
    let event = events
        .iter()
        .find(|event| event.name == name)
        .ok_or_else(|| format!("unknown {channel} event: {name}"))?;
    let trimmed = raw.get().trim();
    if !trimmed.starts_with('{') || !trimmed.ends_with('}') {
        return Err(format!("{channel} event {name} requires an object payload"));
    }
    if event.required.is_empty() && !(channel == "session" && name == "provider_event") {
        return Ok(());
    }
    let payload: Value =
        serde_json::from_str(trimmed).map_err(|error| format!("invalid {channel} event {name} payload: {error}"))?;
    validate_payload(channel, name, &payload)
}

pub(crate) fn validate_payload(channel: &str, name: &str, payload: &Value) -> Result<(), String> {
    let events = match channel {
        "session" => SESSION,
        "provider" => PROVIDER,
        "request" => REQUEST,
        "document" => DOCUMENT,
        _ => return Err(format!("unknown event channel: {channel}")),
    };
    let event = events
        .iter()
        .find(|event| event.name == name)
        .ok_or_else(|| format!("unknown {channel} event: {name}"))?;
    if !payload.is_object() {
        return Err(format!("{channel} event {name} requires an object payload"));
    }
    for field in event.required {
        let value = field
            .path
            .iter()
            .try_fold(payload, |value, key| value.get(*key));
        let valid = value.is_some_and(field.accepts);
        if !valid {
            return Err(format!(
                "{channel} event {name}: {} requires {}",
                field.label, field.description
            ));
        }
    }
    if channel == "session" && name == "provider_event" {
        validate_payload(
            "provider",
            payload["kind"].as_str().unwrap_or_default(),
            payload,
        )?;
    }
    Ok(())
}
