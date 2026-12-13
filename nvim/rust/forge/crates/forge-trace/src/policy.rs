use serde_json::Value;

/// Keep redacted diagnostic text local while public inspection remains metadata-only.
pub(super) fn diagnostic_payload(payload: &Value) -> Value {
    let mut result = metadata_payload(payload);
    if let (Some(source), Some(target)) = (payload.as_object(), result.as_object_mut()) {
        for key in ["message", "error"] {
            if let Some(text) = source.get(key).and_then(Value::as_str) {
                target.insert(key.into(), Value::String(redact_text(text)));
            }
        }
        if let Some(spans) = source.get("span_path").and_then(Value::as_array) {
            target.insert(
                "span_path".into(),
                Value::Array(spans.iter().map(metadata_payload).collect()),
            );
        }
    }
    result
}

/// Remove credential assignments and recognizable token formats without truncating diagnostics.
fn redact_text(text: &str) -> String {
    static CREDENTIALS: std::sync::LazyLock<regex::Regex> = std::sync::LazyLock::new(|| {
        regex::Regex::new(
            r#"(?i)(?:bearer\s+[^\s"',;]+|(?:github_pat_|gh[pousr]_)[a-z0-9_]+|(?:authorization|api[_-]?key|access[_-]?token|refresh[_-]?token|token|password|secret|client[_-]?secret)"?\s*[:=]\s*(?:"[^"]*"|'[^']*'|(?:bearer\s+)?[^\s,;]+))"#,
        ).expect("credential redaction expression is valid")
    });
    CREDENTIALS.replace_all(text, "[REDACTED]").into_owned()
}

/// Bound public metadata text without splitting a UTF-8 code point.
pub(super) fn bounded_text(text: &str) -> &str {
    let mut end = text.len().min(256);
    while !text.is_char_boundary(end) {
        end -= 1;
    }
    &text[..end]
}

/// Retain only bounded allowlisted scalar diagnostic metadata.
pub(super) fn metadata_payload(payload: &Value) -> Value {
    let Some(object) = payload.as_object() else {
        return Value::Null;
    };
    let mut metadata = serde_json::Map::new();
    for (key, value) in object.iter() {
        if !diagnostic_field(key) {
            continue;
        }
        let value = match value {
            Value::String(text) => Value::String(if key.ends_with("_id") {
                text.clone()
            } else {
                bounded_text(text).to_owned()
            }),
            Value::Bool(_) | Value::Number(_) | Value::Null => value.clone(),
            _ => continue,
        };
        metadata.insert(key.clone(), value);
    }
    Value::Object(metadata)
}

/// Identify generic diagnostic metadata permitted in public inspection.
pub(super) fn diagnostic_field(key: &str) -> bool {
    matches!(
        key,
        "level"
            | "target"
            | "name"
            | "file"
            | "line"
            | "method"
            | "command_id"
            | "sequence"
            | "update_step"
            | "work_id"
            | "dispatch"
            | "admission_phase"
            | "finalization_phase"
            | "reducer_settled"
            | "native_open"
            | "native_completion_observed"
            | "native_result_parked"
            | "collection_requested"
            | "pending_observations"
            | "observation_publication_in_flight"
            | "running_jobs"
            | "staged_effect_count"
            | "staged_effect"
            | "effects_admitted"
            | "queued_publications"
            | "publication_active"
            | "publication_drain_requested"
            | "deferred_publications"
            | "broker_deferred"
            | "checks_pending"
            | "question_wait_active"
            | "wait_id"
            | "question_id"
            | "question_revision"
            | "question_count"
            | "input_id"
            | "input_revision"
            | "run_id"
            | "deferral"
            | "route"
            | "complete"
            | "state"
            | "succeeded"
            | "publication_sequence"
            | "delivery"
            | "observed"
            | "entry_accepted"
            | "error_code"
            | "pause_cause"
            | "task_id"
            | "current_task_id"
            | "execution_id"
            | "previous_revision"
            | "current_revision"
            | "previous_phase"
            | "current_phase"
            | "outcome"
            | "operation"
            | "operation_id"
            | "message_id"
            | "submission_id"
            | "attempt_id"
            | "event_sequence"
            | "consumed_sequence"
            | "response_id"
            | "native_sequence"
            | "site"
            | "stage"
            | "admitted_owner"
            | "observation_binding_id"
            | "resolved_scope"
            | "last_observed"
            | "already_failed"
            | "placement_failure"
            | "binding_id"
            | "kind"
            | "event"
            | "signal"
            | "busy_ms"
            | "poll_count"
            | "from_state"
            | "to_state"
            | "request_id"
            | "process_id"
            | "session_id"
            | "agent_id"
            | "exchange_id"
            | "parent_exchange_id"
            | "obligation"
            | "thread_id"
            | "turn_id"
            | "tool_id"
            | "type"
            | "success"
            | "provider"
            | "status"
            | "code"
            | "enabled"
            | "cached"
            | "input_tokens"
            | "cached_input_tokens"
            | "cancelled"
            | "generation"
            | "revision"
            | "phase"
            | "disposition"
            | "retraction_eligible"
            | "native_rollback"
            | "terminal_inventory_error"
            | "elapsed_ms"
            | "duration_ms"
            | "remaining_ms"
            | "stage_item"
            | "plan_id"
            | "received_at_ms"
            | "count"
            | "retry_attempt"
            | "retry_wait_ms"
            | "max_retries"
            | "rows"
            | "bytes"
            | "source_bytes"
            | "result_bytes"
            | "queue_bytes"
            | "queue_count"
            | "active_jobs"
            | "retained_bytes"
            | "oversize_count"
            | "queue_full_count"
            | "encoding_error_count"
            | "obsolete_count"
            | "contention_count"
            | "storage_cause"
            | "subtype"
            | "terminal_reason"
            | "unfinished"
            | "output_known"
            | "branch"
            | "message_finals"
    )
}

/// Filter a retained record to public diagnostic metadata.
pub fn inspection_record(record: &Value) -> Value {
    let mut payload = inspection_metadata(&record["payload"]);
    for (name, pointer) in [("data", "/payload/data"), ("params", "/payload/params")] {
        if let Some(value) = record.pointer(pointer) {
            let metadata = inspection_metadata(value);
            if !metadata.is_empty() {
                payload.insert(name.into(), Value::Object(metadata));
            }
        }
    }
    let mut inspected = serde_json::Map::new();
    for field in ["timestamp_ms", "session_id", "event"] {
        inspected.insert(field.into(), record[field].clone());
    }
    inspected.insert("payload".into(), Value::Object(payload));
    Value::Object(inspected)
}

/// Exclude private bodies and nested values from an inspection payload.
fn inspection_metadata(value: &Value) -> serde_json::Map<String, Value> {
    value
        .as_object()
        .into_iter()
        .flatten()
        .filter(|(key, value)| diagnostic_field(key) && !value.is_object() && !value.is_array())
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect()
}
