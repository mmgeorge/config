use forge_provider_api::change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use forge_provider_api::{Todo, TodoStatus};
use forge_provider_runtime::error::now_ms;
use github_copilot_sdk::SessionEvent;
use serde_json::Value;

pub fn decode_compaction(
    event: &SessionEvent,
    thread: &str,
    previous: Option<&forge_provider_api::compaction::Compaction>,
) -> Result<forge_provider_api::compaction::Compaction, forge_provider_api::ProviderError> {
    use forge_provider_api::compaction::{
        Compaction, CompactionContext, CompactionResult, CompactionState,
    };
    let complete = event.event_type == "session.compaction_complete";
    let succeeded = if complete {
        event
            .data
            .get("success")
            .and_then(Value::as_bool)
            .ok_or_else(|| {
                super::error::native_failure(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                )
            })?
    } else {
        false
    };
    let mut result: CompactionResult = serde_json::from_value::<
        super::compaction_metrics::NativeCompactionResult,
    >(event.data.clone())
    .map(Into::into)
    .map_err(|_error| {
        super::error::native_failure(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderFailureKind::Protocol,
        )
    })?;
    if succeeded && result.error.is_some() {
        return Err(super::error::native_failure(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderFailureKind::Protocol,
        ));
    }
    if complete && !succeeded && result.error.is_none() {
        result.error = Some(
            forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::ThreadCompact,
                forge_provider_api::ProviderFailureKind::Unknown,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        );
    }
    if !complete {
        let mut context = CompactionContext {
            conversation_tokens: result.conversation_tokens.take(),
            system_tokens: result.system_tokens.take(),
            tool_definitions_tokens: result.tool_definitions_tokens.take(),
            ..Default::default()
        };
        context.current_tokens = context
            .conversation_tokens
            .zip(context.system_tokens)
            .zip(context.tool_definitions_tokens)
            .and_then(|((conversation, system), tools)| {
                conversation.checked_add(system)?.checked_add(tools)
            });
        result.context_tokens_before = context.current_tokens;
        result.before_context = Some(context);
    }
    let now = now_ms();
    let update = Compaction {
        id: previous
            .filter(|_| complete)
            .map(|previous| previous.id.clone())
            .unwrap_or_else(|| event.id.clone()),
        thread_id: thread.into(),
        state: if !complete {
            CompactionState::Running
        } else if succeeded {
            CompactionState::Completed
        } else {
            CompactionState::Failed
        },
        manual: event.data.get("customInstructions").is_some(),
        started_at_ms: (!complete).then_some(now),
        completed_at_ms: complete.then_some(now),
        result,
    };
    if let Some(previous) = previous.filter(|previous| previous.id == update.id) {
        let mut retained = previous.clone();
        retained.observe(update, now);
        Ok(retained)
    } else {
        Ok(update)
    }
}

pub fn provider_change_set(data: &Value) -> ProviderChangeSet {
    let file: Vec<_> = data
        .get("changes")
        .or_else(|| data.pointer("/result/changes"))
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(|change| {
            let path = string_field(change, &["path", "filePath"])?;
            let kind = match string_field(change, &["kind"])
                .unwrap_or_else(|| "update".into())
                .as_str()
            {
                "add" | "create" | "new" => ProviderChangeKind::Add,
                "delete" | "remove" => ProviderChangeKind::Delete,
                "move" | "rename" => ProviderChangeKind::Move,
                _ => ProviderChangeKind::Update,
            };
            Some(ProviderFileChange {
                path,
                move_path: string_field(change, &["movePath", "newPath"]),
                kind,
                diff: string_field(change, &["diff", "patch"]).unwrap_or_default(),
            })
        })
        .collect();
    ProviderChangeSet::from(file)
}

/// Decode the entire ordered list or reject the snapshot if any row is malformed.
pub(super) fn todos(rows: Vec<github_copilot_sdk::rpc::PlanSqlTodosRow>) -> Option<Vec<Todo>> {
    rows.into_iter()
        .map(|row| {
            let text = row
                .title
                .or(row.description)
                .filter(|text| !text.trim().is_empty())?;
            let status = match row.status?.to_ascii_lowercase().as_str() {
                "pending" => TodoStatus::Pending,
                "in_progress" | "inprogress" | "active" => TodoStatus::InProgress,
                "completed" | "complete" | "done" => TodoStatus::Completed,
                _ => return None,
            };
            Some(Todo { text, status })
        })
        .collect()
}

pub fn string_field(value: &Value, fields: &[&str]) -> Option<String> {
    fields
        .iter()
        .find_map(|field| value.get(*field).and_then(Value::as_str))
        .map(str::to_owned)
}

pub fn unsigned_field(value: &Value, fields: &[&str]) -> Option<u64> {
    fields
        .iter()
        .find_map(|field| value.get(*field).and_then(Value::as_u64))
}

/// Name the actor that refused a denied tool, or `None` when the completion is no denial.
///
/// Both native denial codes count, while execution failures do not. Copilot prefixes a
/// pre-tool hook's refusal with "Denied by preToolUse hook:", so Harness's own barrier is told
/// apart from another hook and from a refusal the provider reports without naming an actor.
pub fn denial_reason(data: &Value) -> Option<&'static str> {
    let denied = data.get("success").and_then(Value::as_bool) == Some(false)
        && matches!(
            data.pointer("/error/code").and_then(Value::as_str),
            Some("denied" | "rejected")
        );
    if !denied {
        return None;
    }
    let message = data
        .pointer("/error/message")
        .and_then(Value::as_str)
        .unwrap_or_default();
    Some(match message.strip_prefix("Denied by preToolUse hook:") {
        Some(reason) if reason.trim() == super::permission::HOST_BARRIER_DENIAL => {
            "Harness refused this operation before it ran"
        }
        Some(_) => "A Copilot pre-tool hook denied this operation",
        None => "Provider denied this operation",
    })
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    /// Keep duplicate titles in order and distinguish empty results from broken rows.
    #[test]
    fn todos_require_complete_ordered_rows() {
        use forge_provider_api::{Todo, TodoStatus};
        let decode = |rows| super::todos(serde_json::from_value(rows).unwrap());
        let rows = json!([
            {"id":"a","title":"Repeat","status":"completed"},
            {"id":"b","title":"Repeat","status":"in_progress"},
            {"id":"c","title":"Next","status":"pending"}
        ]);
        assert_eq!(
            decode(rows.clone()),
            Some(vec![
                Todo {
                    text: "Repeat".into(),
                    status: TodoStatus::Completed
                },
                Todo {
                    text: "Repeat".into(),
                    status: TodoStatus::InProgress
                },
                Todo {
                    text: "Next".into(),
                    status: TodoStatus::Pending
                },
            ])
        );
        assert_eq!(decode(json!([])), Some(Vec::new()));
        assert_eq!(decode(json!([rows[0], {}])), None);
        assert_eq!(decode(json!([{"title":"Next","status":"invalid"}])), None);
    }
    /// Record the completion payloads Copilot runtime 1.0.103 reports for rejected shell calls.
    ///
    /// A rejection with feedback arrives as code `denied` and one without feedback as
    /// `rejected`; an ordinary failure, including the adapter's own shell failure, is not one.
    #[test]
    fn rejected_shell_completions_are_denials() {
        let completion = |message: &str, code: &str| json!({"toolCallId":"call","success":false,"error":{"message":message,"code":code}});
        assert!(super::denial_reason(&completion(
            "The user rejected this tool call. User feedback: Tool call rejected. Reason: Rejected by the user.",
            "denied",
        ))
        .is_some());
        assert!(
            super::denial_reason(&completion("The user rejected this tool call.", "rejected"))
                .is_some()
        );
        assert!(super::denial_reason(&completion("Shell operation failed", "failure")).is_none());
    }

    /// A denial names the actor that refused the tool, as Copilot's completion message does.
    ///
    /// Every denial once read "Provider denied this operation", although the refusals of a
    /// subagent's tools came from Harness's own pre-tool hook.
    #[test]
    fn denial_reason_names_the_refusing_actor() {
        let completion = |message: &str| json!({"toolCallId":"call","success":false,"error":{"message":message,"code":"denied"}});
        let harness = format!(
            "Denied by preToolUse hook: {}",
            super::super::permission::HOST_BARRIER_DENIAL
        );
        assert_eq!(
            super::denial_reason(&completion(&harness)),
            Some("Harness refused this operation before it ran")
        );
        assert_eq!(
            super::denial_reason(&completion("Denied by preToolUse hook: blocked by policy")),
            Some("A Copilot pre-tool hook denied this operation")
        );
        assert_eq!(
            super::denial_reason(&completion("The user rejected this tool call.")),
            Some("Provider denied this operation")
        );
        assert_eq!(
            super::denial_reason(
                &json!({"toolCallId":"call","success":false,"error":{"message":"Shell operation failed","code":"failure"}})
            ),
            None
        );
    }
}
