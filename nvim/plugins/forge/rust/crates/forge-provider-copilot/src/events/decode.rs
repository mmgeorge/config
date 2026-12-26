use copilot_sdk::SessionEvent;
use forge_provider_api::{Todo, TodoStatus};
use forge_provider_runtime::error::now_ms;

pub(crate) fn decode_compaction(
    event: &SessionEvent,
    thread: &str,
    previous: Option<&forge_provider_api::compaction::Compaction>,
) -> Result<forge_provider_api::compaction::Compaction, forge_provider_api::ProviderError> {
    use forge_provider_api::compaction::{
        Compaction, CompactionContext, CompactionResult, CompactionState,
    };
    let complete = event.event_type == "session.compaction_complete";
    #[derive(Default, serde::Deserialize)]
    #[serde(default, rename_all = "camelCase")]
    struct CompactionMetadata {
        compaction_attempt_id: Option<String>,
        #[serde(deserialize_with = "crate::transport::wire::optional")]
        success: Option<bool>,
        #[serde(deserialize_with = "crate::transport::wire::present")]
        custom_instructions: Option<serde::de::IgnoredAny>,
    }
    let metadata: CompactionMetadata = crate::transport::wire::fields(&event.data);
    let succeeded = if complete {
        metadata.success.ok_or_else(|| {
            crate::error::native_failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Protocol,
            )
        })?
    } else {
        false
    };
    let mut result: CompactionResult = serde_json::from_value::<
        crate::compaction_metrics::NativeCompactionResult,
    >(event.data.clone())
    .map(Into::into)
    .map_err(|_error| {
        crate::error::native_failure(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderErrorKind::Protocol,
        )
    })?;
    if succeeded && result.error.is_some() {
        return Err(crate::error::native_failure(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderErrorKind::Protocol,
        ));
    }
    if complete && !succeeded && result.error.is_none() {
        result.error = Some(
            forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::ThreadCompact,
                forge_provider_api::ProviderErrorKind::Unknown,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        );
    }
    if !complete {
        let mut context = CompactionContext {
            message_tokens: result.message_tokens.take(),
            system_tokens: result.system_tokens.take(),
            tool_definitions_tokens: result.tool_definitions_tokens.take(),
            ..Default::default()
        };
        context.current_tokens = context
            .message_tokens
            .zip(context.system_tokens)
            .zip(context.tool_definitions_tokens)
            .and_then(|((thread, system), tools)| thread.checked_add(system)?.checked_add(tools));
        result.context_tokens_before = context.current_tokens;
        result.before_context = Some(context);
    }
    let now = now_ms();
    let update = Compaction {
        id: previous
            .filter(|previous| {
                complete
                    && metadata
                        .compaction_attempt_id
                        .as_deref()
                        .is_none_or(|id| id == previous.id)
            })
            .map(|previous| previous.id.clone())
            .or(metadata.compaction_attempt_id)
            .unwrap_or_else(|| event.id.clone()),
        thread_id: thread.into(),
        state: if !complete {
            CompactionState::Running
        } else if succeeded {
            CompactionState::Completed
        } else {
            CompactionState::Failed
        },
        manual: metadata.custom_instructions.is_some(),
        started_at_ms: None,
        completed_at_ms: None,
        result,
    }
    .with_event_time(now);
    if let Some(previous) = previous.filter(|previous| previous.id == update.id) {
        let mut retained = previous.clone();
        retained.merge_update(update, now);
        Ok(retained)
    } else {
        Ok(update)
    }
}

/// Decode the entire ordered list or reject the snapshot if any row is malformed.
pub(crate) fn todos(rows: Vec<copilot_sdk::rpc::PlanSqlTodosRow>) -> Option<Vec<Todo>> {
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

/// Name the actor that refused a denied tool, or `None` when the completion is no denial.
///
/// Both native denial codes count, while execution failures do not. Copilot prefixes a
/// pre-tool hook's refusal with "Denied by preToolUse hook:", so Harness's own barrier is told
/// apart from another hook and from a refusal the provider reports without naming an actor.
pub(crate) fn denial_reason(data: &crate::transport::wire::ToolEvent) -> Option<&'static str> {
    let denied = data.success == Some(false)
        && matches!(
            data.error.as_ref().and_then(|diagnostic| diagnostic.code),
            Some("denied" | "rejected")
        );
    if !denied {
        return None;
    }
    let message = data
        .error
        .as_ref()
        .and_then(|diagnostic| diagnostic.message)
        .unwrap_or_default();
    Some(match message.strip_prefix("Denied by preToolUse hook:") {
        Some(reason) if reason.trim() == crate::tools::permissions::HOST_BARRIER_DENIAL => {
            "Harness refused this operation before it ran"
        }
        Some(_) => "A Copilot pre-tool hook denied this operation",
        None => "Provider denied this operation",
    })
}

#[cfg(test)]
mod tests {

    /// Keep duplicate titles in order and distinguish empty results from broken rows.
    #[test]
    fn todos_require_complete_ordered_rows() {
        use copilot_sdk::rpc::PlanSqlTodosRow;
        use forge_provider_api::{Todo, TodoStatus};
        let row = |id: &str, title: &str, status: &str| PlanSqlTodosRow {
            id: Some(id.to_owned()),
            title: Some(title.to_owned()),
            status: Some(status.to_owned()),
            ..Default::default()
        };
        let first = row("a", "Repeat", "completed");
        assert_eq!(
            super::todos(vec![
                first.clone(),
                row("b", "Repeat", "in_progress"),
                row("c", "Next", "pending"),
            ]),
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
        assert_eq!(super::todos(Vec::new()), Some(Vec::new()));
        assert_eq!(super::todos(vec![first, PlanSqlTodosRow::default()]), None);
        assert_eq!(super::todos(vec![row("", "Next", "invalid")]), None);
    }

    /// Distinguish Harness and Copilot denials from ordinary command failures.
    #[test]
    fn denial_reason_names_the_refusing_actor() {
        let harness = format!(
            "Denied by preToolUse hook: {}",
            crate::tools::permissions::HOST_BARRIER_DENIAL
        );
        for (code, message, reason) in [
            (
                "denied",
                harness.as_str(),
                Some("Harness refused this operation before it ran"),
            ),
            (
                "denied",
                "Denied by preToolUse hook: blocked by policy",
                Some("A Copilot pre-tool hook denied this operation"),
            ),
            (
                "denied",
                "The user rejected this tool call. User feedback: Tool call rejected. Reason: Rejected by the user.",
                Some("Provider denied this operation"),
            ),
            (
                "rejected",
                "The user rejected this tool call.",
                Some("Provider denied this operation"),
            ),
            ("failure", "Shell operation failed", None),
        ] {
            let snapshot = crate::fixture::failed("call", code, Some(message), None);
            assert_eq!(
                super::denial_reason(&crate::transport::wire::fields(&crate::test_peer::encode(
                    snapshot
                ))),
                reason,
                "{message}"
            );
        }
    }
}
