use forge_provider_api::change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use forge_provider_api::{Todo, TodoStatus};
use forge_provider_runtime::error::now_ms;
use copilot_sdk::SessionEvent;

pub fn decode_compaction(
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
                forge_provider_api::ProviderFailureKind::Protocol,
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
            forge_provider_api::ProviderFailureKind::Protocol,
        )
    })?;
    if succeeded && result.error.is_some() {
        return Err(crate::error::native_failure(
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
    let mut update = Compaction {
        id: previous
            .filter(|previous| complete && metadata.compaction_attempt_id.as_deref()
                .is_none_or(|id| id == previous.id))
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
        started_at_ms: (!complete).then_some(now),
        completed_at_ms: complete.then_some(now),
        result,
    };
    if let Some(previous) = previous.filter(|previous| previous.id == update.id) {
        if succeeded && update.result.summary_content.is_none() {
            update.result.summary_content = previous.result.summary_content.clone();
        }
        let mut retained = previous.clone();
        retained.observe(update, now);
        Ok(retained)
    } else {
        Ok(update)
    }
}

/// Identify the notifications owned by the independent compaction monitor.
pub(crate) fn compaction_event(event: &SessionEvent) -> bool {
    matches!(
        event.event_type.as_str(),
        "session.compaction_start" | "session.compaction_summarized" | "session.compaction_complete"
    )
}

/// Keep a reported summary on its running attempt until the CLI settles that attempt.
pub(crate) fn compaction_summary(
    event: &SessionEvent,
    previous: Option<&forge_provider_api::Compaction>,
) -> Option<forge_provider_api::Compaction> {
    #[derive(Default, serde::Deserialize)]
    #[serde(default, rename_all = "camelCase")]
    struct Summary {
        compaction_attempt_id: Option<String>,
        success: bool,
        summary_content: Option<String>,
    }
    let summary: Summary = crate::transport::wire::fields(&event.data);
    let previous = previous.filter(|previous| {
        previous.state == forge_provider_api::CompactionState::Running
            && summary.compaction_attempt_id.as_deref() == Some(previous.id.as_str())
    })?;
    if !summary.success {
        return None;
    }
    let mut update = previous.clone();
    update.result.summary_content = Some(summary.summary_content?);
    Some(update)
}

use crate::transport::wire::Row;

type ChangeList = Vec<Row<Change>>;

// A present but malformed list still overrides the nested result.
fn present_changes<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<ChangeList>, D::Error> {
    Ok(Some(
        crate::transport::wire::optional(input)?.unwrap_or_default(),
    ))
}

#[derive(Default, serde::Deserialize)]
#[serde(default)]
pub(crate) struct Changes {
    #[serde(deserialize_with = "present_changes")]
    changes: Option<ChangeList>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    result: Option<ResultChanges>,
}
#[derive(serde::Deserialize)]
struct ResultChanges {
    changes: ChangeList,
}
#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Change {
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    path: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    file_path: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    kind: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    move_path: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    new_path: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    diff: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    patch: Option<String>,
}
pub(crate) fn provider_change_set(envelope: Changes) -> ProviderChangeSet {
    let rows = envelope
        .changes
        .or_else(|| envelope.result.map(|result| result.changes));
    let file: Vec<_> = rows
        .into_iter()
        .flatten()
        .filter_map(|row| {
            let change = row.0?;
            let path = change.path.or(change.file_path)?;
            let kind = match change.kind.unwrap_or_else(|| "update".into()).as_str() {
                "add" | "create" | "new" => ProviderChangeKind::Add,
                "delete" | "remove" => ProviderChangeKind::Delete,
                "move" | "rename" => ProviderChangeKind::Move,
                _ => ProviderChangeKind::Update,
            };
            Some(ProviderFileChange {
                path,
                move_path: change.move_path.or(change.new_path),
                kind,
                diff: change.diff.or(change.patch).unwrap_or_default(),
            })
        })
        .collect();
    ProviderChangeSet::from(file)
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
pub fn denial_reason(data: &crate::transport::wire::ToolEvent) -> Option<&'static str> {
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
        use forge_provider_api::{Todo, TodoStatus};
        use copilot_sdk::rpc::PlanSqlTodosRow;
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
            let completion = crate::fixture::failed("call", code, Some(message), None);
            assert_eq!(
                super::denial_reason(&crate::transport::wire::fields(&crate::test_peer::encode(
                    completion
                ))),
                reason,
                "{message}"
            );
        }
    }
}
