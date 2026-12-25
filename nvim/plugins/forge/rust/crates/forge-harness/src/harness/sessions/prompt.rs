//! Queue prompt commands and resolve their composer submissions.

use super::*;
use crate::protocol::input::{ComposerSubmission, InputChoice, InputConfig, SubmitPrompt};
use crate::session::command::{
    CommandId, CommandRequest, CommandResult, ExecuteCommandError, InputId,
};
use crate::session::input::{InputDraft, InputIntent, InputKind};
use crate::session::SessionView;
use forge_buffer::identity::DocumentId;

#[derive(serde::Serialize)]
#[serde(tag = "kind", content = "data", rename_all = "snake_case")]
enum ComposerEvent {
    PromptSubmission(forge_transcript::SubmissionUpdate),
}

/// Keep prompt requests running after their original RPC caller disconnects.
#[derive(Default)]
pub(super) struct PromptWorkers {
    tasks: Vec<tokio::task::JoinHandle<()>>,
    settlements: Vec<tokio::sync::oneshot::Receiver<()>>,
}

impl PromptWorkers {
    async fn collect_finished(&mut self) -> Result<()> {
        let mut index = 0;
        while index < self.tasks.len() {
            if !self.tasks[index].is_finished() {
                index += 1;
                continue;
            }
            self.tasks
                .swap_remove(index)
                .await
                .context("prompt worker panicked")?;
        }
        Ok(())
    }
}

struct PendingComposerSubmission {
    timeline: Arc<std::sync::Mutex<crate::session::timeline::SessionTimeline>>,
    document: DocumentId,
    token: u64,
}

impl PendingComposerSubmission {
    fn begin(session_view: &SessionView, document: DocumentId, token: u64, text: &str) -> Result<Self> {
        session_view
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .begin_submission(&document, token, text)?;
        Ok(Self {
            timeline: session_view.timeline.clone(),
            document,
            token,
        })
    }

    fn resolve(self, session_id: &str, accepted: bool) -> Result<Option<SessionEvent>> {
        let update = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .resolve_submission(&self.document, self.token, accepted)?;
        update
            .map(|update| {
                SessionEvent::new(
                    session_id.into(),
                    forge_protocol::contract::SessionEventName::ProviderEvent,
                    ComposerEvent::PromptSubmission(update),
                )
                .map_err(Into::into)
            })
            .transpose()
    }
}

impl Drop for PendingComposerSubmission {
    fn drop(&mut self) {
        if let Ok(mut timeline) = self.timeline.lock() {
            let _ = timeline.resolve_submission(&self.document, self.token, false);
        }
    }
}

#[derive(serde::Serialize)]
struct AcceptedPrompt {
    #[serde(flatten)]
    snapshot: Option<crate::session::LiveSessionSnapshot>,
    input_id: InputId,
    accepted: bool,
    command_result: CommandResult,
}

/// Submit a prompt and retain its composer update if the caller disconnects.
pub(super) async fn apply(
    handle: &Arc<SessionHandle>,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    let session_view = &handle.services.view;
    let (command, composer) =
        normalize(session_view.session_id(), request.decode_params()?)?;
    let input = command.command.submission().expect("prompt submits user input");
    let input_id = input.id.clone();
    // Retries already admitted by the session must leave the composer alone.
    let composer = match composer {
        Some(ComposerSubmission { document: Some(document), token })
            if handle.sender.command_status(command.id.clone()).await?.is_none() =>
        {
            Some((document, token))
        }
        _ => None,
    };
    let mut workers = handle.prompt_workers.lock().await;
    workers.collect_finished().await?;
    workers.settlements.retain_mut(|settled| {
        matches!(
            settled.try_recv(),
            Err(tokio::sync::oneshot::error::TryRecvError::Empty)
        )
    });
    let composer = composer
        .map(|(document, token)| {
            PendingComposerSubmission::begin(session_view, document, token, &input.text)
        })
        .transpose()?;
    let handle = Arc::clone(handle);
    let sink = sink.clone();
    let (finished, request_finished) = tokio::sync::oneshot::channel();
    let (settled, settlement) = tokio::sync::oneshot::channel();
    workers.settlements.push(settlement);
    let enqueued = crate::session::ordering::take_enqueue_signal();
    workers.tasks.push(tokio::spawn(async move {
        let result = crate::session::ordering::with_enqueue_signal(
            enqueued,
            handle.execute_command(command, &sink),
        )
        .await;
        let messages = prompt_reply(&handle, request.id, input_id, composer, result);
        drop(handle);
        // Release shutdown and the request waiter before an editor send can block.
        let _ = settled.send(());
        let _ = finished.send(());
        let Ok((event, response)) = messages else {
            return;
        };
        if let Some(event) = event && sink.send_event(event).await.is_err() {
            return;
        }
        let _ = sink.send_control_response(response).await;
    }));
    drop(workers);
    request_finished
        .await
        .context("prompt worker ended before preparing the response")?;
    Ok(())
}

impl SessionHandle {
    /// Wait for prompt commands and composer updates independently of editor output.
    pub(super) async fn finish_prompt_workers(&self) -> Result<()> {
        let mut workers = self.prompt_workers.lock().await;
        while let Some(settlement) = workers.settlements.last_mut() {
            settlement
                .await
                .context("prompt worker ended before settling the command")?;
            workers.settlements.pop();
        }
        workers.collect_finished().await
    }
}

fn prompt_reply(
    handle: &SessionHandle,
    request_id: u64,
    input_id: InputId,
    composer: Option<PendingComposerSubmission>,
    result: Result<CommandResult, ExecuteCommandError>,
) -> Result<(Option<SessionEvent>, Response)> {
    let session_view = &handle.services.view;
    let event = match composer {
        Some(composer) => composer.resolve(session_view.session_id(), result.is_ok())?,
        None => None,
    };
    let response = match result {
        Ok(command_result) => Response::success(
            request_id,
            AcceptedPrompt {
                snapshot: session_view.snapshot().ok(),
                input_id,
                accepted: true,
                command_result,
            },
        )?,
        Err(error) => Response::failure(request_id, error.code(), error.to_string()),
    };
    Ok((event, response))
}

/// Resolve the prompt's IDs, input intent and model choices before queueing it.
fn normalize(
    session_id: &str,
    prompt: SubmitPrompt,
) -> Result<(CommandRequest, Option<ComposerSubmission>)> {
    let SubmitPrompt {
        text,
        attachments,
        queued,
        intent,
        input_id,
        operation_id,
        config,
        model,
        effort,
        service_tier,
        context_window,
        submission,
        target,
        command,
    } = prompt;
    let operation_id = if let Some(identity) = command {
        let id = CommandId::new(identity.id)?;
        ensure!(
            operation_id.as_ref().is_none_or(|existing| existing == &id),
            "conflicting command identities"
        );
        Some(id)
    } else {
        operation_id
    };
    ensure!(
        !text.trim().is_empty() || !attachments.is_empty(),
        "prompt requires text or an attachment"
    );
    crate::protocol::validate_root_target(target.as_ref())?;
    let intent = match (queued, intent) {
        (true, Some(InputIntent::Auto)) => {
            crate::error::bail!("queued prompt conflicts with automatic input intent")
        }
        (true, _) => InputIntent::Queue,
        (false, intent) => intent.unwrap_or_default(),
    };
    let operation_id = match operation_id {
        Some(id) => id,
        None => CommandId::new(match (&input_id, &submission) {
            (Some(input), _) => format!("prompt:{}", input.as_str()),
            (_, Some(ComposerSubmission { document: Some(document), token })) => {
                format!("prompt:{session_id}:{}:{token}", document.0)
            }
            _ => uuid::Uuid::new_v4().to_string(),
        })?,
    };
    let input_id = match input_id {
        Some(id) => id,
        None => InputId::new(format!("prompt-input:{}", operation_id.as_str()))?,
    };
    let mut config = config.unwrap_or_default();
    merge_choice(&mut config.model, model.into())?;
    merge_choice(&mut config.effort, effort.into())?;
    merge_choice(&mut config.service_tier, service_tier.into())?;
    merge_choice(&mut config.context_window, context_window)?;
    let command = CommandRequest::prompt(operation_id, InputDraft {
        id: input_id,
        text,
        kind: InputKind::User,
        attachments,
        config: (config != InputConfig::default()).then_some(config),
        intent,
    })?;
    Ok((command, submission))
}

/// Combine top-level and nested prompt settings without allowing conflicting choices.
fn merge_choice<T: PartialEq>(nested: &mut InputChoice<T>, direct: InputChoice<T>) -> Result<()> {
    if !direct.is_omitted() {
        ensure!(
            nested.is_omitted() || *nested == direct,
            "conflicting prompt model choices"
        );
        *nested = direct;
    }
    Ok(())
}
