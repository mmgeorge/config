//! Copy native history from the live session or an owned checkpoint.

use super::ClaudeProvider;
use super::configure::{effort_level, mcp_servers, validate_configuration};
use super::history::reconcile_stopped_input;
use super::interrupt::withdraw_unanswered_request;
use crate::process::SessionStart;
use crate::recovery::RepairJournal;
use crate::session::ClaudeSessionState;
use crate::transport::conversation::{ClaudeConversation, ConversationOptions};
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure, with_cleanup};
use std::sync::Arc;

impl ClaudeProvider {
    pub(super) async fn fork_thread(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let provider = self.clone();
        let payload = request.clone();
        let worker_context = context.clone();
        self.operations
            .fork
            .observe(
                context,
                ProviderOperation::ThreadFork,
                payload,
                async move { provider.fork_session(worker_context, request).await },
                without_cleanup(
                    ProviderOperation::ThreadFork,
                    ProviderPhase::Observation,
                    FailureDisposition::Uncertain,
                ),
            )
            .await
    }

    /// Reconcile a checkpoint fork's source before the fork helper can read its history.
    async fn repair_fork_source(
        &self,
        source: &str,
        journal: &RepairJournal,
        options: &ConversationOptions,
    ) -> Result<(), ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::ThreadFork;
        let live = self
            .bindings
            .lock_unpoisoned()
            .values()
            .find(|binding| binding.conversation.id() == source)
            .cloned();
        if let Some(live) = live {
            let _operation = live.operation.lock().await;
            live.require_idle(OPERATION).await?;
            return reconcile_stopped_input(&live.conversation, journal, OPERATION).await;
        }
        let cleanup = self.cleanup.scope();
        let result = async {
            let conversation = ClaudeConversation::open(
                self.launcher.clone(),
                Arc::new(ClaudeSessionState::new(self.admission.clone())),
                source.to_owned(),
                SessionStart::Resume {
                    session_id: source.to_owned(),
                    resume_at: None,
                    drops_turn: None,
                },
                options.clone(),
                self.unstarted_sessions.clone(),
                &cleanup,
            )
            .await?;
            reconcile_stopped_input(&conversation, journal, OPERATION).await
        }
        .await;
        match (result, cleanup.shutdown().await) {
            (Ok(()), result) | (result, Ok(())) => result,
            (Err(error), Err(cleanup)) => Err(with_cleanup(error, vec![cleanup])),
        }
    }

    /// Copy native history into a separately owned session id.
    async fn fork_session(
        &self,
        context: OperationContext,
        request: forge_provider_api::session::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadFork)?;
        validate_configuration(
            &request.target.configuration.model,
            &request.target.configuration.access,
        )?;
        let mcp = mcp_servers(
            ProviderOperation::ThreadFork,
            &request.target.configuration.resources.mcp,
        )?;
        let checkpoint_source = match &request.source {
            forge_provider_api::ForkSource::BindingCheckpoint {
                binding,
                provider_session_id,
                checkpoint,
            } => Some((
                self.binding(binding, ProviderOperation::ThreadFork)?,
                provider_session_id,
                checkpoint,
            )),
            forge_provider_api::ForkSource::Binding(_)
            | forge_provider_api::ForkSource::Checkpoint { .. } => None,
        };
        let checkpoint_admission = if let Some((source, history, checkpoint)) = &checkpoint_source {
            if request.target.thread_id == source.owner {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::WrongInvocation,
                ));
            }
            let operation = source.operation.lock().await;
            if !source
                .contains_history_checkpoint(
                    &context,
                    history,
                    checkpoint,
                    ProviderOperation::ThreadFork,
                )
                .await?
            {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::Rejected,
                ));
            }
            Some(operation)
        } else {
            None
        };
        let cleanup = self.cleanup.scope();
        let profile = crate::profile::create(
            &self.runtime_root,
            &cleanup,
            &request.target.configuration.resources,
            ProviderOperation::ThreadFork,
        )?;
        let options = ConversationOptions {
            process_owner: None,
            workspace: request.target.workspace.clone(),
            system_instructions: request.target.system_instructions.clone(),
            mcp_servers: mcp,
            mcp_directory: profile.as_ref().map(|profile| profile.path().to_owned()),
            resources: crate::process::ResourceSettings::new(
                &request.target.configuration.resources,
            ),
            model: request.target.configuration.model.model.clone(),
            effort: effort_level(&request.target.configuration.model.reasoning),
            planning: false,
        };
        let target_id = uuid::Uuid::new_v4().to_string();
        let result = match &request.source {
            forge_provider_api::ForkSource::Binding(binding) => {
                let session = self.binding(binding, ProviderOperation::ThreadFork)?;
                session
                    .state
                    .ensure_admission(ProviderOperation::ThreadFork)?;
                if request.target.thread_id == session.owner {
                    return Err(failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                let _operation = session.operation.lock().await;
                session.sink.check()?;
                context.check_admission(ProviderOperation::ThreadFork)?;
                session
                    .state
                    .ensure_admission(ProviderOperation::ThreadFork)?;
                if !session.has_active_prompt() && !session.state.has_active_work().await {
                    withdraw_unanswered_request(&session, ProviderOperation::ThreadFork).await?;
                }
                let fork_point = match session.fork_point.lock_unpoisoned().as_ref() {
                    Some(super::HistoryTip::Rewound(checkpoint)) => Some(checkpoint.clone()),
                    Some(super::HistoryTip::Latest(_)) | None => None,
                };
                session
                    .conversation
                    .fork(&target_id, fork_point, options, &cleanup)
                    .await
            }
            forge_provider_api::ForkSource::BindingCheckpoint { checkpoint, .. } => {
                let (source, _, _) = checkpoint_source
                    .as_ref()
                    .expect("a binding checkpoint has a validated source");
                source
                    .conversation
                    .fork(
                        &target_id,
                        Some(checkpoint.as_str().to_owned()),
                        options,
                        &cleanup,
                    )
                    .await
            }
            forge_provider_api::ForkSource::Checkpoint {
                provider_session_id,
                checkpoint,
            } => {
                if let Some(journal) = self.repair_journal(provider_session_id.as_str())
                    && journal
                        .load()
                        .map_err(|error| {
                            crate::recovery::failure(ProviderOperation::ThreadFork, error)
                        })?
                        .is_some()
                {
                    let _history = self.history_admission.lock().await;
                    self.repair_fork_source(provider_session_id.as_str(), &journal, &options)
                        .await?;
                }
                crate::transport::conversation::fork_session(
                    &*self.launcher,
                    &self.unstarted_sessions,
                    provider_session_id.as_str(),
                    &target_id,
                    Some(checkpoint.as_str().to_owned()),
                    options,
                    &cleanup,
                )
                .await
            }
        };
        drop(checkpoint_admission);
        let collected = cleanup.shutdown().await;
        let result = match (result, collected) {
            (Ok(()), Ok(())) => Ok(()),
            (Err(error), Ok(())) => Err(error),
            (Ok(()), Err(collection)) => Err(collection),
            (Err(error), Err(collection)) => Err(with_cleanup(error, vec![collection])),
        };
        result.map_err(|error| {
            operation_failure(
                ProviderOperation::ThreadFork,
                &error,
                ProviderPhase::Observation,
                FailureDisposition::Uncertain,
            )
        })?;
        let id = target_id.try_into().map_err(|error| {
            failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol).with_source(error)
        })?;
        Ok(forge_provider_api::ProviderForkResult::unprofiled(id))
    }
}
