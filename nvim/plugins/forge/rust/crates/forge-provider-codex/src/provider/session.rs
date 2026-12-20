//! Keep native identities and execution ownership bound to the correct session.

use super::CodexProvider;
use super::history::{NativeHistory, ThreadHistory};
use super::turn::{CollectedInvocation, NativeTurnId};
use crate::error::failure;
use crate::events::normalization::CodexNormalization;
use crate::resources::CodexResources;
use crate::runtime::CodexRuntime;
use crate::transport::protocol::NativeMessage;
use crate::transport::requests;
use crate::transport::rpc::{NativeRpc, RpcHandle};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events::{ProviderEventSink, ProviderEventStream};
use forge_provider_api::session::{BindingId, ModelSelection, PromptRequest, SessionBinding};
use forge_provider_api::{ProviderError, ProviderFailure};
use forge_provider_runtime::error::{LockUnpoisoned, now_ms};
use serde::Deserialize;
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::{Mutex, mpsc, watch};

impl CodexProvider {
    pub(super) async fn binding(&self, id: &BindingId) -> Result<Arc<CodexBinding>, ProviderError> {
        if let Some(binding) = self.bindings.lock_unpoisoned().get(id).cloned() {
            return Ok(binding);
        }
        let kind = if self.closed_bindings.lock().await.contains(id) {
            ProviderFailureKind::BindingClosed
        } else {
            ProviderFailureKind::SessionMissing
        };
        Err(failure(ProviderOperation::TurnStart, kind))
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ThreadReply {
    pub(super) thread: Option<NativeIdentity>,
    pub(super) thread_id: Option<String>,
    #[serde(rename = "thread_id")]
    pub(super) legacy_id: Option<String>,
    pub(super) model_provider: Option<String>,
    #[serde(default, deserialize_with = "reported_model")]
    pub(super) model: Option<Option<String>>,
    pub(super) instruction_sources: Option<Vec<String>>,
}

#[derive(Deserialize)]
pub(super) struct NativeIdentity {
    pub(super) id: Option<String>,
    #[serde(default, deserialize_with = "reported_model")]
    pub(super) model: Option<Option<String>>,
}

// An explicit null overrides any model reported at the other level.
fn reported_model<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<Option<String>>, D::Error> {
    Option::<String>::deserialize(input).map(Some)
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct TurnReply {
    pub(super) turn_id: Option<String>,
    pub(super) turn: Option<TurnReplyIdentity>,
    #[serde(default)]
    pub(super) model: TurnReplyModel,
}

/// Keep the acknowledged turn ID independent of optional model metadata.
#[derive(Deserialize)]
pub(super) struct TurnReplyIdentity {
    pub(super) id: Option<String>,
    #[serde(default)]
    pub(super) model: TurnReplyModel,
}

/// Distinguish an explicit null from a missing or invalid model observation.
#[derive(Default, Deserialize)]
#[serde(untagged)]
pub(super) enum TurnReplyModel {
    #[default]
    #[serde(skip)]
    Absent,
    Null,
    Model(String),
    Invalid(serde::de::IgnoredAny),
}

pub(super) fn native_model_confirmation(
    snapshot: &ThreadReply,
) -> Result<Option<forge_provider_api::ResolvedModel>, ProviderError> {
    resolve_native_model(
        snapshot
            .model
            .as_ref()
            .or_else(|| snapshot.thread.as_ref()?.model.as_ref())
            .and_then(Option::as_deref),
        ProviderOperation::ThreadOpen,
    )
}

pub(super) fn resolve_native_model(
    model: Option<&str>,
    operation: ProviderOperation,
) -> Result<Option<forge_provider_api::ResolvedModel>, ProviderError> {
    model
        .map(|model| {
            Ok(forge_provider_api::ResolvedModel {
                model_id: forge_provider_api::ModelId::new(model).map_err(|source| {
                    failure(operation, ProviderFailureKind::Protocol).with_source(source)
                })?,
                observed_at_ms: now_ms(),
            })
        })
        .transpose()
}

pub(super) struct ActiveExecution {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) native_turn_id: String,
    pub(super) turn_updates: watch::Sender<Option<String>>,
    pub(super) submissions: Arc<Mutex<Vec<forge_provider_api::CoveredInput>>>,
    pub(super) request: Arc<PromptRequest>,
    pub(super) cancel: mpsc::UnboundedSender<()>,
    pub(super) task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
    pub(super) cleanup_errors: Arc<Mutex<Vec<ProviderError>>>,
}

pub(super) struct AdmittingInput {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) operation_id: String,
    pub(super) native_may_exist: AtomicBool,
    pub(super) cancel: AtomicBool,
    pub(super) done: watch::Sender<bool>,
}

pub(super) struct RollbackAuthorization {
    pub(super) thread_id: String,
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) turn_id: NativeTurnId,
    pub(super) submission_id: forge_provider_api::SubmissionId,
    pub(super) attempt_id: forge_provider_api::DeliveryAttemptId,
}

pub(super) struct BackgroundReader {
    pub(super) cancel: mpsc::UnboundedSender<()>,
    pub(super) task: forge_provider_runtime::retained_task::RetainedTask,
}

pub(super) struct CodexBinding {
    pub(super) interactive: bool,
    pub(super) native_agents: AtomicBool,
    pub(super) child_threads: Mutex<super::children::ChildThreads>,
    pub(super) binding: SessionBinding,
    pub(super) history: std::sync::Mutex<NativeHistory>,
    pub(super) native_tools: Vec<forge_provider_api::control::ControlToolDefinition>,
    pub(super) opened_by: forge_provider_api::OperationId,
    pub(super) owner: forge_provider_api::ThreadId,
    pub(super) workspace: String,
    pub(super) model: Mutex<ModelSelection>,
    pub(super) native_confirmation: Mutex<Option<forge_provider_api::ResolvedModel>>,
    pub(super) native_model_provider: Mutex<Option<String>>,
    pub(super) runtime: Mutex<Arc<CodexRuntime>>,
    pub(super) rpc: RpcHandle,
    pub(super) sink: ProviderEventSink,
    pub(super) stream: Mutex<Option<ProviderEventStream>>,
    pub(super) normalization: Mutex<CodexNormalization>,
    pub(super) pending_messages: Mutex<std::collections::VecDeque<NativeMessage>>,
    pub(super) mcp_context: Mutex<crate::transport::protocol::McpContext>,
    pub(super) resources: Mutex<CodexResources>,
    pub(super) _lease: Option<Arc<dyn forge_provider_api::session::ResourceLease>>,
    pub(super) system_instructions: String,
    pub(super) access: Mutex<forge_provider_api::access::AccessPolicy>,
    pub(super) approval: Mutex<forge_provider_api::approval::ApprovalMode>,
    pub(super) approval_context: crate::tools::approval::ApprovalContext,
    pub(super) active: Mutex<Option<ActiveExecution>>,
    pub(super) admitting: Mutex<Option<Arc<AdmittingInput>>>,
    pub(super) background_reader: Mutex<Option<BackgroundReader>>,
    pub(super) terminal_observer: Mutex<Option<tokio::task::JoinHandle<()>>>,
    /// A fresh thread holds its latest title until the first turn ends.
    pub(super) pending_name: std::sync::Mutex<Option<String>>,
    pub(super) rollback: Mutex<Option<RollbackAuthorization>>,
    pub(super) turn_context: Mutex<crate::turn_context::TurnContextDelivery>,
    pub(super) admission: Mutex<()>,
    pub(super) observations: Arc<tokio::sync::RwLock<bool>>,
    pub(super) fenced: AtomicBool,
    pub(super) invalidated: AtomicBool,
    pub(super) closing: AtomicBool,
    pub(super) forced: AtomicBool,
    pub(super) provider_closed: Arc<AtomicBool>,
    pub(super) isolated: bool,
    /// Retained Background generation, which must run no native tool that changes anything.
    pub(super) background: bool,
    pub(super) configuration: Mutex<forge_provider_api::SessionConfiguration>,
    pub(super) capabilities: forge_provider_api::capability::CapabilityManifest,
    pub(super) settlements: Mutex<
        HashMap<forge_provider_api::InvocationScope, Result<CollectedInvocation, ProviderError>>,
    >,
    pub(super) native_results:
        Mutex<HashMap<forge_provider_api::InvocationScope, forge_provider_api::TurnResult>>,
    pub(super) close_failure: Mutex<Option<ProviderError>>,
    pub(super) close_lock: Mutex<()>,
    pub(super) settlement_lock: Mutex<()>,
    pub(super) retired_rpcs: Mutex<Vec<Arc<NativeRpc>>>,
}

impl CodexBinding {
    /// Flush the latest title before admitting direct renames on this thread.
    pub(super) fn finish_first_turn(&self) {
        let mut pending = self.pending_name.lock_unpoisoned();
        if let Some(name) = pending.take() {
            self.rpc.rename(self.history_id().as_str(), &name);
        }
    }

    /// Read current native history independently of the stable public binding generation.
    pub(super) fn history_id(&self) -> forge_provider_api::ProviderSessionId {
        self.history.lock_unpoisoned().id().clone()
    }

    /// Verify membership without substituting a different native history or changing its contents.
    pub(super) async fn contains_history_checkpoint(
        &self,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
        operation: ProviderOperation,
    ) -> Result<bool, ProviderError> {
        if &self.history_id() != history {
            return Ok(false);
        }
        let reply = self
            .rpc
            .lock()
            .await
            .request::<ThreadHistory>(
                "thread/read",
                requests::ReadThread {
                    thread_id: history.as_str(),
                    include_turns: true,
                },
                operation,
            )
            .await?;
        Ok(reply.is_ok_and(|read| {
            read.thread.id.as_deref() == Some(history.as_str())
                && read
                    .thread
                    .turns
                    .iter()
                    .any(|turn| turn.id.as_deref() == Some(checkpoint.as_str()))
        }))
    }

    /// Preserve the exact reason new input cannot use a revoked generation.
    pub(super) fn check_input_admission(
        &self,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        let kind = if self.provider_closed.load(Ordering::Acquire)
            || self.closing.load(Ordering::Acquire)
        {
            Some(ProviderFailureKind::BindingClosed)
        } else if self.invalidated.load(Ordering::Acquire) || self.fenced.load(Ordering::Acquire) {
            Some(ProviderFailureKind::BindingInvalidated)
        } else {
            None
        };
        match kind {
            Some(kind) => Err(ProviderFailure::new(operation, kind)
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                )
                .into()),
            None => Ok(()),
        }
    }
    /// Reject admission after permanent close revocation or unresolved native mutation.
    pub(super) fn is_fenced(&self) -> bool {
        self.provider_closed.load(Ordering::Acquire)
            || self.closing.load(Ordering::Acquire)
            || self.invalidated.load(Ordering::Acquire)
            || self.fenced.load(Ordering::Acquire)
    }
}
