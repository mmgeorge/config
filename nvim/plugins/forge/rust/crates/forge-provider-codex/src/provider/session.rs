//! Keep native identities and execution ownership bound to the correct session.

use super::CodexProvider;
use super::history::NativeHistory;
use crate::error::failure;
use crate::events::normalization::CodexNormalization;
use crate::resources::CodexResources;
use crate::runtime::CodexRuntime;
use crate::transport::protocol::NativeMessage;
use crate::transport::rpc::{NativeRpc, RpcHandle};
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::events::{ProviderEventSink, ProviderEventStream};
use forge_provider_api::session::{BindingId, SessionBinding};
use forge_provider_api::{ProviderError, ProviderOperationError};
use forge_provider_runtime::error::{LockUnpoisoned, now_ms};
use forge_provider_runtime::settlement::{Settlement, Settlements};
use serde::Deserialize;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU8, Ordering};
use tokio::sync::{Mutex, mpsc, watch};

impl CodexProvider {
    pub(super) async fn binding(&self, id: &BindingId) -> Result<Arc<CodexBinding>, ProviderError> {
        if let Some(binding) = self.bindings.lock_unpoisoned().get(id).cloned() {
            return Ok(binding);
        }
        let kind = if self.closed_bindings.lock().await.contains(id) {
            ProviderErrorKind::BindingClosed
        } else {
            ProviderErrorKind::SessionMissing
        };
        Err(failure(ProviderOperation::TurnStart, kind))
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ThreadReply {
    pub(super) thread: NativeIdentity,
    pub(super) model_provider: Option<String>,
    pub(super) model: Option<String>,
    pub(super) instruction_sources: Option<Vec<String>>,
}

#[derive(Deserialize)]
pub(super) struct NativeIdentity {
    pub(super) id: String,
}

#[derive(Deserialize)]
pub(super) struct TurnReply {
    pub(super) turn: NativeIdentity,
}

pub(super) fn native_model_confirmation(
    snapshot: &ThreadReply,
) -> Result<Option<forge_provider_api::ResolvedModel>, ProviderError> {
    resolve_native_model(snapshot.model.as_deref(), ProviderOperation::ThreadOpen)
}

pub(super) fn resolve_native_model(
    model: Option<&str>,
    operation: ProviderOperation,
) -> Result<Option<forge_provider_api::ResolvedModel>, ProviderError> {
    model
        .map(|model| {
            Ok(forge_provider_api::ResolvedModel {
                model_id: forge_provider_api::ModelId::new(model).map_err(|source| {
                    failure(operation, ProviderErrorKind::Protocol).with_source(source)
                })?,
                confirmed_at_ms: now_ms(),
            })
        })
        .transpose()
}

pub(super) struct ActiveInvocation {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) native_turn_id: String,
    pub(super) turn_updates: watch::Sender<Option<String>>,
    pub(super) cancel: mpsc::UnboundedSender<()>,
    pub(super) task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
    pub(super) cleanup_errors: Arc<Mutex<Vec<ProviderError>>>,
}

impl ActiveInvocation {
    /// Get whether the native turn ended or its reader stopped, so only collection remains.
    pub(super) fn has_ended(&self) -> bool {
        self.turn_updates.borrow().is_none()
            || self.task.as_ref().is_some_and(|task| task.is_finished())
    }
}

pub(super) struct AdmittingInput {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) operation_id: String,
    pub(super) native_may_exist: AtomicBool,
    pub(super) cancel: AtomicBool,
    pub(super) done: watch::Sender<bool>,
}

pub(super) struct BackgroundReader {
    pub(super) cancel: mpsc::UnboundedSender<()>,
    pub(super) task: forge_provider_runtime::retained_task::RetainedTask,
}

/// How far a binding's authority is revoked. Each step keeps the effects of the steps before it.
#[derive(Clone, Copy)]
#[repr(u8)]
pub(super) enum Revocation {
    /// An unresolved native change lets the binding admit no further work.
    Fenced = 1,
    /// Close owns the binding and collects its native resources.
    Closing,
    /// The provider process was terminated under the binding.
    Forced,
}

pub(super) struct CodexBinding {
    pub(super) interactive: bool,
    pub(super) native_agents: AtomicBool,
    pub(super) child_threads: Mutex<super::children::ChildThreads>,
    pub(super) binding: SessionBinding,
    pub(super) history: std::sync::Mutex<NativeHistory>,
    pub(super) native_tools: Vec<forge_provider_api::host_tools::ToolDefinition>,
    pub(super) opened_by: forge_provider_api::OperationId,
    pub(super) owner: forge_provider_api::ThreadId,
    pub(super) workspace: String,
    pub(super) native_confirmation: Mutex<Option<forge_provider_api::ResolvedModel>>,
    pub(super) native_model_provider: Mutex<Option<String>>,
    pub(super) runtime: Arc<CodexRuntime>,
    pub(super) rpc: RpcHandle,
    pub(super) sink: ProviderEventSink,
    pub(super) stream: Mutex<Option<ProviderEventStream>>,
    pub(super) normalization: Mutex<CodexNormalization>,
    pub(super) pending_messages: Mutex<std::collections::VecDeque<NativeMessage>>,
    pub(super) mcp_calls: Mutex<crate::transport::protocol::McpCalls>,
    pub(super) resources: Mutex<CodexResources>,
    pub(super) _lease: Option<Arc<dyn forge_provider_api::session::ResourceLease>>,
    pub(super) system_instructions: String,
    pub(super) approval_context: crate::tools::approval::ApprovalContext,
    pub(super) active: Mutex<Option<ActiveInvocation>>,
    pub(super) admitting: Mutex<Option<Arc<AdmittingInput>>>,
    pub(super) background_reader: Mutex<Option<BackgroundReader>>,
    pub(super) terminal_monitor: Mutex<Option<tokio::task::JoinHandle<()>>>,
    /// A fresh thread holds its latest title until the first turn ends.
    pub(super) pending_name: std::sync::Mutex<Option<String>>,
    pub(super) developer_messages: Mutex<crate::developer_messages::DeveloperMessages>,
    pub(super) admission: Mutex<()>,
    /// The furthest `Revocation` this binding reached, or zero while it admits work.
    pub(super) revocation: AtomicU8,
    pub(super) provider_closed: Arc<AtomicBool>,
    pub(super) isolated: bool,
    pub(super) configuration: Mutex<forge_provider_api::SessionConfiguration>,
    pub(super) capabilities: forge_provider_api::capability::CapabilityManifest,
    /// Results of this binding's turns.
    pub(super) settlements: Settlements,
    /// The newest turn, which close joins. A failed turn admits no successor.
    pub(super) last_settlement: Mutex<Option<Arc<Settlement>>>,
    pub(super) close_failure: Mutex<Option<ProviderError>>,
    pub(super) close_lock: Mutex<()>,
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

    /// Preserve the exact reason new input cannot use a revoked generation.
    pub(super) fn check_input_admission(
        &self,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        let kind =
            if self.provider_closed.load(Ordering::Acquire) || self.reached(Revocation::Closing) {
                Some(ProviderErrorKind::BindingClosed)
            } else if self.reached(Revocation::Fenced) {
                Some(ProviderErrorKind::BindingInvalidated)
            } else {
                None
            };
        match kind {
            Some(kind) => Err(ProviderOperationError::new(operation, kind)
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                )
                .into()),
            None => Ok(()),
        }
    }

    /// Raise the revocation to `step`, leaving a binding that is already past it unchanged.
    pub(super) fn revoke(&self, step: Revocation) {
        self.revocation.fetch_max(step as u8, Ordering::AcqRel);
    }

    /// Get whether the binding was revoked at least as far as `step`.
    pub(super) fn reached(&self, step: Revocation) -> bool {
        self.revocation.load(Ordering::Acquire) >= step as u8
    }

    /// Reject admission after permanent close revocation or unresolved native mutation.
    pub(super) fn is_fenced(&self) -> bool {
        self.provider_closed.load(Ordering::Acquire) || self.reached(Revocation::Fenced)
    }
}
