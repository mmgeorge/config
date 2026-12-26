//! Own one Copilot thread from its open request until its native session is retired.

use super::callbacks::CallbackRouter;
use super::turn::ActiveTurn;
use crate::client::CopilotClient;
use crate::terminal::Terminals;
use crate::thread::{CopilotThread, Withdrawal};
use crate::thread_open::{self, ThreadOpenOptions};
use crate::turn::TurnLedger;
use forge_provider_api::events::ProviderEventSink;
use forge_provider_api::session::{BindingId, SessionRequest};
use forge_provider_api::{
    CompactionResult, FailureDisposition, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase, ProviderSessionId, SessionHistory, ThreadId,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::running_operation;
use forge_provider_runtime::settlement::Settlements;
use forge_provider_runtime::thread_name::ThreadName;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

/// Own every resource of one Forge thread.
///
/// The provider registers a binding before the native open, so a close can always find the
/// session of an open that failed or lost its client.
pub(super) struct CopilotBinding {
    pub(super) id: BindingId,
    pub(super) owner: ThreadId,
    pub(super) sink: ProviderEventSink,
    pub(super) name: Arc<ThreadName>,
    /// Callback routing for the active turn, and the binding's shell helper.
    pub(super) callbacks: Arc<CallbackRouter>,
    pub(super) reported_event_types: crate::events::decoder::ReportedEventTypes,
    /// The applied request, whose resource lease lasts as long as the binding.
    pub(super) request: Mutex<SessionRequest>,
    /// The native session, or `None` before it starts and while a refresh replaces it.
    thread: Mutex<Option<Arc<CopilotThread>>>,
    /// Whether the open finished and handed the binding to the host.
    pub(super) opened: AtomicBool,
    /// Whether native history may hold input that a replacement session must resume.
    pub(super) resumable: AtomicBool,
    /// Whether opening cut an unfinished tail from the native history.
    pub(super) repaired: AtomicBool,
    pub(super) terminals: Arc<Terminals>,
    pub(super) turn: Arc<TurnLedger>,
    pub(super) active: Mutex<Option<Arc<ActiveTurn>>>,
    pub(super) settlements: Settlements,
    /// Serialize prompts, interrupts, and changes to the native session.
    pub(super) admission: tokio::sync::Mutex<()>,
    closing: AtomicBool,
    pub(super) retirement: tokio::sync::Mutex<Retirement>,
    pub(super) history_cleanup: crate::history_cleanup::HistoryCleanup,
}

/// Phases of a close that a retry must not repeat.
#[derive(Default)]
pub(super) struct Retirement {
    pub(super) terminals_stopped: bool,
    pub(super) detached: bool,
    pub(super) complete: bool,
}

impl CopilotBinding {
    /// Create a binding whose native session has not started.
    pub(super) fn new(
        id: BindingId,
        request: SessionRequest,
        sink: ProviderEventSink,
        callbacks: Arc<CallbackRouter>,
    ) -> Arc<Self> {
        let owner = request.thread_id.clone();
        let publisher = callbacks.shell().map(|shell| shell.publisher());
        Arc::new(Self {
            id,
            terminals: Terminals::new(owner.clone(), sink.clone(), publisher),
            owner,
            sink,
            name: ThreadName::new(),
            callbacks,
            reported_event_types: Default::default(),
            request: Mutex::new(request),
            thread: Mutex::new(None),
            opened: AtomicBool::new(false),
            resumable: AtomicBool::new(false),
            repaired: AtomicBool::new(false),
            turn: Default::default(),
            active: Mutex::new(None),
            settlements: Default::default(),
            admission: Default::default(),
            closing: AtomicBool::new(false),
            retirement: Default::default(),
            history_cleanup: Default::default(),
        })
    }

    /// Start or resume the native session and configure it before any prompt.
    ///
    /// A failure leaves a started session in the binding for [`Self::detach`].
    pub(super) async fn attach(
        &self,
        client: &CopilotClient,
        request: &SessionRequest,
        reasoning_effort: Option<String>,
        resume: Option<String>,
    ) -> Result<Arc<CopilotThread>, ProviderError> {
        self.resumable.store(resume.is_some(), Ordering::Release);
        let options =
            super::profile::options(request, self.callbacks.clone(), reasoning_effort, resume);
        let thread = thread_open::open(client, &options, self.owner.as_str()).await?;
        let thread = Arc::new(thread);
        *self.thread.lock_unpoisoned() = Some(thread.clone());
        self.configure(&thread, &options).await?;
        thread.events.bind(self.sink.activity_writer()).await?;
        self.callbacks.register_mcp_tools(&thread).await;
        self.terminals.attach(&thread).await;
        Ok(thread)
    }

    /// Apply the settings that Copilot accepts only on a live session.
    async fn configure(
        &self,
        thread: &CopilotThread,
        options: &ThreadOpenOptions,
    ) -> Result<(), ProviderError> {
        let isolated = options.isolated_text;
        let resources = &options.resources;
        thread_open::apply_settings(thread, options).await?;
        if isolated {
            thread_open::confirm_isolated_instructions(thread).await?;
        }
        // Repair every resume of retained native history, including a replacement session after
        // an access change: a prompt the host interrupted before Copilot answered it stays the
        // history's last request, and the next prompt's turn would carry it out.
        if options.native_session_id.is_some() && crate::history_repair::repair(thread).await? {
            self.repaired.store(true, Ordering::Release);
        }
        if !isolated && !resources.skill_overrides.is_empty() {
            thread.reconcile_skills(&resources.skill_overrides).await?;
        }
        if isolated || !resources.mcp_overrides.is_empty() {
            crate::mcp::apply_overrides(thread, &resources.mcp_overrides, isolated)
                .await
                .map_err(|error| {
                    error.into_provider().unwrap_or_else(|error| {
                        crate::error::contextual_failure(
                            ProviderOperation::ThreadOpen,
                            ProviderErrorKind::Runtime,
                            error,
                        )
                    })
                })?;
        }
        Ok(())
    }

    /// Stop the session's readers and detach it from the SDK, keeping it for a retry on failure.
    pub(super) async fn detach(&self) -> Result<(), ProviderError> {
        self.terminals.detach().await;
        match self.current_thread() {
            Some(thread) => thread.disconnect().await,
            None => Ok(()),
        }
    }

    /// Forget a detached session before a refresh starts its replacement.
    pub(super) fn clear_thread(&self) {
        self.thread.lock_unpoisoned().take();
    }

    /// Get the native session, whether or not the binding finished opening.
    pub(super) fn current_thread(&self) -> Option<Arc<CopilotThread>> {
        self.thread.lock_unpoisoned().clone()
    }

    /// Get the native session an operation needs.
    pub(super) fn thread(
        &self,
        operation: ProviderOperation,
    ) -> Result<Arc<CopilotThread>, ProviderError> {
        self.current_thread()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))
    }

    /// Get the project directory. The SDK session's own workspace is its state directory.
    pub(super) fn workspace(&self) -> String {
        self.request.lock_unpoisoned().workspace.clone()
    }

    /// Get the durable native history, or `None` for a temporary one.
    pub(super) fn provider_session_id(
        &self,
        operation: ProviderOperation,
    ) -> Result<Option<ProviderSessionId>, ProviderError> {
        let temporary = matches!(
            self.request.lock_unpoisoned().history,
            SessionHistory::Temporary
        );
        if temporary {
            return Ok(None);
        }
        ProviderSessionId::try_from(self.thread(operation)?.native_session_id())
            .map(Some)
            .map_err(|_| failure(operation, ProviderErrorKind::Protocol))
    }

    /// Check whether this binding uses the given native history, even before it finishes opening.
    pub(super) fn uses_history(&self, history: &ProviderSessionId) -> bool {
        self.request.lock_unpoisoned().history.resume_id() == Some(history)
            || self
                .current_thread()
                .is_some_and(|thread| thread.native_session_id() == history.as_str())
    }

    /// Permanently reject new work and callbacks.
    pub(super) fn fence(&self) {
        self.closing.store(true, Ordering::Release);
        self.callbacks.close_admission();
    }

    /// Reject work on a closing binding or after a configuration left its state unknown.
    pub(super) fn require_open(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if !self.closing.load(Ordering::Acquire) {
            return Ok(());
        }
        let disposition = match operation {
            ProviderOperation::TurnStart | ProviderOperation::TurnSteer => {
                FailureDisposition::Invalidated
            }
            _ => FailureDisposition::Unchanged,
        };
        Err(
            ProviderOperationError::new(operation, ProviderErrorKind::BindingClosed)
                .at_phase(ProviderPhase::Admission, disposition)
                .into(),
        )
    }

    /// Reject work that cannot run beside a native turn.
    pub(super) fn require_idle(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if self.active.lock_unpoisoned().is_some() {
            return Err(failure(operation, ProviderErrorKind::ExecutionActive));
        }
        Ok(())
    }

    /// Fence the binding at once if the current operation is interrupted after a change.
    pub(super) fn fence_on_interrupt(self: &Arc<Self>) {
        let binding = Arc::downgrade(self);
        running_operation::set_fence(move || {
            if let Some(binding) = binding.upgrade() {
                binding.fence();
            }
        });
    }

    /// Compact native history under the host's operation ID. The caller holds admission.
    pub(super) async fn compact(&self, id: String) -> Result<CompactionResult, ProviderError> {
        let thread = self.thread(ProviderOperation::ThreadCompact)?;
        let compactions = &thread.events.compactions;
        compactions.lock_unpoisoned().register(id.clone());
        let result = thread.compact(id.clone(), &self.owner).await;
        // The intake can read the CLI's notifications after its answer arrives, so only an
        // unanswered request gives its identity up.
        if result.is_err() {
            compactions.lock_unpoisoned().release_unanswered(&id);
        }
        Ok(CompactionResult {
            compaction: result?,
            watermark: self.sink.watermark(),
        })
    }

    /// Stop the native turn and wait until its reader ends, without waiting for callbacks.
    pub(super) async fn interrupt(&self) -> Result<(), ProviderError> {
        if let Some(shell) = self.callbacks.shell() {
            shell.cancel_waits();
        }
        self.turn
            .request_stop()
            .map_err(|_| failure(ProviderOperation::TurnInterrupt, ProviderErrorKind::Runtime))?;
        if !self.turn.is_active() {
            return Ok(());
        }
        let thread = self.thread(ProviderOperation::TurnInterrupt)?;
        // Bound native settlement, not host callbacks: an abort receipt alone proves no terminal state.
        tokio::time::timeout(Duration::from_secs(10), self.abort_turn(&thread))
            .await
            .unwrap_or_else(|error| {
                Err(ProviderError::from(
                    ProviderOperationError::new(
                        ProviderOperation::TurnInterrupt,
                        ProviderErrorKind::Timeout,
                    )
                    .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated),
                )
                .with_source(error))
            })
    }

    /// Withdraw unread steers, then abort the turn once Copilot has started it.
    ///
    /// Stop and writer admission share the ledger's lock: every admitted send precedes the abort,
    /// and the ledger rejects sends attempted after the stop.
    async fn abort_turn(&self, thread: &CopilotThread) -> Result<(), ProviderError> {
        /// Bound how long a stop waits for Copilot to start a turn it accepted.
        ///
        /// Copilot usually starts an accepted message within a few hundred milliseconds; a start
        /// held back longer, as by a slow MCP load, is aborted while still queued.
        const NATIVE_START_GRACE: Duration = Duration::from_secs(2);
        running_operation::wait(self.turn.finish_pending_sends())
            .await
            .unwrap_or_else(Err)?;
        let mut awaiting_start = Vec::new();
        for (message, prompt) in self.turn.queued_steers() {
            if let Some(prompt) = prompt {
                match thread.withdraw_unanswered(message.clone(), prompt).await? {
                    Withdrawal::Removed | Withdrawal::Interrupted => continue,
                    Withdrawal::Refused => {}
                }
            }
            awaiting_start.push(message);
        }
        for message in awaiting_start {
            self.turn.wait_steer_start(&message).await;
        }
        // An abort before Copilot starts the accepted input's turn does not prevent that turn, so
        // the abort waits for the start. A turn that has not started within the grace is aborted
        // anyway, as Copilot then discards input it still queues.
        let _ = tokio::time::timeout(NATIVE_START_GRACE, self.turn.wait_native_start()).await;
        if self.turn.is_active() {
            running_operation::wait(thread.abort())
                .await
                .unwrap_or_else(Err)?;
        }
        self.turn.wait_inactive().await;
        Ok(())
    }
}
