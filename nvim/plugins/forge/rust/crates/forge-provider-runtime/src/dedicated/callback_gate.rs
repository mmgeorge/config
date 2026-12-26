//! Decide whether a binding admits native work and which invocation owns its callbacks.

use forge_provider_api::{
    FailureDisposition, InvocationScope, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase,
};
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use tokio::sync::{Mutex, RwLock, RwLockReadGuard};
use tokio_util::sync::CancellationToken;

/// Callback routing that an adapter installs for one invocation.
pub trait InvocationCallbacks: Send + Sync + 'static {
    /// Get the invocation that owns these callbacks.
    fn scope(&self) -> &InvocationScope;
    /// Cancel running callbacks and drop their host authority.
    fn revoke(&mut self);
}

/// Admission and callback ownership of one binding.
pub struct CallbackGate<Callbacks> {
    /// Callbacks of the running invocation.
    pub active: RwLock<Option<Callbacks>>,
    /// Callbacks of the last settled invocation, which still routes late events.
    pub retained: RwLock<Option<Callbacks>>,
    admission: AtomicBool,
    provider_admission: Arc<AtomicBool>,
    revocation: CancellationToken,
    collected: AtomicBool,
    first_failure: Mutex<Option<ProviderError>>,
    running: RwLock<()>,
}

impl<Callbacks: InvocationCallbacks> CallbackGate<Callbacks> {
    /// Create an open gate that also closes when `provider_admission` does.
    pub fn new(provider_admission: Arc<AtomicBool>) -> Self {
        Self {
            active: RwLock::new(None),
            retained: RwLock::new(None),
            admission: AtomicBool::new(true),
            provider_admission,
            revocation: CancellationToken::new(),
            collected: AtomicBool::new(false),
            first_failure: Mutex::new(None),
            running: RwLock::new(()),
        }
    }

    /// Get whether this binding still permits new operations.
    pub fn is_admitting(&self) -> bool {
        self.admission.load(Ordering::Acquire) && self.provider_admission.load(Ordering::Acquire)
    }

    /// Reject new work on a closed or invalidated binding.
    pub fn ensure_admission(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        self.check(operation, ProviderPhase::Admission)
    }

    /// Report revoked work as invalidated until its native resources are collected.
    pub(super) fn check(
        &self,
        operation: ProviderOperation,
        phase: ProviderPhase,
    ) -> Result<(), ProviderError> {
        if self.is_admitting() {
            return Ok(());
        }
        let (kind, disposition) = if self.collected.load(Ordering::Acquire) {
            (ProviderErrorKind::BindingClosed, FailureDisposition::Closed)
        } else {
            (
                ProviderErrorKind::BindingInvalidated,
                FailureDisposition::Invalidated,
            )
        };
        Err(ProviderOperationError::new(operation, kind)
            .at_phase(phase, disposition)
            .into())
    }

    /// Refuse new native work.
    pub fn close_admission(&self) {
        self.admission.store(false, Ordering::Release);
        self.revocation.cancel();
    }

    /// Wait until this binding refuses new native work.
    pub async fn admission_closed(&self) {
        self.revocation.cancelled().await;
    }

    /// Get the first failure that closed the binding.
    pub async fn binding_failure(&self) -> Option<ProviderError> {
        self.first_failure.lock().await.clone()
    }

    /// Record a binding failure unless an earlier one is already retained.
    pub async fn retain_failure(&self, cause: ProviderError) {
        self.first_failure.lock().await.get_or_insert(cause);
    }

    /// Close the binding with `cause` without waiting for the callback that may be reporting it.
    pub async fn invalidate(&self, cause: ProviderError) {
        self.close_admission();
        self.retain_failure(cause).await;
        self.revoke_authority().await;
    }

    /// Record that the binding's native resources were collected.
    pub(super) fn mark_collected(&self) {
        self.collected.store(true, Ordering::Release);
    }

    /// Keep a callback counted as running until the returned guard drops.
    pub async fn begin_callback(&self) -> RwLockReadGuard<'_, ()> {
        self.running.read().await
    }

    /// Wait for running callbacks to return.
    pub async fn wait_for_callbacks(&self) {
        let _finished = self.running.write().await;
    }

    /// Cancel callbacks without waiting for them to return.
    pub async fn revoke_authority(&self) {
        for slot in [&self.active, &self.retained] {
            if let Some(callbacks) = slot.write().await.as_mut() {
                callbacks.revoke();
            }
        }
    }

    /// Cancel callbacks and wait for them to return.
    pub async fn revoke_callbacks(&self) {
        self.revoke_authority().await;
        self.wait_for_callbacks().await;
    }

    /// Cancel only the callbacks of `scope`, leaving a successor's alone.
    pub async fn revoke_invocation(&self, scope: &InvocationScope) {
        let mut revoked = false;
        for slot in [&self.active, &self.retained] {
            if let Some(callbacks) = slot
                .write()
                .await
                .as_mut()
                .filter(|callbacks| callbacks.scope() == scope)
            {
                callbacks.revoke();
                revoked = true;
            }
        }
        if revoked {
            self.wait_for_callbacks().await;
        }
    }

    /// Report whether an invocation is running.
    pub async fn has_active_turn(&self) -> bool {
        self.active.read().await.is_some()
    }

    /// Read the running invocation, or the last settled one.
    pub async fn latest<Value>(&self, read: impl Fn(&Callbacks) -> Option<Value>) -> Option<Value> {
        if let Some(value) = self.active.read().await.as_ref().and_then(&read) {
            return Some(value);
        }
        self.retained.read().await.as_ref().and_then(&read)
    }

    /// Settle the running invocation while keeping its routing for late events.
    pub async fn retire(&self) {
        // Hold both slots so a late event always finds the invocation in one of them.
        let mut active = self.active.write().await;
        *self.retained.write().await = active.take();
    }
}
