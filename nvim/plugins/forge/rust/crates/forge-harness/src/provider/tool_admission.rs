use super::{HarnessEvent, InvocationScope, ProviderEvent, TurnAddress};
use crate::error::{HarnessError, Result};
use forge_provider_api::permissions::PermissionSubject;
use forge_provider_api::{
    ItemCompletion, ItemEvent, ItemId, ThreadId, ToolItemEvent, TurnEvent, TurnId,
};
use std::collections::HashMap;
use std::sync::{Arc, Mutex, MutexGuard};
use tokio::sync::Notify;

#[derive(Default, PartialEq)]
enum TurnState {
    #[default]
    Pending,
    Running,
    Collected,
}

enum ToolWork {
    Approved,
    Executing,
    Background,
    Finished,
}

/// Fence permission callbacks and account for work authorized under the current write scope.
#[derive(Default)]
pub(crate) struct ToolAdmission {
    state: Mutex<AdmissionState>,
    changed: Notify,
}

impl ToolAdmission {
    /// Stop admitting callbacks racing with a write-scope restart.
    pub(crate) fn drain_write_scope(self: &Arc<Self>) -> Result<WriteScopeDrain> {
        let mut state = self.lock()?;
        crate::error::ensure!(!state.draining, "write-scope drain already owns this turn");
        state.draining = true;
        Ok(WriteScopeDrain(self.clone()))
    }

    /// Admit a callback before evaluating policy so a restart cannot overtake an Allow response.
    pub(crate) fn permission_call(
        self: &Arc<Self>,
        scope: &InvocationScope,
        subject: &PermissionSubject,
    ) -> Result<Option<PermissionCall>> {
        let turn = TurnAddress {
            scope: scope.clone(),
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
        };
        let mut state = self.lock()?;
        if state.draining || state.finished || state.turns.get(&turn).is_some_and(TurnWork::ended) {
            return Ok(None);
        }
        state.pending += 1;
        Ok(Some(PermissionCall {
            admission: self.clone(),
            turn,
            subject: subject.clone(),
            allowed: false,
        }))
    }

    /// Close foreground admission unless a certified continuation already owns the exchange.
    pub(crate) fn finish_foreground(&self) -> Result<()> {
        let mut state = self.lock()?;
        if !state
            .turns
            .values()
            .any(|turn| turn.state == TurnState::Running)
        {
            state.finished = true;
            for turn in state.turns.values_mut() {
                turn.collect_foreground();
            }
        }
        drop(state);
        self.changed.notify_waiters();
        Ok(())
    }

    /// Record execution evidence before event delivery. Display announcements alone cannot
    /// establish that an operation has been admitted.
    pub(super) fn observe(&self, observation: &HarnessEvent) -> Result<()> {
        let HarnessEvent::Native { scope, event, .. } = observation else {
            return Ok(());
        };
        let Some(scope) = scope.invocation() else {
            return Ok(());
        };
        let address = |thread_id: &ThreadId, turn_id: &TurnId| TurnAddress {
            scope: scope.clone(),
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
        };
        match event.as_ref() {
            ProviderEvent::Turn {
                thread_id,
                turn_id,
                event: TurnEvent::Started(_),
            } => {
                let mut state = self.lock()?;
                let turn = state.turns.entry(address(thread_id, turn_id)).or_default();
                if !turn.ended() {
                    turn.state = TurnState::Running;
                    state.finished = false;
                }
            }
            ProviderEvent::Turn {
                thread_id,
                turn_id,
                event: TurnEvent::Completed(_),
            } => {
                self.lock()?
                    .turns
                    .entry(address(thread_id, turn_id))
                    .or_default()
                    .collect_foreground();
                self.changed.notify_waiters();
            }
            ProviderEvent::Item {
                thread_id,
                turn_id,
                item_id,
                event,
            } => {
                let work = match event {
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    } => ToolWork::Executing,
                    ItemEvent::Tool {
                        event: ToolItemEvent::Backgrounded,
                    } => ToolWork::Background,
                    ItemEvent::Completed(
                        ItemCompletion::CommandExecution(_)
                        | ItemCompletion::FileChange(_)
                        | ItemCompletion::ToolCall(_),
                    ) => ToolWork::Finished,
                    _ => return Ok(()),
                };
                let mut state = self.lock()?;
                let turn = state.turns.entry(address(thread_id, turn_id)).or_default();
                if matches!(work, ToolWork::Finished) {
                    if turn.ended() {
                        turn.tools.remove(item_id);
                    } else {
                        // A late permission answer or duplicate start cannot reopen this item.
                        turn.tools.insert(item_id.clone(), work);
                    }
                    drop(state);
                    self.changed.notify_waiters();
                } else if !turn.ended()
                    && !matches!(
                        turn.tools.get(item_id),
                        Some(ToolWork::Finished | ToolWork::Background)
                    )
                {
                    turn.tools.insert(item_id.clone(), work);
                }
            }
            _ => {}
        }
        Ok(())
    }

    /// Lock permission admission and execution evidence as one transition.
    fn lock(&self) -> Result<MutexGuard<'_, AdmissionState>> {
        self.state
            .lock()
            .map_err(|_| HarnessError::Rejected("tool admission lock poisoned".to_owned()))
    }
}

/// Hold the admission fence until the write-scope transition ends.
pub(crate) struct WriteScopeDrain(Arc<ToolAdmission>);

impl WriteScopeDrain {
    /// Wait for callbacks and admitted tools without interrupting them.
    pub(crate) async fn settled(&self) -> Result<()> {
        loop {
            let changed = self.0.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self.0.lock()?;
                if state.pending == 0 && state.turns.values().all(TurnWork::settled) {
                    return Ok(());
                }
            }
            changed.await;
        }
    }
}

impl Drop for WriteScopeDrain {
    fn drop(&mut self) {
        self.0
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .draining = false;
    }
}

/// Keep permission evaluation in flight through its answer, then retain an allowed tool's identity.
pub(crate) struct PermissionCall {
    admission: Arc<ToolAdmission>,
    turn: TurnAddress,
    subject: PermissionSubject,
    allowed: bool,
}

impl PermissionCall {
    /// Record the positive decision before the adapter receives it.
    pub(crate) fn allow(&mut self) {
        self.allowed = true;
    }
}

impl Drop for PermissionCall {
    fn drop(&mut self) {
        let mut state = self
            .admission
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.pending -= 1;
        if self.allowed && !state.finished {
            let turn = state.turns.entry(self.turn.clone()).or_default();
            if !turn.ended() {
                match &self.subject {
                    PermissionSubject::Tool(item) => {
                        turn.tools.entry(item.clone()).or_insert(ToolWork::Approved);
                    }
                    PermissionSubject::Unattached => turn.unattached = true,
                }
            }
        }
        drop(state);
        self.admission.changed.notify_waiters();
    }
}

#[derive(Default)]
struct AdmissionState {
    draining: bool,
    finished: bool,
    pending: usize,
    turns: HashMap<TurnAddress, TurnWork>,
}

#[derive(Default)]
struct TurnWork {
    state: TurnState,
    unattached: bool,
    tools: HashMap<ItemId, ToolWork>,
}

impl TurnWork {
    /// Release foreground work at provider collection, retaining detached executions.
    fn collect_foreground(&mut self) {
        self.state = TurnState::Collected;
        self.unattached = false;
        self.tools
            .retain(|_, work| matches!(work, ToolWork::Background));
    }

    /// Identify callbacks that arrived after provider collection.
    fn ended(&self) -> bool {
        self.state == TurnState::Collected
    }

    /// Require positive settlement for each grant and execution.
    fn settled(&self) -> bool {
        !self.unattached
            && self
                .tools
                .values()
                .all(|work| matches!(work, ToolWork::Finished))
    }
}
