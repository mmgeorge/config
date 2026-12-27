//! Keep the exchange, its checkpoint and its permissions across provider prompts.
//! The timeline shares the running record and retains it while the session waits for input.

use std::sync::Arc;

use crate::error::Result;
use crate::session::Exchange;
use crate::session::timeline::SessionTimeline;
use crate::session::provider::{InvocationScope, ProviderInput};

/// Keep one exchange active from the opening prompt to the closing checkpoint.
pub(crate) struct ActiveExchange {
    pub(in crate::session) turn_status: Option<forge_provider_api::SanitizedMessage>,
    pub(in crate::session) access_label: Option<&'static str>,
    pub(in crate::session) task_permit: Option<crate::task::TaskPermit>,
    pub(in crate::session) checkpoint: Option<crate::session::checkpoints::CheckpointTask>,
    pub(in crate::session) tool_gate: Option<crate::session::checkpoints::ToolGate>,
    pub(in crate::session) exchange_id: forge_provider_api::ExchangeId,
    phase: ExchangePhase,
    pub(in crate::session) last_turn_input: Option<(InvocationScope, ProviderInput)>,
    /// Whether Stop may still restore the opening prompt, subject to native send evidence.
    pub(in crate::session) can_restore_prompt: bool,
}

/// Keep a reference only while a provider or a stopped exchange needs the record.
enum ExchangePhase {
    Running(Arc<Exchange>),
    /// The timeline holds the record. Questions and check results can change it before the next turn.
    Waiting,
    /// The previous exchange is closing before the next prompt can start.
    Finalizing,
    /// Stop has been saved. The final workspace checkpoint is still outstanding.
    Stopped(Arc<Exchange>),
}

impl ActiveExchange {
    /// Hold an exchange whose record stays in the timeline until its turn starts.
    pub(super) fn waiting_for_turn(
        exchange_id: forge_provider_api::ExchangeId,
        task_permit: Option<crate::task::TaskPermit>,
    ) -> Self {
        Self {
            turn_status: None,
            access_label: None,
            task_permit,
            checkpoint: None,
            tool_gate: None,
            exchange_id,
            phase: ExchangePhase::Waiting,
            last_turn_input: None,
            can_restore_prompt: false,
        }
    }

    pub(in crate::session) fn new(record: impl Into<Arc<Exchange>>) -> Self {
        let record = record.into();
        let mut active = Self::waiting_for_turn(record.id.as_str().into(), None);
        active.attach(record);
        active
    }

    pub(in crate::session) fn begin_prompt(
        &mut self,
        record: Arc<Exchange>,
        scope: &InvocationScope,
        input: &ProviderInput,
    ) {
        self.attach(record);
        self.last_turn_input = Some((scope.clone(), input.clone()));
    }

    pub(in crate::session) fn attach(&mut self, record: Arc<Exchange>) {
        self.phase = ExchangePhase::Running(record);
    }

    /// Release the request reference while the session holds the timeline lock.
    /// Restore it even when the provider event fails validation.
    pub(in crate::session) fn update<T>(
        &mut self,
        timeline: &mut SessionTimeline,
        apply: impl FnOnce(&mut Exchange) -> Result<T>,
    ) -> Result<T> {
        let Some(shared) = self.share(timeline)? else {
            return apply(self.record_mut());
        };
        self.release_record();
        let result = apply(Arc::make_mut(shared));
        self.attach(Arc::clone(shared));
        result
    }

    /// Keep question, plan and check rows that changed independently of the request.
    pub(super) fn share<'a>(
        &mut self,
        timeline: &'a mut SessionTimeline,
    ) -> Result<Option<&'a mut Arc<Exchange>>> {
        let Some(shared) = timeline.exchange_mut(&self.record().id) else {
            return Ok(None);
        };
        if !Arc::ptr_eq(shared, self.shared_mut()) {
            crate::session::timeline::events::merge_rows(shared, self.record_mut(), None)?;
            *shared = Arc::clone(self.shared_mut());
        }
        Ok(Some(shared))
    }

    /// Release the running reference so the timeline holds the latest record.
    pub(super) fn release_record(&mut self) {
        self.phase = ExchangePhase::Waiting;
    }

    pub(super) fn begin_close(&mut self) {
        self.phase = ExchangePhase::Finalizing;
    }

    pub(super) fn stopped_record(record: Arc<Exchange>) -> Self {
        let mut active = Self::waiting_for_turn(record.id.as_str().into(), None);
        active.phase = ExchangePhase::Stopped(record);
        active
    }

    pub(in crate::session) fn waiting(&self) -> bool {
        matches!(self.phase, ExchangePhase::Waiting)
    }

    pub(in crate::session) fn stopped(&self) -> bool {
        matches!(self.phase, ExchangePhase::Stopped(_))
    }

    pub(in crate::session) fn shared(&self) -> Option<&Arc<Exchange>> {
        match &self.phase {
            ExchangePhase::Running(record) | ExchangePhase::Stopped(record) => Some(record),
            _ => None,
        }
    }

    pub(crate) fn record(&self) -> &Exchange {
        self.shared().expect("active exchange")
    }

    pub(in crate::session) fn record_mut(&mut self) -> &mut Exchange {
        Arc::make_mut(self.shared_mut())
    }

    pub(in crate::session) fn shared_mut(&mut self) -> &mut Arc<Exchange> {
        match &mut self.phase {
            ExchangePhase::Running(record) | ExchangePhase::Stopped(record) => record,
            _ => unreachable!("only an attached exchange can be changed"),
        }
    }

    pub(in crate::session) fn release_tools(&self, saved: &Result<()>) {
        if let Some(gate) = &self.tool_gate {
            gate.complete(
                saved
                    .as_ref()
                    .map(|_| ())
                    .map_err(|_| crate::session::checkpoints::CheckpointGateError::Persistence),
            );
        }
    }

    pub(in crate::session) fn tools_blocked(&self) -> bool {
        self.tool_gate.as_ref().is_some_and(|gate| !gate.ready())
    }

    /// Release callers still waiting for a checkpoint that will never finish.
    pub(super) fn close_tool_gate(&self) {
        if let Some(gate) = &self.tool_gate {
            gate.complete(Err(
                crate::session::checkpoints::CheckpointGateError::GateClosed,
            ));
        }
    }
}

impl Drop for ActiveExchange {
    fn drop(&mut self) {
        self.close_tool_gate();
    }
}
