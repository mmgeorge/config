//! Wait for whatever a running turn needs next: its tools, plan, questions or provider.

use super::*;
use crate::session::checkpoints::CheckpointReady;
use crate::session::plan_execution::TurnPlan;
use crate::session::tool_callback::TurnTools;

/// A provider turn and the work that ends with it.
pub(crate) struct RunningTurn {
    pub(in crate::session) turn: Turn,
    pub(in crate::session) tools: TurnTools,
    pub(in crate::session) plan: TurnPlan,
    pub(in crate::session) questions: TurnQuestions,
    pub(in crate::session) todos: Option<todos::TodoRefresh>,
    /// Wakes the session to save the opening checkpoint.
    pub(super) checkpoint: Option<CheckpointReady>,
    pub(super) update_sink: Option<updates::SessionUpdateSink>,
}

/// The question changes a turn reacts to while it runs.
pub(in crate::session) struct TurnQuestions {
    changes: tokio::sync::watch::Receiver<u64>,
    pub(super) enabled: bool,
}

impl RunningTurn {
    /// Wait for one source without holding the session lock.
    pub(super) async fn next(&mut self) -> Result<ExchangeEvent> {
        if self.turn.draining() {
            return tokio::select! {
                () = checkpoint_ready(&mut self.checkpoint) => Ok(ExchangeEvent::CheckpointReady),
                event = self.turn.next_remaining() => event,
            };
        }
        if let Some(event) = self.turn.waiting_event()? {
            return Ok(event);
        }
        let can_read_todos = !self.turn.events.sending();
        tokio::select! {
            biased;
            request = self.tools.next() => Ok(ExchangeEvent::ToolCallback(request)),
            changed = self.questions.changed() => changed.map(|()| ExchangeEvent::QuestionChanged),
            () = checkpoint_ready(&mut self.checkpoint) => Ok(ExchangeEvent::CheckpointReady),
            request = self.plan.next() => Ok(ExchangeEvent::PlanToolRequest(request)),
            () = todos::read(&mut self.todos), if can_read_todos => Ok(ExchangeEvent::TodosRead),
            event = self.turn.next() => event,
            error = updates::failed(self.update_sink.as_ref()) => Ok(ExchangeEvent::UpdateFailed(error)),
        }
    }
}

impl TurnQuestions {
    pub(super) fn new(changes: tokio::sync::watch::Receiver<u64>, enabled: bool) -> Self {
        Self { changes, enabled }
    }

    /// Check for a change the turn has not applied yet.
    pub(super) fn has_changed(&self) -> bool {
        self.enabled && self.changes.has_changed().unwrap_or(false)
    }

    async fn changed(&mut self) -> Result<()> {
        if !self.enabled {
            return std::future::pending().await;
        }
        self.changes
            .changed()
            .await
            .context("question updates ended during the turn")
    }
}

async fn checkpoint_ready(checkpoint: &mut Option<CheckpointReady>) {
    match checkpoint {
        Some(ready) => ready.wait().await,
        None => std::future::pending().await,
    }
    *checkpoint = None;
}
