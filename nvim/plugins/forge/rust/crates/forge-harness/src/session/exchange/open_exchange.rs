//! Open an exchange, keep it across prompts and release it when it closes.

use std::sync::Arc;

use crate::error::{Context, Result};
use crate::session::timeline::{SessionTimeline, TimelineChange};
use crate::session::{ActiveExchange, Exchange, ExchangeState, Session, edits};

impl Session {
    /// Prefer the exchange waiting for input over a newer queued opening.
    pub(in crate::session) fn current_exchange(&self) -> Result<Option<Arc<Exchange>>> {
        let timeline = SessionTimeline::lock(&self.view.timeline)?;
        Ok(self.selected_exchange(&timeline).cloned())
    }

    fn selected_exchange<'a>(&self, timeline: &'a SessionTimeline) -> Option<&'a Arc<Exchange>> {
        self.waiting_exchange_id()
            .and_then(|id| timeline.live_exchange(id))
            .or_else(|| timeline.unfinished_exchange())
    }

    pub(crate) fn waiting_exchange_id(&self) -> Option<&str> {
        self.exchange
            .as_ref()
            .filter(|active| active.waiting())
            .map(|active| active.exchange_id.as_str())
    }

    pub(in crate::session) fn waiting_exchange(&self) -> Result<Option<Arc<Exchange>>> {
        let Some(id) = self.waiting_exchange_id() else {
            return Ok(None);
        };
        self.live_exchange(id)
    }

    pub(in crate::session) fn live_exchange(&self, id: &str) -> Result<Option<Arc<Exchange>>> {
        Ok(SessionTimeline::lock(&self.view.timeline)?
            .live_exchange(id)
            .filter(|exchange| exchange.session_id == self.info.id)
            .cloned())
    }

    pub(in crate::session) fn finalizing_exchange(&self) -> Result<Option<Arc<Exchange>>> {
        Ok(SessionTimeline::lock(&self.view.timeline)?
            .finalizing_exchange()
            .cloned())
    }

    /// Include completed records so late acknowledgements can't reopen a stopped exchange.
    pub(in crate::session) fn timeline_exchange(&self, id: &str) -> Result<Option<Arc<Exchange>>> {
        Ok(SessionTimeline::lock(&self.view.timeline)?.shared_exchange(id))
    }

    pub(in crate::session) fn waiting_for_checks(
        &self,
        exchange: Option<&Exchange>,
    ) -> Result<bool> {
        match exchange {
            Some(exchange) if exchange.is_waiting() => {
                self.view.check_runner.has_pending_checks(&exchange.id)
            }
            _ => Ok(false),
        }
    }

    /// Ignore the last provider invocation while this exchange waits for checks.
    pub(in crate::session) fn steering_scope(
        &self,
        exchange: Option<&Exchange>,
    ) -> Result<Option<crate::session::provider::InvocationScope>> {
        if self.waiting_for_checks(exchange)? {
            return Ok(None);
        }
        Ok(exchange
            .and_then(|exchange| exchange.turn.last())
            .map(|turn| turn.provider().scope.clone()))
    }

    /// Revalidate a selected waiting exchange without silently continuing a different request.
    pub(crate) fn can_resume_exchange(
        &self,
        target: &crate::session::provider::ExchangeId,
    ) -> Result<bool> {
        let timeline = SessionTimeline::lock(&self.view.timeline)?;
        let Some(selected) = timeline
            .live_exchange(target.as_str())
            .filter(|exchange| exchange.session_id == self.info.id)
        else {
            return Ok(false);
        };
        crate::error::ensure!(
            self.selected_exchange(&timeline)
                .is_some_and(|current| current.id == selected.id)
                && timeline.can_resume(&selected.id),
            "waiting exchange changed before applying settings"
        );
        Ok(true)
    }

    /// Get the current exchange that still owns an undelivered check result.
    pub(crate) fn exchange_awaiting_checks(
        &self,
    ) -> Result<Option<crate::session::provider::ExchangeId>> {
        let exchange_id = match self.waiting_exchange_id() {
            Some(id) => Some(id.to_owned()),
            None => SessionTimeline::lock(&self.view.timeline)?
                .running_root_exchange_id()
                .map(str::to_owned),
        };
        let Some(exchange_id) = exchange_id else {
            return Ok(None);
        };
        Ok(self
            .view
            .check_runner
            .has_pending_checks(&exchange_id)?
            .then(|| crate::session::provider::ExchangeId::from(exchange_id.as_str())))
    }

    pub(in crate::session) fn start_exchange(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        self.require_restore_recovered()?;
        self.edits = Some(edits::ExchangeEdits::open(exchange));
        let tool_gate = self
            .checkpoint
            .as_ref()
            .map(|_| crate::session::checkpoints::ToolGate::new());
        let checkpoint = self.checkpoint.clone().map(|checkpoint| {
            let objects = self.store.objects.clone();
            let repositories = Arc::clone(&self.runtime.repositories);
            let session_id = self.info.id.clone();
            crate::session::checkpoints::CheckpointTask::spawn(async move {
                checkpoint
                    .capture(&objects, &repositories, &session_id, now_ms)
                    .await
                    .map_err(|source| {
                        crate::session::checkpoints::CheckpointCaptureError::SnapshotCapture {
                            source: Box::new(source),
                        }
                    })
            })
        });
        let mut active = self.new_active_exchange(exchange)?;
        active.checkpoint = checkpoint;
        active.tool_gate = tool_gate;
        // A paused task still needs its starting exchange after an interrupt.
        active.can_restore_prompt = !matches!(
            exchange.opening,
            crate::session::ExchangeOpening::TaskStarted { .. }
        );
        self.exchange = Some(active);
        Ok(())
    }

    pub(in crate::session) fn reopen_exchange(&mut self, exchange: &Exchange) -> Result<()> {
        self.require_restore_recovered()?;
        if self
            .edits
            .as_ref()
            .is_some_and(|edits| edits.exchange_id.as_str() != exchange.id)
        {
            self.edits = None;
        }
        self.exchange = Some(self.new_active_exchange(exchange)?);
        Ok(())
    }

    pub(in crate::session) fn new_active_exchange(
        &self,
        exchange: &Exchange,
    ) -> Result<ActiveExchange> {
        let permit = self
            .tasks
            .current()?
            .filter(|task| task.entry_accepted())
            .map(|task| task.permit());
        Ok(ActiveExchange::waiting_for_turn(
            exchange.id.as_str().into(),
            permit,
        ))
    }

    /// Change the exchange, borrowing the timeline's current record when no turn holds it.
    pub(in crate::session) fn update_waiting_exchange<T>(
        &mut self,
        update: impl FnOnce(&mut Self, &mut ActiveExchange) -> Result<T>,
    ) -> Result<T> {
        let record = self
            .waiting_exchange()?
            .context("waiting exchange is missing")?;
        let mut active = self
            .exchange
            .take()
            .context("waiting exchange is missing")?;
        active.attach(record);
        let result = update(self, &mut active);
        let retained = self.retain_exchange(&mut active);
        active.release_record();
        self.exchange = Some(active);
        let result = result?;
        retained?;
        Ok(result)
    }

    /// Keep independently added question and check rows while the exchange waits.
    pub(in crate::session) fn wait_for_next_turn(&self, active: &mut ActiveExchange) -> Result<()> {
        self.retain_exchange(active)?;
        active.release_record();
        Ok(())
    }

    /// Keep the exchange only while its closing checkpoint is pending.
    pub(in crate::session) fn finish_displaced_exchange(&mut self, exchange: &Exchange) {
        if exchange.state() == ExchangeState::Finalizing {
            if let Some(active) = self
                .exchange
                .as_mut()
                .filter(|active| active.exchange_id.as_str() == exchange.id)
            {
                active.begin_close();
            }
        } else {
            self.release_exchange(&exchange.id);
        }
    }

    /// Keep the same record in the timeline and the pending Stop until the checkpoint is saved.
    pub(in crate::session) fn close_after_checkpoint(
        &mut self,
        exchange: Exchange,
    ) -> Result<TimelineChange> {
        let mut record = Arc::new(exchange);
        let change = self.update_shared_exchange(&mut record);
        self.exchange = Some(ActiveExchange::stopped_record(record));
        change
    }

    pub(in crate::session) fn release_exchange(&mut self, id: &str) {
        self.exchange
            .take_if(|active| active.exchange_id.as_str() == id);
    }

    #[cfg(test)]
    pub(in crate::session) async fn test_open_exchange(
        &mut self,
        text: &str,
        now_ms: i64,
    ) -> Result<Exchange> {
        let mut updates = Vec::new();
        let opening = crate::session::ExchangeOpening::user_text(text.to_owned());
        let mut exchange = self.new_exchange(text, opening, now_ms, &mut updates)?;
        exchange.metrics.live_edits = Some(Default::default());
        self.store
            .save_allocated_exchange_opening(&mut exchange, None, None)?;
        self.pending_updates(updates)?.send().await?;
        Ok(exchange)
    }
}
