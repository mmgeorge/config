use super::*;

impl Session {
    /// Report whether an ordinary follow-up continues unfinished check setup from the last exchange.
    pub(super) fn continued_check_setup(&self) -> Result<bool> {
        if self.tasks.current()?.is_some() {
            return Ok(false);
        }
        let active = self.current_exchange()?;
        let timeline = SessionTimeline::lock(&self.view.timeline)?;
        let previous = active.as_deref().or_else(|| timeline.latest_exchange());
        let opened_at_ms = match previous {
            Some(exchange)
                if !exchange.cancellation_requested
                    && exchange.state() != ExchangeState::Cancelled
                    && exchange.disposition() == crate::session::HistoryDisposition::Current =>
            {
                exchange.check_setup.then_some(exchange.created_at_ms)
            }
            Some(_) => None,
            None => self.cold_check_setup,
        };
        let Some(opened_at_ms) = opened_at_ms else {
            return Ok(false);
        };
        drop(timeline);
        let published = self
            .view
            .check_runner
            .has_configuration_evidence(opened_at_ms, None)?;
        Ok(!published)
    }

    pub(super) fn plan_is_configuring_checks(&self) -> Result<bool> {
        Ok(self.tasks.current()?.is_some_and(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan }
                if plan.artifact.state == PlanState::ConfiguringChecks)
        }))
    }

    /// Start the retained plan once this session publishes the matching configuration.
    pub(super) fn advance_configured_plan_now(
        &mut self,
        owning_turn: Option<crate::task::TaskTurnId>,
    ) -> Result<bool> {
        let Some(task) = self.tasks.current()? else {
            return Ok(false);
        };
        let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return Ok(false);
        };
        if plan.artifact.state != PlanState::ConfiguringChecks
            || !matches!(
                task.status(),
                crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
            )
            || self.view.questions.snapshot().required_pending()
        {
            return Ok(false);
        }
        let Ok(snapshot) =
            crate::session::checks::ConfigSnapshot::load(Path::new(&self.info.workspace))
        else {
            return Ok(false);
        };
        let published = self
            .view
            .check_runner
            .has_configuration_evidence(plan.artifact.created_at_ms, Some(&snapshot.digest))?;
        if !published {
            return Ok(false);
        }
        let turn_id = match owning_turn {
            Some(turn_id) => turn_id,
            None => {
                let active = self.current_exchange()?;
                let timeline = SessionTimeline::lock(&self.view.timeline)?;
                active
                    .as_deref()
                    .or_else(|| timeline.latest_exchange())
                    .map(|exchange| crate::task::TaskTurnId {
                        exchange_ordinal: exchange.ordinal,
                        turn_ordinal: exchange.turn.len(),
                    })
                    .or_else(|| task.turn.as_ref().map(|turn| turn.id.clone()))
                    .or_else(|| task.last_recorded_turn.clone())
                    .context("check setup exchange is missing")?
            }
        };
        let mut plan = plan.artifact.clone();
        let plan_id = plan.id.clone();
        let document = self
            .view
            .plan_file
            .read_working_document(&self.info.id, &plan_id)?;
        if !self
            .view
            .plan_file
            .authoring_directory(&self.info.id, &plan_id)
            .exists()
        {
            self.view
                .plan_file
                .authoring_create(&self.info.id, &document)?;
        }
        PlanStateMachine::apply(&mut plan, PlanEvent::ChecksConfigured, self.clock.now_ms())?;
        let now_ms = self.clock.now_ms();
        // The plan task section names the request; the step only says that setup finished.
        let instruction = PlanPrompt::checks_saved(&snapshot.digest);
        self.tasks.apply(
            &mut self.store,
            &task.permit(),
            crate::task::TaskEvent::PlanArtifactUpdated(Box::new(plan)),
            now_ms,
        )?;
        let task = self
            .tasks
            .current()?
            .context("pending plan task is missing")?;
        self.tasks.reserve_follow_up(
            &mut self.store,
            &task.permit(),
            turn_id,
            instruction,
            "Project check setup completed".into(),
            now_ms,
        )?;
        Ok(true)
    }
}
