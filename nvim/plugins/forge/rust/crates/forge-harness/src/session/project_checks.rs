use super::*;
use crate::session::planning::WorkspaceDesign;

impl Session {
    /// Preserves unfinished setup decisions across ordinary follow-ups without extending them to another task.
    pub(super) fn continued_check_setup(
        &self,
    ) -> Result<Option<crate::session::checks::CheckSetupState>> {
        if self.tasks.current()?.is_some() {
            return Ok(None);
        }
        let active = self.current_exchange()?;
        let timeline = SessionTimeline::lock(&self.observer.timeline)?;
        let previous = active
            .as_deref()
            .or_else(|| timeline.latest_exchange());
        let setup = match previous {
            Some(exchange)
                if !exchange.cancellation_requested
                    && exchange.state() != ExchangeState::Cancelled
                    && exchange.disposition() == crate::session::HistoryDisposition::Current =>
            {
                exchange
                    .check_setup
                    .map(|setup| (setup, exchange.created_at_ms))
            }
            Some(_) => None,
            None => self.cold_check_setup,
        };
        let Some((setup, created_at_ms)) = setup else {
            return Ok(None);
        };
        drop(timeline);
        let published = self
            .observer.check_runner
            .has_configuration_evidence(created_at_ms, None)?;
        Ok((!published).then_some(setup))
    }

    pub(super) fn plan_is_configuring_checks(&self) -> Result<bool> {
        Ok(self.tasks.current()?.is_some_and(|task| {
            matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan }
                if plan.artifact.state == PlanState::ConfiguringChecks)
        }))
    }

    /// Start the retained plan once this session publishes the matching configuration.
    pub(super) fn advance_configured_plan_now(
        &mut self,
        owning_turn: Option<crate::session::tasks::TaskTurnId>,
    ) -> Result<bool> {
        let Some(task) = self.tasks.current()? else {
            return Ok(false);
        };
        let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return Ok(false);
        };
        if plan.artifact.state != PlanState::ConfiguringChecks
            || !matches!(
                task.status(),
                crate::session::tasks::TaskStatus::Running
                    | crate::session::tasks::TaskStatus::Waiting
            )
            || self.observer.questions.snapshot().required_pending()
        {
            return Ok(false);
        }
        let Ok(snapshot) =
            crate::session::checks::ConfigSnapshot::load(Path::new(&self.info.workspace))
        else {
            return Ok(false);
        };
        let published = self
            .observer.check_runner
            .has_configuration_evidence(plan.artifact.created_at_ms, Some(&snapshot.digest))?;
        if !published {
            return Ok(false);
        }
        let turn_id = match owning_turn {
            Some(turn_id) => turn_id,
            None => {
                let active = self.current_exchange()?;
                let timeline = SessionTimeline::lock(&self.observer.timeline)?;
                active
                    .as_deref()
                    .or_else(|| timeline.latest_exchange())
                    .map(|exchange| crate::session::tasks::TaskTurnId {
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
        let mut document = self
            .observer.plan_file
            .read_working_document(&self.info.id, &plan_id)?;
        if document.design.is_none() {
            let original = document.clone();
            document.design = Some(crate::session::planning::DeclarationDesign::open_draft(
                Path::new(&self.info.workspace),
            )?);
            self.observer.plan_file.write_working_document_if_unchanged(
                &self.info.id,
                &plan_id,
                &original,
                &document,
            )?;
        }
        if !self
            .observer.plan_file
            .authoring_directory(&self.info.id, &plan_id)
            .exists()
        {
            self.observer.plan_file
                .authoring_create(&self.info.id, &document)?;
        }
        PlanStateMachine::apply(&mut plan, PlanEvent::ChecksConfigured, self.clock.now_ms())?;
        let now_ms = self.clock.now_ms();
        // The plan task section names the request; the step only says that setup finished.
        let instruction = PlanPrompt::checks_saved(&snapshot.digest);
        self.tasks.apply(
            &mut self.store,
            &task.permit(),
            crate::session::tasks::TaskEvent::PlanArtifactUpdated(Box::new(plan)),
            now_ms,
        )?;
        self.check_setup = false;
        let task = self
            .tasks
            .current()?
            .context("pending plan task is missing")?;
        self.tasks.reserve_continuation(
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
