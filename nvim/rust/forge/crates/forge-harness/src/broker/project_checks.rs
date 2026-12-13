use super::*;
use crate::plan::WorkspaceDesign;

impl HarnessBroker {
    /// Preserves unfinished setup decisions across ordinary follow-ups without extending them to another task.
    pub(super) fn continued_check_setup(
        &self,
        admission: &ExchangeAdmission,
    ) -> Result<Option<crate::checks::CheckSetupState>> {
        if self.task_controller.current()?.is_some() || admission.agent_run_id.is_some() {
            return Ok(None);
        }
        let active = self.owner_current_exchange()?;
        let presentation = self
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        let previous = active
            .as_ref()
            .or_else(|| presentation.latest_resident_exchange());
        let setup = match previous {
            Some(exchange)
                if !exchange.cancellation_requested
                    && exchange.state() != ExchangeState::Cancelled
                    && exchange.disposition() == crate::exchange::HistoryDisposition::Current =>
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
        drop(presentation);
        let published = self
            .check_runner
            .has_configuration_evidence(created_at_ms, None)?;
        Ok((!published).then_some(setup))
    }

    pub(super) fn plan_is_configuring_checks(&self) -> Result<bool> {
        Ok(self.task_controller.current()?.is_some_and(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan }
                if plan.artifact.state == PlanState::ConfiguringChecks)
        }))
    }

    /// Start the retained plan once this session publishes the matching configuration.
    pub(super) fn advance_configured_plan_now(
        &mut self,
        owning_turn: Option<crate::task::TaskTurnId>,
    ) -> Result<bool> {
        let Some(task) = self.task_controller.current()? else {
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
            || self.questions.snapshot()?.required_pending()
        {
            return Ok(false);
        }
        let Ok(snapshot) = crate::checks::ConfigSnapshot::load(Path::new(&self.session.workspace))
        else {
            return Ok(false);
        };
        let published = self
            .check_runner
            .has_configuration_evidence(plan.artifact.created_at_ms, Some(&snapshot.digest))?;
        if !published {
            return Ok(false);
        }
        let turn_id = match owning_turn {
            Some(turn_id) => turn_id,
            None => {
                let active = self.owner_current_exchange()?;
                let presentation = self
                    .presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
                active
                    .as_ref()
                    .or_else(|| presentation.latest_resident_exchange())
                    .map(|exchange| crate::task::TaskTurnId {
                        exchange_ordinal: exchange.ordinal,
                        turn_ordinal: exchange.turn.len(),
                    })
                    .or_else(|| task.turn.as_ref().map(|turn| turn.id.clone()))
                    .or_else(|| task.observed_turn.clone())
                    .context("check setup exchange is missing")?
            }
        };
        let mut plan = plan.artifact.clone();
        let plan_id = plan.id.clone();
        let mut document = self
            .plan_file
            .read_working_document(&self.session.id, &plan_id)?;
        if document.design.is_none() {
            let original = document.clone();
            document.design = Some(crate::plan::DeclarationDesign::open_draft(Path::new(
                &self.session.workspace,
            ))?);
            self.plan_file.write_working_document_if_unchanged(
                &self.session.id,
                &plan_id,
                &original,
                &document,
            )?;
        }
        if !self
            .plan_file
            .authoring_directory(&self.session.id, &plan_id)
            .exists()
        {
            self.plan_file
                .authoring_create(&self.session.id, &document)?;
        }
        PlanStateMachine::apply(&mut plan, PlanEvent::ChecksConfigured, self.clock.now_ms())?;
        let now_ms = self.clock.now_ms();
        // The plan task section names the request; the step only says that setup finished.
        let instruction = PlanPrompt::checks_saved(&snapshot.digest);
        self.task_controller.apply(
            &mut self.store,
            &task.permit(),
            crate::task::TaskEvent::PlanArtifactUpdated(Box::new(plan)),
            now_ms,
        )?;
        self.check_setup = false;
        let task = self
            .task_controller
            .current()?
            .context("pending plan task is missing")?;
        self.task_controller.reserve_continuation(
            &mut self.store,
            &task.permit(),
            turn_id,
            instruction,
            crate::task::TaskContinuationNotice {
                reason: "Project check setup completed".into(),
                display: None,
            },
            now_ms,
        )?;
        Ok(true)
    }

    pub(super) async fn project_checks(
        &mut self,
        method: RuntimeMethod,
        params: Value,
    ) -> Result<(Value, Vec<SessionEvent>)> {
        let task_id = self
            .task_controller
            .current()?
            .filter(|task| !task.status().terminal())
            .map(|task| task.id.as_str().to_owned());
        let result = match method {
            RuntimeMethod::SessionCheckList => self.check_runner.catalog(task_id.as_deref())?,
            RuntimeMethod::SessionCheckStatus => {
                #[derive(Deserialize)]
                struct CheckStatus {
                    run_id: String,
                    #[serde(default, deserialize_with = "parameter_hint")]
                    wait_for_completion: bool,
                    #[serde(default, deserialize_with = "parameter_hint")]
                    wait_ms: Option<u64>,
                }
                let CheckStatus {
                    run_id,
                    wait_for_completion,
                    wait_ms,
                } = serde_json::from_value(params)?;
                let wait_ms = wait_ms.unwrap_or(if wait_for_completion { 60000 } else { 0 });
                serde_json::to_value(
                    self.check_runner
                        .status(&run_id, wait_ms, wait_for_completion)
                        .await?,
                )?
            }
            _ => anyhow::bail!("unknown checks operation"),
        };
        Ok((result, Vec::new()))
    }

    /// Delete one definition through the shared check configuration writer.
    pub(super) async fn delete_check(
        &mut self,
        params: Value,
    ) -> Result<(Value, Vec<SessionEvent>)> {
        let request: crate::protocol::settings::DeleteCheck = serde_json::from_value(params)?;
        let result = self
            .check_runner
            .edit_definition(
                request.check_id,
                request.expected_revision,
                crate::checks::UserDefinitionChange::Delete,
                self.event_sink.as_ref(),
            )
            .await?;
        Ok((result, Vec::new()))
    }
}
