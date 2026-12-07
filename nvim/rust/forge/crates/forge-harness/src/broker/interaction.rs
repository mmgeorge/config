use super::*;

/// Retain validated completion metadata and its exact outstanding host effects.
pub(crate) struct StagedHostCompletion {
    pub(crate) output: crate::provider::ProviderCompletion,
    pub(crate) mode: PromptMode,
    pub(crate) settlement: Option<Arc<crate::provider::session_execution::SettlementCell>>,
    pub(crate) batches: Option<Vec<crate::provider::HostEffectBatch>>,
    pub(crate) expected_effects: Vec<crate::provider::session_execution::HostEffectId>,
    pub(crate) refresh_elicitation: bool,
}

pub(crate) struct AppliedQuestionEffect {
    pub(crate) id: crate::provider::session_execution::HostEffectId,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) needs_publication: bool,
}
enum QuestionEffect {
    Ask(crate::plan::PlanQuestionSet),
    Answer(crate::plan::PlanQuestionAnswer),
    Withdraw(crate::plan::PlanQuestionWithdrawal),
}

/// Apply rejected callback dispositions even to native snapshots captured before rejection.
fn discard_rejected_host_effects(
    output: &mut crate::provider::ProviderCompletion,
    batches: &mut Vec<crate::provider::HostEffectBatch>,
) {
    if !batches
        .iter()
        .any(crate::provider::HostEffectBatch::is_rejected)
    {
        return;
    }
    let mut retained =
        crate::provider::HostEffectBatch::active_completion(batches).unwrap_or_default();
    retained.descendant_work_admitted |= output.descendant_work_admitted;
    retained.native = std::mem::take(&mut output.native);
    retained.dispatched_task_permit = output.dispatched_task_permit.take();
    retained.dispatched_execution_id = output.dispatched_execution_id.take();
    retained.dispatched_entry_id = output.dispatched_entry_id.take();
    *output = retained;
    batches.retain(|batch| !batch.is_rejected());
}

/// Restore an unapplied in-memory plan snapshot without overwriting newer durable progress.
pub(super) fn reconcile_plan_effect(
    current: &mut PlanRecord,
    recorded: Option<PlanRecord>,
) -> Result<()> {
    let recorded = recorded.context("applied plan effect has no retained plan state")?;
    anyhow::ensure!(
        current.id == recorded.id,
        "plan effect receipt belongs to another plan"
    );
    let older = current.model_revision < recorded.model_revision
        || current.user_revision < recorded.user_revision
        || current.document_version < recorded.document_version;
    let newer = current.model_revision > recorded.model_revision
        || current.user_revision > recorded.user_revision
        || current.document_version > recorded.document_version;
    anyhow::ensure!(
        !(older && newer),
        "plan effect receipt conflicts with durable plan progress"
    );
    if older {
        *current = recorded;
    } else if !newer {
        anyhow::ensure!(
            current.state == recorded.state,
            "plan effect receipt conflicts with durable plan state"
        );
    }
    Ok(())
}

/// Identify every finalization mutation in the cumulative host completion.
fn applicable_host_effects(
    output: &crate::provider::ProviderCompletion,
    batches: &[crate::provider::HostEffectBatch],
    mode: PromptMode,
    discarded_planning: bool,
) -> Result<Vec<crate::provider::session_execution::HostEffectId>> {
    use crate::provider::session_execution::{HostEffectId, HostEffectKind};
    let crate::provider::ProviderCompletion {
        native,
        host_file_changes,
        descendant_work_admitted,
        plan_edit,
        design_patch,
        plan_submit,
        plan_read,
        plan_question,
        question_answer,
        question_withdrawal,
        control_error,
        goal_control,
        dispatched_task_permit,
        dispatched_execution_id,
        dispatched_entry_id,
        structured_plan,
    } = output;
    // Native metadata and authorization fields are consumed by the existing idempotent state path.
    let _ = (
        native,
        descendant_work_admitted,
        plan_read,
        control_error,
        dispatched_task_permit,
        dispatched_execution_id,
        dispatched_entry_id,
        structured_plan,
    );
    anyhow::ensure!(
        matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            || (plan_edit.is_empty() && design_patch.is_empty() && plan_submit.is_none()),
        "planning effects are not authorized for this interaction"
    );
    anyhow::ensure!(
        usize::from(plan_submit.is_some())
            + usize::from(plan_question.is_some())
            + usize::from(question_answer.is_some())
            + usize::from(question_withdrawal.is_some())
            <= 1,
        "multiple terminal host controls cannot settle together"
    );
    let mut expected = Vec::new();
    for batch in batches.iter().filter(|_| !discarded_planning) {
        expected.extend(
            (0..batch.completion.plan_edit.len()).map(|ordinal| HostEffectId {
                batch_revision: batch.revision,
                kind: HostEffectKind::PlanEdit,
                ordinal,
            }),
        );
        expected.extend(
            (0..batch.completion.design_patch.len()).map(|ordinal| HostEffectId {
                batch_revision: batch.revision,
                kind: HostEffectKind::DesignPatch,
                ordinal,
            }),
        );
    }
    for batch in batches {
        expected.extend(
            (0..batch.completion.host_file_changes.len()).map(|ordinal| HostEffectId {
                batch_revision: batch.revision,
                kind: HostEffectKind::FileChange,
                ordinal,
            }),
        );
    }
    anyhow::ensure!(
        expected
            .iter()
            .filter(|id| id.kind == HostEffectKind::FileChange)
            .count()
            == host_file_changes.len(),
        "host file effects do not match their retained batch provenance"
    );
    anyhow::ensure!(
        expected
            .iter()
            .filter(|id| id.kind == HostEffectKind::PlanEdit)
            .count()
            == plan_edit.len()
            && expected
                .iter()
                .filter(|id| id.kind == HostEffectKind::DesignPatch)
                .count()
                == design_patch.len(),
        "host effect batches do not match the cumulative completion"
    );
    let terminal = if plan_submit.is_some() {
        Some(HostEffectKind::PlanSubmit)
    } else if plan_question.is_some() {
        Some(HostEffectKind::PlanQuestion)
    } else if question_answer.is_some() {
        Some(HostEffectKind::QuestionAnswer)
    } else if question_withdrawal.is_some() {
        Some(HostEffectKind::QuestionWithdrawal)
    } else {
        None
    };
    if let Some(kind) = terminal {
        let batch = batches
            .iter()
            .rev()
            .find(|batch| match kind {
                HostEffectKind::PlanSubmit => batch.completion.plan_submit.is_some(),
                HostEffectKind::PlanQuestion => batch.completion.plan_question.is_some(),
                HostEffectKind::QuestionAnswer => batch.completion.question_answer.is_some(),
                HostEffectKind::QuestionWithdrawal => {
                    batch.completion.question_withdrawal.is_some()
                }
                HostEffectKind::PlanEdit
                | HostEffectKind::DesignPatch
                | HostEffectKind::GoalEvidence
                | HostEffectKind::FileChange => false,
            })
            .context("terminal host effect has no batch provenance")?;
        expected.push(HostEffectId {
            batch_revision: batch.revision,
            kind,
            ordinal: 0,
        });
    }
    if goal_control.is_some() {
        let batch = batches
            .iter()
            .rev()
            .find(|batch| batch.completion.goal_control.is_some())
            .context("goal control has no host effect batch")?;
        expected.push(HostEffectId {
            batch_revision: batch.revision,
            kind: HostEffectKind::GoalEvidence,
            ordinal: 0,
        });
    }
    Ok(expected)
}

/// Omit only terminal effects whose exact retained batch has already been published.
fn discard_published_terminal_effects(
    output: &mut crate::provider::ProviderCompletion,
    batches: &[crate::provider::HostEffectBatch],
    cell: &crate::provider::session_execution::SettlementCell,
) -> Result<()> {
    use crate::provider::session_execution::{HostEffectId, HostEffectKind};
    let published = |kind| -> Result<bool> {
        let batch = batches.iter().rev().find(|batch| match kind {
            HostEffectKind::PlanSubmit => batch.completion.plan_submit.is_some(),
            HostEffectKind::PlanQuestion => batch.completion.plan_question.is_some(),
            HostEffectKind::QuestionAnswer => batch.completion.question_answer.is_some(),
            HostEffectKind::QuestionWithdrawal => batch.completion.question_withdrawal.is_some(),
            HostEffectKind::PlanEdit
            | HostEffectKind::DesignPatch
            | HostEffectKind::GoalEvidence
            | HostEffectKind::FileChange => false,
        });
        match batch {
            Some(batch) => Ok(cell.effect_published(HostEffectId {
                batch_revision: batch.revision,
                kind,
                ordinal: 0,
            })?),
            None => Ok(false),
        }
    };
    if published(HostEffectKind::PlanSubmit)? {
        output.plan_submit.take();
    }
    if published(HostEffectKind::PlanQuestion)? {
        output.plan_question.take();
    }
    if published(HostEffectKind::QuestionAnswer)? {
        output.question_answer.take();
    }
    if published(HostEffectKind::QuestionWithdrawal)? {
        output.question_withdrawal.take();
    }
    if let Some(batch) = batches
        .iter()
        .rev()
        .find(|batch| batch.completion.goal_control.is_some())
    {
        let id = HostEffectId {
            batch_revision: batch.revision,
            kind: HostEffectKind::GoalEvidence,
            ordinal: 0,
        };
        if cell.effect_published(id)? {
            output.goal_control.take();
        }
    }
    Ok(())
}

/// Identify the batch that owns explicit goal control, or the latest native evidence batch.
pub(super) fn goal_evidence_id(
    staged: &StagedHostCompletion,
) -> Result<crate::provider::session_execution::HostEffectId> {
    use crate::provider::session_execution::{HostEffectId, HostEffectKind};
    let batches = staged
        .batches
        .as_ref()
        .context("goal evidence has no batch provenance")?;
    let batch = if staged.output.goal_control.is_some() {
        batches
            .iter()
            .rev()
            .find(|batch| batch.completion.goal_control.is_some())
    } else {
        batches.last()
    }
    .context("goal evidence has no batch provenance")?;
    Ok(HostEffectId {
        batch_revision: batch.revision,
        kind: HostEffectKind::GoalEvidence,
        ordinal: 0,
    })
}

impl HarnessBroker {
    /// Apply a non-planning question control once and retain its exact presentation.
    pub(crate) fn apply_owned_question_effect(
        &mut self,
        interaction: &mut Exchange,
        staged: &mut StagedHostCompletion,
    ) -> Result<Option<AppliedQuestionEffect>> {
        use crate::provider::session_execution::{
            HostEffectId, HostEffectKind, HostEffectOutput, ResultEffectAdmission,
        };
        let effect = if let Some(question) = staged.output.plan_question.take() {
            Some(QuestionEffect::Ask(question.normalize()?))
        } else if let Some(answer) = staged.output.question_answer.take() {
            Some(QuestionEffect::Answer(answer))
        } else {
            staged
                .output
                .question_withdrawal
                .take()
                .map(QuestionEffect::Withdraw)
        };
        let Some(effect) = effect else {
            return Ok(None);
        };
        let kind = match &effect {
            QuestionEffect::Ask(_) => HostEffectKind::PlanQuestion,
            QuestionEffect::Answer(_) => HostEffectKind::QuestionAnswer,
            QuestionEffect::Withdraw(_) => HostEffectKind::QuestionWithdrawal,
        };
        let batch = staged
            .batches
            .as_ref()
            .and_then(|batches| {
                batches.iter().rev().find(|batch| match kind {
                    HostEffectKind::PlanQuestion => batch.completion.plan_question.is_some(),
                    HostEffectKind::QuestionAnswer => batch.completion.question_answer.is_some(),
                    HostEffectKind::QuestionWithdrawal => {
                        batch.completion.question_withdrawal.is_some()
                    }
                    HostEffectKind::PlanEdit
                    | HostEffectKind::DesignPatch
                    | HostEffectKind::PlanSubmit
                    | HostEffectKind::GoalEvidence
                    | HostEffectKind::FileChange => false,
                })
            })
            .context("question effect has no batch provenance")?;
        let id = HostEffectId {
            batch_revision: batch.revision,
            kind,
            ordinal: 0,
        };
        let cell = staged
            .settlement
            .as_ref()
            .context("question effect has no settlement owner")?;
        let events = match cell.begin_result_effect(id)? {
            ResultEffectAdmission::Applied(output) => {
                for node in output.nodes {
                    if !interaction
                        .node_list
                        .iter()
                        .any(|existing| existing.id() == node.id())
                    {
                        interaction.append_content_node(node);
                    }
                }
                if interaction.elicitation().is_none() && output.elicitation.is_some() {
                    interaction.set_elicitation(output.elicitation);
                    interaction.set_awaiting_input(output.awaiting_input);
                }
                if output.publication_drained {
                    Vec::new()
                } else {
                    output.events
                }
            }
            ResultEffectAdmission::Apply(mut guard) => {
                let node_start = interaction.node_list.len();
                let mut events = Vec::new();
                match effect {
                    QuestionEffect::Ask(question) => {
                        let plan_waiting = self.active_plan_awaits_input()?;
                        guard.begin_mutation();
                        if !plan_waiting {
                            interaction.append_content_node(ExchangeNode::QuestionPresented {
                                id: format!("{}:question:{}", interaction.id, Uuid::new_v4()),
                                question: question.clone().into(),
                                answer: None,
                            });
                        }
                        if !self.replace_active_elicitation(question.clone(), &mut events)? {
                            interaction.set_awaiting_input(true);
                            interaction.set_elicitation(Some(PlanElicitation::new(question)));
                            self.store
                                .save_interaction_question(interaction, self.clock.now_ms())?;
                            events.push(self.event("question", json!({"owner":"interaction","plan_id":self.current_plan_id()?,
                                "exchange_id":interaction.id,"elicitation":interaction.elicitation()}))?);
                        }
                    }
                    QuestionEffect::Answer(answer) => {
                        guard.begin_mutation();
                        self.answer_active_elicitation_from_model(answer, &mut events)?;
                    }
                    QuestionEffect::Withdraw(withdrawal) => {
                        guard.begin_mutation();
                        self.withdraw_active_elicitation(withdrawal, &mut events)?;
                    }
                }
                guard.commit_output(HostEffectOutput {
                    nodes: interaction
                        .node_list
                        .range(node_start..interaction.node_list.len())
                        .cloned()
                        .collect(),
                    events: events.clone(),
                    elicitation: interaction.elicitation().cloned(),
                    awaiting_input: interaction.awaiting_input(),
                    publication_drained: false,
                    plan_document: None,
                    continuing: None,
                    plan_record: None,
                })?;
                events
            }
        };
        if staged.refresh_elicitation {
            let owner = self
                .store
                .load_exchange_metadata(&interaction.id)?
                .context("question control lost its owning exchange")?;
            interaction.set_elicitation(owner.elicitation().cloned());
            interaction.set_awaiting_input(owner.awaiting_input());
        }
        let needs_publication = cell.pending_effect_publications()?.contains(&id);
        Ok(Some(AppliedQuestionEffect {
            id,
            events,
            needs_publication,
        }))
    }

    /// Read whether the current exchange must still receive its tool check results.
    pub(crate) fn exchange_waits_for_check_results(&self) -> Result<bool> {
        Ok(self.exchange_waiting_for_check_results()?.is_some())
    }

    /// Get the current exchange that still owns an undelivered check result.
    pub(crate) fn exchange_waiting_for_check_results(
        &self,
    ) -> Result<Option<crate::provider::ExchangeId>> {
        if !self.store.uses_event_history() {
            let Some(exchange) = self
                .store
                .exchange_in_state(&self.session.id, ExchangeState::Running)?
            else {
                return Ok(None);
            };
            return Ok((!self
                .check_runner
                .pending_exchange_checks(&self.store, &exchange)?
                .is_empty())
            .then(|| exchange.id.into()));
        }
        let current = self.store.current_exchange_state(&self.session.id)?;
        let Some(exchange) = &current.latest else {
            return Ok(None);
        };
        Ok((exchange.state == ExchangeState::Running
            && !self
                .store
                .pending_event_check_results(&self.session.id, &exchange.id)?
                .is_empty())
        .then(|| crate::provider::ExchangeId::from(exchange.id.as_str())))
    }

    /// Apply interaction admission and retain all presentation for ordered delivery.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn stage_admit_interaction(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        user_opening: Option<crate::exchange::ExchangeOpening>,
        selected: Option<&crate::provider::ExchangeId>,
        input: &ProviderInput,
        submission: &crate::provider::submission::Submission,
        decision: Option<crate::storage::TerminalExchangeDecision<'_>>,
    ) -> Result<(Exchange, bool, Vec<SessionEvent>, Vec<AppliedProviderEvent>)> {
        let submission_record = submission.record()?;
        let input_message_id = submission_record.input_message_id.clone();
        let now_ms = self.clock.now_ms();
        let admitted_prompt = admission.map(|value| value.prompt.as_str()).unwrap_or(text);
        let automatic_repair = admission.is_some_and(|value| value.automatic_owner.is_some());
        if automatic_repair {
            let mut previous = self
                .store
                .latest_exchange(&self.session.id)?
                .context("automatic repair has no originating exchange")?;
            anyhow::ensure!(
                previous.check_owner.as_ref()
                    == admission.and_then(|value| value.check_owner.as_ref()),
                "automatic repair check ownership changed"
            );
            previous.repair_checks(now_ms)?;
            self.store.save_exchange(&previous)?;
        }
        let opening = user_opening
            .as_ref()
            .or_else(|| admission.map(|value| &value.opening));
        let session_title = match opening {
            Some(crate::exchange::ExchangeOpening::TaskStarted { start }) => start.title.as_str(),
            _ => admitted_prompt,
        };
        // A saved legacy exchange can already be closed with check results still outstanding.
        let waiting = if !self.store.uses_event_history()
            && selected.is_none()
            && matches!(self.input_purpose, crate::input::InputPurpose::User)
            && let Some(crate::exchange::ExchangeOpening::User { content }) = opening
            && matches!(
                admission,
                Some(ExchangeAdmission {
                    automatic_owner: None,
                    plan_event_id: None,
                    agent_run_id: None,
                    check_owner: None,
                    ..
                })
            )
            && let Some(mut previous) = self.store.latest_exchange(&self.session.id)?
            && previous.state() == ExchangeState::Complete
            && previous.disposition() == crate::exchange::HistoryDisposition::Current
            && !self
                .check_runner
                .pending_exchange_checks(&self.store, &previous)?
                .is_empty()
        {
            previous.continue_check_result(now_ms)?;
            let (intent, label) = content.exchange_input();
            previous.append_input(intent, label, now_ms)?;
            Some(previous)
        } else {
            None
        };
        let joined = waiting.is_some();
        let (mut interaction, new_interaction, events, mut effects) = match waiting {
            Some(exchange) => (exchange, false, Vec::new(), Vec::new()),
            None => self.stage_interaction_for_turn(
                admitted_prompt,
                session_title,
                admission.is_some() && !automatic_repair,
                now_ms,
                selected,
            )?,
        };
        let continuing = !new_interaction && !joined;
        let continuing_completed = decision.is_some() && interaction.is_finished();
        let delivers_check = matches!(
            input.turn().kind(),
            forge_provider_api::forge::TurnKind::CheckResult { .. }
        );
        let question_discussion = self.store.uses_event_history()
            && selected.is_some()
            && matches!(
                input.turn().kind(),
                forge_provider_api::forge::TurnKind::PendingQuestions {
                    scope: forge_provider_api::forge::PendingScope::Conversation,
                    ..
                }
            )
            && interaction
                .elicitation()
                .is_some_and(|question| question.clarification_active);
        let selected_user_resume = selected.is_some()
            && !delivers_check
            && !question_discussion
            && submission_record.is_user_input()
            && input_message_id.is_some();
        let selected_check_resume = if self.store.uses_event_history() {
            selected_user_resume || delivers_check
        } else {
            selected_user_resume && self.exchange_waiting_for_check_results()?.as_ref() == selected
        };
        if selected_check_resume {
            anyhow::ensure!(
                selected.is_some_and(|owner| owner.as_str() == interaction.id)
                    && interaction.session_id == self.session.id
                    && interaction.is_parked()
                    && interaction.disposition() == crate::exchange::HistoryDisposition::Current,
                "check delivery or steering requires its original parked exchange"
            );
            if selected_user_resume {
                anyhow::ensure!(
                    self.exchange_waiting_for_check_results()?.as_ref() == selected,
                    "steering lost its exchange waiting for checks"
                );
            }
        }
        let selected_workflow_resume = selected.is_some()
            && admission.is_none()
            && self.store.uses_event_history()
            && (mode == PromptMode::GoalContinuation
                || (matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                    && interaction.is_parked()));
        let resume = (continuing
            && (mode == PromptMode::Chat
                || selected_workflow_resume
                || selected_check_resume
                || question_discussion
                || decision.is_some())
            && !automatic_repair
            && admission.is_none_or(|admission| {
                admission.plan_event_id.is_none()
                    && admission.agent_run_id.is_none()
                    && admission.check_owner.is_none()
            }))
        .then(|| {
            crate::exchange::ExchangeResumePredecessor::capture(
                &interaction,
                input.turn().restarted_steering_ids(),
                submission.receipt_id(),
            )
        });
        use crate::storage::TerminalExchangeDecision;
        if let Some(decision) = &decision {
            anyhow::ensure!(
                resume.is_some(),
                "the decision did not select a retained exchange"
            );
            match decision {
                TerminalExchangeDecision::RequiredAnswer(question) => {
                    interaction.continue_required_question(question, now_ms)?;
                }
                TerminalExchangeDecision::PlanReview { .. } => interaction.revise_plan(now_ms)?,
            }
        } else if continuing {
            interaction.resume(now_ms)?;
        }
        if continuing_completed {
            interaction.checkpoint_after = None;
            interaction.checkpoint_diff_text = None;
            interaction.attributed_matches_checkpoint = false;
        }
        // Internal continuations have their own journal record but no new user input identity.
        // Keep the originating input link when they resume the same retained exchange.
        if !joined && !selected_check_resume && decision.is_none() {
            interaction.input_message_id = input_message_id.or(interaction.input_message_id);
        }
        interaction.approval_mode = Some(self.session.approval_mode);
        if new_interaction {
            let access = self.foreground_access(self.session.access.clone());
            interaction.opening_access_label = Some(access.abbreviation().to_owned());
        }
        if new_interaction && let Some(admission) = admission {
            interaction.opening = user_opening.unwrap_or_else(|| admission.opening.clone());
            if self.check_setup {
                interaction.check_setup = Some(crate::checks::CheckSetupState::Discovery);
            } else if mode == PromptMode::Chat {
                interaction.check_setup = self.continued_check_setup(admission)?;
            }
            interaction.check_owner.clone_from(&admission.check_owner);
            if let Some(run_id) = admission.agent_run_id.as_deref()
                && let Some(run) = self.agent_registry.get(run_id).cloned()
            {
                self.agent_registry.execution_mut(run_id).parent_exchange_id =
                    Some(interaction.id.clone());
                self.store.save_agent_run(&run)?;
                self.agent_registry.insert(run);
            }
            if interaction.checklist.is_none() && self.current_execution()?.is_some() {
                interaction.checklist = self
                    .store
                    .latest_exchange(&self.session.id)?
                    .and_then(|previous| previous.checklist);
            }
        }
        if new_interaction
            && let Some(task) = self.task_controller.current()?
            && matches!(&task.workflow, crate::task::WorkflowSnapshot::Implement { execution } if execution.record.baseline_checkpoint.is_none())
            && let Some(checkpoint) = interaction.checkpoint_before.clone()
        {
            self.task_controller.apply(
                &mut self.store,
                &task.permit(),
                crate::task::TaskEvent::ExecutionBaselineCaptured(checkpoint),
                now_ms,
            )?;
        }
        for input_id in input.turn().restarted_steering_ids() {
            interaction.bind_restarted_steering(input_id, submission.receipt_id().clone())?;
        }
        interaction.resume(self.clock.now_ms())?;
        if let Some(decision) = decision {
            let previous = resume.as_ref().context("missing decision predecessor")?;
            self.store.save_terminal_exchange_resume(
                &interaction,
                previous,
                decision,
                &submission_record,
            )?;
        } else if let Some(previous) = &resume
            && question_discussion
        {
            self.store
                .save_question_discussion_resume(&interaction, previous)?;
        } else if let Some(previous) = &resume
            && (interaction.elicitation().is_none() || selected_check_resume)
        {
            self.store.save_resumed_exchange(&interaction, previous)?;
        } else if let Some(decision) = admission.and_then(|value| value.plan_event_id.as_deref()) {
            self.store.save_revision_exchange(&interaction, decision)?;
        } else if new_interaction && self.store.uses_event_history() {
            self.store
                .save_event_exchange_opening_with_receipt(&interaction, submission)?;
        } else {
            self.store.save_exchange(&interaction)?;
        }
        effects.push(self.prepare_prompt_admission(true)?);
        if let Some(owner) = admission.and_then(|value| value.automatic_owner.as_deref()) {
            let mut automatic =
                crate::checks::AutomaticChecks::open(&self.check_runner.root, owner)?;
            automatic.repair_exchange = Some(interaction.id.clone());
            automatic.save()?;
        }
        let ordinary_root = new_interaction
            && mode == PromptMode::Chat
            && selected.is_none()
            && matches!(self.input_purpose, crate::input::InputPurpose::User)
            && matches!(
                interaction.opening,
                crate::exchange::ExchangeOpening::User {
                    content: crate::input::UserInputContent::UserText { .. }
                }
            )
            && matches!(
                admission,
                Some(ExchangeAdmission {
                    check_owner: None,
                    automatic_owner: None,
                    plan_event_id: None,
                    agent_run_id: None,
                    ..
                })
            );
        let retained = if ordinary_root {
            self.prepare_root_opening(&interaction)?
        } else if let Some(previous) = resume {
            self.prepare_root_resume(&interaction, &previous)?
        } else {
            None
        };
        let retained_admission = retained.is_some();
        effects.push(match retained {
            Some(patch) => AppliedProviderEvent::Timeline(patch),
            None if new_interaction => {
                let admitted = self.load_committed_live_interaction(&interaction)?;
                AppliedProviderEvent::Timeline(self.present_admitted_interaction(admitted)?)
            }
            None => AppliedProviderEvent::Timeline(
                self.reconcile_committed_live_interaction(&interaction)?,
            ),
        });
        self.trace.record(
            &self.session.id,
            "turn.state",
            json!({
                "exchange_id":interaction.id,"message_id":interaction.input_message_id,
                "from_state":"queued","to_state":"working",
            }),
        );
        if mode == PromptMode::Plan || admission.is_some_and(|value| value.plan_event_id.is_some())
        {
            effects.push(AppliedProviderEvent::Timeline(self.reconcile_timeline()?));
        }
        self.session.active_task = self.task_controller.current()?;
        let snapshot = if retained_admission {
            self.observer.publish_opening_state(self, &interaction)?
        } else {
            self.snapshot()?
        };
        effects.push(AppliedProviderEvent::Update(
            SessionUpdate::ExecutionState {
                snapshot: Box::new(snapshot),
            },
        ));
        Ok((interaction, new_interaction, events, effects))
    }

    /// Give the live timeline its own addressed record of a committed fresh opening.
    fn prepare_root_opening(&self, source: &Exchange) -> Result<Option<TimelinePatch>> {
        let mut exchange = self
            .store
            .load_exchange_metadata(&source.id)?
            .context("committed root opening is missing")?;
        exchange.output_store = Some(self.data_root.clone());
        let status = self.live_interaction_status(Some(source))?;
        self.presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .admit_root_exchange(
                exchange,
                &status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )
    }

    /// Project a committed ordinary resume using its retained lifecycle predecessor.
    fn prepare_root_resume(
        &self,
        source: &Exchange,
        previous: &crate::exchange::ExchangeResumePredecessor<'_>,
    ) -> Result<Option<TimelinePatch>> {
        let status = self.live_interaction_status(Some(source))?;
        self.presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .resume_root_exchange(
                source,
                previous,
                &status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )
    }

    pub(super) async fn run_interaction_input_inner(
        &mut self,
        text: String,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
        input: ProviderInput,
    ) -> Result<(Value, Vec<SessionEvent>)> {
        let (sink, updates) = publication::channel();
        let dispatch = self.begin_local_interaction_dispatch(text, mode, admission, input, sink)?;
        let result = self.drive_local_foreground(dispatch, updates).await?;
        let value = result.response.result().cloned().ok_or_else(|| {
            anyhow::anyhow!(
                "local foreground dispatch failed: {:?}",
                result.response.error()
            )
        })?;
        Ok((value, result.event))
    }

    /// Persist an authenticated host file effect without recreating native tool activity.
    pub(super) fn commit_host_file_change(
        &mut self,
        interaction: &mut Exchange,
        change: &crate::tools::lsp::HostFileChange,
        id: crate::provider::session_execution::HostEffectId,
        cell: Option<&Arc<crate::provider::session_execution::SettlementCell>>,
        retain_completion: bool,
    ) -> Result<()> {
        use crate::provider::session_execution::{HostEffectOutput, ResultEffectAdmission};
        let guard = match cell.map(|cell| cell.begin_result_effect(id)).transpose()? {
            Some(ResultEffectAdmission::Apply(guard)) => Some(guard),
            Some(ResultEffectAdmission::Applied(_)) => None,
            None => None,
        };
        let mut guard = guard;
        if change.scope.owner().agent_id().as_str() == interaction.agent_id
            && change.scope.owner().session_id().as_str() == interaction.session_id
        {
            interaction.commit_host_file_change(change, |staged, edit| {
                if let Some(guard) = &mut guard {
                    guard.begin_mutation();
                }
                self.store
                    .save_addressed_host_file_change(staged, edit, retain_completion)
            })?;
        } else {
            if let Some(guard) = &mut guard {
                guard.begin_mutation();
            }
            self.record_observed_host_file_change(None, change)?;
        }
        if let Some(guard) = guard {
            guard.commit_output(HostEffectOutput {
                nodes: Vec::new(),
                events: Vec::new(),
                elicitation: None,
                awaiting_input: false,
                publication_drained: true,
                plan_document: None,
                continuing: None,
                plan_record: None,
            })?;
        }
        change.recorded()?;
        Ok(())
    }

    /// Apply completion metadata and derive the exact host effect set under broker ownership.
    pub(crate) fn stage_host_completion(
        &mut self,
        interaction: &mut Exchange,
        mut output: crate::provider::ProviderCompletion,
        mut mode: PromptMode,
    ) -> Result<Box<StagedHostCompletion>> {
        let settlement = self.host_settlement();
        let mut batches = settlement.as_ref().map(|cell| cell.batches()).transpose()?;
        if let Some(batches) = &mut batches {
            discard_rejected_host_effects(&mut output, batches);
        }
        let current = self.task_controller.current()?;
        let mut discarded_planning = false;
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            && output
                .dispatched_task_permit
                .as_ref()
                .is_some_and(|permit| permit.validate(current.as_ref()).is_err())
        {
            discarded_planning = true;
            output.plan_edit.clear();
            output.design_patch.clear();
            output.plan_read = None;
            output.plan_submit = None;
            output.plan_question = None;
            output.question_answer = None;
            output.question_withdrawal = None;
            output.control_error = None;
            mode = PromptMode::Chat;
        }
        self.trace.record(
            &self.session.id,
            "model.completed",
            serde_json::to_value(&output)?,
        );
        if let Some(context_usage) = output
            .metrics
            .context_usage
            .as_ref()
            .and_then(crate::session::ContextUsage::from_report)
        {
            self.session.context_usage = Some(context_usage);
            self.context_usage_fresh = true;
        }
        if let Some(identity) = &output.provider_session_id {
            self.retain_session_identity(
                &crate::provider::ThreadOwner::root(&self.session.id),
                identity,
            )?;
        }
        self.session.provider_checkpoint_id = output.provider_checkpoint_id.clone();
        if let Some(checkpoint) = &output.provider_checkpoint_id {
            interaction.provider_checkpoint_id = Some(checkpoint.clone());
        }
        if !output.runtime.provider.is_empty() {
            self.session.provider_label = output.runtime.provider.clone();
        }

        if let Some(batches) = &batches {
            for batch in batches {
                for (ordinal, change) in batch.completion.host_file_changes.iter().enumerate() {
                    self.commit_host_file_change(
                        interaction,
                        change,
                        crate::provider::session_execution::HostEffectId {
                            batch_revision: batch.revision,
                            kind: crate::provider::session_execution::HostEffectKind::FileChange,
                            ordinal,
                        },
                        settlement.as_ref(),
                        true,
                    )?;
                }
            }
        } else {
            for change in &output.host_file_changes {
                interaction.commit_host_file_change(change, |staged, edit| {
                    self.store
                        .save_addressed_host_file_change(staged, edit, true)
                })?;
                change.recorded()?;
            }
        }

        if let Some(control_error) = output.control_error.take() {
            anyhow::bail!(control_error);
        }

        if let (Some(cell), Some(batches)) = (&settlement, &batches) {
            discard_published_terminal_effects(&mut output, batches, cell)?;
        }
        let elicitation_control_count = usize::from(output.plan_question.is_some())
            + usize::from(output.question_answer.is_some())
            + usize::from(output.question_withdrawal.is_some());
        let refresh_elicitation =
            interaction.elicitation().is_some() && elicitation_control_count > 0;
        anyhow::ensure!(
            elicitation_control_count <= 1,
            "provider turn emitted multiple Harness question control actions"
        );
        if mode == PromptMode::Plan {
            anyhow::ensure!(
                output.question_answer.is_none() && output.question_withdrawal.is_none(),
                "planning generation cannot answer or withdraw a pending question"
            );
        }

        let expected_effects = match &batches {
            Some(batches) => applicable_host_effects(&output, batches, mode, discarded_planning)?,
            None => Vec::new(),
        };
        Ok(Box::new(StagedHostCompletion {
            output,
            mode,
            settlement,
            batches,
            expected_effects,
            refresh_elicitation,
        }))
    }
}

#[cfg(test)]
mod receipt_tests {
    use super::*;

    async fn started_receipt_exchange(
        broker: &mut HarnessBroker,
        text: &str,
    ) -> Result<(Exchange, crate::provider::TurnAddress)> {
        let (mut exchange, _, _) = broker
            .test_stage_interaction_for_turn(text, true, 100)
            .await?;
        let scope = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root(&broker.session.id),
            exchange.id.clone(),
        );
        let address = crate::provider::test_support::address(&scope);
        let event = crate::provider::ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(
                100,
            )),
        };
        if broker.store.uses_event_history() {
            broker.store.save_event_exchange_opening(&exchange)?;
            crate::storage::test::seed_event_turn_request(&broker.store, &scope, 100)?;
            let start = exchange
                .observe_provider_evidence(&scope.into(), &event, 100, Vec::new())?
                .turn_start
                .context("fixture turn did not start")?;
            assert!(broker.store.save_native_turn_start(&exchange, &start)?);
        } else {
            exchange.observe_provider_event(&scope.into(), &event, 100)?;
            broker.store.save_exchange(&exchange)?;
        }
        Ok((exchange, address))
    }

    /// Keep mutation exclusion after a failed save and acknowledge only the successful retry.
    #[tokio::test]
    async fn failed_file_change_save_retains_reservation_and_unsaved_state() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let (mut exchange, address) =
            started_receipt_exchange(&mut broker, "Record committed rename").await?;
        let original_prompt = exchange.prompt.as_ptr();
        let indexed = broker.store.uses_event_history();
        if indexed {
            let result = forge_provider_api::TurnResult::new(
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                150,
                None,
                Vec::new(),
                Vec::new(),
                Some(forge_provider_api::CheckpointId::new(
                    "committed-checkpoint",
                )?),
            )?;
            let completed =
                crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
            let observation = crate::provider::test_support::native_event(
                address.scope.clone(),
                crate::provider::ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: crate::provider::TurnEvent::Completed(completed),
                },
            );
            assert!(matches!(
                broker.commit_terminal_evidence(&mut exchange, &observation)?,
                Some(super::super::AddressedTerminal::Committed(_))
            ));
        }
        let retained_clock = broker
            .store
            .load_exchange(&exchange.id)?
            .context("fixture exchange disappeared")?
            .clock;
        let change = crate::tools::lsp::HostFileChange {
            reservation: Some(crate::checks::MutationReservation::acquire(
                &(workspace.path()).join("harness-state"),
                workspace.path(),
            )?),
            scope: address.scope,
            call_id: forge_provider_api::control::ToolCallId::new("rename")?,
            native_item_id: None,
            changes: Default::default(),
        };
        let database = crate::storage::test::raw_connection(data.path())?;
        database.execute_batch(if indexed {
            "CREATE TRIGGER refuse_file_change BEFORE INSERT ON session_event
             WHEN NEW.kind = 'host_file_recorded'
             BEGIN SELECT RAISE(ABORT,'file change refused'); END;"
        } else {
            "CREATE TRIGGER refuse_file_change BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'file change refused'); END;"
        })?;
        let completion = || ProviderCompletion {
            native: forge_provider_api::completion::ProviderCompletion {
                provider_checkpoint_id: Some("committed-checkpoint".into()),
                ..Default::default()
            },
            host_file_changes: vec![change.clone()],
            ..Default::default()
        };
        let error = broker
            .stage_host_completion(&mut exchange, completion(), PromptMode::Chat)
            .err()
            .context("failed storage unexpectedly acknowledged the mutation")?;
        assert!(format!("{error:#}").contains("file change refused"));
        assert!(exchange.host_file_changes.is_empty());
        assert!(
            broker
                .store
                .load_exchange(&exchange.id)?
                .context("original exchange disappeared")?
                .host_file_changes
                .is_empty()
        );
        assert!(
            crate::checks::CheckReservation::acquire(
                &(workspace.path()).join("harness-state"),
                workspace.path(),
                crate::checks::CheckPurpose::Verify
            )
            .is_err()
        );
        database.execute_batch(if indexed {
            "DROP TRIGGER refuse_file_change;
             CREATE TRIGGER protect_tool_timing BEFORE INSERT ON session_event
             WHEN NEW.kind IN ('exchange_clock_changed', 'turn_timing', 'tool_state_changed')
             BEGIN SELECT RAISE(ABORT,'host file effect resynchronized timing payload'); END;"
        } else {
            "DROP TRIGGER refuse_file_change;
             CREATE TRIGGER protect_tool_timing BEFORE UPDATE OF payload ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'host file effect resynchronized timing payload'); END;"
        })?;
        broker.stage_host_completion(&mut exchange, completion(), PromptMode::Chat)?;
        assert_eq!(exchange.host_file_changes, vec![change.clone()]);
        assert_eq!(exchange.prompt.as_ptr(), original_prompt);
        let retained = broker
            .store
            .load_exchange(&exchange.id)?
            .context("recorded exchange disappeared")?;
        assert_eq!(retained.host_file_changes, vec![change]);
        assert_eq!(
            retained.clock,
            if indexed {
                retained_clock
            } else {
                exchange.clock
            }
        );
        assert_eq!(
            retained.provider_checkpoint_id.as_deref(),
            Some("committed-checkpoint")
        );
        let _verification = crate::checks::CheckReservation::acquire(
            &(workspace.path()).join("harness-state"),
            workspace.path(),
            crate::checks::CheckPurpose::Verify,
        )?;
        Ok(())
    }

    /// A routing thread is not durable history, and absent terminal metadata cannot erase known history.
    #[tokio::test]
    async fn turn_routes_and_absent_completion_preserve_native_history() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let (mut exchange, _) =
            started_receipt_exchange(&mut broker, "Retain native history").await?;
        assert!(
            broker.session.provider_session_id.is_none(),
            "turn routing created durable native history"
        );
        broker.session.provider_session_id = Some("known-native-history".into());
        broker.save_session()?;
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("known-native-history")
        );
        let completion = ProviderCompletion {
            native: forge_provider_api::completion::ProviderCompletion {
                capability: broker.capability.clone(),
                ..Default::default()
            },
            ..Default::default()
        };
        broker.stage_host_completion(&mut exchange, completion, PromptMode::Chat)?;
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("known-native-history")
        );
        assert_eq!(
            broker
                .store
                .load_session(&broker.session.id)?
                .unwrap()
                .provider_session_id
                .as_deref(),
            Some("known-native-history")
        );
        Ok(())
    }

    #[test]
    fn rejected_callback_cannot_reappear_in_stale_terminal_effects() -> Result<()> {
        let rejected = crate::provider::HostEffectBatch::new(
            1,
            ProviderCompletion {
                plan_edit: vec![serde_json::from_value(
                    json!({"plan_id":"plan", "expected_version":1,
                "plan":{"title":"must not apply"}}),
                )?],
                ..Default::default()
            },
        );
        let retained = crate::provider::HostEffectBatch::new(
            2,
            ProviderCompletion {
                plan_submit: Some(crate::provider::PlanSubmitRequest {
                    reason: None,
                    plan_id: "plan".into(),
                    expected_version: 1,
                    authoring_snapshot: None,
                    resolution_remaining: None,
                }),
                ..Default::default()
            },
        );
        let mut snapshot = vec![rejected.clone(), retained];
        let mut output = crate::provider::HostEffectBatch::active_completion(&snapshot).unwrap();
        rejected.reject();
        discard_rejected_host_effects(&mut output, &mut snapshot);
        assert!(output.plan_edit.is_empty());
        assert!(output.plan_submit.is_some());
        let expected = applicable_host_effects(&output, &snapshot, PromptMode::Plan, false)?;
        assert_eq!(expected.len(), 1);
        assert_eq!(expected[0].batch_revision, 2);
        assert_eq!(
            expected[0].kind,
            crate::provider::session_execution::HostEffectKind::PlanSubmit
        );
        Ok(())
    }
}
