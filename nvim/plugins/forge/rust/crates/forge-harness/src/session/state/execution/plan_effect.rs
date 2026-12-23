use crate::session::planning::WorkspaceDesign;
use crate::session::provider::session_execution::{
    HostEffectAdmission, HostEffectGuard, HostEffectId, HostEffectOutput, ResultEffectAdmission,
    SettlementCell,
};
use crate::session::state::*;

/// An ordered semantic mutation, prepared against one admitted plan authority.
pub(crate) enum PlanMutation {
    Edit(Box<crate::session::planning::PlanEditRequest>),
    Design(crate::session::planning::DesignPatchRequest),
}

/// Own a plan mutation and its receipt while the session state is available to other requests.
pub(crate) struct PlanMutationJob {
    pub(crate) store: Arc<crate::session::planning::PlanFileStore>,
    pub(crate) session_id: String,
    pub(crate) workspace: PathBuf,
    pub(crate) plan: PlanRecord,
    pub(crate) mutation: PlanMutation,
    pub(crate) id: HostEffectId,
    pub(crate) cell: Arc<SettlementCell>,
    pub(crate) task_controller: Arc<crate::session::tasks::SessionTaskController>,
    pub(crate) permit: crate::session::tasks::TaskPermit,
    pub(crate) now_ms: i64,
}

/// Retain a successful write's guard until durable plan metadata is committed.
pub(crate) enum PlanMutationResult {
    Applied(Box<Option<PlanRecord>>),
    Written {
        before: Box<PlanRecord>,
        plan: Box<PlanRecord>,
        document: Box<crate::session::planning::PlanDocument>,
        guard: HostEffectGuard,
    },
}

/// Validate and render a submitted plan without retaining session state or task authority locks.
pub(crate) struct PlanSubmissionJob {
    pub(crate) store: Arc<crate::session::planning::PlanFileStore>,
    pub(crate) session_id: String,
    pub(crate) workspace: PathBuf,
    pub(crate) plan: PlanRecord,
    pub(crate) request: crate::session::provider::PlanSubmitRequest,
    pub(crate) id: HostEffectId,
    pub(crate) cell: Arc<SettlementCell>,
    pub(crate) task_controller: Arc<crate::session::tasks::SessionTaskController>,
    pub(crate) permit: crate::session::tasks::TaskPermit,
}

/// Keep a submitted revision's receipt until its metadata and presentation are durable.
pub(crate) enum PlanSubmissionResult {
    Applied(Box<HostEffectOutput>),
    Written(Box<PlanSubmissionWrite>),
}

/// Publish the events and optional source-tail change produced by a committed submission.
pub(crate) struct CommittedPlanSubmission {
    pub(in crate::session::state) events: Vec<SessionEvent>,
    pub(in crate::session::state) projection: Option<PlanSubmissionProjection>,
}

/// Identify which source rows and durable lifecycle event the live timeline can append.
pub(in crate::session::state) struct PlanSubmissionProjection {
    pub(in crate::session::state) source_start: usize,
    pub(in crate::session::state) lifecycle: PlanLifecycleRecord,
}

/// Retain one submitted revision and its receipt through host commit.
pub(crate) struct PlanSubmissionWrite {
    before: Box<PlanRecord>,
    plan: Box<PlanRecord>,
    document: Box<crate::session::planning::PlanDocument>,
    rendered: crate::session::planning::RenderedPlan,
    digest: String,
    diff_text: String,
    declaration: Option<crate::session::DeclarationRevision>,
    warnings: Vec<crate::session::planning::PlanViolation>,
    /// Saved review comments of the document this revision replaces.
    review_comments: crate::session::planning::review_delivery::ReviewCommentSnapshot,
    guard: HostEffectGuard,
}

/// Normalize a plan question and reserve its identity without retaining session state.
pub(crate) struct PlanQuestionJob {
    pub(crate) store: Arc<crate::session::planning::PlanFileStore>,
    pub(crate) session_id: String,
    pub(crate) plan: PlanRecord,
    pub(crate) question: crate::session::planning::PlanQuestionSet,
    pub(crate) id: HostEffectId,
    pub(crate) cell: Arc<SettlementCell>,
}

pub(crate) enum PlanQuestionResult {
    Applied(Box<HostEffectOutput>),
    Prepared {
        before: Box<PlanRecord>,
        document: Box<crate::session::planning::PlanDocument>,
        question: crate::session::planning::PlanQuestionSet,
        guard: HostEffectGuard,
    },
}

impl PlanQuestionJob {
    pub(crate) async fn run(self) -> Result<PlanQuestionResult> {
        if let Some(output) = self.cell.applied_result(self.id)? {
            return Ok(PlanQuestionResult::Applied(output));
        }
        let document = self
            .store
            .read_working_document(&self.session_id, &self.plan.id)?;
        let digest = forge_plan::digest_serialized(&document)?;
        let guard = match self.cell.begin_plan_result_effect(
            self.id,
            &self.plan.id,
            document.version,
            &digest,
        )? {
            ResultEffectAdmission::Applied(output) => {
                return Ok(PlanQuestionResult::Applied(output));
            }
            ResultEffectAdmission::Apply(guard) => guard,
        };
        let question = self.question.normalize()?;
        Ok(PlanQuestionResult::Prepared {
            before: Box::new(self.plan),
            document: Box::new(document),
            question,
            guard,
        })
    }
}

impl PlanSubmissionJob {
    /// Validate before fencing, then commit only the prepared CAS under task authority.
    pub(crate) async fn run(self) -> Result<PlanSubmissionResult> {
        if let Some(output) = self.cell.applied_result(self.id)? {
            return Ok(PlanSubmissionResult::Applied(output));
        }
        let before = self.plan.clone();
        crate::error::ensure!(
            self.request.plan_id == self.plan.id,
            "submitted plan id does not match active plan"
        );
        let deadline = crate::session::planning::resolution_deadline::ResolutionDeadline::new(
            self.request
                .resolution_remaining
                .unwrap_or(crate::session::planning::resolution_deadline::LIMIT),
        );
        let cache = self.store.analysis.clone();
        Box::pin(cache.scope(self.prepare(before, deadline))).await
    }

    async fn prepare(
        self,
        before: PlanRecord,
        deadline: crate::session::planning::resolution_deadline::ResolutionDeadline,
    ) -> Result<PlanSubmissionResult> {
        let Self {
            store,
            session_id,
            workspace,
            mut plan,
            request,
            id,
            cell,
            task_controller,
            permit,
        } = self;
        let original = store.read_working_document(&session_id, &plan.id)?;
        crate::error::ensure!(
            original.version == request.expected_version,
            "plan version changed before submission validation"
        );
        let digest = forge_plan::digest_serialized(&original)?;
        let mut guard =
            match cell.begin_plan_result_effect(id, &plan.id, original.version, &digest)? {
                ResultEffectAdmission::Applied(output) => {
                    return Ok(PlanSubmissionResult::Applied(output));
                }
                ResultEffectAdmission::Apply(guard) => guard,
            };
        // Keep the tool's validation evidence when it submitted a sealed authoring snapshot.
        let source = match request.authoring_snapshot {
            Some(snapshot) => {
                crate::session::planning::PlanSubmissionSource::AuthoringSnapshot(snapshot)
            }
            None => {
                let mut document = original.clone();
                if let Some(design) = &mut document.design {
                    *design = deadline
                        .wait(design.validated_with_preferences(
                            &workspace,
                            &document.title,
                            Some(store.settings_root()),
                        ))
                        .await?
                        .into_design();
                }
                crate::session::planning::PlanSubmissionSource::Document(Box::new(document))
            }
        };
        let previous = if plan.model_revision == 0 {
            None
        } else {
            Some(store.read_submitted_document(&session_id, &plan.id, plan.model_revision)?)
        };
        let revision = plan
            .model_revision
            .checked_add(1)
            .context("plan revision exhausted")?;
        let prepare_store = store.clone();
        let prepare_session = session_id.clone();
        let prepare_plan = plan.id.clone();
        let prepared = deadline
            .process(move || {
                prepare_store.prepare_submission(
                    &prepare_session,
                    &prepare_plan,
                    revision,
                    request.expected_version,
                    &original,
                    source,
                )
            })
            .await?;
        let warnings = prepared.warnings();
        let review_comments = store.review_comment_snapshot(&session_id, &plan.id)?;
        deadline.remaining()?;
        guard.begin_mutation();
        let result = task_controller
            .commit_plan_write(&permit, || store.commit_prepared_submission(prepared));
        let (document, rendered, digest) = match result {
            Ok(result) => result,
            Err(error) => {
                if matches!(
                    error.kind(),
                    crate::error::HarnessError::WorkingDocumentChanged(_)
                ) || matches!(error.kind(), crate::error::HarnessError::StaleTask(_))
                {
                    return Err(error.after_cleanup(guard.cancel_definite()));
                }
                return Err(error);
            }
        };
        plan.model_revision = revision;
        let (diff_text, declaration) = if let Some(design) = &document.design {
            let delta = crate::session::planning::revision::DeclarationDelta::between(
                previous.as_ref(),
                design,
            )?;
            (
                delta.files,
                Some(crate::session::DeclarationRevision {
                    reason: request.reason,
                    plan_id: plan.id.clone(),
                    revision,
                    document_diff: delta.document,
                    baseline_paths: delta.baseline_paths,
                }),
            )
        } else {
            let previous_markdown = previous
                .as_ref()
                .map(|document| crate::session::planning::render_plan_at(document, &workspace))
                .transpose()?
                .map(|rendered| rendered.markdown)
                .unwrap_or_default();
            (
                crate::session::planning::render_plan_delta(
                    &plan.working_path,
                    &previous_markdown,
                    &rendered.markdown,
                ),
                None,
            )
        };
        Ok(PlanSubmissionResult::Written(Box::new(
            PlanSubmissionWrite {
                before: Box::new(before),
                plan: Box::new(plan),
                document: Box::new(document),
                rendered,
                digest,
                diff_text,
                declaration,
                warnings,
                review_comments,
                guard,
            },
        )))
    }
}

/// Retain ordered plan mutations and the task authority advanced by their own commits.
pub(crate) struct PlanMutationQueue {
    plan: PlanRecord,
    permit: crate::session::tasks::TaskPermit,
    entry_id: Option<crate::session::tasks::TaskInputId>,
    cell: Arc<SettlementCell>,
    pending: std::collections::VecDeque<(HostEffectId, PlanMutation)>,
    in_flight: bool,
}

impl PlanMutationQueue {
    pub(crate) fn permit(&self) -> &crate::session::tasks::TaskPermit {
        &self.permit
    }
    pub(crate) fn plan(&self) -> &PlanRecord {
        &self.plan
    }
    /// Consume only the edits represented by this completion's retained batch provenance.
    pub(crate) fn new(
        staged: &mut interaction::StagedHostCompletion,
        plan: PlanRecord,
        permit: crate::session::tasks::TaskPermit,
    ) -> Result<Self> {
        let cell = staged
            .settlement
            .clone()
            .context("plan mutation has no settlement owner")?;
        let batches = staged
            .batches
            .as_ref()
            .context("plan mutation has no batch provenance")?;
        let edits: Vec<_> = batches
            .iter()
            .flat_map(|batch| {
                (0..batch.completion.plan_edit.len()).map(move |ordinal| HostEffectId {
                    batch_revision: batch.revision,
                    kind: crate::session::provider::session_execution::HostEffectKind::PlanEdit,
                    ordinal,
                })
            })
            .collect();
        let designs: Vec<_> = batches
            .iter()
            .flat_map(|batch| {
                (0..batch.completion.design_patch.len()).map(move |ordinal| HostEffectId {
                    batch_revision: batch.revision,
                    kind: crate::session::provider::session_execution::HostEffectKind::DesignPatch,
                    ordinal,
                })
            })
            .collect();
        crate::error::ensure!(
            edits.len() == staged.output.plan_edit.len()
                && designs.len() == staged.output.design_patch.len(),
            "plan mutation batch provenance does not match completion"
        );
        let mut pending = std::collections::VecDeque::new();
        pending.extend(
            edits
                .into_iter()
                .zip(std::mem::take(&mut staged.output.plan_edit))
                .map(|(id, request)| (id, PlanMutation::Edit(Box::new(request)))),
        );
        pending.extend(
            designs
                .into_iter()
                .zip(std::mem::take(&mut staged.output.design_patch))
                .map(|(id, request)| (id, PlanMutation::Design(request))),
        );
        Ok(Self {
            plan,
            permit,
            entry_id: staged.output.dispatched_entry_id.clone(),
            cell,
            pending,
            in_flight: false,
        })
    }

    /// Prepare one job at a time so its receipt order matches the host mutation order.
    pub(crate) fn next_job(
        &mut self,
        session_state: &SessionState,
    ) -> Result<Option<PlanMutationJob>> {
        crate::error::ensure!(!self.in_flight, "plan mutation is already in flight");
        self.permit
            .validate(session_state.task_controller.current()?.as_ref())?;
        let Some((id, mutation)) = self.pending.pop_front() else {
            return Ok(None);
        };
        let job = PlanMutationJob {
            store: session_state.plan_file.clone(),
            session_id: session_state.session.id.clone(),
            workspace: PathBuf::from(&session_state.session.workspace),
            plan: self.plan.clone(),
            mutation,
            id,
            cell: self.cell.clone(),
            task_controller: session_state.task_controller.clone(),
            permit: self.permit.clone(),
            now_ms: session_state.clock.now_ms(),
        };
        self.in_flight = true;
        Ok(Some(job))
    }

    /// Persist one mutation and refresh only the authority advanced by that same commit.
    pub(crate) fn complete(
        &mut self,
        session_state: &mut SessionState,
        result: Result<PlanMutationResult>,
    ) -> Result<()> {
        crate::error::ensure!(self.in_flight, "plan mutation has no active job");
        self.in_flight = false;
        session_state.commit_plan_mutation(
            &mut self.plan,
            &self.permit,
            self.entry_id.as_ref(),
            result?,
        )?;
        let current = session_state
            .task_controller
            .current()?
            .context("planning task disappeared")?;
        self.permit.validate_observation(Some(&current))?;
        self.permit = current.permit();
        Ok(())
    }
}

impl PlanMutationJob {
    /// Compute first, then guard only the authority check and atomic document replacement.
    pub(crate) async fn run(self) -> Result<PlanMutationResult> {
        let Self {
            store,
            session_id,
            workspace,
            mut plan,
            mutation,
            id,
            cell,
            task_controller,
            permit,
            now_ms,
        } = self;
        if let Some(output) = cell.applied_result(id)? {
            return Ok(PlanMutationResult::Applied(Box::new(
                output.plan_record.clone(),
            )));
        }
        let before = plan.clone();
        let original = store.read_working_document(&session_id, &plan.id)?;
        let digest = forge_plan::digest_serialized(&original)?;
        let mut guard = match cell.begin_plan_effect(id, &plan.id, original.version, &digest)? {
            HostEffectAdmission::Applied(snapshot) => {
                return Ok(PlanMutationResult::Applied(snapshot));
            }
            HostEffectAdmission::Apply(guard) => guard,
        };
        let updated =
            match mutation {
                PlanMutation::Edit(request) => {
                    if request.plan_id != plan.id {
                        guard.cancel_definite()?;
                        crate::error::bail!("edited plan id does not match active plan");
                    }
                    match crate::session::planning::apply_plan_edit(&original, *request) {
                        Ok(result) => result.document,
                        Err(error) => {
                            return Err(crate::HarnessError::from(error)
                                .after_cleanup(guard.cancel_definite()));
                        }
                    }
                }
                PlanMutation::Design(request) => {
                    match original.patch_design(
                        &crate::session::planning::PlanWorkspace(&workspace),
                        request,
                    ) {
                        Ok(document) => document,
                        Err(error) => {
                            return Err(crate::HarnessError::from(error)
                                .after_cleanup(guard.cancel_definite()));
                        }
                    }
                }
            };
        if plan.state == PlanState::AwaitingReview {
            if let Err(error) =
                PlanStateMachine::apply(&mut plan, PlanEvent::ChangesRequested, now_ms)
            {
                return Err(error.after_cleanup(guard.cancel_definite()));
            }
            plan.review = None;
            plan.user_revision += 1;
            plan.generation.reset_no_progress();
        }
        plan.document_version = updated.version;
        plan.title = updated.title.clone();
        plan.updated_at_ms = now_ms;
        guard.begin_mutation();
        let result = task_controller.commit_plan_write(&permit, || {
            store.write_working_mutation_guarded(&before, &original, &updated)
        });
        if let Err(error) = result {
            if matches!(
                error.kind(),
                crate::error::HarnessError::WorkingDocumentChanged(_)
            ) || matches!(error.kind(), crate::error::HarnessError::StaleTask(_))
            {
                return Err(error.after_cleanup(guard.cancel_definite()));
            }
            return Err(error);
        }
        Ok(PlanMutationResult::Written {
            before: Box::new(before),
            plan: Box::new(plan),
            document: Box::new(updated),
            guard,
        })
    }
}

impl SessionState {
    /// Commit a plan question only while its task and canonical document remain current.
    pub(crate) fn commit_plan_question(
        &mut self,
        interaction: &mut Exchange,
        current: &mut PlanRecord,
        permit: &crate::session::tasks::TaskPermit,
        entry_id: Option<&crate::session::tasks::TaskInputId>,
        result: PlanQuestionResult,
    ) -> Result<Vec<SessionEvent>> {
        permit.validate(self.task_controller.current()?.as_ref())?;
        match result {
            PlanQuestionResult::Applied(output) => {
                let output = *output;
                interaction::reconcile_plan_effect(current, output.plan_record.clone())?;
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
                Ok(if output.publication_drained {
                    Vec::new()
                } else {
                    output.events
                })
            }
            PlanQuestionResult::Prepared {
                before,
                document,
                question,
                mut guard,
            } => {
                let before = *before;
                let document = *document;
                crate::error::ensure!(*current == before, "plan metadata changed before question");
                let task = self
                    .task_controller
                    .current()?
                    .context("planning task disappeared")?;
                permit.validate(Some(&task))?;
                crate::error::ensure!(
                    task.entry.as_ref().map(|entry| &entry.id) == entry_id,
                    "planning task entry changed"
                );
                let mut plan = before;
                let mut events = Vec::new();
                let mut lifecycle = Vec::new();
                let previous_waiting = interaction.awaiting_input();
                if let Some(question) = plan.question_ledger.unresolved(question) {
                    match plan.elicitation.as_mut() {
                        Some(elicitation) => elicitation.replace_question_set(question.clone()),
                        None => plan.elicitation = Some(PlanElicitation::new(question.clone())),
                    }
                    PlanStateMachine::apply(
                        &mut plan,
                        PlanEvent::QuestionAsked,
                        self.clock.now_ms(),
                    )?;
                    let record = PlanLifecycleRecord {
                        title: plan.title.clone(),
                        anchor: Some(crate::session::planning::ExchangeAnchor::capture(
                            interaction,
                        )),
                        id: Uuid::new_v4().to_string(),
                        session_id: self.session.id.clone(),
                        plan_id: plan.id.clone(),
                        kind: PlanLifecycleKind::QuestionAsked,
                        model_revision: plan.model_revision,
                        user_revision: plan.user_revision,
                        overall_comment: None,
                        annotation: Vec::new(),
                        question: Some(question.clone()),
                        answer: None,
                        created_at_ms: self.clock.now_ms(),
                    };
                    events.push(self.event(
                        forge_protocol::contract::SessionEventName::PlanQuestion,
                        PlanQuestionEvent {
                            plan: &plan,
                            lifecycle: &record,
                            question: &question,
                        },
                    )?);
                    lifecycle.push(record);
                } else {
                    plan.updated_at_ms = self.clock.now_ms();
                }
                let waiting = previous_waiting || !lifecycle.is_empty();
                let output = HostEffectOutput {
                    nodes: Vec::new(),
                    events: events.clone(),
                    elicitation: interaction.elicitation().cloned(),
                    awaiting_input: waiting,
                    publication_drained: false,
                    plan_document: Some((
                        plan.id.clone(),
                        document.version,
                        forge_plan::digest_serialized(&document)?,
                    )),
                    plan_record: Some(plan.clone()),
                };

                // Stage only the wait flag while the task transaction borrows the exchange.
                guard.begin_mutation();
                interaction.set_awaiting_input(waiting);
                let result = self.task_controller.apply_with_plan_document(
                    &mut self.store,
                    permit,
                    self.plan_file.guard_working_document(&document),
                    crate::session::tasks::TaskEvent::PlanArtifactUpdated(Box::new(plan.clone())),
                    crate::history::TaskEffects {
                        lifecycle,
                        borrowed_exchange: Some(interaction),
                        ..Default::default()
                    },
                    self.clock.now_ms(),
                );
                if let Err(error) = result {
                    interaction.set_awaiting_input(previous_waiting);
                    if matches!(
                        error.kind(),
                        crate::error::HarnessError::WorkingDocumentChanged(_)
                    ) || matches!(error.kind(), crate::error::HarnessError::StaleTask(_))
                    {
                        return Err(error.after_cleanup(guard.cancel_definite()));
                    }
                    return Err(error);
                }
                if let Err(error) = guard.commit_output(output) {
                    interaction.set_awaiting_input(previous_waiting);
                    return Err(error.into());
                }
                *current = plan;
                Ok(events)
            }
        }
    }

    /// Commit submitted plan state and retain its exact presentation in the receipt.
    pub(crate) fn commit_plan_submission(
        &mut self,
        interaction: &mut Exchange,
        scope: &crate::session::provider::InvocationScope,
        current: &mut PlanRecord,
        permit: &crate::session::tasks::TaskPermit,
        entry_id: Option<&crate::session::tasks::TaskInputId>,
        result: PlanSubmissionResult,
    ) -> Result<CommittedPlanSubmission> {
        permit.validate(self.task_controller.current()?.as_ref())?;
        match result {
            PlanSubmissionResult::Applied(output) => {
                let output = *output;
                interaction::reconcile_plan_effect(current, output.plan_record.clone())?;
                for node in output.nodes {
                    if !interaction.has_content_node(node.id()) {
                        interaction.append_content_node(node);
                    }
                }
                if interaction.elicitation().is_none() && output.elicitation.is_some() {
                    interaction.set_elicitation(output.elicitation);
                    interaction.set_awaiting_input(output.awaiting_input);
                }
                Ok(CommittedPlanSubmission {
                    events: if output.publication_drained {
                        Vec::new()
                    } else {
                        output.events
                    },
                    projection: None,
                })
            }
            PlanSubmissionResult::Written(write) => {
                let PlanSubmissionWrite {
                    before,
                    plan,
                    document,
                    rendered,
                    digest,
                    diff_text,
                    declaration,
                    warnings,
                    review_comments,
                    guard,
                } = *write;
                let before = *before;
                let document = *document;
                let mut plan = *plan;
                crate::error::ensure!(
                    *current == before,
                    "plan metadata changed during submission"
                );
                let task = self
                    .task_controller
                    .current()?
                    .context("planning task disappeared")?;
                permit.validate(Some(&task))?;
                crate::error::ensure!(
                    task.entry.as_ref().map(|entry| &entry.id) == entry_id,
                    "planning task entry changed"
                );
                let lifecycle_kind = if before.model_revision == 0 {
                    PlanLifecycleKind::Created
                } else {
                    PlanLifecycleKind::RevisionCreated
                };
                plan.document_version = document.version;
                plan.submitted_version = Some(document.version);
                plan.review = None;
                plan.title = document.title.clone();
                plan.review_digest = Some(digest);
                plan.validation_warning = warnings;
                // The new revision replaces the reviewed document: the review a prompt delivered
                // retires with it, and what no prompt delivered stays pending on this revision.
                let delivery = self.plan_file.review_delivery(&before)?;
                let has_undelivered_comment = review_comments.has_undelivered_comment(&delivery);
                let unplaced = self.plan_file.carry_review_comments(
                    &self.session.id,
                    &plan.id,
                    review_comments,
                    &delivery,
                    &rendered,
                    |body, attachments| {
                        crate::session::planning::prepare_review_body(
                            self.providers,
                            &self.data_root,
                            &self.session,
                            body,
                            attachments,
                        )
                    },
                )?;
                plan.retire_delivered_review(delivery, unplaced);
                PlanStateMachine::apply(&mut plan, PlanEvent::PlanSubmitted, self.clock.now_ms())?;
                let now_ms = self.clock.now_ms();
                let source_start = interaction.source_node_count();
                let resolution = if lifecycle_kind == PlanLifecycleKind::RevisionCreated {
                    self.observer
                        .admission
                        .runtime()?
                        .plan_lifecycle
                        .revision_request
                        .as_deref()
                        .filter(|item| {
                            item.plan_id == plan.id
                                && item.model_revision == before.model_revision
                                && item.user_revision == plan.user_revision
                        })
                        .filter(|item| !item.annotation.is_empty())
                        .map(|lifecycle| crate::session::PlanCommentResolution {
                            id: format!(
                                "{}:resolved-comments:{}",
                                interaction.id, plan.user_revision
                            ),
                            annotation: lifecycle.annotation.clone(),
                            created_at_ms: now_ms,
                        })
                } else {
                    None
                };
                let nodes = crate::session::PlanSubmissionNodes {
                    resolution,
                    artifact: crate::session::ArtifactChange {
                        id: format!("{}:artifact:{}", interaction.id, plan.model_revision),
                        path: plan.working_path.clone(),
                        revision_request: false,
                        diff_text,
                        declaration,
                        created_at_ms: now_ms,
                    },
                };
                let lifecycle = PlanLifecycleRecord {
                    title: plan.title.clone(),
                    anchor: Some(crate::session::planning::ExchangeAnchor {
                        exchange_id: interaction.id.clone(),
                        node_count: source_start + usize::from(nodes.resolution.is_some()) + 1,
                    }),
                    id: Uuid::new_v4().to_string(),
                    session_id: self.session.id.clone(),
                    plan_id: plan.id.clone(),
                    kind: lifecycle_kind,
                    model_revision: plan.model_revision,
                    user_revision: plan.user_revision,
                    overall_comment: None,
                    annotation: Vec::new(),
                    question: None,
                    answer: None,
                    created_at_ms: now_ms,
                };
                let effects = {
                    crate::error::ensure!(
                        scope.exchange_id.as_str() == interaction.id,
                        "plan submission belongs to another exchange"
                    );
                    crate::history::TaskEffects {
                        plan_submission: Some(crate::history::PlanSubmissionHistory {
                            turn_id: scope.turn_id.as_str(),
                            lifecycle: &lifecycle,
                            nodes: &nodes,
                        }),
                        ..Default::default()
                    }
                };
                let approval = if task.auto_accept_plan
                    && !has_undelivered_comment
                    && plan.manual_changes.is_empty()
                    && plan.unplaced_review_comments.is_empty()
                    && document.design.is_some()
                {
                    Some(crate::session::tasks::SubmittedApproval {
                        scope: scope.clone(),
                        digest: plan
                            .review_digest
                            .clone()
                            .context("submitted plan digest is missing")?,
                    })
                } else {
                    None
                };
                self.task_controller.apply_with_plan_document(
                    &mut self.store,
                    permit,
                    self.plan_file.guard_working_document(&document),
                    crate::session::tasks::TaskEvent::PlanSubmitted {
                        artifact: Box::new(plan.clone()),
                        approval,
                    },
                    effects,
                    now_ms,
                )?;
                let node_start = interaction.node_list.len();
                nodes.append_to(|node| interaction.append_content_node(node));
                let event = self.event(
                    if lifecycle_kind == PlanLifecycleKind::Created {
                        forge_protocol::contract::SessionEventName::PlanCreated
                    } else {
                        forge_protocol::contract::SessionEventName::PlanRevisionCreated
                    },
                    {
                        #[derive(Serialize)]
                        struct PublishedPlan<'a> {
                            plan: &'a PlanRecord,
                            lifecycle: &'a PlanLifecycleRecord,
                            document: &'a crate::session::planning::PlanDocument,
                            content: &'a str,
                            navigation: &'a crate::session::planning::PlanNavigationIndex,
                        }
                        PublishedPlan {
                            plan: &plan,
                            lifecycle: &lifecycle,
                            document: &document,
                            content: &rendered.markdown,
                            navigation: &rendered.navigation,
                        }
                    },
                )?;
                guard.commit_output(HostEffectOutput {
                    nodes: interaction
                        .node_list
                        .range(node_start..interaction.node_list.len())
                        .cloned()
                        .collect(),
                    events: vec![event.clone()],
                    elicitation: interaction.elicitation().cloned(),
                    awaiting_input: interaction.awaiting_input(),
                    publication_drained: false,
                    plan_document: Some((
                        plan.id.clone(),
                        document.version,
                        forge_plan::digest_serialized(&document)?,
                    )),
                    plan_record: Some(plan.clone()),
                })?;
                *current = plan;
                Ok(CommittedPlanSubmission {
                    events: vec![event],
                    projection: Some(PlanSubmissionProjection {
                        source_start,
                        lifecycle,
                    }),
                })
            }
        }
    }

    /// Persist the authorized plan metadata before marking its document receipt applied.
    pub(crate) fn commit_plan_mutation(
        &mut self,
        current: &mut PlanRecord,
        permit: &crate::session::tasks::TaskPermit,
        entry_id: Option<&crate::session::tasks::TaskInputId>,
        result: PlanMutationResult,
    ) -> Result<()> {
        permit.validate(self.task_controller.current()?.as_ref())?;
        match result {
            PlanMutationResult::Applied(snapshot) => {
                let snapshot = *snapshot;
                interaction::reconcile_plan_effect(current, snapshot)
            }
            PlanMutationResult::Written {
                before,
                plan,
                document,
                guard,
            } => {
                let before = *before;
                let document = *document;
                let plan = *plan;
                crate::error::ensure!(
                    *current == before,
                    "plan metadata changed during the owned mutation"
                );
                let task = self
                    .task_controller
                    .current()?
                    .context("planning task disappeared")?;
                permit.validate(Some(&task))?;
                crate::error::ensure!(
                    task.entry.as_ref().map(|entry| &entry.id) == entry_id,
                    "planning task entry changed"
                );
                self.task_controller.apply_with_plan_document(
                    &mut self.store,
                    permit,
                    self.plan_file.guard_working_document(&document),
                    crate::session::tasks::TaskEvent::PlanArtifactUpdated(Box::new(plan.clone())),
                    Default::default(),
                    self.clock.now_ms(),
                )?;
                guard.commit(
                    plan.id.clone(),
                    document.version,
                    forge_plan::digest_serialized(&document)?,
                    Some(plan.clone()),
                )?;
                *current = plan;
                Ok(())
            }
        }
    }
}
