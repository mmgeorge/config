use crate::session::planning::WorkspaceDesign;
use crate::session::provider::threads::{
    TurnMutationGuard, TurnMutationId, CommittedMutation, MutationAdmission, SettlementCell,
};
use super::*;

/// Validate and render a submitted plan without retaining session state or task authority locks.
pub(crate) struct PlanSubmissionJob {
    pub(crate) store: Arc<crate::session::planning::PlanFileStore>,
    pub(crate) session_id: String,
    pub(crate) workspace: PathBuf,
    pub(crate) plan: PlanRecord,
    pub(crate) request: crate::session::provider::PlanSubmitRequest,
    pub(crate) id: TurnMutationId,
    pub(crate) cell: Arc<SettlementCell>,
    pub(crate) tasks: Arc<crate::session::tasks::SessionTasks>,
    pub(crate) permit: crate::session::tasks::TaskPermit,
}

/// Distinguish a retry with a saved result from a newly written revision.
pub(crate) enum PlanSubmissionResult {
    Applied(Box<CommittedMutation>),
    Written(Box<PlanSubmissionWrite>),
}

/// Retain one submitted revision and its receipt through host commit.
pub(crate) struct PlanSubmissionWrite {
    revision: u32,
    plan: PlanRecord,
    document: Box<crate::session::planning::PlanDocument>,
    rendered: crate::session::planning::RenderedPlan,
    digest: String,
    diff_text: String,
    declaration: Option<crate::session::DeclarationRevision>,
    warnings: Vec<crate::session::planning::PlanViolation>,
    /// Saved review comments of the document this revision replaces.
    review_comments: crate::session::planning::review_comments::ReviewCommentSnapshot,
    guard: TurnMutationGuard,
}

impl PlanSubmissionJob {
    /// Validate the saved draft and write it only while the task revision is current.
    pub(crate) async fn run(self) -> Result<PlanSubmissionResult> {
        if let Some(output) = self.cell.committed_mutation(self.id)? {
            return PlanSubmissionResult::replay(&self.plan, output);
        }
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
        Box::pin(cache.scope(self.write_revision(deadline))).await
    }

    async fn write_revision(
        self,
        deadline: crate::session::planning::resolution_deadline::ResolutionDeadline,
    ) -> Result<PlanSubmissionResult> {
        let Self {
            store,
            session_id,
            workspace,
            plan,
            request,
            id,
            cell,
            tasks,
            permit,
        } = self;
        let original = store.read_working_document(&session_id, &plan.id)?;
        crate::error::ensure!(
            original.version == request.expected_version,
            "plan version changed before submission validation"
        );
        let digest = forge_plan::digest_serialized(&original)?;
        let mut guard =
            match cell.reserve_plan_mutation(id, &plan.id, original.version, &digest)? {
                MutationAdmission::Applied(output) => {
                    return PlanSubmissionResult::replay(&plan, output);
                }
                MutationAdmission::Apply(guard) => guard,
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
        let result = tasks
            .write_plan_if_current(&permit, || store.save_submission(prepared));
        let (document, rendered, digest) = match result {
            Ok(result) => result,
            Err(error) => {
                if matches!(
                    error.kind(),
                    crate::error::HarnessError::WorkingDocumentChangedError(_)
                ) || matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_))
                {
                    return Err(error.after_cleanup(guard.cancel_definite()));
                }
                return Err(error);
            }
        };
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
                revision,
                plan,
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

impl PlanSubmissionResult {
    /// Reject replay if saved revisions moved in conflicting directions.
    fn replay(current: &PlanRecord, output: Box<CommittedMutation>) -> Result<Self> {
        let saved = output.plan_record.as_ref().context("applied submission has no plan")?;
        crate::error::ensure!(current.id == saved.id, "submission belongs to another plan");
        let older = current.model_revision < saved.model_revision
            || current.user_revision < saved.user_revision
            || current.document_version < saved.document_version;
        let newer = current.model_revision > saved.model_revision
            || current.user_revision > saved.user_revision
            || current.document_version > saved.document_version;
        crate::error::ensure!(
            !(older && newer),
            "submission conflicts with saved plan revisions"
        );
        crate::error::ensure!(
            older || newer || current.state == saved.state,
            "submission conflicts with saved plan state"
        );
        Ok(Self::Applied(output))
    }
}

impl Session {
    /// Save the revision and keep its editor updates available for retries.
    pub(crate) fn commit_plan_submission(
        &mut self,
        interaction: &mut Exchange,
        scope: &crate::session::provider::InvocationScope,
        permit: &crate::session::tasks::TaskPermit,
        entry_id: Option<&crate::session::tasks::TaskInputId>,
        result: PlanSubmissionResult,
    ) -> Result<Vec<SessionEvent>> {
        let task = self.tasks.current()?.context("planning task disappeared")?;
        permit.validate(Some(&task))?;
        match result {
            PlanSubmissionResult::Applied(output) => {
                let output = *output;
                for node in output.nodes {
                    if !interaction.has_content_node(node.id()) {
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
            PlanSubmissionResult::Written(write) => {
                let PlanSubmissionWrite {
                    revision,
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
                let document = *document;
                let mut plan = plan;
                let previous_revision = plan.model_revision;
                let sent_comments = self.observer.plan_file.review_comment_history(&plan)?;
                crate::error::ensure!(
                    task.entry.as_ref().map(|entry| &entry.id) == entry_id,
                    "planning task entry changed"
                );
                let lifecycle_kind = if previous_revision == 0 {
                    PlanLifecycleKind::Created
                } else {
                    PlanLifecycleKind::RevisionCreated
                };
                plan.model_revision = revision;
                plan.document_version = document.version;
                plan.submitted_version = Some(document.version);
                plan.review = None;
                plan.title = document.title.clone();
                plan.review_digest = Some(digest);
                plan.validation_warning = warnings;
                // The new revision replaces the reviewed document: the review a prompt delivered
                // retires with it, and what no prompt delivered stays pending on this revision.
                let has_unsent_comment = review_comments.has_unsent_comment(&sent_comments);
                let unplaced = self.observer.plan_file.carry_review_comments(
                    &self.info.id,
                    &plan.id,
                    review_comments,
                    &sent_comments,
                    &rendered,
                    |body, attachments| {
                        crate::session::planning::prepare_review_body(
                            self.runtime.providers,
                            &self.observer.data_root,
                            &self.info,
                            body,
                            attachments,
                        )
                    },
                )?;
                plan.retire_sent_review(sent_comments, unplaced);
                PlanStateMachine::apply(&mut plan, PlanEvent::PlanSubmitted, self.clock.now_ms())?;
                let now_ms = self.clock.now_ms();
                let source_start = interaction.source_node_count();
                let resolution = if lifecycle_kind == PlanLifecycleKind::RevisionCreated {
                    self.observer
                        .session_cache
                        .runtime()?
                        .plan_lifecycle
                        .revision_request
                        .as_deref()
                        .filter(|item| {
                            item.plan_id == plan.id
                                && item.model_revision == previous_revision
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
                    session_id: self.info.id.clone(),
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
                let history = {
                    crate::error::ensure!(
                        scope.exchange_id.as_str() == interaction.id,
                        "plan submission belongs to another exchange"
                    );
                    crate::history::TaskRecords {
                        plan_submission: Some(crate::history::PlanSubmissionHistory {
                            turn_id: scope.turn_id.as_str(),
                            lifecycle: &lifecycle,
                            nodes: &nodes,
                        }),
                        ..Default::default()
                    }
                };
                let approval = if task.auto_accept_plan
                    && !has_unsent_comment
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
                self.tasks.apply_with_plan_document(
                    &mut self.store,
                    permit,
                    self.observer.plan_file.guard_working_document(&document),
                    crate::session::tasks::TaskEvent::PlanSubmitted {
                        artifact: Box::new(plan.clone()),
                        approval,
                    },
                    history,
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
                let (_, row) = crate::session::timeline::planning::lifecycle_event(lifecycle, &plan.title)
                    .expect("the submission was anchored to the active exchange");
                guard.record_output(CommittedMutation {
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
                    plan_record: Some(plan),
                })?;
                interaction.append_plan_event(Arc::new(row));
                Ok(vec![event])
            }
        }
    }
}
