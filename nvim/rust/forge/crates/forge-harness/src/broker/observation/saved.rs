use super::*;
use crate::exchange::rollback::{
    ExchangeRollbackReview, ForkCheckpoints, ForkTurnReview, RewindProvider,
};
use crate::protocol::history::PlanChoice;
use crate::protocol::thread::{ListStatusChanges, ListThreadExchanges, ListThreads};
use crate::storage::{HistoryReader, SqliteStore};

/// Identify the RPCs whose results come from committed session history.
pub(crate) fn handles(method: RuntimeMethod) -> bool {
    matches!(
        method,
        RuntimeMethod::SessionExchangeList
            | RuntimeMethod::SessionForkTurnList
            | RuntimeMethod::SessionExchangeAnswerGet
            | RuntimeMethod::ThreadList
            | RuntimeMethod::ThreadExchangeList
            | RuntimeMethod::StatusChangeList
            | RuntimeMethod::SessionPromptHistoryRecall
            | RuntimeMethod::SessionPlanGet
            | RuntimeMethod::SessionPlanList
            | RuntimeMethod::SessionPlanDeclarationGet
            | RuntimeMethod::SessionUsageTokensGet
    )
}

/// Read committed session data without consulting a controller or starting a provider.
pub(crate) fn read(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &Path,
    workspace: Option<&Path>,
    session_id: Option<&str>,
    method: RuntimeMethod,
    params: Value,
    live_thread_exchange: Option<(&str, crate::exchange::ExchangeState)>,
) -> Result<Value> {
    let store = HistoryReader::current(data_root)?;
    store.read_snapshot(|| {
        if method == RuntimeMethod::SessionPromptHistoryRecall {
            return Ok(serde_json::to_value(recall_prompt_history(
                &store,
                serde_json::from_value(params)?,
            )?)?);
        }
        if method == RuntimeMethod::ThreadList {
            let ListThreads(scope) = serde_json::from_value(params)?;
            return Ok(serde_json::to_value(store.thread_list(scope)?)?);
        }
        if method == RuntimeMethod::StatusChangeList {
            let ListStatusChanges(scope) = serde_json::from_value(params)?;
            return Ok(serde_json::to_value(store.status_change_list(scope)?)?);
        }
        let id = session_id.context("saved read requires a session")?;
        let session = store
            .load_session(id)?
            .context("session context does not exist")?;
        if let Some(workspace) = workspace {
            anyhow::ensure!(
                crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
                "session uses a different workspace"
            );
        }
        let reads = SavedReads {
            providers,
            data_root,
            store: &store,
            session,
        };
        match method {
            RuntimeMethod::SessionExchangeList => {
                require_empty_parameters(&params)?;
                Ok(serde_json::to_value(reads.exchange_list()?)?)
            }
            RuntimeMethod::SessionForkTurnList => {
                require_empty_parameters(&params)?;
                reads.fork_turn_list()
            }
            RuntimeMethod::SessionExchangeAnswerGet => {
                #[derive(Deserialize)]
                struct ExchangeAnswerRequest {
                    input_id: String,
                }
                let ExchangeAnswerRequest { input_id } = serde_json::from_value(params)?;
                reads.exchange_answer(&input_id)
            }
            RuntimeMethod::ThreadExchangeList => {
                let request: ListThreadExchanges = serde_json::from_value(params)?;
                Ok(serde_json::to_value(store.thread_exchange_list(
                    id,
                    live_thread_exchange,
                    request.include_handoff,
                )?)?)
            }
            RuntimeMethod::SessionPlanGet => reads.plan(params),
            RuntimeMethod::SessionPlanList => Ok(serde_json::to_value(reads.plan_list()?)?),
            RuntimeMethod::SessionPlanDeclarationGet => Ok(serde_json::to_value(
                reads.plan_declaration(serde_json::from_value(params)?)?,
            )?),
            RuntimeMethod::SessionUsageTokensGet => Ok(serde_json::to_value(
                store.session_token_spend(&reads.session.id)?.report(),
            )?),
            _ => anyhow::bail!("request is not a saved read"),
        }
    })
}

fn require_empty_parameters(params: &Value) -> Result<()> {
    anyhow::ensure!(
        matches!(params, Value::Object(fields) if fields.is_empty()),
        "expected an empty parameter object"
    );
    Ok(())
}

#[derive(Deserialize)]
struct DeclarationRequest {
    plan_id: String,
    path: String,
    revision: u32,
    #[serde(default, deserialize_with = "parameter_hint")]
    baseline: bool,
    #[serde(default, deserialize_with = "parameter_hint")]
    document: bool,
}

#[derive(Serialize)]
struct PlanDeclaration {
    text: String,
    path: String,
    revision: u32,
    baseline: bool,
}

struct SavedReads<'store> {
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &'store Path,
    store: &'store SqliteStore,
    session: HarnessSession,
}

impl SavedReads<'_> {
    fn exchange_list(&self) -> Result<Vec<ExchangeRollbackReview>> {
        let exchanges = self.store.list_exchange_metadata(&self.session.id)?;
        let capability = self.provider_capability()?;
        let provider = self.rewind_provider(&capability)?;
        Ok(ExchangeRollbackReview::list(
            SystemClock.now_ms(),
            exchanges,
            &self.store.list_plan(&self.session.id)?,
            &provider,
        ))
    }

    /// Evaluate each segment against the provider conversation that owns its checkpoints.
    fn fork_turn_list(&self) -> Result<Value> {
        let exchanges = self.store.fork_exchanges(&self.session.id)?;
        let capability = self.provider_capability()?;
        let mut choices = Vec::new();
        for segment in exchanges.chunk_by(|left, right| {
            left.session_id == right.session_id && left.disposition() == right.disposition()
        }) {
            let checkpoints = self.store.fork_checkpoints(
                &self.session.id,
                &segment[0],
                &self.session.provider,
                &capability,
            )?;
            Self::append_fork_turns(&mut choices, segment, &checkpoints);
        }
        Ok(serde_json::to_value(choices)?)
    }

    /// Present finished turns even when their original checkpoint is no longer usable.
    fn append_fork_turns<'exchange>(
        choices: &mut Vec<ForkTurnReview<'exchange>>,
        exchanges: &'exchange [crate::exchange::Exchange],
        checkpoints: &ForkCheckpoints,
    ) {
        for exchange in exchanges {
            if !exchange.is_finished() {
                continue;
            }
            let Some(turn) = exchange
                .turn
                .last()
                .filter(|turn| turn.completed_at_ms().is_some())
            else {
                continue;
            };
            choices.push(ForkTurnReview {
                id: &exchange.id,
                ordinal: exchange.ordinal,
                turn_id: turn.provider().scope.turn_id.as_str(),
                turn_ordinal: exchange.turn.len(),
                opening: &exchange.opening,
                prompt: &exchange.prompt,
                elapsed_ms: Some(exchange.duration_ms()),
                fork_unavailable: checkpoints.unavailable(turn),
            });
        }
    }

    fn provider_capability(&self) -> Result<ProviderCapability> {
        let id = self.providers.select(&self.session.provider)?;
        let mut capability = self.providers.descriptor(&id)?.capability;
        capability.native_fork |= self.session.native_fork;
        Ok(capability)
    }

    fn rewind_provider<'session>(
        &'session self,
        capability: &'session ProviderCapability,
    ) -> Result<RewindProvider<'session>> {
        Ok(RewindProvider {
            label: &self.session.provider_label,
            capability,
            native_history: self.session.provider_session_id.is_some(),
            newest_session_compaction_ms: self.store.newest_session_compaction(&self.session.id)?,
        })
    }

    /// Read the answer and progress of the exchange opened by one queued input.
    fn exchange_answer(&self, input_id: &str) -> Result<Value> {
        use crate::turn::{MessageDelivery, MessageKind, MessageState};

        let session = &self.session;
        let Some(exchange) = self.store.load_input_exchange(&session.id, input_id)? else {
            return Ok(Value::Null);
        };
        let model = exchange
            .turn
            .iter()
            .rev()
            .find_map(|turn| turn.resolved_model())
            .map_or(session.model.as_str(), |model| model.model_id.as_str());
        let state = exchange.state();
        let answer = (state == crate::exchange::ExchangeState::Complete).then(|| {
            exchange
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
                .filter(|message| {
                    message.kind() == MessageKind::Assistant
                        && message.delivery() == MessageDelivery::Final
                        && message.state() == MessageState::Completed
                        && !message.text().trim().is_empty()
                })
                .map(|message| message.text())
                .collect::<Vec<_>>()
                .join("\n\n")
        });
        let failure = exchange.finalization_error.clone().or_else(|| {
            exchange
                .turn
                .iter()
                .rev()
                .find_map(|turn| turn.errors().last())
                .map(ToString::to_string)
        });
        let settings = crate::settings::SettingsStore::read_only(self.data_root)?.get(
            &session.workspace,
            &session.id,
            &session.provider,
        )?;
        let thought = forge_transcript::discussion::answer_thought(
            &exchange.id,
            settings
                .desired
                .status_thoughts
                .unwrap_or(true)
                .then(|| exchange.latest_reasoning_summary())
                .flatten(),
        )?;
        #[derive(Serialize)]
        struct ExchangeAnswer<'a> {
            exchange_id: &'a str,
            state: ExchangeState,
            model: &'a str,
            model_label: Option<&'a String>,
            effort: &'a str,
            service_tier: &'a crate::provider::ServiceTier,
            thought: Option<forge_buffer::block::BufferBlock>,
            activity: forge_exchange::discussion::CommentAnswerActivity,
            answer: Option<String>,
            failure: Option<String>,
        }
        Ok(serde_json::to_value(ExchangeAnswer {
            exchange_id: &exchange.id,
            state,
            model,
            model_label: session
                .model_label
                .as_ref()
                .filter(|_| model == session.model),
            effort: &session.effort,
            service_tier: &session.service_tier,
            thought,
            activity: forge_exchange::discussion::CommentAnswerActivity::from_exchange(&exchange),
            answer,
            failure,
        })?)
    }

    /// Reads a submitted plan without selecting or resuming its owning task.
    fn plan(&self, params: Value) -> Result<Value> {
        #[derive(Deserialize)]
        struct PlanRequest {
            plan_id: String,
        }
        let PlanRequest { plan_id } = PlanRequest::deserialize(&params)?;
        if crate::plan::implementation_report::report_exchange(&plan_id).is_some() {
            let source =
                self.plan_files()?
                    .capture_report(self.store, &self.session.id, &plan_id)?;
            #[derive(Serialize)]
            struct ExecutionReport<'a> {
                id: &'a str,
                state: &'static str,
                title: &'a str,
                session_id: &'a str,
                working_path: &'a std::path::Path,
                document_version: u64,
                model_revision: u64,
                review_digest: &'a str,
            }
            return Ok(serde_json::to_value(ExecutionReport {
                id: &plan_id,
                state: "execution_report",
                title: &source.document.title,
                session_id: &self.session.id,
                working_path: &source.path,
                document_version: source.document.version,
                model_revision: source.document.version,
                review_digest: &source.saved_digest,
            })?);
        }
        let plan = self.load_plan(&plan_id)?;
        anyhow::ensure!(plan.review_digest.is_some(), "plan has no submitted review");
        #[derive(Deserialize)]
        struct RevisionSelection {
            revision: Option<u32>,
        }
        if let Some(revision) = RevisionSelection::deserialize(&params)?.revision {
            let stranded = plan.state == PlanState::Accepted
                && !self
                    .store
                    .list_plan_execution(&self.session.id)?
                    .iter()
                    .any(|execution| execution.plan_id == plan.id);
            if revision != plan.model_revision
                || (plan.state != PlanState::AwaitingReview && !stranded)
            {
                anyhow::ensure!(
                    revision > 0 && revision <= plan.model_revision,
                    "plan revision is unavailable"
                );
                let source = self.plan_files()?.capture_revision_source(
                    &self.session.id,
                    &plan.id,
                    revision,
                )?;
                #[derive(Serialize)]
                struct HistoricalPlan {
                    #[serde(flatten)]
                    plan: PlanRecord,
                    historical_revision: u32,
                }
                let mut plan = plan;
                plan.title.clone_from(&source.document.title);
                plan.working_path = source
                    .path
                    .to_str()
                    .context("plan path is not valid UTF-8")?
                    .to_owned();
                plan.document_version = source.document.version;
                plan.model_revision = revision;
                plan.review_digest =
                    Some(crate::plan::digest(&serde_json::to_vec(&source.document)?));
                return Ok(serde_json::to_value(HistoricalPlan {
                    plan,
                    historical_revision: revision,
                })?);
            }
        }
        Ok(serde_json::to_value(plan)?)
    }

    fn plan_list(&self) -> Result<Vec<PlanChoice>> {
        let plan_files = self.plan_files()?;
        let session = &self.session;
        let execution = self.store.list_plan_execution(&session.id)?;
        let mut choices = Vec::new();
        for plan in self.store.list_plan(&session.id)? {
            if plan.model_revision == 0 && !plan_files.authoring_has_draft(&session.id, &plan.id)? {
                continue;
            }
            choices.push(PlanChoice {
                implemented: execution.iter().any(|record| {
                    record.plan_id == plan.id && record.state == PlanExecutionState::Complete
                }),
                digest: plan.review_digest,
                id: plan.id,
                created_at_ms: plan.created_at_ms,
                title: plan.title,
                session_name: session.name.clone(),
                revision_count: plan.model_revision,
                state: plan.state,
            });
        }
        Ok(choices)
    }

    /// Reads an immutable submitted declaration without acquiring execution ownership.
    fn plan_declaration(&self, request: DeclarationRequest) -> Result<PlanDeclaration> {
        let DeclarationRequest {
            plan_id,
            path,
            revision,
            baseline,
            document: overview,
        } = request;
        let plan = self.load_plan(&plan_id)?;
        anyhow::ensure!(
            revision > 0 && revision <= plan.model_revision,
            "plan revision is unavailable"
        );
        let document =
            self.plan_files()?
                .read_submitted_document(&self.session.id, &plan_id, revision)?;
        let design = document
            .design
            .context("plan has no declaration snapshot")?;
        let text = if overview {
            design
                .document
                .sections()
                .into_iter()
                .find(|section| section.title == path)
                .context("unknown plan overview section")?
                .text
        } else if baseline {
            crate::plan::calls::present(
                &path,
                &design
                    .baseline
                    .get(&path)
                    .context("declaration baseline not found")?
                    .text,
                design
                    .baseline_calls
                    .get(&path)
                    .map(Vec::as_slice)
                    .unwrap_or_default(),
            )?
            .declaration
            .text
            .clone()
        } else {
            let parsed = design.parsed()?;
            crate::plan::calls::present(
                &path,
                parsed
                    .proposed
                    .get(&path)
                    .context("proposed declaration not found")?,
                parsed
                    .proposed_calls
                    .get(&path)
                    .map(Vec::as_slice)
                    .unwrap_or_default(),
            )?
            .declaration
            .text
            .clone()
        };

        Ok(PlanDeclaration {
            text,
            path,
            revision,
            baseline,
        })
    }

    fn load_plan(&self, plan_id: &str) -> Result<PlanRecord> {
        let plan = self
            .store
            .load_plan(plan_id)?
            .context("plan artifact not found")?;
        anyhow::ensure!(
            plan.session_id == self.session.id,
            "plan belongs to another session"
        );
        Ok(plan)
    }

    fn plan_files(&self) -> Result<PlanFileStore> {
        PlanFileStore::new(self.data_root, &self.session.workspace)
    }
}

/// Read the latest draft older than the supplied cursor, regardless of its owning session.
fn recall_prompt_history(
    store: &SqliteStore,
    request: crate::protocol::session::RecallPrompt,
) -> Result<crate::protocol::session::PromptRecall> {
    use crate::protocol::session::{PromptRecall, RecalledPrompt};
    let before = request
        .before
        .as_deref()
        .map(|value| -> Result<i64> {
            let order = value
                .parse::<i64>()
                .context("invalid prompt recall cursor")?;
            anyhow::ensure!(
                order > 0 && order.to_string() == value,
                "invalid prompt recall cursor"
            );
            Ok(order)
        })
        .transpose()?;
    let entry = store
        .recall_event_prompt(before)?
        .map(|(order, draft)| RecalledPrompt {
            cursor: order.to_string(),
            draft,
        });
    Ok(PromptRecall { entry })
}
