use crate::clock::{Clock, SystemClock};
use crate::error::{Context, Result};
use crate::plan::{PlanExecutionState, PlanFileStore, PlanRecord, PlanState};
use crate::protocol::RuntimeMethod;
use crate::session::ExchangeState;
use crate::session_info::SessionInfo;
use forge_protocol::message::Request;
use forge_provider_api::model::ProviderCapability;
use serde::{Deserialize, Serialize};
use std::path::Path;

use super::super::advisory;
use crate::history::{ForkCheckpoints, HistoryStore, ReadStore};
use crate::plan::implementation_report::report_exchange;
use crate::protocol::history::PlanChoice;
use crate::protocol::thread::{ListStatusChanges, ListThreadExchanges, ListThreads};
use crate::session::rollback::{
    ExchangeRollbackReview, ForkTurnReview, RewindProvider,
};

/// Select the saved read before acquiring a history snapshot.
pub(crate) fn saved_request(
    method: RuntimeMethod,
    request: &Request,
) -> Result<SavedRequest> {
    let session = match method {
        RuntimeMethod::SessionPromptHistoryRecall => {
            return Ok(SavedRequest::Prompt(request.decode_params()?));
        }
        RuntimeMethod::ThreadList => {
            return Ok(SavedRequest::Threads(request.decode_params()?));
        }
        RuntimeMethod::StatusChangeList => {
            return Ok(SavedRequest::StatusChanges(request.decode_params()?));
        }
        RuntimeMethod::SessionExchangeList => {
            crate::error::ensure!(
                request.params.is_object(),
                "expected an empty parameter object"
            );
            request
                .decode_params::<crate::protocol::history::ListExchanges>()
                .context("expected an empty parameter object")?;
            SessionRead::Exchanges
        }
        RuntimeMethod::SessionForkTurnList => {
            crate::error::ensure!(
                request.params.is_object(),
                "expected an empty parameter object"
            );
            request
                .decode_params::<crate::protocol::session::ListForkTurns>()
                .context("expected an empty parameter object")?;
            SessionRead::ForkTurns
        }
        RuntimeMethod::SessionExchangeAnswerGet => {
            #[derive(Deserialize)]
            struct ExchangeAnswerRequest {
                input_id: String,
            }
            let ExchangeAnswerRequest { input_id } = request.decode_params()?;
            SessionRead::Answer { input_id }
        }
        RuntimeMethod::ThreadExchangeList => SessionRead::ThreadExchanges(request.decode_params()?),
        RuntimeMethod::SessionPlanGet => {
            #[derive(Deserialize)]
            struct PlanRequest {
                plan_id: String,
            }
            #[derive(Deserialize)]
            struct RevisionSelection {
                revision: Option<u32>,
            }
            let PlanRequest { plan_id } = request.decode_params::<PlanRequest>()?;
            if report_exchange(&plan_id).is_some() {
                SessionRead::ExecutionReport { plan_id }
            } else {
                SessionRead::Plan {
                    plan_id,
                    revision: request.decode_params::<RevisionSelection>()?.revision,
                }
            }
        }
        RuntimeMethod::SessionPlanList => SessionRead::Plans,
        RuntimeMethod::SessionPlanDeclarationGet => {
            SessionRead::Declaration(request.decode_params()?)
        }
        RuntimeMethod::SessionUsageTokensGet => SessionRead::Tokens,
        _ => crate::error::bail!("request is not a saved read"),
    };
    Ok(SavedRequest::Session(session))
}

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

pub(crate) enum SavedRequest {
    Prompt(crate::protocol::session::RecallPrompt),
    Threads(ListThreads),
    StatusChanges(ListStatusChanges),
    Session(SessionRead),
}

pub(crate) enum SessionRead {
    Exchanges,
    ForkTurns,
    Answer {
        input_id: String,
    },
    ThreadExchanges(ListThreadExchanges),
    ExecutionReport {
        plan_id: String,
    },
    Plan {
        plan_id: String,
        revision: Option<u32>,
    },
    Plans,
    Declaration(DeclarationRequest),
    Tokens,
}

#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum SavedReply {
    Prompt(crate::protocol::session::PromptRecall),
    Threads(Vec<forge_history::thread::ThreadLink>),
    StatusChanges(Vec<forge_history::thread::StatusChangeLink>),
    Exchanges(Vec<ExchangeRollbackReview>),
    ForkTurns(Vec<ForkTurnReview>),
    Answer(Option<Box<ExchangeAnswer>>),
    ThreadExchanges(Vec<forge_history::thread::ThreadExchange>),
    Plan(SavedPlan),
    Plans(Vec<PlanChoice>),
    Declaration(PlanDeclaration),
    Tokens(forge_history::usage::SessionTokenReport),
}

/// Read committed session data without starting a live session.
pub(crate) fn read(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &Path,
    workspace: Option<&Path>,
    session_id: Option<&str>,
    request: SavedRequest,
    live_thread_exchange: Option<(&str, crate::session::ExchangeState)>,
) -> Result<SavedReply> {
    let store = ReadStore::current(data_root)?;
    store.read_snapshot(|| {
        let request = match request {
            SavedRequest::Prompt(request) => {
                return recall_prompt_history(&store, request).map(SavedReply::Prompt);
            }
            SavedRequest::Threads(ListThreads(scope)) => {
                return store.thread_list(scope).map(SavedReply::Threads);
            }
            SavedRequest::StatusChanges(ListStatusChanges(scope)) => {
                return store
                    .status_change_list(scope)
                    .map(SavedReply::StatusChanges);
            }
            SavedRequest::Session(request) => request,
        };
        let id = session_id.context("saved read requires a session")?;
        let session = store
            .load_session(id)?
            .context("session context does not exist")?;
        if let Some(workspace) = workspace {
            crate::error::ensure!(
                crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
                "session uses a different workspace"
            );
        }
        let reads = SavedReads {
            providers,
            data_root,
            store: &store,
            info: session,
        };
        Ok(match request {
            SessionRead::Exchanges => SavedReply::Exchanges(reads.exchange_list()?),
            SessionRead::ForkTurns => SavedReply::ForkTurns(reads.fork_turn_list()?),
            SessionRead::Answer { input_id } => {
                SavedReply::Answer(reads.exchange_answer(&input_id)?.map(Box::new))
            }
            SessionRead::ThreadExchanges(request) => SavedReply::ThreadExchanges(
                store.thread_exchange_list(id, live_thread_exchange, request)?,
            ),
            SessionRead::ExecutionReport { plan_id } => {
                SavedReply::Plan(reads.execution_report(plan_id)?)
            }
            SessionRead::Plan { plan_id, revision } => {
                SavedReply::Plan(reads.plan(plan_id, revision)?)
            }
            SessionRead::Plans => SavedReply::Plans(reads.plan_list()?),
            SessionRead::Declaration(request) => {
                SavedReply::Declaration(reads.plan_declaration(request)?)
            }
            SessionRead::Tokens => SavedReply::Tokens(store.session_token_spend(id)?.report()),
        })
    })
}

#[derive(Serialize)]
pub(crate) struct ExchangeAnswer {
    exchange_id: String,
    state: ExchangeState,
    model: String,
    model_label: Option<String>,
    effort: String,
    service_tier: crate::session::provider::ServiceTier,
    thought: Option<forge_buffer::block::BufferBlock>,
    activity: forge_exchange::discussion::CommentAnswerActivity,
    answer: Option<String>,
    failure: Option<String>,
}

#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum SavedPlan {
    ExecutionReport {
        id: String,
        state: &'static str,
        title: String,
        session_id: String,
        working_path: std::path::PathBuf,
        document_version: u64,
        model_revision: u64,
        review_digest: String,
    },
    Historical {
        #[serde(flatten)]
        plan: Box<PlanRecord>,
        historical_revision: u32,
    },
    Current(Box<PlanRecord>),
}

#[derive(Deserialize)]
pub(crate) struct DeclarationRequest {
    plan_id: String,
    path: String,
    revision: u32,
    #[serde(default, deserialize_with = "advisory")]
    baseline: bool,
    #[serde(default, deserialize_with = "advisory")]
    document: bool,
}

#[derive(Serialize)]
pub(crate) struct PlanDeclaration {
    text: String,
    path: String,
    revision: u32,
    baseline: bool,
}

struct SavedReads<'store> {
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &'store Path,
    store: &'store HistoryStore,
    info: SessionInfo,
}

impl SavedReads<'_> {
    fn exchange_list(&self) -> Result<Vec<ExchangeRollbackReview>> {
        let exchanges = self.store.list_exchange(&self.info.id)?;
        let capability = self.provider_capability()?;
        let provider = self.rewind_provider(&capability)?;
        Ok(ExchangeRollbackReview::list(
            SystemClock.now_ms(),
            exchanges,
            &self.store.list_plan(&self.info.id)?,
            &provider,
        ))
    }

    /// Evaluate each segment against the provider thread that recorded its checkpoints.
    fn fork_turn_list(&self) -> Result<Vec<ForkTurnReview>> {
        let exchanges = self.store.fork_exchanges(&self.info.id)?;
        let capability = self.provider_capability()?;
        let mut choices = Vec::new();
        for segment in exchanges.chunk_by(|left, right| {
            left.session_id == right.session_id && left.disposition() == right.disposition()
        }) {
            let checkpoints = self.store.fork_checkpoints(
                &self.info.id,
                &segment[0],
                &self.info.provider,
                &capability,
            )?;
            Self::append_fork_turns(&mut choices, segment, &checkpoints);
        }
        Ok(choices)
    }

    /// Present finished turns even when their original checkpoint is no longer usable.
    fn append_fork_turns(
        choices: &mut Vec<ForkTurnReview>,
        exchanges: &[crate::session::Exchange],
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
                id: exchange.id.clone(),
                ordinal: exchange.ordinal,
                turn_id: turn.provider().scope.turn_id.as_str().to_owned(),
                turn_ordinal: exchange.turn.len(),
                opening: exchange.opening.clone(),
                prompt: exchange.prompt.clone(),
                elapsed_ms: Some(exchange.duration_ms()),
                fork_unavailable: checkpoints.unavailable(turn),
            });
        }
    }

    fn provider_capability(&self) -> Result<ProviderCapability> {
        let id = self.providers.select(&self.info.provider)?;
        let mut capability = self.providers.descriptor(&id)?.capability;
        capability.native_fork |= self.info.native_fork;
        Ok(capability)
    }

    fn rewind_provider<'session>(
        &'session self,
        capability: &'session ProviderCapability,
    ) -> Result<RewindProvider<'session>> {
        Ok(RewindProvider {
            label: &self.info.provider_label,
            capability,
            native_history: self.info.provider_session_id.is_some(),
            newest_session_compaction_ms: self.store.newest_session_compaction(&self.info.id)?,
        })
    }

    /// Read the answer and progress of the exchange opened by one queued input.
    fn exchange_answer(&self, input_id: &str) -> Result<Option<ExchangeAnswer>> {
        use forge_exchange::turn::{MessageDisplay, MessageKind, MessageState};

        let session = &self.info;
        let Some(exchange) = self.store.load_input_exchange(&session.id, input_id)? else {
            return Ok(None);
        };
        let model = exchange
            .turn
            .iter()
            .rev()
            .find_map(|turn| turn.resolved_model())
            .map_or(session.model.as_str(), |model| model.model_id.as_str());
        let state = exchange.state();
        let answer = (state == crate::session::ExchangeState::Complete).then(|| {
            exchange
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
                .filter(|message| {
                    message.kind() == MessageKind::Assistant
                        && message.display() == MessageDisplay::Response
                        && message.state() == MessageState::Completed
                        && !message.text().trim().is_empty()
                })
                .map(|message| message.text())
                .collect::<Vec<_>>()
                .join("\n\n")
        });
        let turn_failure = exchange
            .turn
            .iter()
            .rev()
            .find_map(|turn| turn.errors().last())
            .map(ToString::to_string);
        let failure = match (turn_failure, exchange.finalization_error.as_deref()) {
            (Some(turn), Some(finalization)) if turn != finalization => {
                Some(format!("{turn}\nFinalization: {finalization}"))
            }
            (Some(turn), _) => Some(turn),
            (None, finalization) => finalization.map(str::to_owned),
        };
        let settings = crate::settings::SettingsStore::read_only(self.data_root)?.get(
            &session.workspace,
            &session.id,
            &session.provider,
        )?;
        let thought = forge_transcript::question::answer_thought(
            &exchange.id,
            settings
                .desired
                .status_thoughts
                .unwrap_or(true)
                .then(|| exchange.latest_reasoning_summary())
                .flatten(),
        )?;
        Ok(Some(ExchangeAnswer {
            exchange_id: exchange.id.clone(),
            state,
            model: model.to_owned(),
            model_label: session
                .model_label
                .as_ref()
                .filter(|_| model == session.model)
                .cloned(),
            effort: session.effort.clone(),
            service_tier: session.service_tier,
            thought,
            activity: forge_exchange::discussion::CommentAnswerActivity::from_exchange(&exchange),
            answer,
            failure,
        }))
    }

    fn execution_report(&self, plan_id: String) -> Result<SavedPlan> {
        let files = self.plan_files()?;
        let exchange = report_exchange(&plan_id).context("invalid execution report identity")?;
        let report = self.store.execution_report(&self.info.id, exchange)?;
        let source = files.capture_report(&report, &self.info.id, &plan_id)?;
        Ok(SavedPlan::ExecutionReport {
            id: plan_id,
            state: "execution_report",
            title: source.document.title.clone(),
            session_id: self.info.id.clone(),
            working_path: source.path.clone(),
            document_version: source.document.version,
            model_revision: source.document.version,
            review_digest: source.saved_digest.clone(),
        })
    }

    /// Read a submitted plan without selecting or resuming its owning task.
    fn plan(&self, plan_id: String, revision: Option<u32>) -> Result<SavedPlan> {
        let plan = self.load_plan(&plan_id)?;
        crate::error::ensure!(plan.review_digest.is_some(), "plan has no submitted review");
        if let Some(revision) = revision {
            let stranded = plan.state == PlanState::Accepted
                && !self
                    .store
                    .list_plan_execution(&self.info.id)?
                    .iter()
                    .any(|execution| execution.plan_id == plan.id);
            if revision != plan.model_revision
                || (plan.state != PlanState::AwaitingReview && !stranded)
            {
                crate::error::ensure!(
                    revision > 0 && revision <= plan.model_revision,
                    "plan revision is unavailable"
                );
                let source = self.plan_files()?.capture_revision_source(
                    &self.info.id,
                    &plan.id,
                    revision,
                )?;
                let mut plan = plan;
                plan.title.clone_from(&source.document.title);
                plan.working_path = source
                    .path
                    .to_str()
                    .context("plan path is not valid UTF-8")?
                    .to_owned();
                plan.document_version = source.document.version;
                plan.model_revision = revision;
                plan.review_digest = Some(forge_plan::digest_serialized(&source.document)?);
                return Ok(SavedPlan::Historical {
                    plan: Box::new(plan),
                    historical_revision: revision,
                });
            }
        }
        Ok(SavedPlan::Current(Box::new(plan)))
    }

    fn plan_list(&self) -> Result<Vec<PlanChoice>> {
        let plan_files = self.plan_files()?;
        let session = &self.info;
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

    /// Read a submitted declaration without opening a provider thread.
    fn plan_declaration(&self, request: DeclarationRequest) -> Result<PlanDeclaration> {
        let DeclarationRequest {
            plan_id,
            path,
            revision,
            baseline,
            document: overview,
        } = request;
        let plan = self.load_plan(&plan_id)?;
        crate::error::ensure!(
            revision > 0 && revision <= plan.model_revision,
            "plan revision is unavailable"
        );
        let document =
            self.plan_files()?
                .read_submitted_document(&self.info.id, &plan_id, revision)?;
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
        } else {
            use forge_syntax::source::SourceSide;
            let (side, missing) = if baseline {
                (SourceSide::Old, "declaration baseline not found")
            } else {
                (SourceSide::New, "proposed declaration not found")
            };
            design.declaration(&path, side)?.context(missing)?.declaration.text.clone()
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
        crate::error::ensure!(
            plan.session_id == self.info.id,
            "plan belongs to another session"
        );
        Ok(plan)
    }

    fn plan_files(&self) -> Result<PlanFileStore> {
        PlanFileStore::new(self.data_root, &self.info.workspace)
    }
}

/// Read the latest draft older than the supplied cursor, regardless of its owning session.
fn recall_prompt_history(
    store: &HistoryStore,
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
            crate::error::ensure!(
                order > 0 && order.to_string() == value,
                "invalid prompt recall cursor"
            );
            Ok(order)
        })
        .transpose()?;
    let entry = store
        .recall_prompt(before)?
        .map(|(order, draft)| RecalledPrompt {
            cursor: order.to_string(),
            draft,
        });
    Ok(PromptRecall { entry })
}
