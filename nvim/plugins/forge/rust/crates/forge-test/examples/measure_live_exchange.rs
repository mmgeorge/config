#![recursion_limit = "256"]
// This benchmark inspects disposable temp storage directly, outside any running host.
#![allow(clippy::disallowed_methods)]
//! Deterministic synthetic multi-child live-exchange benchmark.
//!
//! Drives 1 root exchange and 4 observed child agents executing configurable synthetic
//! commands (~14 KB output each) with an optional ~800 KB `SemanticProgress` plan
//! comparison attached to the working status, and prints a concise JSON summary.

use std::{
    collections::{BTreeMap, HashMap},
    fs,
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, AtomicUsize, Ordering},
    },
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};

use async_trait::async_trait;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::{Context, Result, ensure};
use forge_harness::history::{SqliteStore, state};
use forge_harness::session::continuation::ContinuationBudget;
use forge_harness::session::planning::{
    PlanExecutionRecord, PlanExecutionState, PlanRecord, PlanState,
};
use forge_harness::session::presentation::session::PresentationRequest;
use forge_harness::session::tasks::Task;
use forge_harness::session::{ActivityPhase, ActivitySnapshot};
use forge_plan::SemanticProgress;
use forge_protocol::message::Message;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, AgentActiveState, AgentDelegation, AgentDescription,
    AgentEvent, AgentId, AgentLifecycleEvent, AgentOutcome, BindingId, CancelRequest,
    ConfiguredSession, EventScope, EventSequence, InputAcceptance, InspectableArguments,
    InvocationScope, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageClassification,
    MessageCompletion, MessageOutcome, OpenedSession, OperationContext, PromptRequest,
    ProviderError, ProviderFailure, ProviderFailureKind, ProviderModel, ProviderOperation,
    SessionBinding, SessionConfiguration, SessionRequest, TextUpdate, ThreadId, ToolCompletion,
    ToolDescriptor, ToolItemEvent, ToolOutcome, TurnAddress, TurnInterruptResult, TurnResult,
    capability::CapabilityManifest,
    catalog::QueryContext,
    events::{self, ProviderEventSink},
    message::{AgentMessageRole, AgentMessageStart},
    provider::Provider,
    tool::ToolSemantics,
    turn::{TurnCompletionReason, TurnOutcome},
};
use forge_test::{SessionFixture, TestState, provider::MockProvider};
use forge_thread_identity::ScopeOwner;
use rusqlite::Connection;
use serde::{Deserialize, Serialize};
use tokio::sync::Mutex as AsyncMutex;

const CHILD_NAMES: [&str; 4] = [
    "worker_alpha",
    "worker_beta",
    "worker_gamma",
    "worker_delta",
];
const TOOL_OUTPUT_BYTES: usize = 14 * 1024;
const OUTPUT_CHUNKS_PER_TOOL: usize = 4;
const TARGET_COMPARISON_BYTES: usize = 800 * 1024;

struct CliConfig {
    tools: usize,
    large_comparison: bool,
    sync_interval_ms: u64,
}

impl Default for CliConfig {
    fn default() -> Self {
        Self {
            tools: 600,
            large_comparison: true,
            sync_interval_ms: 25,
        }
    }
}

fn parse_args() -> Result<CliConfig> {
    let mut config = CliConfig::default();
    let mut args = std::env::args().skip(1);
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--tools" => {
                let raw = args.next().context("--tools requires a number")?;
                config.tools = raw.parse().context("invalid --tools value")?;
            }
            "--large-comparison" => config.large_comparison = true,
            "--no-large-comparison" => config.large_comparison = false,
            "--sync-interval-ms" => {
                let raw = args
                    .next()
                    .context("--sync-interval-ms requires a number")?;
                config.sync_interval_ms =
                    raw.parse().context("invalid --sync-interval-ms value")?;
            }
            "--help" | "-h" => {
                eprintln!(
                    "Usage: measure_live_exchange [--tools N] [--large-comparison | --no-large-comparison] [--sync-interval-ms N]"
                );
                std::process::exit(0);
            }
            other => {
                forge_harness::error::bail!("unknown argument: {other}");
            }
        }
    }
    ensure!(config.tools >= 1, "--tools must be at least 1");
    Ok(config)
}

#[derive(Default)]
struct ProviderMetrics {
    event_lags_ms: Mutex<Vec<f64>>,
    turn_completed_at: Mutex<Option<Instant>>,
    dispatched_events: AtomicUsize,
}

impl ProviderMetrics {
    fn record_lag(&self, duration: Duration) {
        self.dispatched_events.fetch_add(1, Ordering::Relaxed);
        self.event_lags_ms
            .lock()
            .unwrap()
            .push(duration.as_secs_f64() * 1000.0);
    }

    fn mark_turn_completed(&self, at: Instant) {
        *self.turn_completed_at.lock().unwrap() = Some(at);
    }
}

struct BenchmarkSession {
    sink: ProviderEventSink,
}

struct BenchmarkProvider {
    tools: usize,
    metrics: Arc<ProviderMetrics>,
    sessions: AsyncMutex<HashMap<BindingId, BenchmarkSession>>,
    turns_started: AtomicUsize,
}

impl BenchmarkProvider {
    fn new(tools: usize, metrics: Arc<ProviderMetrics>) -> Arc<Self> {
        Arc::new(Self {
            tools,
            metrics,
            sessions: AsyncMutex::new(HashMap::new()),
            turns_started: AtomicUsize::new(0),
        })
    }

    fn manifest() -> CapabilityManifest {
        CapabilityManifest::from_descriptor(forge_test::descriptor())
    }
}

#[derive(Serialize)]
struct CommandArgs<'a> {
    command: &'a str,
}

#[derive(Serialize)]
struct DelegateArgs<'a> {
    worker: &'a str,
}

#[async_trait]
impl Provider for BenchmarkProvider {
    async fn capabilities(
        &self,
        _binding: Option<&BindingId>,
    ) -> std::result::Result<CapabilityManifest, ProviderError> {
        Ok(Self::manifest())
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> std::result::Result<OpenedSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadOpen)?;
        let id = BindingId::new(uuid::Uuid::new_v4().to_string())
            .expect("UUID binding identity is nonempty");
        let history = request.history.resume_id().cloned().unwrap_or_else(|| {
            uuid::Uuid::new_v4()
                .to_string()
                .try_into()
                .expect("UUID history identity is nonempty")
        });
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: id.clone(),
            provider_session_id: Some(history),
        };
        let (sink, events) = events::channel(
            id.clone(),
            EventScope::Binding {
                thread_id: ThreadId::from(request.owner().clone()),
            },
        );
        self.sessions
            .lock()
            .await
            .insert(id, BenchmarkSession { sink });
        Ok(OpenedSession {
            binding,
            capabilities: Self::manifest(),
            events,
        })
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        _binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> std::result::Result<ConfiguredSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        Ok(ConfiguredSession {
            configuration,
            capabilities: Self::manifest(),
            watermark: EventSequence::default(),
        })
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.sessions.lock().await.remove(binding);
        Ok(())
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        _binding: &BindingId,
        request: CancelRequest,
    ) -> std::result::Result<TurnInterruptResult, ProviderError> {
        context.check_admission(ProviderOperation::TurnInterrupt)?;
        Ok(TurnInterruptResult {
            operation_id: context.id().clone(),
            thread_id: request.scope.thread_id.clone(),
            turn_id: request.scope.turn_id.clone(),
            withdrawn: None,
            watermark: EventSequence::default(),
        })
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> std::result::Result<InputAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnStart)?;
        let sink = self
            .sessions
            .lock()
            .await
            .get(binding)
            .map(|session| session.sink.clone())
            .ok_or_else(|| {
                ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::SessionMissing,
                )
            })?;
        let turn_index = self.turns_started.fetch_add(1, Ordering::Relaxed);
        let tools = self.tools;
        let metrics = self.metrics.clone();
        let acceptance = InputAcceptance {
            submission_id: request.submission_id.clone(),
        };
        let parent = sink.invocation_sink(&request.scope)?;
        let root_address = TurnAddress {
            scope: request.scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        let publisher = parent.turn_publisher(root_address.clone())?;
        tokio::spawn(async move {
            if let Err(err) = run_benchmark_turn(
                turn_index,
                tools,
                request,
                parent,
                root_address,
                publisher,
                metrics,
            )
            .await
            {
                eprintln!("benchmark turn error: {err}");
            }
        });
        Ok(acceptance)
    }

    async fn terminate(&self, context: OperationContext) -> std::result::Result<(), ProviderError> {
        self.shutdown(context).await
    }

    async fn shutdown(&self, context: OperationContext) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        self.sessions.lock().await.clear();
        Ok(())
    }

    async fn model_list(
        &self,
        context: OperationContext,
        _query: QueryContext,
    ) -> std::result::Result<Vec<ProviderModel>, ProviderError> {
        context.check_admission(ProviderOperation::ModelList)?;
        Ok(vec![forge_test::model("synth-model")])
    }
}

async fn send_timed(
    writer: &AdapterActivityWriter,
    activity: AdapterActivity,
    metrics: &ProviderMetrics,
) -> std::result::Result<(), ProviderError> {
    let started = Instant::now();
    writer.send_wait(activity).await?;
    metrics.record_lag(started.elapsed());
    Ok(())
}

async fn emit_synthetic_tool(
    writer: &AdapterActivityWriter,
    turn: &TurnAddress,
    tool_index: usize,
    metrics: &ProviderMetrics,
) -> std::result::Result<(), ProviderError> {
    let item_id = ItemId::new(format!("tool-{tool_index:04}")).expect("item id is nonempty");
    let command = format!("check_module_{tool_index:04} --workspace widget_builder");
    let descriptor = ToolDescriptor {
        semantics: ToolSemantics::Command {
            text: command.clone(),
            shell: Some("nu".into()),
            directory: Some("widget_builder".into()),
        },
        name: "shell".into(),
        title: format!("Check module {tool_index:04}"),
        arguments: InspectableArguments::capture(CommandArgs { command: &command })
            .expect("command arguments serialize"),
    };
    send_timed(
        writer,
        AdapterActivity::Item {
            thread_id: turn.thread_id.clone(),
            turn_id: turn.turn_id.clone(),
            item_id: item_id.clone(),
            event: ItemEvent::Started(ItemStart::CommandExecution(descriptor)),
        },
        metrics,
    )
    .await?;
    send_timed(
        writer,
        AdapterActivity::Item {
            thread_id: turn.thread_id.clone(),
            turn_id: turn.turn_id.clone(),
            item_id: item_id.clone(),
            event: ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        },
        metrics,
    )
    .await?;
    let chunk_size = TOOL_OUTPUT_BYTES / OUTPUT_CHUNKS_PER_TOOL;
    for chunk_idx in 0..OUTPUT_CHUNKS_PER_TOOL {
        let chunk = build_synthetic_chunk(tool_index, chunk_idx, chunk_size);
        send_timed(
            writer,
            AdapterActivity::Item {
                thread_id: turn.thread_id.clone(),
                turn_id: turn.turn_id.clone(),
                item_id: item_id.clone(),
                event: ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append(chunk)),
                },
            },
            metrics,
        )
        .await?;
    }
    send_timed(
        writer,
        AdapterActivity::Item {
            thread_id: turn.thread_id.clone(),
            turn_id: turn.turn_id.clone(),
            item_id,
            event: ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        },
        metrics,
    )
    .await?;
    Ok(())
}

fn build_synthetic_chunk(tool_index: usize, chunk_index: usize, target_bytes: usize) -> String {
    let mut output = String::with_capacity(target_bytes + 64);
    let mut line_no = 0usize;
    while output.len() < target_bytes {
        output.push_str(&format!(
            "module_{tool_index:04}: chunk={chunk_index} line={line_no:03} status=ok elapsed_us=37\n"
        ));
        line_no += 1;
    }
    output.truncate(target_bytes);
    output
}

async fn run_benchmark_turn(
    turn_index: usize,
    total_tools: usize,
    request: PromptRequest,
    parent: ProviderEventSink,
    root_turn: TurnAddress,
    publisher: forge_provider_api::events::TurnPublisher,
    metrics: Arc<ProviderMetrics>,
) -> std::result::Result<(), ProviderError> {
    publisher.start_handle().observed(now_ms()).await?;
    if turn_index > 0 {
        let completed_at = now_ms();
        let result = TurnResult::new(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            completed_at,
            None,
            request.input_coverage(),
            Vec::new(),
            None,
        )
        .expect("synthetic empty turn result is valid");
        publisher.native_ended().await;
        publisher.completed(result, completed_at).await?;
        return Ok(());
    }

    let root_writer = parent.activity_writer();
    let (root_tools, child_counts) = distribute_tools(total_tools);

    // Start all 4 observed children before running interleaved tool workloads.
    let mut child_handles = Vec::with_capacity(CHILD_NAMES.len());
    let mut next_tool_id = 1usize;
    for (idx, name) in CHILD_NAMES.iter().enumerate() {
        let count = child_counts[idx];
        let start_id = next_tool_id;
        next_tool_id += count;

        let delegation_item =
            ItemId::new(format!("delegate-{idx}")).expect("delegation item id is nonempty");
        let delegation = ToolDescriptor {
            semantics: Default::default(),
            name: "delegate_worker".into(),
            title: format!("Delegate to {name}"),
            arguments: InspectableArguments::capture(DelegateArgs { worker: name })
                .expect("delegate args serialize"),
        };
        send_timed(
            &root_writer,
            AdapterActivity::Item {
                thread_id: root_turn.thread_id.clone(),
                turn_id: root_turn.turn_id.clone(),
                item_id: delegation_item.clone(),
                event: ItemEvent::Started(ItemStart::ToolCall(delegation)),
            },
            &metrics,
        )
        .await?;
        send_timed(
            &root_writer,
            AdapterActivity::Item {
                thread_id: root_turn.thread_id.clone(),
                turn_id: root_turn.turn_id.clone(),
                item_id: delegation_item.clone(),
                event: ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            },
            &metrics,
        )
        .await?;

        let agent_id = AgentId::new(format!("child-agent-{idx}")).expect("agent id is nonempty");
        let child_scope = InvocationScope::new(
            root_turn
                .scope
                .thread_id
                .child(&agent_id)
                .expect("child thread id is valid"),
            root_turn.scope.exchange_id.clone(),
        );
        let child_turn = TurnAddress {
            thread_id: child_scope.thread_id.clone(),
            turn_id: child_scope.turn_id().expect("child turn id is valid"),
            scope: child_scope,
        };
        let agent = Arc::new(AgentDescription {
            model: Some("synth-model".into()),
            reasoning_effort: Some("medium".into()),
            parent_agent_id: None,
            delegation: Some(AgentDelegation {
                parent_thread_id: root_turn.thread_id.clone(),
                parent_turn_id: root_turn.turn_id.clone(),
                parent_item_id: Some(delegation_item.clone()),
            }),
            thread_id: Some(child_turn.thread_id.clone()),
            definition: forge_provider_api::agent::AgentProfile::Known((*name).into()),
            nickname: Some((*name).into()),
            task: Some(format!("Verify widget_builder batch {idx}")),
        });
        send_timed(
            &root_writer,
            AdapterActivity::Agent {
                agent_id: agent_id.clone(),
                event: AgentEvent::Lifecycle {
                    event: AgentLifecycleEvent::Started {
                        agent: agent.clone(),
                        state: AgentActiveState::Starting,
                    },
                },
            },
            &metrics,
        )
        .await?;
        let child_publisher = parent.observed_turn_publisher(child_turn.clone())?;
        child_publisher.start_handle().observed(now_ms()).await?;
        let child_writer = parent
            .activity_writer()
            .register_observed_turn(child_turn.clone())?;
        child_handles.push((
            idx,
            *name,
            start_id,
            count,
            delegation_item,
            agent_id,
            agent,
            child_turn,
            child_publisher,
            child_writer,
        ));
    }

    let root_start_id = next_tool_id;
    let mut join_set = tokio::task::JoinSet::new();

    for (
        idx,
        name,
        start_id,
        count,
        delegation_item,
        agent_id,
        agent,
        child_turn,
        child_publisher,
        child_writer,
    ) in child_handles
    {
        let root_writer = root_writer.clone();
        let root_turn = root_turn.clone();
        let metrics = metrics.clone();
        join_set.spawn(async move {
            for offset in 0..count {
                emit_synthetic_tool(&child_writer, &child_turn, start_id + offset, &metrics)
                    .await?;
            }
            let message_id =
                ItemId::new(format!("child-msg-{idx}")).expect("child msg id is nonempty");
            let text = Arc::new(format!("{name} verified {count} modules."));
            for activity in AdapterActivity::complete_agent_message(
                &child_turn.thread_id,
                &child_turn.turn_id,
                &message_id,
                AgentMessageStart {
                    text: Arc::clone(&text),
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                },
                MessageCompletion {
                    text,
                    outcome: MessageOutcome::Completed,
                },
            ) {
                send_timed(&child_writer, activity, &metrics).await?;
            }
            send_timed(
                &child_writer,
                AdapterActivity::Agent {
                    agent_id,
                    event: AgentEvent::Lifecycle {
                        event: AgentLifecycleEvent::Finished {
                            agent,
                            outcome: AgentOutcome::Completed,
                        },
                    },
                },
                &metrics,
            )
            .await?;
            child_publisher.native_ended().await;
            let completed_at = now_ms();
            let result = TurnResult::new(
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
                completed_at,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )
            .expect("synthetic child turn result is valid");
            child_publisher.completed(result, completed_at).await?;
            send_timed(
                &root_writer,
                AdapterActivity::Item {
                    thread_id: root_turn.thread_id.clone(),
                    turn_id: root_turn.turn_id.clone(),
                    item_id: delegation_item,
                    event: ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                        outcome: ToolOutcome::Succeeded,
                        descriptor: None,
                        output: None,
                        changes: Default::default(),
                    })),
                },
                &metrics,
            )
            .await?;
            Ok::<(), ProviderError>(())
        });
    }

    // Run root tools concurrently with the 4 child workers.
    for offset in 0..root_tools {
        emit_synthetic_tool(&root_writer, &root_turn, root_start_id + offset, &metrics).await?;
    }

    while let Some(joined) = join_set.join_next().await {
        match joined {
            Ok(Ok(())) => {}
            Ok(Err(err)) => return Err(err),
            Err(err) => {
                eprintln!("child task panicked: {err}");
            }
        }
    }

    let root_msg_id = ItemId::new("root-summary").expect("root msg id is nonempty");
    let summary = Arc::new(format!(
        "Completed verification across {total_tools} synthetic modules."
    ));
    for activity in AdapterActivity::complete_agent_message(
        &root_turn.thread_id,
        &root_turn.turn_id,
        &root_msg_id,
        AgentMessageStart {
            text: Arc::clone(&summary),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        },
        MessageCompletion {
            text: summary,
            outcome: MessageOutcome::Completed,
        },
    ) {
        send_timed(&root_writer, activity, &metrics).await?;
    }

    let completed_at = now_ms();
    let result = TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        completed_at,
        None,
        request.input_coverage(),
        Vec::new(),
        None,
    )
    .expect("synthetic root turn result is valid");
    publisher.native_ended().await;
    metrics.mark_turn_completed(Instant::now());
    publisher.completed(result, completed_at).await?;
    Ok(())
}

fn distribute_tools(total: usize) -> (usize, [usize; 4]) {
    let root = if total >= 5 { (total / 10).max(1) } else { 0 };
    let remaining = total.saturating_sub(root);
    let base = remaining / 4;
    let extra = remaining % 4;
    let mut children = [base; 4];
    for slot in children.iter_mut().take(extra) {
        *slot += 1;
    }
    (root, children)
}

fn build_large_semantic_progress(target_bytes: usize) -> SemanticProgress {
    let mut progress = SemanticProgress::default();
    let mut index = 0usize;
    let mut approx_bytes = 0usize;
    while approx_bytes < target_bytes {
        let path = format!("crates/widget_builder/src/module_{index:04}.rs");
        let detail = format!(
            "{path}: synthetic declaration comparison entry {index:04} verifying struct WidgetSpec{index:04} and method build_stage_{index:04}"
        );
        match index % 4 {
            0 => {
                approx_bytes += path.len() + 4;
                progress.matched.push(path.clone());
            }
            1 => {
                approx_bytes += detail.len() + 4;
                progress.different.push(detail);
            }
            2 => {
                approx_bytes += detail.len() + 4;
                progress.missing.push(detail);
            }
            _ => {
                approx_bytes += detail.len() + 4;
                progress.unverified.push(detail);
            }
        }
        let digest = format!("{index:064x}");
        approx_bytes += path.len() + digest.len() + 8;
        progress.source_digest.insert(path, digest);
        index += 1;
    }
    progress
}

fn seed_large_comparison_task(
    data_root: &Path,
    session_id: &str,
    baseline_checkpoint: Option<String>,
) -> Result<usize> {
    let plan_id = "bench-plan-01".to_owned();
    let execution_id = "bench-exec-01".to_owned();
    let progress = build_large_semantic_progress(TARGET_COMPARISON_BYTES);
    let progress_bytes = serde_json::to_vec(&progress)?.len();

    let plan = PlanRecord {
        id: plan_id.clone(),
        session_id: session_id.to_owned(),
        title: "Synthetic widget_builder implementation plan".into(),
        request: "Build and verify all widget_builder modules".into(),
        state: PlanState::Generating,
        working_path: "working.json".into(),
        document_version: 1,
        model_revision: 0,
        user_revision: 0,
        created_at_ms: 1,
        updated_at_ms: 1,
        submitted_version: None,
        accepted_revision: None,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        review_digest: None,
        accepted_digest: None,
        elicitation: None,
        review: None,
        question_ledger: Default::default(),
        generation: Default::default(),
        validation_warning: Vec::new(),
    };
    let execution = PlanExecutionRecord {
        id: execution_id,
        session_id: session_id.to_owned(),
        plan_id,
        state: PlanExecutionState::Paused,
        original_revision: 1,
        revision: 1,
        generation: 0,
        baseline_checkpoint,
        manual_verification: Vec::new(),
        implementation_report: None,
        planning_provider_session_id: None,
        execution_provider_session_id: None,
        lifecycle: Vec::new(),
        findings: Vec::new(),
        progress,
        revision_history: Vec::new(),
        approval_comments: Vec::new(),
        pending_revision_reason: None,
        resume_after_review: false,
        observed_source: BTreeMap::new(),
        observed_checkpoint: None,
        observed_document_version: 0,
        created_at_ms: 1,
        completed_at_ms: None,
    };

    let mut store = SqliteStore::open(data_root)?;
    store.save_plan(&plan)?;
    store.save_plan_execution(&execution)?;
    drop(store);

    let revision_dir = state::directory(data_root)
        .join("plans")
        .join(session_id)
        .join(&plan.id)
        .join("revisions");
    fs::create_dir_all(&revision_dir)?;
    let submitted_document = forge_plan::PlanDocument {
        schema_version: forge_plan::PLAN_SCHEMA_VERSION,
        version: 1,
        plan_id: plan.id.clone(),
        title: plan.title.clone(),
        prompt: plan.request.clone(),
        overview: "Synthetic widget_builder implementation plan overview.".into(),
        design: None,
        usage: None,
        entity_changes: Vec::new(),
        dependencies: Vec::new(),
        flows: Vec::new(),
        stages: Vec::new(),
        assumptions: Vec::new(),
    };
    fs::write(
        revision_dir.join("submitted-0001.json"),
        serde_json::to_vec(&submitted_document)?,
    )?;

    let task = Task::execute(
        "Synthetic widget_builder implementation plan".into(),
        execution,
        ContinuationBudget {
            turn_count: 1,
            max_turn_count: 1,
            consecutive_no_progress: 0,
            max_consecutive_no_progress: 1,
        },
        now_ms(),
    )?;
    let task_json = serde_json::to_string(&task)?;
    let db_path = state::database(data_root);
    let conn = Connection::open(&db_path)?;
    conn.execute(
        "UPDATE session SET task = ?2 WHERE id = ?1",
        rusqlite::params![session_id, task_json],
    )?;
    Ok(progress_bytes)
}

/// Tracks cumulative SQLite WAL frames and commit records across WAL checkpoints/resets.
struct WalTracker {
    wal_path: PathBuf,
    // Highest observed (frames, commits) per WAL salt-1 generation.
    generations: HashMap<u32, (u64, u64)>,
}

impl WalTracker {
    fn new(db_path: &Path) -> Self {
        let mut wal_os = db_path.as_os_str().to_os_string();
        wal_os.push("-wal");
        Self {
            wal_path: PathBuf::from(wal_os),
            generations: HashMap::new(),
        }
    }

    fn sample(&mut self) {
        let Ok(bytes) = fs::read(&self.wal_path) else {
            return;
        };
        if bytes.len() < 32 {
            return;
        }
        let magic = u32::from_be_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]);
        if magic != 0x377f_0682 && magic != 0x377f_0683 {
            return;
        }
        let page_size = u32::from_be_bytes([bytes[8], bytes[9], bytes[10], bytes[11]]) as usize;
        if page_size < 512 || !page_size.is_power_of_two() {
            return;
        }
        let header_salt1 = u32::from_be_bytes([bytes[16], bytes[17], bytes[18], bytes[19]]);
        let header_salt2 = u32::from_be_bytes([bytes[20], bytes[21], bytes[22], bytes[23]]);
        let frame_size = 24 + page_size;
        let mut frames = 0u64;
        let mut commits = 0u64;
        let mut offset = 32usize;
        while offset + frame_size <= bytes.len() {
            let db_size = u32::from_be_bytes([
                bytes[offset + 4],
                bytes[offset + 5],
                bytes[offset + 6],
                bytes[offset + 7],
            ]);
            let salt1 = u32::from_be_bytes([
                bytes[offset + 8],
                bytes[offset + 9],
                bytes[offset + 10],
                bytes[offset + 11],
            ]);
            let salt2 = u32::from_be_bytes([
                bytes[offset + 12],
                bytes[offset + 13],
                bytes[offset + 14],
                bytes[offset + 15],
            ]);
            if salt1 != header_salt1 || salt2 != header_salt2 {
                break;
            }
            frames += 1;
            if db_size > 0 {
                commits += 1;
            }
            offset += frame_size;
        }
        let entry = self.generations.entry(header_salt1).or_insert((0, 0));
        if frames > entry.0 {
            entry.0 = frames;
        }
        if commits > entry.1 {
            entry.1 = commits;
        }
    }

    fn totals(&self) -> (u64, u64) {
        let frames = self.generations.values().map(|(f, _)| *f).sum();
        let commits = self.generations.values().map(|(_, c)| *c).sum();
        (frames, commits)
    }
}

fn truncate_wal(db_path: &Path) -> Result<()> {
    let conn = Connection::open(db_path)?;
    conn.execute_batch("PRAGMA wal_checkpoint(TRUNCATE);")?;
    Ok(())
}

fn percentile(samples: &mut [f64], p: f64) -> f64 {
    if samples.is_empty() {
        return 0.0;
    }
    samples.sort_by(|a, b| a.total_cmp(b));
    let idx = ((samples.len() as f64 - 1.0) * p).round() as usize;
    samples[idx.min(samples.len() - 1)]
}

fn round2(value: f64) -> f64 {
    (value * 100.0).round() / 100.0
}

fn now_ms() -> i64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_millis() as i64)
        .unwrap_or(1)
}

#[derive(Deserialize)]
struct ActivityChanged {
    activity: ActivitySnapshot,
}

#[derive(Serialize)]
struct BenchmarkReport {
    tools: usize,
    children: usize,
    large_comparison: bool,
    comparison_bytes: usize,
    dispatched_events: usize,
    wall_ms: f64,
    drain_after_complete_ms: f64,
    max_event_lag_ms: f64,
    p95_event_lag_ms: f64,
    document_changed_bytes: usize,
    document_changed_count: usize,
    sync_count: usize,
    p95_sync_ms: f64,
    sqlite_wal_frames: u64,
    sqlite_commits: u64,
}

#[tokio::main]
async fn main() -> Result<()> {
    let config = parse_args()?;
    let state = TestState::new()?;
    let data_root = state.path().join("data");

    // 1. Create a clean disposable session, then shut down so we can optionally seed the
    //    active Implement task with an ~800 KB SemanticProgress before reopening.
    let mut setup = SessionFixture::builder()
        .state(state.clone())
        .open()
        .await?;
    let session_id = setup.session.clone();
    let baseline_checkpoint = if config.large_comparison {
        setup
            .provider()
            .turn([forge_test::provider::step::response(
                "Baseline initialized.",
            )])
            .await?;
        let warmup = setup.chat("Initialize baseline").await?;
        warmup.checkpoint_before
    } else {
        None
    };
    setup.shutdown().await?;

    let comparison_bytes = if config.large_comparison {
        seed_large_comparison_task(&data_root, &session_id, baseline_checkpoint)?
    } else {
        0
    };

    // 2. Reopen the disposable session against the deterministic BenchmarkProvider.
    let provider_metrics = Arc::new(ProviderMetrics::default());
    let provider = BenchmarkProvider::new(config.tools, provider_metrics.clone());
    let providers = MockProvider::default();
    providers.session(provider);
    let mut test = SessionFixture::builder()
        .state(state.clone())
        .resume(session_id.clone())
        .provider(providers)
        .open()
        .await?;

    // 3. Open a live transcript document so SessionPresentation projects every update.
    let document = DocumentId("bench-transcript".into());
    let view = ViewId("bench-view".into());
    let opened = test
        .client
        .service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view,
                width: WidthProfile::default(),
            },
        )
        .await?
        .into_open()?;
    let initial_revision = opened.transcript.revision;
    test.client.discard_buffered_notifications();

    // 4. Truncate WAL right before the measured exchange so WAL frame/commit counts cover
    //    only the live exchange under test.
    let db_path = state::database(&data_root);
    truncate_wal(&db_path)?;
    let stop_flag = Arc::new(AtomicBool::new(false));

    let wal_stop = stop_flag.clone();
    let wal_db_path = db_path.clone();
    let wal_task = tokio::spawn(async move {
        let mut tracker = WalTracker::new(&wal_db_path);
        while !wal_stop.load(Ordering::Relaxed) {
            tracker.sample();
            tokio::time::sleep(Duration::from_millis(15)).await;
        }
        tracker.sample();
        tracker.totals()
    });

    // 5. Interleave `session.active.document` (`Sync`) calls while the exchange runs.
    let sync_stop = stop_flag.clone();
    let sync_service = test.client.service.clone();
    let sync_session = session_id.clone();
    let sync_doc = document.clone();
    let sync_interval = Duration::from_millis(config.sync_interval_ms.max(1));
    let sync_task = tokio::spawn(async move {
        let mut revision = initial_revision;
        let mut latencies_ms = Vec::new();
        while !sync_stop.load(Ordering::Relaxed) {
            let started = Instant::now();
            if let Ok(reply) = sync_service
                .document(
                    Some(sync_session.clone()),
                    PresentationRequest::Sync {
                        document: sync_doc.clone(),
                        revision,
                    },
                )
                .await
            {
                latencies_ms.push(started.elapsed().as_secs_f64() * 1000.0);
                if let Ok(sync) = reply.into_sync() {
                    if let Some(snapshot) = sync.snapshot {
                        revision = snapshot.revision;
                    } else if let Some(last) = sync.patch.last() {
                        revision = last.next;
                    }
                }
            }
            tokio::time::sleep(sync_interval).await;
        }
        latencies_ms
    });

    // 6. Submit the prompt and drain all notifications until the exchange settles to Idle.
    let started_at = Instant::now();
    let _submission = test
        .submit("Build and verify all widget_builder modules")
        .await?;

    let mut document_changed_count = 0usize;
    let mut document_changed_bytes = 0usize;
    let mut recent_events = std::collections::VecDeque::new();
    let settled_at = loop {
        let frame = match tokio::time::timeout(Duration::from_secs(60), test.client.frame()).await {
            Ok(frame) => frame?,
            Err(_) => {
                let state = test.client.state(&session_id).await.ok();
                forge_harness::error::bail!(
                    "timed out waiting for settlement (dispatched_events={}, turn_completed={}, document_changed_count={}, document_changed_bytes={}, state_status={:?}, recent_events={:?})",
                    provider_metrics.dispatched_events.load(Ordering::Relaxed),
                    provider_metrics.turn_completed_at.lock().unwrap().is_some(),
                    document_changed_count,
                    document_changed_bytes,
                    state.map(|s| s.status),
                    recent_events,
                );
            }
        };
        if let Message::Event(event) = frame {
            let encoded = serde_json::to_vec(&event)?;
            if recent_events.len() >= 8 {
                recent_events.pop_front();
            }
            let max_preview = if event.event == "provider_event" {
                800
            } else {
                120
            };
            let preview =
                String::from_utf8_lossy(&encoded[..encoded.len().min(max_preview)]).into_owned();
            recent_events.push_back((event.event.clone(), encoded.len(), preview));
            if event.event == "document_changed" {
                document_changed_count += 1;
                document_changed_bytes += encoded.len();
            } else if event.event == "activity_changed"
                && let Ok(changed) = event.decode_payload::<ActivityChanged>()
                && changed.activity.phase == ActivityPhase::Idle
                && provider_metrics.turn_completed_at.lock().unwrap().is_some()
            {
                break Instant::now();
            }
        }
    };
    let wall_ms = started_at.elapsed().as_secs_f64() * 1000.0;

    stop_flag.store(true, Ordering::Relaxed);
    let mut sync_latencies = sync_task.await.context("sync task failed")?;
    let (sqlite_wal_frames, sqlite_commits) = wal_task.await.context("wal task failed")?;

    let _ = test
        .client
        .service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Close { document },
        )
        .await;
    test.shutdown().await?;

    let drain_after_complete_ms = provider_metrics
        .turn_completed_at
        .lock()
        .unwrap()
        .map(|completed| {
            settled_at
                .saturating_duration_since(completed)
                .as_secs_f64()
                * 1000.0
        })
        .unwrap_or(0.0);
    let mut lags = provider_metrics.event_lags_ms.lock().unwrap().clone();
    let max_event_lag_ms = lags.iter().copied().fold(0.0_f64, f64::max);
    let p95_event_lag_ms = percentile(&mut lags, 0.95);
    let sync_count = sync_latencies.len();
    let p95_sync_ms = percentile(&mut sync_latencies, 0.95);

    let report = BenchmarkReport {
        tools: config.tools,
        children: CHILD_NAMES.len(),
        large_comparison: config.large_comparison,
        comparison_bytes,
        dispatched_events: provider_metrics.dispatched_events.load(Ordering::Relaxed),
        wall_ms: round2(wall_ms),
        drain_after_complete_ms: round2(drain_after_complete_ms),
        max_event_lag_ms: round2(max_event_lag_ms),
        p95_event_lag_ms: round2(p95_event_lag_ms),
        document_changed_bytes,
        document_changed_count,
        sync_count,
        p95_sync_ms: round2(p95_sync_ms),
        sqlite_wal_frames,
        sqlite_commits,
    };
    println!("{}", serde_json::to_string_pretty(&report)?);
    Ok(())
}
