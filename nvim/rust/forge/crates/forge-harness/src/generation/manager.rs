use anyhow::{Context, Result, ensure};
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_protocol::{
    message::{Message, RequestEvent, SessionEvent},
    outbound::MessageSender,
};
use serde::Deserialize;

#[derive(serde::Serialize)]
struct ObservationEnd {
    reason: &'static str,
}

#[derive(serde::Serialize)]
pub struct BackgroundTimeline<Session> {
    sessions: Vec<Session>,
    session: Option<Session>,
    #[serde(skip_serializing_if = "Option::is_none", flatten)]
    detail: Option<TimelineDetail>,
}

#[derive(serde::Serialize)]
struct TimelineDetail {
    settings: crate::settings::SettingsSnapshot,
    result: Option<BackgroundPresentation>,
}

/// Select a saved conversation and optionally update its settings or presentation.
#[derive(Default, Deserialize)]
pub struct BackgroundTimelineRequest {
    pub data_root: PathBuf,
    pub workspace: String,
    pub session_id: Option<String>,
    pub presentation: Option<crate::buffer::session::PresentationRequest>,
    pub auto_compaction: Option<crate::session::AutoCompaction>,
    pub expected_revision: Option<u64>,
}

impl<Session> BackgroundTimeline<Session> {
    pub fn presentation(&self) -> Option<&BackgroundPresentation> {
        self.detail.as_ref()?.result.as_ref()
    }
}

/// The selected operation defines the editor's reply shape.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum BackgroundPresentation {
    Open(Box<crate::buffer::session::PresentationOpen>),
    Sync(Box<crate::buffer::session::PresentationSync<forge_buffer::patch::BufferPatch>>),
    Highlighted {},
    Diff(crate::buffer::session::diff_view::DiffUpdate),
    Dispatched(crate::buffer::session::PresentationReply),
}

#[derive(serde::Serialize)]
#[serde(tag = "kind", content = "data", rename_all = "snake_case")]
enum DocumentProgress<'a> {
    Status(&'a crate::session::state_machine::SessionPhase),
}

#[derive(serde::Serialize)]
struct GenerationProgress<'a, Event> {
    session_id: &'a str,
    event: Event,
}

#[derive(serde::Serialize)]
struct CleanupFailure {
    error: String,
}

use std::sync::atomic::{AtomicBool, Ordering};
use std::{collections::HashMap, fs, path::PathBuf, sync::Arc, time::Duration};
use tokio::sync::{Mutex, Semaphore, oneshot};
use tokio::task::JoinSet;
use tracing::{Instrument, instrument::WithSubscriber};

use super::BackgroundContext;
use crate::{
    broker::{BrokerRuntime, HarnessBroker, InitializeRequest},
    generation::TextGenerationConfig,
    session::SessionStore,
    storage::SqliteStore,
};

/// Captures all immutable inputs for a single Background exchange.
pub struct BackgroundRequest {
    /// Request cancellation retained through admission and provider cleanup.
    pub cancellation: super::CancellationToken,
    /// Current response contract, independent of the conversation's preceding task.
    pub purpose: crate::provider::TextGeneration,
    /// Explicit provider settings, independent of the selected chat.
    pub config: TextGenerationConfig,
    /// Repository and history captured with the current diff.
    pub context: BackgroundContext,
    /// Complete current task input.
    pub input: String,
    /// Request-correlated delivery channel for progress and session errors.
    pub delivery: Option<(MessageSender, u64)>,
}

#[derive(serde::Serialize)]
/// Returns generated text before optional background maintenance finishes.
pub struct BackgroundResult {
    /// Durable session owning the generation and its timeline.
    pub session_id: String,
    /// Validated final assistant message.
    pub text: String,
}

/// Retain the native owner and its observer between tool-free generation requests.
struct RetainedBackground {
    runtime: Arc<BrokerRuntime>,
    ownership: Arc<fs::File>,
    trace: Arc<forge_trace::TraceStore>,
    session_id: String,
    observer: Arc<crate::provider::session_execution::SessionObservationInbox>,
    leased: AtomicBool,
    last_used: std::sync::Mutex<std::time::Instant>,
}

struct BackgroundLease {
    retained: Arc<RetainedBackground>,
}

enum ObservationContinuity {
    Reliable,
    Collected,
    Lost,
}

impl BackgroundLease {
    fn acquire(retained: Arc<RetainedBackground>) -> Result<Self> {
        ensure!(
            !retained.leased.swap(true, Ordering::AcqRel),
            "Background runtime is already leased"
        );
        Ok(Self { retained })
    }
}

impl Drop for BackgroundLease {
    fn drop(&mut self) {
        *self
            .retained
            .last_used
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = std::time::Instant::now();
        self.retained.leased.store(false, Ordering::Release);
    }
}

/// Owns Background operation lifetimes independently of interactive Harness startup.
pub struct BackgroundManager {
    providers: forge_provider_api::registry::ProviderCatalog,
    source: forge_provider_api::registry::ProviderSource,
    pub(super) repositories: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    markdown_math: std::sync::OnceLock<Arc<crate::markdown_math::MarkdownMath>>,
    admission: Mutex<HashMap<String, Arc<Mutex<()>>>>,
    tasks: Mutex<JoinSet<()>>,
    trace: Mutex<HashMap<PathBuf, Arc<forge_trace::TraceStore>>>,
    runtime_admission: Semaphore,
    preparation: Mutex<()>,
    shutdown: super::CancellationToken,
    retained: Mutex<HashMap<String, Arc<RetainedBackground>>>,
    cleanup_pending: std::sync::Mutex<Vec<Arc<RetainedBackground>>>,
    presentation:
        Mutex<HashMap<String, Arc<std::sync::Mutex<crate::buffer::session::SessionPresentation>>>>,
}

impl BackgroundManager {
    /// Share native repository and diff ownership with the host.
    pub fn new(
        source: impl Into<forge_provider_api::registry::ProviderSource>,
        repositories: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Arc<Self> {
        let source = source.into();
        Arc::new(Self {
            providers: source.catalog(),
            source,
            repositories,
            diff,
            syntax,
            markdown_math: std::sync::OnceLock::new(),
            admission: Mutex::new(HashMap::new()),
            tasks: Mutex::new(JoinSet::new()),
            trace: Mutex::new(HashMap::new()),
            runtime_admission: Semaphore::new(4),
            preparation: Mutex::new(()),
            shutdown: super::CancellationToken::new(),
            retained: Mutex::new(HashMap::new()),
            cleanup_pending: std::sync::Mutex::new(Vec::new()),
            presentation: Mutex::new(HashMap::new()),
        })
    }

    /// Install the host converter before background documents are opened.
    pub(crate) fn set_markdown_math(&self, convert: Arc<crate::markdown_math::MarkdownMath>) {
        self.markdown_math.get_or_init(|| convert);
    }

    /// Admit one persistent exchange and retain cleanup after returning its text.
    pub async fn generate(
        self: &Arc<Self>,
        request: BackgroundRequest,
    ) -> Result<BackgroundResult> {
        let (sender, receiver) = oneshot::channel();
        let owner = Arc::clone(self);
        let mut tasks = self.tasks.lock().await;
        ensure!(
            !self.shutdown.is_cancelled(),
            "Background manager is shutting down"
        );
        while tasks.try_join_next().is_some() {}
        let trace = {
            let mut trace = self.trace.lock().await;
            match trace.entry(request.config.data_root.clone()) {
                std::collections::hash_map::Entry::Occupied(entry) => entry.get().clone(),
                std::collections::hash_map::Entry::Vacant(entry) => entry
                    .insert(Arc::new(crate::trace::open(&request.config.data_root)?))
                    .clone(),
            }
        };
        let dispatch = trace.dispatch();
        let span = tracing::dispatcher::with_default(&dispatch, || {
            tracing::info_span!(
                "background.generation",
                request_id = request.delivery.as_ref().map(|(_, request_id)| *request_id),
                process_id = std::process::id(),
                session_id = tracing::field::Empty,
                method = "repository.generation",
                provider = request.config.provider.kind.as_str(),
            )
        });
        tasks.spawn(
            async move {
                owner.run(request, sender, trace).await;
            }
            .instrument(span)
            .with_subscriber(dispatch),
        );
        drop(tasks);
        receiver
            .await
            .context("Background generation worker stopped")?
    }

    async fn run(
        &self,
        request: BackgroundRequest,
        sender: oneshot::Sender<Result<BackgroundResult>>,
        trace: Arc<forge_trace::TraceStore>,
    ) {
        let key = format!(
            "{}:{}",
            request.config.data_root.display(),
            request.context.workspace
        );
        let gate = self
            .admission
            .lock()
            .await
            .entry(key.clone())
            .or_default()
            .clone();
        let admitted = async {
            let admission = gate.lock().await;
            let runtime = self
                .runtime_admission
                .acquire()
                .await
                .expect("Background admission remains open while draining");
            (admission, runtime)
        };
        let (_admission, _runtime) = tokio::select! {
            biased;
            _ = request.cancellation.cancelled() => {
                let _ = sender.send(Err(anyhow::anyhow!("Background generation cancelled")));
                return;
            }
            _ = self.shutdown.cancelled() => {
                let _ = sender.send(Err(anyhow::anyhow!("Background generation cancelled")));
                return;
            }
            admitted = admitted => admitted,
        };
        let prepared = self.prepare(&request, &key, trace).await;
        let (mut broker, runtime, model) = match prepared {
            Ok(prepared) => prepared,
            Err(error) => {
                tracing::error!(target: "forge::provider", event_name = "background.preparation.failed",
                    error = %format_args!("{error:#}"));
                let _ = sender.send(Err(error));
                return;
            }
        };
        let session_id = broker
            .snapshot()
            .expect("prepared Background snapshot")
            .session
            .id;
        let (sink, events) = crate::broker::publication::channel();
        let delivery = request.delivery.clone();
        let progress_session = session_id.clone();
        let forward = tokio::spawn(
            forward_progress(events, delivery, progress_session)
                .in_current_span()
                .with_current_subscriber(),
        );
        let policy = crate::settings::SettingsStore::open(&request.config.data_root)
            .and_then(|store| {
                store.get(
                    &request.context.workspace,
                    &session_id,
                    request.config.provider.kind.as_str(),
                )
            })
            .map(|snapshot| {
                snapshot
                    .desired
                    .auto_compaction
                    .unwrap_or_else(|| request.config.auto_compaction.clone())
            });
        let policy = match policy {
            Ok(policy) => policy,
            Err(error) => {
                forward.abort();
                let _ = forward.await;
                let error = match broker.release_lease() {
                    Ok(()) => error,
                    Err(release) => {
                        error.context(format!("Background lease release also failed: {release:#}"))
                    }
                };
                tracing::error!(target: "forge::provider", event_name = "background.preparation.failed",
                    error = %format_args!("{error:#}"));
                let _ = sender.send(Err(error));
                return;
            }
        };
        let cancellation = broker.turn_cancellation();
        let input = request.purpose.background_input(&request.input);
        let result = {
            let generation = broker.generate_background(input, model, policy, sink);
            tokio::pin!(generation);
            tokio::select! {
                biased;
                _ = request.cancellation.cancelled() => {
                    cancellation.request();
                    let _ = generation.await;
                    Err(anyhow::anyhow!("Background generation cancelled"))
                }
                _ = self.shutdown.cancelled() => {
                    cancellation.request();
                    let _ = generation.await;
                    Err(anyhow::anyhow!("Background generation cancelled"))
                }
                result = &mut generation => result.and_then(|text| request.purpose.validate(&text)),
            }
        };
        let forwarded = forward
            .await
            .context("Background publication worker failed")
            .and_then(|result| result);
        let result = match (result, forwarded) {
            (Ok(text), Ok(())) => Ok(text),
            (Err(error), Ok(())) => Err(error),
            (Ok(_), Err(error)) => Err(error),
            (Err(error), Err(publication)) => Err(error.context(format!(
                "Background publication also failed: {publication:#}"
            ))),
        };
        if let Err(error) = &result {
            tracing::error!(target: "forge::provider", event_name = "background.generation.failed",
                error = %format_args!("{error:#}"));
        }
        let succeeded = result.is_ok();
        let _ = sender.send(result.map(|text| BackgroundResult {
            text,
            session_id: session_id.clone(),
        }));
        let mut native_compaction_observed = false;
        let mut observation = ObservationContinuity::Reliable;
        {
            let inbox = &runtime.retained.observer;
            let deadline = tokio::time::Instant::now() + Duration::from_secs(120);
            let mut pending: Option<String> = None;
            let root_thread = crate::provider::ThreadOwner::root(&session_id).thread_id();
            loop {
                let observations = async {
                    inbox.notified().await?;
                    if inbox.is_closed() && !inbox.has_pending()? {
                        return Ok(None);
                    }
                    inbox.drain().map(Some)
                };
                // Generation has settled through its event watermark; only explicit ongoing
                // compaction justifies waiting for another event on the persistent stream.
                let observed = if pending.is_some() {
                    tokio::time::timeout_at(deadline, observations).await
                } else if inbox.is_closed() || inbox.has_pending().unwrap_or(true) {
                    Ok(observations.await)
                } else {
                    break;
                };
                // Drain every accepted observation before interpreting the typed
                // owner end. Intentional collection is not a native terminal.
                let observed = match observed {
                    Ok(Ok(None)) => {
                        let end = inbox.end();
                        match end {
                            Some(
                                crate::provider::session_execution::ObservationEnd::Collected {
                                    reason,
                                },
                            ) => {
                                let reason = match reason { crate::provider::session_execution::OwnerCloseReason::Shutdown => "shutdown" };
                                broker.trace.record(
                                    &session_id,
                                    "background.observation_collected",
                                    ObservationEnd { reason },
                                );
                                if matches!(observation, ObservationContinuity::Reliable) {
                                    observation = ObservationContinuity::Collected;
                                }
                                Ok(Ok(None))
                            }
                            Some(crate::provider::session_execution::ObservationEnd::Lost {
                                failure,
                            }) => Ok(Err(crate::provider::ProviderError::Observation(failure))),
                            None => Ok(Ok(None)),
                        }
                    }
                    observed => observed,
                };
                if let Ok(Err(error)) = &observed {
                    observation = ObservationContinuity::Lost;
                    let failure = format!("Background session observation failed: {error:#}");
                    report(&request.delivery, &session_id, failure).await;
                }
                match observed {
                    Ok(Ok(Some(events))) => {
                        for event in events {
                            if let crate::provider::session_execution::OwnerObservation::Event(
                                crate::provider::HarnessEvent::Native {
                                    event: boxed_native_event,
                                    ..
                                },
                            ) = &event
                                && let crate::provider::ProviderEvent::Thread {
                                    thread_id,
                                    event:
                                        forge_provider_api::ThreadEvent::CompactionUpdated {
                                            compaction,
                                            ..
                                        },
                                } = boxed_native_event.as_ref()
                                && thread_id == &root_thread
                            {
                                native_compaction_observed = true;
                                pending = if compaction.state
                                    == crate::provider::CompactionState::Running
                                {
                                    Some(compaction.id.clone())
                                } else {
                                    None
                                };
                            }
                            if let Err(error) = broker.observe_session_event(event) {
                                observation = ObservationContinuity::Lost;
                                report(
                                    &request.delivery,
                                    &session_id,
                                    format!("Background session observation failed: {error:#}"),
                                )
                                .await;
                            }
                        }
                    }
                    _ => {
                        if let Some(id) = pending.take() {
                            let marked = match broker.observed_compaction_observation_lost(&id) {
                                Ok(delivery) => delivery.deliver().await.map(|_| ()),
                                Err(error) => Err(error),
                            };
                            if let Err(error) = marked {
                                report(&request.delivery, &session_id, format!("Could not retain unconfirmed Background compaction: {error:#}")).await;
                            }
                            report(
                                &request.delivery,
                                &session_id,
                                "Background compaction completion was not confirmed".into(),
                            )
                            .await;
                        }
                        break;
                    }
                }
            }
        }
        let reusable = matches!(observation, ObservationContinuity::Reliable);
        if succeeded
            && reusable
            && !native_compaction_observed
            && let Err(error) = broker.auto_compact().await
        {
            report(
                &request.delivery,
                &session_id,
                format!("Background compaction failed: {error}"),
            )
            .await;
        }
        if !succeeded || !reusable {
            let _preparation = self.preparation.lock().await;
            let removed = self.retained.lock().await.remove(&key);
            if let Some(removed) = removed
                && let Err(error) = self.retire(removed).await
            {
                report(
                    &request.delivery,
                    &session_id,
                    format!("Background provider cleanup failed: {error:#}"),
                )
                .await;
            }
        }
        if let Err(error) = broker.release_lease() {
            report(
                &request.delivery,
                &session_id,
                format!("Background ownership cleanup failed: {error:#}"),
            )
            .await;
        }
        drop(broker);
        if !succeeded || !reusable {
            self.prune_closed_presentation(&session_id).await;
        }
    }

    async fn prepare(
        &self,
        request: &BackgroundRequest,
        key: &str,
        trace: Arc<forge_trace::TraceStore>,
    ) -> Result<(
        HarnessBroker,
        BackgroundLease,
        crate::settings::ValidatedModelSelection,
    )> {
        // Serialize cache selection, collection, and allocation so concurrent workspaces
        // cannot each observe an available native-runtime slot before publishing it.
        let _preparation = tokio::select! {
            biased;
            _ = request.cancellation.cancelled() => anyhow::bail!("Background generation cancelled"),
            _ = self.shutdown.cancelled() => anyhow::bail!("Background generation cancelled"),
            preparation = self.preparation.lock() => preparation,
        };
        let pending: Vec<_> = self
            .cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .iter()
            .cloned()
            .collect();
        for runtime in pending {
            runtime
                .runtime
                .shutdown()
                .await
                .context("Background runtime collection is incomplete; cleanup retry failed")?;
            self.cleanup_pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .retain(|pending| !Arc::ptr_eq(pending, &runtime));
        }
        ensure!(
            !request.config.model.trim().is_empty(),
            "Background model cannot be empty"
        );
        ensure!(
            self.providers
                .resolve(
                    &self
                        .providers
                        .select(request.config.provider.kind.as_str())?
                )?
                .capability
                .integration
                .background_generation,
            "This provider does not support tool-free persistent Background sessions"
        );
        #[expect(
            clippy::disallowed_methods,
            reason = "a Background run owns a store for its whole asynchronous preparation, and a writer lease cannot cross an await"
        )]
        let store = SqliteStore::open(&request.config.data_root)?;
        let retained_session = self
            .retained
            .lock()
            .await
            .get(key)
            .map(|retained| retained.session_id.clone());
        let previous = store
            .background_catalog(&request.context.workspace)?
            .into_iter()
            .find(|session| retained_session.as_deref() == Some(session.id.as_str()));
        let session_id = match previous {
            Some(previous)
                if previous.provider == request.config.provider.kind.as_str()
                    && previous.model == request.config.model =>
            {
                Some(previous.id)
            }
            previous => {
                let reason = if previous.is_some() {
                    "Background provider or model changed"
                } else {
                    "No retained Background conversation"
                };
                tracing::debug!(target: "forge::provider", event_name = "background.conversation.opening", reason);
                None
            }
        };
        let new_session_name = session_id.is_none().then_some("Background");
        // Explicit generation settings are validated before the broker commits them.
        let initialize = InitializeRequest {
            data_root: request
                .config
                .data_root
                .to_str()
                .context("Background data root must be UTF-8")?
                .into(),
            workspace: request.context.workspace.clone(),
            client_id: format!("background-{}", uuid::Uuid::new_v4()),
            provider: request.config.provider.clone(),
            model: "default".into(),
            effort: "default".into(),
            session_id,
            background: true,
            new_session_name: new_session_name.map(str::to_owned),
            config_dir: None,
            permission_file: None,
            provider_launch_by_provider: Default::default(),
            goal_max_turns: 20,
        };
        let cached = {
            let cache = self.retained.lock().await;
            if let Some(retained) = cache.get(key) {
                if initialize.session_id.as_deref() == Some(retained.session_id.as_str()) {
                    Some(BackgroundLease::acquire(retained.clone())?)
                } else {
                    None
                }
            } else {
                None
            }
        };
        if let Some(retained) = cached {
            let presentation = self
                .presentation
                .lock()
                .await
                .get(&retained.retained.session_id)
                .cloned()
                .context("retained Background presentation is unavailable")?;
            let mut broker = HarnessBroker::initialize_background(
                initialize,
                retained.retained.runtime.clone(),
                presentation,
            )?;
            tracing::Span::current().record("session_id", retained.retained.session_id.as_str());
            let recovery = async {
                let registry = broker.execution_registry();
                let owner = crate::provider::ThreadOwner::root(&retained.retained.session_id);
                let engine = registry.owner(owner.clone()).await?;
                let mut retained = retained;
                if !engine.is_healthy().await {
                    engine.close().await?;
                    loop {
                        match retained.retained.observer.drain() {
                            Ok(events) if events.is_empty() => break,
                            Ok(events) => {
                                for event in events {
                                    broker.observe_session_event(event)?;
                                }
                            }
                            Err(error) => {
                                tracing::error!(
                                    target: "forge::provider",
                                    event_name = "background.observation.lost",
                                    error = %format_args!("{error:#}")
                                );
                                break;
                            }
                        }
                    }
                    let observer = registry.replace(owner).await?;
                    broker.observer().replace_session_events(observer.clone());
                    let replacement = Arc::new(RetainedBackground {
                        runtime: retained.retained.runtime.clone(),
                        ownership: retained.retained.ownership.clone(),
                        trace: retained.retained.trace.clone(),
                        session_id: retained.retained.session_id.clone(),
                        observer,
                        leased: AtomicBool::new(false),
                        last_used: std::sync::Mutex::new(std::time::Instant::now()),
                    });
                    let replacement_lease = BackgroundLease::acquire(replacement.clone())?;
                    self.retained
                        .lock()
                        .await
                        .insert(key.to_owned(), replacement);
                    retained = replacement_lease;
                }
                request.context.verify(&self.repositories).await?;
                Ok::<_, anyhow::Error>(retained)
            }
            .await;
            let retained = match recovery {
                Ok(retained) => retained,
                Err(error) => {
                    return match broker.release_lease() {
                        Ok(()) => Err(error),
                        Err(release) => Err(error.context(format!(
                            "Background recovery lease release also failed: {release:#}"
                        ))),
                    };
                }
            };
            let model = broker.configure_background_model(&request.config).await?;
            return Ok((broker, retained, model));
        }
        let evicted = {
            let mut cache = self.retained.lock().await;
            let mut evicted = Vec::new();
            if let Some(previous) = cache.remove(key) {
                evicted.push(previous);
            }
            if cache.len() >= 4 {
                let idle = cache
                    .iter()
                    .filter(|(_, runtime)| !runtime.leased.load(Ordering::Acquire))
                    .min_by_key(|(_, runtime)| {
                        *runtime
                            .last_used
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)
                    })
                    .map(|(key, _)| key.clone())
                    .context("all retained Background runtimes are busy")?;
                if let Some(previous) = cache.remove(&idle) {
                    evicted.push(previous);
                }
            }
            evicted
        };
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .extend(evicted.iter().cloned());
        let mut cleanup_failure = None;
        for previous in evicted {
            match collect_retained_runtime(&previous).await {
                Ok(()) => {
                    self.cleanup_pending
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .retain(|pending| !Arc::ptr_eq(pending, &previous));
                    self.prune_closed_presentation(&previous.session_id).await;
                }
                Err(error) => {
                    cleanup_failure.get_or_insert(error);
                }
            }
        }
        if let Some(error) = cleanup_failure {
            return Err(error);
        }
        let runtime = BrokerRuntime::initialize(
            self.source.clone(),
            &initialize,
            crate::workspace::WorkspaceKind::Git(PathBuf::from(&request.context.workspace)),
            Arc::clone(&self.repositories),
            Arc::clone(&self.diff),
            Arc::new(crate::checks::LocalCheckCommands),
        )?;
        // Publish the presentation with the new session before a viewer can open it.
        let (mut broker, session_id, ownership) = {
            let mut presentations = self.presentation.lock().await;
            let broker = HarnessBroker::initialize_with_runtime(initialize, Arc::clone(&runtime))?;
            let session_id = broker.snapshot()?.session.id;
            let directory = crate::storage::state::directory(&request.config.data_root)
                .join("background-owner");
            fs::create_dir_all(&directory)?;
            let ownership = fs::OpenOptions::new()
                .create(true)
                .truncate(false)
                .read(true)
                .write(true)
                .open(directory.join(format!(
                    "{}.lock",
                    crate::plan::digest(session_id.as_bytes())
                )))?;
            ownership
                .try_lock()
                .context("Background session already has a live owner")?;
            presentations.insert(session_id.clone(), broker.presentation());
            (broker, session_id, Arc::new(ownership))
        };
        tracing::Span::current().record("session_id", session_id.as_str());
        let registry = broker.execution_registry();
        let owner = crate::provider::ThreadOwner::root(&session_id);
        let observation = async {
            registry.owner(owner.clone()).await?;
            Ok::<_, anyhow::Error>(registry.observer(owner)?)
        }
        .await;
        let observer = match observation {
            Ok(observer) => observer,
            Err(error) => {
                drop(broker);
                self.prune_closed_presentation(&session_id).await;
                return Err(error);
            }
        };
        let retained = Arc::new(RetainedBackground {
            runtime,
            ownership,
            trace,
            session_id,
            observer,
            leased: AtomicBool::new(false),
            last_used: std::sync::Mutex::new(std::time::Instant::now()),
        });
        let lease = BackgroundLease::acquire(retained.clone())?;
        self.retained
            .lock()
            .await
            .insert(key.to_owned(), retained.clone());
        let prepared = async {
            let model = broker.configure_background_model(&request.config).await?;
            request.context.verify(&self.repositories).await?;
            Ok::<_, anyhow::Error>(model)
        }
        .await;
        match prepared {
            Ok(model) => Ok((broker, lease, model)),
            Err(error) => {
                drop(lease);
                self.retained.lock().await.remove(key);
                let session_id = retained.session_id.clone();
                let cleanup = self.retire(retained).await;
                drop(broker);
                self.prune_closed_presentation(&session_id).await;
                match cleanup {
                    Ok(()) => Err(error),
                    Err(cleanup) => Err(error.context(format!(
                        "Background preparation cleanup failed: {cleanup:#}"
                    ))),
                }
            }
        }
    }

    async fn prune_closed_presentation(&self, session_id: &str) {
        let mut presentations = self.presentation.lock().await;
        if presentations.get(session_id).is_some_and(|presentation| {
            Arc::strong_count(presentation) == 1
                && presentation
                    .lock()
                    .is_ok_and(|presentation| !presentation.is_open())
        }) {
            presentations.remove(session_id);
        }
    }

    /// Retain native cleanup ownership until collection succeeds, including cancelled shutdown waits.
    async fn retire(&self, runtime: Arc<RetainedBackground>) -> Result<()> {
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(runtime.clone());
        collect_retained_runtime(&runtime).await?;
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(|pending| !Arc::ptr_eq(pending, &runtime));
        Ok(())
    }

    /// Drain admitted work and report every incomplete provider collection obligation.
    pub async fn shutdown(&self) -> Result<()> {
        self.shutdown.cancel();
        let mut failure = None;
        let mut tasks = self.tasks.lock().await;
        while let Some(result) = tasks.join_next().await {
            if let Err(error) = result {
                failure.get_or_insert_with(|| anyhow::Error::from(error));
            }
        }
        drop(tasks);
        let retained = std::mem::take(&mut *self.retained.lock().await);
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .extend(retained.into_values());
        let pending = self
            .cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        for runtime in pending {
            match collect_retained_runtime(&runtime).await {
                Ok(()) => {
                    self.cleanup_pending
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .retain(|pending| !Arc::ptr_eq(pending, &runtime));
                }
                Err(error) => {
                    failure.get_or_insert(error);
                }
            }
        }
        match failure {
            Some(error) => Err(error),
            None => {
                let traces = std::mem::take(&mut *self.trace.lock().await);
                tokio::task::spawn_blocking(move || {
                    for trace in traces.into_values() {
                        trace.close()?;
                    }
                    Ok::<_, forge_trace::TraceError>(())
                })
                .await
                .context("collect Background trace writers")??;
                Ok(())
            }
        }
    }

    /// Read or project Background history without acquiring provider ownership.
    pub async fn timeline(
        &self,
        query: BackgroundTimelineRequest,
    ) -> Result<BackgroundTimeline<impl serde::Serialize>> {
        #[expect(
            clippy::disallowed_methods,
            reason = "a Background query owns a store for its whole asynchronous preparation, and a writer lease cannot cross an await"
        )]
        let store = SqliteStore::open(&query.data_root)?;
        let repository = self
            .repositories
            .open(PathBuf::from(query.workspace))
            .await?
            .context("Background history requires a Git worktree")?;
        let workspace = repository
            .identity
            .worktree_root
            .as_deref()
            .context("Background history requires a Git worktree")?
            .to_string_lossy();
        let sessions = store.background_catalog(&workspace)?;
        let selected = match &query.session_id {
            Some(id) => Some(
                sessions
                    .iter()
                    .find(|session| &session.id == id)
                    .context("Background session not found")?,
            ),
            None => sessions.first(),
        };
        let Some(selected) = selected.cloned() else {
            return Ok(BackgroundTimeline {
                sessions,
                session: None,
                detail: None,
            });
        };
        let mut settings = crate::settings::SettingsStore::open(&query.data_root)?;
        let mut snapshot = settings.get(&selected.workspace, &selected.id, &selected.provider)?;
        if let Some(policy) = query.auto_compaction {
            let observed = store
                .load_session(&selected.id)?
                .context("Background session not found")?;
            policy.validate(observed.context_usage.as_ref())?;
            let mut layer = settings.layer_settings(
                crate::settings::SettingScope::Session,
                &selected.workspace,
                &selected.id,
            )?;
            layer.auto_compaction = Some(policy);
            settings.update(
                query
                    .expected_revision
                    .context("Background policy requires expected revision")?,
                crate::settings::SettingScope::Session,
                &selected.workspace,
                &selected.id,
                &layer,
            )?;
            snapshot = settings.get(&selected.workspace, &selected.id, &selected.provider)?;
        }
        let result = if let Some(request) = query.presentation {
            use crate::buffer::session::PresentationRequest;

            let presentation = {
                let mut presentations = self.presentation.lock().await;
                presentations
                    .entry(selected.id.clone())
                    .or_insert_with(|| {
                        Arc::new(std::sync::Mutex::new(
                            crate::buffer::session::SessionPresentation::new(selected.id.clone()),
                        ))
                    })
                    .clone()
            };
            if let Some(result) = crate::buffer::session::diff_view::update(
                presentation.clone(),
                &request,
                query.data_root.clone(),
                self.diff.clone(),
                self.syntax.clone(),
                self.repositories.clone(),
            )
            .await?
            {
                Some(BackgroundPresentation::Diff(result))
            } else if let PresentationRequest::Highlight { document } = request {
                let job = presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("Background presentation lock poisoned"))?
                    .capture_syntax(&document)?;
                if let Some(job) = job {
                    let highlighted = job
                        .analyze(
                            &self.syntax,
                            None,
                            self.markdown_math.get().map(Arc::as_ref),
                        )
                        .await?;
                    presentation
                        .lock()
                        .map_err(|_| anyhow::anyhow!("Background presentation lock poisoned"))?
                        .apply_syntax(&document, &job, highlighted)?;
                }
                Some(BackgroundPresentation::Highlighted {})
            } else {
                let mut presentation = presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("Background presentation lock poisoned"))?;
                Some(match request {
                    PresentationRequest::Open {
                        document,
                        view,
                        width,
                    } => {
                        presentation.set_heading_display(snapshot.desired.heading_display())?;
                        let reader = crate::storage::HistoryReader::current(&query.data_root)?;
                        BackgroundPresentation::Open(Box::new(
                            presentation.open_with_history(&reader, document, view, width)?,
                        ))
                    }
                    PresentationRequest::Sync { document, revision } => {
                        presentation.set_heading_display(snapshot.desired.heading_display())?;
                        let reader = crate::storage::HistoryReader::current(&query.data_root)?;
                        BackgroundPresentation::Sync(Box::new(
                            presentation
                                .sync_with_history(&reader, &document, revision)?
                                .into_owned(),
                        ))
                    }
                    request => BackgroundPresentation::Dispatched(presentation.dispatch(request)?),
                })
            }
        } else {
            None
        };
        Ok(BackgroundTimeline {
            sessions,
            session: Some(selected),
            detail: Some(TimelineDetail {
                settings: snapshot,
                result,
            }),
        })
    }
}

/// Collect a retired Background owner's trace only after native execution cleanup succeeds.
async fn collect_retained_runtime(retained: &RetainedBackground) -> Result<()> {
    let dispatch = retained.trace.dispatch();
    let span = tracing::dispatcher::with_default(&dispatch, || {
        tracing::info_span!(
            "background.collection",
            session_id = retained.session_id.as_str()
        )
    });
    retained
        .runtime
        .shutdown()
        .instrument(span)
        .with_subscriber(dispatch)
        .await?;
    // Background runtimes own separate trace leases even when they share a data
    // root with Main. Releasing this lease leaves other live owners usable.
    let trace = retained.runtime.trace();
    tokio::task::spawn_blocking(move || trace.close())
        .await
        .context("collect Background trace writer")??;
    Ok(())
}

/// Forward ordered Background progress and surface errors before a flush can acknowledge it.
async fn forward_progress(
    mut events: crate::broker::publication::SessionUpdateStream,
    delivery: Option<(MessageSender, u64)>,
    progress_session: String,
) -> Result<()> {
    while let Some(event) = events.recv().await? {
        if let Some((delivery, request_id)) = &delivery {
            let session_id = &progress_session;
            let progress = match &event {
                crate::broker::publication::SessionUpdate::Runtime { .. } => RequestEvent::new(
                    *request_id,
                    forge_protocol::contract::RequestEventName::RepositoryGenerationProgress,
                    GenerationProgress {
                        session_id,
                        event: &event,
                    },
                )?,
                crate::broker::publication::SessionUpdate::DocumentChanged { patch } => {
                    let Some(status) = patch.notification().status() else {
                        continue;
                    };
                    RequestEvent::new(
                        *request_id,
                        forge_protocol::contract::RequestEventName::RepositoryGenerationProgress,
                        GenerationProgress {
                            session_id,
                            event: DocumentProgress::Status(status),
                        },
                    )?
                }
                _ => continue,
            };
            // Progress is advisory and the generated text arrives in the response, so a stalled
            // editor drops progress rather than closing its connection.
            delivery.send_progress(Message::RequestEvent(progress))?;
        }
    }
    Ok::<_, anyhow::Error>(())
}

async fn report(delivery: &Option<(MessageSender, u64)>, session: &str, error: String) {
    tracing::error!(target: "forge::provider", event_name = "background.cleanup.failed",
        session_id = session, error = %error);
    if let Some((delivery, _)) = delivery {
        let _ = delivery
            .send_event(
                SessionEvent::new(
                    session.into(),
                    forge_protocol::contract::SessionEventName::BackgroundError,
                    CleanupFailure { error },
                )
                .expect("failure message is text"),
            )
            .await;
    }
}
