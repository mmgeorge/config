use crate::error::{Context, Result, ensure};
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_protocol::{
    message::{Message, RequestEvent, SessionEvent},
    outbound::MessageSender,
};
use serde::Deserialize;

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
    pub presentation: Option<crate::session::presentation::session::PresentationRequest>,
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
    Open(Box<crate::session::presentation::session::PresentationOpen>),
    Sync(
        Box<
            crate::session::presentation::session::PresentationSync<
                forge_buffer::patch::BufferPatch,
            >,
        >,
    ),
    Highlighted {},
    Diff(crate::session::presentation::session::diff_view::DiffUpdate),
    Dispatched(crate::session::presentation::session::PresentationReply),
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

use super::BackgroundContext;
use crate::history::SqliteStore;
use crate::session::state::{InitializeRequest, SessionRuntime, SessionState};
use crate::settings::TextGenerationConfig;

/// Captures all immutable inputs for a single Background exchange.
pub struct BackgroundRequest {
    /// Request cancellation retained through admission and provider cleanup.
    pub cancellation: super::CancellationToken,
    /// Current response contract, independent of the conversation's preceding task.
    pub purpose: crate::session::provider::TextGeneration,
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
    runtime: Arc<SessionRuntime>,
    ownership: Arc<fs::File>,
    trace: Arc<forge_trace::TraceStore>,
    session_id: String,
    observer: Arc<crate::session::provider::session_execution::EventQueue>,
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
    provider_instances: forge_provider_api::registry::ProviderInstanceRegistry,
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
    presentation: Mutex<
        HashMap<
            String,
            Arc<std::sync::Mutex<crate::session::presentation::session::SessionPresentation>>,
        >,
    >,
}

impl BackgroundManager {
    /// Share native repository and diff ownership with the host.
    pub fn new(
        instances: impl Into<forge_provider_api::registry::ProviderInstanceRegistry>,
        repositories: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Arc<Self> {
        let provider_instances = instances.into();
        Arc::new(Self {
            providers: provider_instances.catalog(),
            provider_instances,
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
                    .insert(Arc::new(crate::trace::open_workspace(
                        &request.config.data_root,
                        &request.context.workspace,
                    )?))
                    .clone(),
            }
        };
        tasks.spawn(async move { owner.run(request, sender, trace).await });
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
                let _ = sender.send(Err(crate::error::HarnessError::Rejected("Background generation cancelled".to_owned())));
                return;
            }
            _ = self.shutdown.cancelled() => {
                let _ = sender.send(Err(crate::error::HarnessError::Rejected("Background generation cancelled".to_owned())));
                return;
            }
            admitted = admitted => admitted,
        };
        let prepared = self.prepare(&request, &key, trace).await;
        let (mut session_state, runtime, model) = match prepared {
            Ok(prepared) => prepared,
            Err(error) => {
                let _ = sender.send(Err(error));
                return;
            }
        };
        let session_id = session_state
            .snapshot()
            .expect("prepared Background snapshot")
            .session
            .id;
        let (sink, events) = crate::session::state::publication::channel();
        let delivery = request.delivery.clone();
        let progress_session = session_id.clone();
        let forward = tokio::spawn(forward_progress(events, delivery, progress_session));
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
                let mut error = error;
                if let Err(forward) = forward
                    .await
                    .context("Background publication worker failed")
                    .and_then(|result| result)
                {
                    error = error.with_secondary(forward);
                }
                if let Err(release) = session_state.release_lease() {
                    error = error.with_secondary(release);
                };
                let _ = sender.send(Err(error));
                return;
            }
        };
        let cancellation = session_state.turn_cancellation();
        let input = request.purpose.background_input(&request.input);
        let result = {
            let generation = session_state.generate_background(input, model, policy, sink);
            tokio::pin!(generation);
            tokio::select! {
                biased;
                _ = request.cancellation.cancelled() => {
                    cancellation.request();
                    generation_after_cancellation(generation.await)
                }
                _ = self.shutdown.cancelled() => {
                    cancellation.request();
                    generation_after_cancellation(generation.await)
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
            (Err(error), Err(publication)) => Err(error.with_secondary(publication)),
        };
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
            let root_thread = crate::session::provider::ThreadOwner::root(&session_id).thread_id();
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
                                crate::session::provider::session_execution::ObservationEnd::Collected {
                                    ..
                                },
                            ) => {
                                if matches!(observation, ObservationContinuity::Reliable) {
                                    observation = ObservationContinuity::Collected;
                                }
                                Ok(Ok(None))
                            }
                            Some(crate::session::provider::session_execution::ObservationEnd::Lost {
                                failure,
                            }) => Ok(Err(crate::session::provider::ProviderError::Execution(failure))),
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
                            if let crate::session::provider::events::QueueItem::Event(
                                crate::session::provider::HarnessEvent::Native {
                                    event: boxed_native_event,
                                    ..
                                },
                            ) = &event
                                && let crate::session::provider::ProviderEvent::Thread {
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
                                    == crate::session::provider::CompactionState::Running
                                {
                                    Some(compaction.id.clone())
                                } else {
                                    None
                                };
                            }
                            if let Err(error) = session_state.observe_session_event(event) {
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
                            let marked =
                                match session_state.observed_compaction_observation_lost(&id) {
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
            && let Err(error) = session_state.auto_compact().await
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
        if let Err(error) = session_state.release_lease() {
            report(
                &request.delivery,
                &session_id,
                format!("Background ownership cleanup failed: {error:#}"),
            )
            .await;
        }
        drop(session_state);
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
        SessionState,
        BackgroundLease,
        crate::settings::ValidatedModelSelection,
    )> {
        // Serialize cache selection, collection, and allocation so concurrent workspaces
        // cannot each observe an available native-runtime slot before publishing it.
        let _preparation = tokio::select! {
            biased;
            _ = request.cancellation.cancelled() => crate::error::bail!("Background generation cancelled"),
            _ = self.shutdown.cancelled() => crate::error::bail!("Background generation cancelled"),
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
            _ => None,
        };
        let new_session_name = session_id.is_none().then_some("Background");
        // Explicit generation settings are validated before the session state commits them.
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
            source_locations: Default::default(),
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
            let mut session_state = SessionState::initialize_background(
                initialize,
                retained.retained.runtime.clone(),
                presentation,
            )?;
            let recovery = async {
                let registry = session_state.execution_registry();
                let owner =
                    crate::session::provider::ThreadOwner::root(&retained.retained.session_id);
                let engine = registry.owner(owner.clone()).await?;
                let mut retained = retained;
                let observer = registry.observer(owner.clone())?;
                let replaced = !Arc::ptr_eq(&observer, &retained.retained.observer);
                if replaced || !engine.is_healthy().await {
                    if !replaced {
                        engine.close().await?;
                    }
                    loop {
                        match retained.retained.observer.drain() {
                            Ok(events) if events.is_empty() => break,
                            Ok(events) => {
                                for event in events {
                                    session_state.observe_session_event(event)?;
                                }
                            }
                            Err(error) => return Err(error.into()),
                        }
                    }
                    // Initialization may already have acquired a fresh instance.
                    let observer = if replaced {
                        observer
                    } else {
                        let observer = registry.replace(owner).await?;
                        let provider = session_state.provider_handle();
                        if provider.session_lost() {
                            provider.await_disposal().await?;
                            session_state.replace_invalidated_instance()?
                        } else {
                            observer
                        }
                    };
                    session_state
                        .observer()
                        .replace_session_events(observer.clone());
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
                Ok::<_, crate::error::HarnessError>(retained)
            }
            .await;
            let retained = match recovery {
                Ok(retained) => retained,
                Err(error) => {
                    return match session_state.release_lease() {
                        Ok(()) => Err(error),
                        Err(release) => Err(error.with_secondary(release)),
                    };
                }
            };
            let model = session_state
                .configure_background_model(&request.config)
                .await?;
            return Ok((session_state, retained, model));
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
                    retain_background_failure(
                        &mut cleanup_failure,
                        error.context(format!(
                            "collect Background session {}",
                            previous.session_id
                        )),
                    );
                }
            }
        }
        if let Some(error) = cleanup_failure {
            return Err(error);
        }
        let runtime = SessionRuntime::initialize(
            self.provider_instances.clone(),
            &initialize,
            crate::workspace::WorkspaceKind::Git(PathBuf::from(&request.context.workspace)),
            Arc::clone(&self.repositories),
            Arc::clone(&self.diff),
            Arc::clone(&self.syntax),
            Arc::new(crate::session::checks::LocalCheckCommands),
        )?;
        // Publish the presentation with the new session before a viewer can open it.
        let (mut session_state, session_id, ownership) = {
            let mut presentations = self.presentation.lock().await;
            let session_state =
                SessionState::initialize_with_runtime(initialize, Arc::clone(&runtime))?;
            let session_id = session_state.snapshot()?.session.id;
            let directory = crate::history::state::directory(&request.config.data_root)
                .join("background-owner");
            fs::create_dir_all(&directory)?;
            let ownership = fs::OpenOptions::new()
                .create(true)
                .truncate(false)
                .read(true)
                .write(true)
                .open(directory.join(format!(
                    "{}.lock",
                    crate::session::planning::digest(session_id.as_bytes())
                )))?;
            ownership
                .try_lock()
                .context("Background session already has a live owner")?;
            presentations.insert(session_id.clone(), session_state.presentation());
            (session_state, session_id, Arc::new(ownership))
        };
        let registry = session_state.execution_registry();
        let owner = crate::session::provider::ThreadOwner::root(&session_id);
        let observation = async {
            registry.owner(owner.clone()).await?;
            Ok::<_, crate::error::HarnessError>(registry.observer(owner)?)
        }
        .await;
        let observer = match observation {
            Ok(observer) => observer,
            Err(error) => {
                drop(session_state);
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
            let model = session_state
                .configure_background_model(&request.config)
                .await?;
            request.context.verify(&self.repositories).await?;
            Ok::<_, crate::error::HarnessError>(model)
        }
        .await;
        match prepared {
            Ok(model) => Ok((session_state, lease, model)),
            Err(error) => {
                drop(lease);
                self.retained.lock().await.remove(key);
                let session_id = retained.session_id.clone();
                let cleanup = self.retire(retained).await;
                drop(session_state);
                self.prune_closed_presentation(&session_id).await;
                match cleanup {
                    Ok(()) => Err(error),
                    Err(cleanup) => Err(error.with_secondary(cleanup)),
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
                retain_background_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error).context("join Background worker"),
                );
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
                    retain_background_failure(
                        &mut failure,
                        error.context(format!("collect Background session {}", runtime.session_id)),
                    );
                }
            }
        }
        match failure {
            Some(error) => Err(error),
            None => {
                let traces = std::mem::take(&mut *self.trace.lock().await);
                tokio::task::spawn_blocking(move || -> Result<()> {
                    let mut failure = None;
                    for (path, trace) in traces {
                        if let Err(error) = trace.close() {
                            retain_background_failure(
                                &mut failure,
                                crate::error::HarnessError::from(error).context(format!(
                                    "collect Background trace for {}",
                                    path.display()
                                )),
                            );
                        }
                    }
                    failure.map_or(Ok(()), Err)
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
        let worktree = repository
            .identity
            .worktree_root
            .as_deref()
            .context("Background history requires a Git worktree")?;
        let workspace = worktree.to_string_lossy();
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
            use crate::session::presentation::session::PresentationRequest;

            let presentation = {
                let mut presentations = self.presentation.lock().await;
                presentations
                    .entry(selected.id.clone())
                    .or_insert_with(|| {
                        Arc::new(std::sync::Mutex::new(
                            crate::session::presentation::session::SessionPresentation::new(
                                selected.id.clone(),
                            ),
                        ))
                    })
                    .clone()
            };
            if let Some(result) = crate::session::presentation::session::diff_view::update(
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
                    .map_err(|_| {
                        crate::error::HarnessError::Poisoned(
                            "Background presentation lock poisoned",
                        )
                    })?
                    .capture_syntax(&document)?;
                if let Some(job) = job {
                    let highlighted = job
                        .analyze(
                            &self.syntax,
                            None,
                            self.markdown_math.get().map(Arc::as_ref),
                            crate::session::presentation::linked_diff::Reader {
                                root: &query.data_root,
                                workspace: worktree,
                                repositories: &self.repositories,
                                engine: &self.diff,
                            },
                        )
                        .await?;
                    presentation
                        .lock()
                        .map_err(|_| {
                            crate::error::HarnessError::Poisoned(
                                "Background presentation lock poisoned",
                            )
                        })?
                        .apply_syntax(&document, &job, highlighted)?;
                }
                Some(BackgroundPresentation::Highlighted {})
            } else {
                let mut presentation = presentation.lock().map_err(|_| {
                    crate::error::HarnessError::Poisoned("Background presentation lock poisoned")
                })?;
                Some(match request {
                    PresentationRequest::Open {
                        document,
                        view,
                        width,
                    } => {
                        presentation.set_heading_display(snapshot.desired.heading_display())?;
                        let reader = crate::history::HistoryReader::current(&query.data_root)?;
                        BackgroundPresentation::Open(Box::new(
                            presentation.open_with_history(&reader, document, view, width)?,
                        ))
                    }
                    PresentationRequest::Sync { document, revision } => {
                        presentation.set_heading_display(snapshot.desired.heading_display())?;
                        let reader = crate::history::HistoryReader::current(&query.data_root)?;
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

/// Keep the first failure's classification and add each failed cleanup to its diagnostic.
fn retain_background_failure(
    failure: &mut Option<crate::error::HarnessError>,
    additional: crate::error::HarnessError,
) {
    *failure = Some(match failure.take() {
        Some(primary) => primary.with_secondary(additional),
        None => additional,
    });
}

fn generation_after_cancellation(result: Result<String>) -> Result<String> {
    let cancellation =
        crate::error::HarnessError::Rejected("Background generation cancelled".into());
    match result {
        Err(error) => Err(error.with_secondary(cancellation)),
        Ok(_) => Err(cancellation),
    }
}

/// Collect a retired Background owner's trace only after native execution cleanup succeeds.
async fn collect_retained_runtime(retained: &RetainedBackground) -> Result<()> {
    retained.runtime.shutdown().await?;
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
    mut events: crate::session::state::publication::SessionUpdateStream,
    delivery: Option<(MessageSender, u64)>,
    progress_session: String,
) -> Result<()> {
    while let Some(event) = events.recv().await? {
        if let Some((delivery, request_id)) = &delivery {
            let session_id = &progress_session;
            let progress = match &event {
                crate::session::state::publication::SessionUpdate::Runtime { .. } => {
                    RequestEvent::new(
                        *request_id,
                        forge_protocol::contract::RequestEventName::RepositoryGenerationProgress,
                        GenerationProgress {
                            session_id,
                            event: &event,
                        },
                    )?
                }
                crate::session::state::publication::SessionUpdate::DocumentChanged(change) => {
                    let Some(status) = change.status() else {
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
    Ok::<_, crate::error::HarnessError>(())
}

async fn report(delivery: &Option<(MessageSender, u64)>, session: &str, error: String) {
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
