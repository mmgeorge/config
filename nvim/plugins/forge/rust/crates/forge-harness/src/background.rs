//! Keep persistent Background sessions and their transcript views.

use crate::error::{Context, Result, ensure};
use crate::history::HistoryStore;
use crate::session::Session;
use crate::session::{InitializeRequest, WorkspaceRuntime};
use crate::settings::TextGenerationConfig;
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_protocol::outbound::MessageSender;
use std::{collections::HashMap, path::PathBuf, sync::Arc};
use tokio::sync::{Mutex, Semaphore, oneshot};
use tokio::task::JoinSet;

mod repository_context;
mod session;
mod timeline;

pub use repository_context::BackgroundContext;
pub use timeline::{BackgroundTimeline, BackgroundTimelineRequest, BackgroundViewReply};
pub use tokio_util::sync::CancellationToken;
use session::{BackgroundLease, BackgroundSession, report};
use timeline::TimelineDetail;

const MAX_BACKGROUND_SESSIONS: usize = 4;
type WorkspaceKey = (PathBuf, String);

/// Describe one persistent Background exchange.
pub struct BackgroundRequest {
    /// Request cancellation retained through admission and provider cleanup.
    pub cancellation: CancellationToken,
    /// Current response contract, independent of the conversation's preceding task.
    pub purpose: crate::session::provider::TextGeneration,
    /// Explicit provider settings, independent of the selected chat.
    pub config: TextGenerationConfig,
    /// Repository and history captured with the current diff.
    pub context: BackgroundContext,
    /// Complete current task input.
    pub input: String,
    /// Connection and request ID for progress and session errors.
    pub progress: Option<(MessageSender, u64)>,
}

/// Return the exchange's final text and session ID.
#[derive(serde::Serialize)]
pub struct BackgroundResult {
    /// Session whose saved history includes the generated text.
    pub session_id: String,
    /// Validated final assistant message.
    pub text: String,
}

/// Run and reuse Background sessions independently of interactive Harness startup.
pub struct BackgroundSessions {
    providers: forge_provider_api::registry::ProviderCatalog,
    provider_instances: forge_provider_api::registry::ProviderInstanceRegistry,
    repositories: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    markdown_math: std::sync::OnceLock<Arc<crate::markdown_math::MarkdownMath>>,
    workspace_locks: Mutex<HashMap<WorkspaceKey, Arc<Mutex<()>>>>,
    tasks: Mutex<JoinSet<()>>,
    trace: Mutex<HashMap<PathBuf, Arc<forge_trace::TraceStore>>>,
    provider_slots: Semaphore,
    session_allocation: Mutex<()>,
    shutdown: CancellationToken,
    retained: Mutex<HashMap<WorkspaceKey, Arc<BackgroundSession>>>,
    cleanup_pending: std::sync::Mutex<Vec<Arc<BackgroundSession>>>,
    timelines: Mutex<
        HashMap<
            String,
            Arc<std::sync::Mutex<crate::session::timeline::SessionTimeline>>,
        >,
    >,
}

impl BackgroundSessions {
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
            workspace_locks: Mutex::new(HashMap::new()),
            tasks: Mutex::new(JoinSet::new()),
            trace: Mutex::new(HashMap::new()),
            provider_slots: Semaphore::new(MAX_BACKGROUND_SESSIONS),
            session_allocation: Mutex::new(()),
            shutdown: CancellationToken::new(),
            retained: Mutex::new(HashMap::new()),
            cleanup_pending: std::sync::Mutex::new(Vec::new()),
            timelines: Mutex::new(HashMap::new()),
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
        let sessions = Arc::clone(self);
        let mut tasks = self.tasks.lock().await;
        ensure!(
            !self.shutdown.is_cancelled(),
            "Background sessions are shutting down"
        );
        while tasks.try_join_next().is_some() {}
        {
            let mut traces = self.trace.lock().await;
            if let std::collections::hash_map::Entry::Vacant(entry) =
                traces.entry(request.config.data_root.clone())
            {
                entry.insert(Arc::new(crate::trace::open_workspace(
                    &request.config.data_root,
                    &request.context.workspace,
                )?));
            }
        }
        tasks.spawn(async move { sessions.run(request, sender).await });
        drop(tasks);
        receiver
            .await
            .context("Background generation worker stopped")?
    }


    /// Read Background history or update the selected saved transcript.
    pub async fn timeline(
        &self,
        query: BackgroundTimelineRequest,
    ) -> Result<BackgroundTimeline<impl serde::Serialize>> {
        #[expect(
            clippy::disallowed_methods,
            reason = "a Background query owns a store for the asynchronous timeline request, and a writer lease cannot cross an await"
        )]
        let store = HistoryStore::open(&query.data_root)?;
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
        let settings = crate::settings::SettingsStore::read_only(&query.data_root)?;
        let snapshot = settings.get(&selected.workspace, &selected.id, &selected.provider)?;
        let result = if let Some(request) = query.view {
            use crate::session::timeline::ViewRequest;

            let timeline = {
                let mut timelines = self.timelines.lock().await;
                timelines
                    .entry(selected.id.clone())
                    .or_insert_with(|| {
                        Arc::new(std::sync::Mutex::new(
                            crate::session::timeline::SessionTimeline::new(
                                selected.id.clone(),
                            ),
                        ))
                    })
                    .clone()
            };
            if let Some(result) = crate::session::timeline::diff_view::update(
                timeline.clone(),
                &request,
                query.data_root.clone(),
                self.diff.clone(),
                self.syntax.clone(),
                self.repositories.clone(),
            )
            .await?
            {
                Some(BackgroundViewReply::Diff(result))
            } else if let ViewRequest::Highlight { document } = request {
                crate::session::timeline::syntax::highlight(
                    &timeline,
                    &document,
                    &self.syntax,
                    None,
                    self.markdown_math.get().map(Arc::as_ref),
                    crate::session::timeline::linked_diff::Reader {
                        root: &query.data_root,
                        workspace: worktree,
                        repositories: &self.repositories,
                        engine: &self.diff,
                    },
                )
                .await?;
                Some(BackgroundViewReply::Highlighted {})
            } else {
                use crate::session::timeline::SessionTimeline;
                let display = snapshot.desired.heading_display();
                Some(match request {
                    ViewRequest::Open { document, view, width } => {
                        let (mut timeline, loaded) = SessionTimeline::lock_for_open(
                            &timeline, &query.data_root, &width, Some(display),
                        )?;
                        BackgroundViewReply::Open(Box::new(
                            timeline.open_prepared_attachment(document, view, width, None, loaded)?,
                        ))
                    }
                    ViewRequest::Sync { document, revision } => {
                        let mut timeline = SessionTimeline::lock_for_display(
                            &timeline, display, Some(&document),
                        )?;
                        BackgroundViewReply::Sync(Box::new(
                            timeline.sync(&document, revision)?,
                        ))
                    }
                    request => BackgroundViewReply::View(
                        SessionTimeline::apply_request(&timeline, request)?,
                    ),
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

    /// Drain admitted work and report every incomplete provider collection obligation.
    pub async fn shutdown(&self) -> Result<()> {
        self.shutdown.cancel();
        let mut failure = None;
        let mut tasks = self.tasks.lock().await;
        while let Some(result) = tasks.join_next().await {
            if let Err(error) = result {
                record_cleanup_failure(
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
        for session in pending {
            match session.close().await {
                Ok(()) => self.release_closed_session(&session),
                Err(error) => {
                    record_cleanup_failure(
                        &mut failure,
                        error.context(format!("collect Background session {}", session.id)),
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
                            record_cleanup_failure(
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

    async fn run(
        &self,
        request: BackgroundRequest,
        sender: oneshot::Sender<Result<BackgroundResult>>,
    ) {
        let key = (
            request.config.data_root.clone(),
            request.context.workspace.clone(),
        );
        let gate = self
            .workspace_locks
            .lock()
            .await
            .entry(key.clone())
            .or_default()
            .clone();
        let admitted = async {
            let admission = gate.lock().await;
            let runtime = self
                .provider_slots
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
        let (mut live, lease, model) = match self.open_session(&request, &key).await {
            Ok(session) => session,
            Err(error) => {
                let _ = sender.send(Err(error));
                return;
            }
        };
        let session = &lease.session;
        let session_id = live
            .snapshot()
            .expect("snapshot for the Background exchange")
            .session
            .id;
        let result = session
            .generate(&mut live, model, &request, &self.shutdown)
            .await;
        let succeeded = result.is_ok();
        let _ = sender.send(result.map(|text| BackgroundResult {
            text,
            session_id: session_id.clone(),
        }));

        let reusable = session.drain_events(&mut live, &request.progress).await;
        let retire = !succeeded || !reusable;
        if retire {
            let _allocation = self.session_allocation.lock().await;
            let removed = self.retained.lock().await.remove(&key);
            if let Some(removed) = removed
                && let Err(error) = self.close_session(removed).await
            {
                report(
                    &request.progress,
                    &session_id,
                    format!("Background provider cleanup failed: {error:#}"),
                )
                .await;
            }
        }
        if let Err(error) = live.release_lease() {
            report(
                &request.progress,
                &session_id,
                format!("Background session lock cleanup failed: {error:#}"),
            )
            .await;
        }
        drop(live);
        if retire {
            self.prune_closed_timeline(&session_id).await;
        }
    }

    async fn open_session(
        &self,
        request: &BackgroundRequest,
        key: &WorkspaceKey,
    ) -> Result<(
        Session,
        BackgroundLease,
        crate::settings::ValidatedModelSelection,
    )> {
        // Serialize cache selection, collection, and allocation so concurrent workspaces
        // cannot each observe an available native-runtime slot before publishing it.
        let _allocation = tokio::select! {
            biased;
            _ = request.cancellation.cancelled() => crate::error::bail!("Background generation cancelled"),
            _ = self.shutdown.cancelled() => crate::error::bail!("Background generation cancelled"),
            allocation = self.session_allocation.lock() => allocation,
        };
        self.retry_provider_shutdowns().await?;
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
            reason = "a Background run owns a store for asynchronous session opening, and a writer lease cannot cross an await"
        )]
        let store = HistoryStore::open(&request.config.data_root)?;
        let retained = self.retained.lock().await.get(key).cloned();
        let previous = store
            .background_catalog(&request.context.workspace)?
            .into_iter()
            .find(|session| {
                retained
                    .as_ref()
                    .is_some_and(|retained| retained.id.as_str() == session.id.as_str())
            });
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
        if let Some(session) = retained
            && initialize.session_id.as_deref() == Some(session.id.as_str())
        {
            let lease = session.lease()?;
            let timeline = self
                .timelines
                .lock()
                .await
                .get(session.id.as_str())
                .cloned()
                .context("retained Background timeline is unavailable")?;
            let (live, model) = session
                .resume(initialize, timeline, request, &self.repositories)
                .await?;
            return Ok((live, lease, model));
        }
        self.evict_sessions(key).await?;
        self.start_session(initialize, request, key).await
    }

    async fn start_session(
        &self,
        initialize: InitializeRequest,
        request: &BackgroundRequest,
        key: &WorkspaceKey,
    ) -> Result<(Session, BackgroundLease, crate::settings::ValidatedModelSelection)> {
        let runtime = WorkspaceRuntime::initialize(
            self.provider_instances.clone(),
            &initialize,
            crate::workspace::WorkspaceKind::Git(PathBuf::from(&request.context.workspace)),
            Arc::clone(&self.repositories),
            Arc::clone(&self.diff),
            Arc::clone(&self.syntax),
            Arc::new(crate::session::checks::LocalCheckCommands),
        )?;
        // Publish the timeline with the new session before a viewer can open it.
        let (mut live, session_id, session_lock) = {
            let mut timelines = self.timelines.lock().await;
            let live =
                Session::initialize_with_runtime(initialize, Arc::clone(&runtime))?;
            let session_id = live.snapshot()?.session.id;
            let session_lock = BackgroundSession::lock_file(&request.config.data_root, &session_id)?;
            timelines.insert(session_id.clone(), live.timeline());
            (live, session_id, session_lock)
        };
        let session = match BackgroundSession::attach(
            session_id.as_str().into(),
            runtime,
            session_lock,
            live.provider_threads(),
        )
        .await
        {
            Ok(session) => session,
            Err(error) => {
                drop(live);
                self.prune_closed_timeline(&session_id).await;
                return Err(error);
            }
        };
        let lease = session.lease()?;
        self.retained.lock().await.insert(key.clone(), session.clone());
        let selected = async {
            let model = live
                .configure_background_model(&request.config)
                .await?;
            request.context.verify(&self.repositories).await?;
            Ok::<_, crate::error::HarnessError>(model)
        }
        .await;
        match selected {
            Ok(model) => Ok((live, lease, model)),
            Err(error) => {
                drop(lease);
                self.retained.lock().await.remove(key);
                let cleanup = self.close_session(session).await;
                drop(live);
                self.prune_closed_timeline(&session_id).await;
                match cleanup {
                    Ok(()) => Err(error),
                    Err(cleanup) => Err(error.with_secondary(cleanup)),
                }
            }
        }
    }

    async fn evict_sessions(&self, key: &WorkspaceKey) -> Result<()> {
        let evicted = {
            let mut sessions = self.retained.lock().await;
            let mut evicted = Vec::new();
            if let Some(previous) = sessions.remove(key) {
                evicted.push(previous);
            }
            if sessions.len() >= MAX_BACKGROUND_SESSIONS {
                let idle = sessions.iter()
                    .filter_map(|(key, session)| session.idle_since().map(|idle| (key, idle)))
                    .min_by_key(|(_, idle)| *idle)
                    .map(|(key, _)| key.clone())
                    .context("all retained Background sessions are busy")?;
                if let Some(previous) = sessions.remove(&idle) {
                    evicted.push(previous);
                }
            }
            evicted
        };
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .extend(evicted.iter().cloned());
        let mut failure = None;
        for session in evicted {
            match session.close().await {
                Ok(()) => {
                    self.release_closed_session(&session);
                    self.prune_closed_timeline(session.id.as_str()).await;
                }
                Err(error) => record_cleanup_failure(
                    &mut failure,
                    error.context(format!("collect Background session {}", session.id)),
                ),
            }
        }
        failure.map_or(Ok(()), Err)
    }

    async fn retry_provider_shutdowns(&self) -> Result<()> {
        let pending = self
            .cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        for session in pending {
            session.stop_provider().await
                .context("retry incomplete Background provider shutdown")?;
            self.release_closed_session(&session);
        }
        Ok(())
    }

    async fn prune_closed_timeline(&self, session_id: &str) {
        let mut timelines = self.timelines.lock().await;
        if timelines.get(session_id).is_some_and(|timeline| {
            Arc::strong_count(timeline) == 1
                && timeline
                    .lock()
                    .is_ok_and(|timeline| !timeline.is_open())
        }) {
            timelines.remove(session_id);
        }
    }

    /// Retain the session until provider cleanup succeeds.
    async fn close_session(&self, session: Arc<BackgroundSession>) -> Result<()> {
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(session.clone());
        session.close().await?;
        self.release_closed_session(&session);
        Ok(())
    }

    fn release_closed_session(&self, session: &Arc<BackgroundSession>) {
        self.cleanup_pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(|pending| !Arc::ptr_eq(pending, session));
    }
}

/// Keep the first failure's classification and add each failed cleanup to its diagnostic.
fn record_cleanup_failure(
    failure: &mut Option<crate::error::HarnessError>,
    additional: crate::error::HarnessError,
) {
    *failure = Some(match failure.take() {
        Some(primary) => primary.with_secondary(additional),
        None => additional,
    });
}
