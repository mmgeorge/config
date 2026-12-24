//! Run exchanges and retain one Background session between requests.

use super::{BackgroundRequest, CancellationToken};
use crate::error::{Context, Result, ensure};
use crate::session::{
    Session,
    updates::{SessionUpdate, SessionUpdateStream},
};
use crate::session::provider::threads::{EventQueue, ObservationEnd, ProviderRuntime};
use crate::session::provider::{ProviderError, ProviderEvent, SessionId, ThreadIdentity};
use crate::session::timeline::SessionTimeline;
use crate::session::{InitializeRequest, WorkspaceRuntime};
use crate::settings::ValidatedModelSelection;
use forge_git::store::RepositoryStore;
use forge_protocol::{
    message::{Message, RequestEvent, SessionEvent},
    outbound::MessageSender,
};
use std::{
    fs,
    path::Path,
    sync::{Arc, Mutex},
    time::{Duration, Instant},
};

#[derive(serde::Serialize)]
#[serde(tag = "kind", content = "data", rename_all = "snake_case")]
enum TranscriptProgress<'a> {
    Status(&'a crate::session::phase::SessionPhase),
}

#[derive(serde::Serialize)]
struct BackgroundProgress<'a, Event> {
    session_id: &'a str,
    event: Event,
}

#[derive(serde::Serialize)]
struct BackgroundError {
    error: String,
}

/// Keep a provider runtime and its event queue for one reusable session.
pub(super) struct BackgroundSession {
    runtime: Arc<WorkspaceRuntime>,
    _session_lock: fs::File,
    pub(super) id: SessionId,
    state: Mutex<SessionState>,
}

struct SessionState {
    events: Arc<EventQueue>,
    /// Idle since this instant, or leased by the active request.
    idle_since: Option<Instant>,
}

/// Mark the session idle when its exchange and cleanup finish.
pub(super) struct BackgroundLease {
    pub(super) session: Arc<BackgroundSession>,
}

impl Drop for BackgroundLease {
    fn drop(&mut self) {
        self.session.state().idle_since = Some(Instant::now());
    }
}

impl BackgroundSession {
    /// Keep the session lock and event reader alive with the reusable provider runtime.
    pub(super) async fn attach(
        id: SessionId,
        runtime: Arc<WorkspaceRuntime>,
        session_lock: fs::File,
        threads: Arc<ProviderRuntime>,
    ) -> Result<Arc<Self>> {
        threads.open_thread(&id).await?;
        let events = threads.event_queue(&id)?;
        Ok(Arc::new(Self {
            runtime,
            _session_lock: session_lock,
            id,
            state: Mutex::new(SessionState {
                events,
                idle_since: Some(Instant::now()),
            }),
        }))
    }

    /// Acquire the filesystem lock for a Background session.
    pub(super) fn lock_file(root: &Path, session_id: &str) -> Result<fs::File> {
        let directory = crate::history::state::directory(root).join("background-owner");
        fs::create_dir_all(&directory)?;
        let lock = fs::OpenOptions::new()
            .create(true)
            .truncate(false)
            .read(true)
            .write(true)
            .open(directory.join(format!(
                "{}.lock",
                crate::session::planning::digest(session_id.as_bytes())
            )))?;
        lock.try_lock().context("Background session is already locked")?;
        Ok(lock)
    }

    /// Keep a running exchange from being evicted.
    pub(super) fn lease(self: &Arc<Self>) -> Result<BackgroundLease> {
        ensure!(
            self.state().idle_since.take().is_some(),
            "Background session is already leased"
        );
        Ok(BackgroundLease {
            session: Arc::clone(self),
        })
    }

    /// Get when the session became eligible for eviction.
    pub(super) fn idle_since(&self) -> Option<Instant> {
        self.state().idle_since
    }

    /// Resume the saved conversation, repairing the provider event stream if it ended.
    pub(super) async fn resume(
        &self,
        initialize: InitializeRequest,
        timeline: Arc<Mutex<SessionTimeline>>,
        request: &BackgroundRequest,
        repositories: &RepositoryStore,
    ) -> Result<(Session, ValidatedModelSelection)> {
        let mut live =
            Session::initialize_background(initialize, self.runtime.clone(), timeline)?;
        let validated = async {
            self.recover_thread(&mut live).await?;
            request.context.verify(repositories).await
        }
        .await;
        if let Err(error) = validated {
            return match live.release_lease() {
                Ok(()) => Err(error),
                Err(release) => Err(error.with_secondary(release)),
            };
        }
        let model = live.configure_background_model(&request.config).await?;
        Ok((live, model))
    }

    /// Run the exchange and wait for progress messages before replying with its text.
    pub(super) async fn generate(
        &self,
        live: &mut Session,
        model: ValidatedModelSelection,
        request: &BackgroundRequest,
        shutdown: &CancellationToken,
    ) -> Result<String> {
        let (sink, events) = crate::session::updates::channel();
        let forward = tokio::spawn(forward_progress(
            events,
            request.progress.clone(),
            self.id.as_str().to_owned(),
        ));
        let cancellation = live.turn_cancellation();
        let input = request.purpose.background_input(&request.input);
        let result = {
            let exchange = live.generate_background(input, model, sink);
            tokio::pin!(exchange);
            tokio::select! {
                biased;
                _ = request.cancellation.cancelled() => {
                    cancellation.request();
                    cancelled_exchange(exchange.await)
                }
                _ = shutdown.cancelled() => {
                    cancellation.request();
                    cancelled_exchange(exchange.await)
                }
                result = &mut exchange => result.and_then(|text| request.purpose.validate(&text)),
            }
        };
        let forwarded = forward
            .await
            .context("Background progress worker failed")
            .and_then(|result| result);
        match (result, forwarded) {
            (Ok(text), Ok(())) => Ok(text),
            (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
            (Err(error), Err(progress)) => Err(error.with_secondary(progress)),
        }
    }

    /// Drain provider events after the reply. Wait only while a compaction is running.
    pub(super) async fn drain_events(
        &self,
        live: &mut Session,
        progress: &Option<(MessageSender, u64)>,
    ) -> bool {
        let event_queue = Arc::clone(&self.state().events);
        let deadline = tokio::time::Instant::now() + Duration::from_secs(120);
        let root_thread = ThreadIdentity::root(self.id.as_str()).thread_id();
        let mut reusable = true;
        let mut compaction_id: Option<String> = None;
        loop {
            let next = async {
                event_queue.notified().await?;
                if event_queue.is_closed() && !event_queue.has_pending()? {
                    return Ok(None);
                }
                event_queue.drain().map(Some)
            };
            let batch = if compaction_id.is_some() {
                tokio::time::timeout_at(deadline, next).await
            } else if event_queue.is_closed() || event_queue.has_pending().unwrap_or(true) {
                Ok(next.await)
            } else {
                return reusable;
            };
            match batch {
                Ok(Ok(Some(events))) => {
                    for event in events {
                        if let crate::session::provider::events::QueueItem::Event(
                            crate::session::provider::HarnessEvent::Native {
                                event: native, ..
                            },
                        ) = &event
                            && let ProviderEvent::Thread {
                                thread_id,
                                event: forge_provider_api::ThreadEvent::CompactionUpdated {
                                    compaction, ..
                                },
                            } = native.as_ref()
                            && thread_id == &root_thread
                        {
                            compaction_id = (compaction.state
                                == crate::session::provider::CompactionState::Running)
                                .then(|| compaction.id.clone());
                        }
                        if let Err(error) = live.observe_session_event(event) {
                            reusable = false;
                            self.report_event_error(progress, error).await;
                        }
                    }
                }
                Ok(Ok(None)) => {
                    match event_queue.end() {
                        Some(ObservationEnd::Lost { failure }) => {
                            reusable = false;
                            self.report_event_error(progress, ProviderError::Execution(failure))
                                .await;
                        }
                        Some(ObservationEnd::Closed) => reusable = false,
                        None => {}
                    }
                    break;
                }
                Ok(Err(error)) => {
                    reusable = false;
                    self.report_event_error(progress, error).await;
                    break;
                }
                Err(_) => break,
            }
        }
        if let Some(id) = compaction_id {
            self.mark_compaction_unconfirmed(live, progress, &id).await;
        }
        reusable
    }

    /// Retry native shutdown after interrupted cleanup.
    pub(super) async fn stop_provider(&self) -> Result<()> {
        self.runtime.shutdown().await
    }

    /// Close the native session, then release its trace writer lease.
    pub(super) async fn close(&self) -> Result<()> {
        self.stop_provider().await?;
        let trace = self.runtime.trace();
        tokio::task::spawn_blocking(move || trace.close())
            .await
            .context("collect Background trace writer")??;
        Ok(())
    }

    async fn recover_thread(&self, live: &mut Session) -> Result<()> {
        let threads = live.provider_threads();
        let handle = threads.open_thread(&self.id).await?;
        let events = threads.event_queue(&self.id)?;
        let previous = Arc::clone(&self.state().events);
        let replaced = !Arc::ptr_eq(&events, &previous);
        if !replaced && handle.is_healthy().await {
            return Ok(());
        }
        if !replaced {
            handle.close().await?;
        }
        loop {
            let events = previous.drain()?;
            if events.is_empty() {
                break;
            }
            for event in events {
                live.observe_session_event(event)?;
            }
        }
        // Opening the saved conversation may have already acquired a replacement.
        let events = if replaced {
            events
        } else {
            let events = threads.replace(&self.id).await?;
            let provider = live.provider_handle();
            if provider.session_lost() {
                provider.await_disposal().await?;
                live.replace_invalidated_instance()?
            } else {
                events
            }
        };
        live
            .observer()
            .replace_session_events(Arc::clone(&events));
        self.state().events = events;
        Ok(())
    }

    async fn report_event_error(
        &self,
        progress: &Option<(MessageSender, u64)>,
        error: impl std::fmt::Display,
    ) {
        report(
            progress,
            self.id.as_str(),
            format!("Background provider event failed: {error:#}"),
        )
        .await;
    }

    async fn mark_compaction_unconfirmed(
        &self,
        live: &mut Session,
        progress: &Option<(MessageSender, u64)>,
        id: &str,
    ) {
        let marked = match live.mark_compaction_unconfirmed(id) {
            Ok(updates) => updates.publish().await.map(|_| ()),
            Err(error) => Err(error),
        };
        if let Err(error) = marked {
            report(
                progress,
                self.id.as_str(),
                format!("Could not save unconfirmed Background compaction: {error:#}"),
            )
            .await;
        }
        report(
            progress,
            self.id.as_str(),
            "Background compaction was not confirmed".into(),
        )
        .await;
    }

    fn state(&self) -> std::sync::MutexGuard<'_, SessionState> {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

/// Send a Background session error on its original request's connection.
pub(super) async fn report(progress: &Option<(MessageSender, u64)>, session: &str, error: String) {
    if let Some((progress, _)) = progress {
        let _ = progress
            .send_event(
                SessionEvent::new(
                    session.into(),
                    forge_protocol::contract::SessionEventName::BackgroundError,
                    BackgroundError { error },
                )
                .expect("failure message is text"),
            )
            .await;
    }
}

fn cancelled_exchange(result: Result<String>) -> Result<String> {
    let cancellation =
        crate::error::HarnessError::Rejected("Background generation cancelled".into());
    match result {
        Err(error) => Err(error.with_secondary(cancellation)),
        Ok(_) => Err(cancellation),
    }
}

/// Forward ordered Background progress and surface errors before a flush can acknowledge it.
async fn forward_progress(
    mut events: SessionUpdateStream,
    progress: Option<(MessageSender, u64)>,
    progress_session: String,
) -> Result<()> {
    while let Some(event) = events.recv().await? {
        if let Some((sink, request_id)) = &progress {
            let session_id = &progress_session;
            let progress = match &event {
                SessionUpdate::Runtime { .. } => {
                    RequestEvent::new(
                        *request_id,
                        forge_protocol::contract::RequestEventName::RepositoryGenerationProgress,
                        BackgroundProgress {
                            session_id,
                            event: &event,
                        },
                    )?
                }
                SessionUpdate::DocumentChanged(change) => {
                    let Some(status) = change.status() else {
                        continue;
                    };
                    RequestEvent::new(
                        *request_id,
                        forge_protocol::contract::RequestEventName::RepositoryGenerationProgress,
                        BackgroundProgress {
                            session_id,
                            event: TranscriptProgress::Status(status),
                        },
                    )?
                }
                _ => continue,
            };
            // Progress is advisory and the generated text arrives in the response, so a stalled
            // editor drops progress rather than closing its connection.
            sink.send_progress(Message::RequestEvent(progress))?;
        }
    }
    Ok::<_, crate::error::HarnessError>(())
}
