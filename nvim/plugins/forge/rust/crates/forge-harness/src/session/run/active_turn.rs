//! Poll the running turn and publish updates in provider order.
use super::*;

/// Keep terminal result observation independent of who owns native work and committed output.
pub(super) enum TurnReply {
    /// Notify a compatibility caller; its result publications retain their existing transport path.
    Caller(oneshot::Sender<Result<ForegroundResult>>),
    /// Retain terminal events for owner-admitted work without requiring an external forwarder.
    Retained {
        publications: Arc<crate::session::publication::SessionPublications>,
    },
    /// Preserve collected runtime resources after their one terminal notification has completed.
    Notified,
}

pub(super) struct QueuedTurn {
    pub(super) id: uuid::Uuid,
    pub(super) transaction: ForegroundTurn,
    pub(super) reply: TurnReply,
    pub(super) updates: Option<crate::session::updates::SessionUpdateStream>,
    /// Hold the root execution permit from admission through settlement, so queued input sees
    /// the turn as active work and steers into it or waits rather than starting beside it.
    pub(super) provider_permit: crate::session::provider_slot::ProviderPermit,
}

pub(super) enum ForegroundProgress {
    Waiting,
    Finished,
    Failed(crate::error::HarnessError, Recovery),
}

/// Keep handoff evidence separate from foreground lifecycle and native acceptance.
pub(super) enum TurnSend {
    NotStarted,
    InFlight {
        scope: crate::session::provider::InvocationScope,
        observer: crate::session::provider::SendObserver,
    },
    Sent(Arc<forge_provider_api::submission::SendConfirmation>),
    Lost,
}

/// Observe one live work item without retaining mutable foreground state across the wait.
pub(super) struct PendingSend {
    pub(super) work_id: uuid::Uuid,
    pub(super) observer: crate::session::provider::SendObserver,
}

/// Distinguish lifecycle facts from committed output awaiting publication.
pub(super) enum ForegroundInput {
    Signal(Box<ForegroundSignal>, bool),
    Update(Box<crate::session::updates::SessionUpdate>),
    PublicationClosed,
}

impl ForegroundInput {
    fn job(
        result: Option<std::result::Result<Result<ForegroundSignal>, tokio::task::JoinError>>,
        publication: bool,
    ) -> Self {
        let kind = if publication { "publication" } else { "turn" };
        let signal = match result {
            Some(Ok(result)) => result.unwrap_or_else(ForegroundSignal::JobFailed),
            Some(Err(error)) => ForegroundSignal::JobFailed(crate::error::HarnessError::Rejected(
                format!("foreground {kind} task failed: {error}"),
            )),
            None => ForegroundSignal::JobFailed(crate::error::HarnessError::Rejected(
                format!("foreground {kind} task disappeared"),
            )),
        };
        Self::Signal(Box::new(signal), publication)
    }
}

pub(super) struct ActiveTurn {
    pub(super) id: uuid::Uuid,
    pub(super) transaction: ForegroundTurn,
    publisher: Arc<crate::session::publication::SessionPublications>,
    pub(super) reply: TurnReply,
    pub(super) jobs: JoinSet<Result<ForegroundSignal>>,
    pub(super) publication_job: JoinSet<Result<ForegroundSignal>>,
    // Keep mutation guards alive through shutdown if history could not save the result.
    pub(super) uncommitted_signals: Vec<ForegroundSignal>,
    pending_callbacks: VecDeque<Box<crate::session::provider::CallbackRequest>>,
    pub(super) publications: VecDeque<ForegroundJob>,
    pub(super) collection_signals: VecDeque<ForegroundSignal>,
    pub(super) pending_jobs: VecDeque<ForegroundJob>,
    publication_drain_requested: bool,
    pub(super) handoff: TurnSend,
    pub(super) updates: Option<crate::session::updates::SessionUpdateStream>,
    pub(super) _provider_permit: crate::session::provider_slot::ProviderPermit,
}

impl ActiveTurn {
    /// Install all owned resources before polling another phase.
    pub(super) fn new(prepared: QueuedTurn, publisher: Arc<crate::session::publication::SessionPublications>) -> Self {
        let QueuedTurn {
            id,
            transaction,
            reply,
            updates,
            provider_permit,
        } = prepared;
        Self {
            publisher,
            id,
            transaction,
            reply,
            jobs: JoinSet::new(),
            uncommitted_signals: Vec::new(),
            pending_callbacks: VecDeque::new(),
            publications: VecDeque::new(),
            collection_signals: VecDeque::new(),
            pending_jobs: VecDeque::new(),
            publication_job: JoinSet::new(),
            publication_drain_requested: false,
            handoff: TurnSend::NotStarted,
            updates,
            _provider_permit: provider_permit,
        }
    }

    /// Retire admitted but unsent work without starting its native preparation effect.
    pub(super) fn stopping(
        prepared: QueuedTurn,
        publisher: Arc<crate::session::publication::SessionPublications>,
    ) -> Self {
        let mut runtime = Self::new(prepared, publisher);
        runtime.jobs.spawn(async {
            Ok(ForegroundSignal::JobFailed(
                CommandError::SessionClosing.into(),
            ))
        });
        runtime
    }

    /// Attach a handoff observer once, then clone only its result observation for cancellation-safe waiting.
    pub(super) fn pending_handoff(&mut self) -> Option<PendingSend> {
        if matches!(self.handoff, TurnSend::NotStarted)
            && let Some((scope, observer)) = self.transaction.send_observer()
        {
            self.handoff = TurnSend::InFlight { scope, observer };
        }
        match &self.handoff {
            TurnSend::InFlight { observer, .. } => Some(PendingSend {
                work_id: self.id,
                observer: observer.clone(),
            }),
            TurnSend::NotStarted | TurnSend::Sent(_) | TurnSend::Lost => None,
        }
    }

    /// Record a send result already available before retiring the native request.
    pub(super) fn read_handoff(&mut self, session: &str, step: u64) {
        if let TurnSend::InFlight { observer, .. } = &self.handoff
            && let Some(result) = observer.current().transpose()
        {
            self.observe_handoff(result, session, step);
        }
    }

    /// Record the native send independently of input acceptance and the provider's reply.
    pub(super) fn observe_handoff(
        &mut self,
        result: Result<
            Arc<forge_provider_api::submission::SendConfirmation>,
            forge_provider_api::submission::SendUnconfirmedError,
        >,
        session: &str,
        step: u64,
    ) {
        let TurnSend::InFlight { scope, .. } = &self.handoff else {
            return;
        };
        match result {
            Ok(confirmation) if confirmation.scope() == scope => {
                tracing::debug!(session, step, target = "input", "native send confirmed");
                tracing::info!(event_name = "startup.input", session_id = session,
                    phase = "native_dispatch", exchange_id = %scope.exchange_id,
                    turn_id = %scope.turn_id);
                self.handoff = TurnSend::Sent(confirmation);
            }
            Ok(_) | Err(_) => self.handoff = TurnSend::Lost,
        }
    }

    /// Read one observation or owned job result without retaining a session state lock.
    pub(super) async fn next(&mut self) -> ForegroundInput {
        if let Some(signal) = self.collection_signals.pop_front() {
            return ForegroundInput::Signal(Box::new(signal), false);
        }
        if self.publication_drain_requested
            && self.jobs.is_empty()
            && self.publication_job.is_empty()
            && self.publications.is_empty()
            && self.pending_jobs.is_empty()
        {
            self.publication_drain_requested = false;
            return ForegroundInput::Signal(Box::new(ForegroundSignal::PublicationDrained), false);
        }
        tokio::select! {
            update = async {
                match self.updates.as_mut() { Some(updates) => updates.recv().await, None => std::future::pending().await }
            } => match update {
                Ok(Some(update)) => ForegroundInput::Update(Box::new(update)),
                Ok(None) => { self.updates = None; ForegroundInput::PublicationClosed }
                Err(error) => ForegroundInput::Signal(Box::new(ForegroundSignal::JobFailed(error.into())), false),
            },
            signal = self.transaction.next(), if !matches!(self.transaction, ForegroundTurn::Done(_)) => {
                ForegroundInput::Signal(Box::new(signal.unwrap_or_else(ForegroundSignal::JobFailed)), false)
            }
            result = self.publication_job.join_next(), if !self.publication_job.is_empty() => {
                ForegroundInput::job(result, true)
            }
            result = self.jobs.join_next(), if !self.jobs.is_empty() => {
                ForegroundInput::job(result, false)
            }
        }
    }

    /// Queue tool requests until commands have run and apply other turn updates immediately.
    pub(super) async fn update(
        &mut self,
        live: &Arc<Mutex<Session>>,
        signal: ForegroundSignal,
        completed_publication: bool,
        storage_unavailable: bool,
    ) -> Result<ForegroundProgress> {
        if matches!(self.transaction, ForegroundTurn::Done(_)) {
            return Ok(self.settled_update(signal, completed_publication));
        }
        if let ForegroundSignal::ToolCallback(request) = signal {
            self.pending_callbacks.push_back(request);
            return Ok(ForegroundProgress::Waiting);
        }
        if storage_unavailable {
            self.uncommitted_signals.push(signal);
            crate::error::bail!("cannot update the turn after session storage failed");
        }
        self.apply_update(live, signal, completed_publication).await
    }

    /// Join work that was running when the reducer settled, without stepping the reducer again.
    ///
    /// Output that still needs forwarding is published in order; any other result belongs to the
    /// settled transaction and is dropped. The turn finishes once nothing remains running.
    fn settled_update(
        &mut self,
        signal: ForegroundSignal,
        completed_publication: bool,
    ) -> ForegroundProgress {
        match signal {
            ForegroundSignal::ToolCallback(request) => {
                request.reject(crate::session::provider::ProviderError::MutationUnconfirmed);
            }
            ForegroundSignal::Publish(kind, events) => {
                self.publish_events(kind, events);
                return ForegroundProgress::Waiting;
            }
            _ => {}
        }
        self.advance_publication(completed_publication);
        if self.drained() {
            ForegroundProgress::Finished
        } else {
            ForegroundProgress::Waiting
        }
    }

    /// Report whether no job or publication of this turn is running or queued.
    pub(super) fn drained(&self) -> bool {
        self.jobs.is_empty() && self.publication_job.is_empty() && self.publications.is_empty()
    }

    async fn apply_update(
        &mut self,
        live: &Arc<Mutex<Session>>,
        signal: ForegroundSignal,
        completed_publication: bool,
    ) -> Result<ForegroundProgress> {
        if let ForegroundSignal::Publish(kind, events) = signal {
            self.publish_events(kind, events);
            return Ok(ForegroundProgress::Waiting);
        }
        // An empty streaming publication acknowledgement changes no session state while running
        // with no queued observations, so advance queued publications directly on the session task.
        if matches!(&signal, ForegroundSignal::Streamed(events) if events.is_empty())
            && self.transaction.running().is_some_and(|turn| {
                turn.failure.is_none() && turn.pending_session_observations.is_empty()
            })
        {
            self.advance_publication(completed_publication);
            return Ok(ForegroundProgress::Waiting);
        }
        let collection_started = matches!(&signal, ForegroundSignal::CollectionStarted(_));
        if collection_started {
            self.reject_pending_callbacks();
        }
        let action = {
            let publication_sink = self.transaction.publication_sink()?;
            let mut live = live.clone().lock_owned().await;
            // A turn update can commit history. Let the blocking pool hold the live
            // lock while it applies the signal and prepares the transcript changes.
            let mut transaction =
                std::mem::replace(&mut self.transaction, ForegroundTurn::Transitioning);
            let (transaction, action) = tokio::task::spawn_blocking(move || {
                let action =
                    live.with_publication_sink(&publication_sink, |live| {
                        match live.step_foreground(&mut transaction, signal) {
                            Ok(action) => Ok(action),
                            Err(error) => {
                                live.fail_turn(&mut transaction, error)
                            }
                        }
                    });
                (transaction, action)
            })
            .await
            .map_err(|error| {
                crate::error::HarnessError::Rejected(format!(
                    "foreground step worker failed: {error}"
                ))
            })?;
            self.transaction = transaction;
            action?
        };
        if collection_started {
            let pending = std::mem::take(&mut self.pending_jobs);
            for job in pending {
                if job.runs_during_stop() {
                    self.pending_jobs.push_back(job);
                } else {
                    self.collection_signals.push_back(job.retire());
                }
            }
        }
        self.advance_publication(completed_publication);
        match action {
            ForegroundAction::Wait => {}
            ForegroundAction::WaitForPublicationDrain => self.publication_drain_requested = true,
            ForegroundAction::Run(job) => self.schedule(job),
            ForegroundAction::RunCleanup(job) => {
                self.publication_drain_requested = false;
                self.schedule(job);
            }
            ForegroundAction::Finish => {
                // An observation or scan tick read while the settlement commit ran can stage or
                // start work after the reducer's final drain. The transaction is settled, so
                // staged work never starts; work already running is joined before finishing.
                self.pending_jobs.clear();
                if self.drained() {
                    return Ok(ForegroundProgress::Finished);
                }
                return Ok(ForegroundProgress::Waiting);
            }
            ForegroundAction::FinishFailure(error, recovery) => {
                crate::error::ensure!(
                    self.jobs.is_empty()
                        && self.publication_job.is_empty()
                        && self.publications.is_empty()
                        && self.pending_jobs.is_empty(),
                    "foreground failure still has pending effects"
                );
                return Ok(ForegroundProgress::Failed(error, recovery));
            }
        }
        Ok(ForegroundProgress::Waiting)
    }

    /// Retain ordinary work until the update's command transition has revalidated its admission.
    fn schedule(&mut self, job: ForegroundJob) {
        if job.is_publication() {
            if self.publication_job.is_empty() {
                self.launch_publication(job);
            } else {
                self.publications.push_back(job);
            }
        } else {
            self.pending_jobs.push_back(job);
        }
    }

    /// Apply one tool request after checking whether a command stopped the turn.
    pub(super) async fn apply_pending_callback(
        &mut self,
        live: &Arc<Mutex<Session>>,
        allow_callbacks: bool,
    ) {
        if !allow_callbacks || matches!(self.transaction, ForegroundTurn::Done(_)) {
            self.reject_pending_callbacks();
            return;
        }
        if matches!(&self.transaction, ForegroundTurn::Active { transaction, .. } if transaction.callback.is_some())
        {
            return;
        }
        if let Some(request) = self.pending_callbacks.pop_front()
            && let Err(error) = self
                .apply_update(live, ForegroundSignal::ToolCallback(request), false)
                .await
        {
            self.collection_signals
                .push_back(ForegroundSignal::JobFailed(error));
        }
    }

    pub(super) fn reject_pending_callbacks(&mut self) {
        for request in self.pending_callbacks.drain(..) {
            request.reject(crate::session::provider::ProviderError::Cancelled);
        }
    }

    /// Answer every steering input this turn still holds once it can no longer deliver one.
    ///
    /// A collected turn stays owned until its provider restarts, and the restart waits for every
    /// steering delivery to settle. An input the turn kept would therefore hold the restart that
    /// alone releases it, so collection releases the lane, each input deferred to a continuation,
    /// and each input a finished job returned, before the turn is retained.
    pub(super) fn release_steering(&mut self) {
        if let ForegroundTurn::Active { transaction, .. } = &mut self.transaction
        {
            transaction.steering.discard_unsent();
        }
        self.uncommitted_signals.retain_mut(|signal| match signal {
            ForegroundSignal::UserInput(_) => false,
            ForegroundSignal::SteeringFinished(input, _) => {
                input.take();
                true
            }
            _ => true,
        });
    }

    /// Launch jobs already selected by the post-command admission decision.
    pub(super) fn start_jobs(&mut self, allow_new_jobs: bool) {
        if allow_new_jobs {
            self.transaction.authorize_submission();
        }
        let pending = self.pending_jobs.len();
        for _ in 0..pending {
            let job = self
                .pending_jobs
                .pop_front()
                .expect("the captured staged prefix remains owned");
            if allow_new_jobs || job.runs_during_stop() {
                self.jobs.spawn(job.run());
            } else if self.transaction.collection_requested() {
                self.collection_signals.push_back(job.retire());
            } else {
                self.pending_jobs.push_back(job);
            }
        }
    }

    fn advance_publication(&mut self, completed: bool) {
        if completed && let Some(job) = self.publications.pop_front() {
            self.launch_publication(job);
        }
    }

    pub(super) fn launch_publication(&mut self, job: ForegroundJob) {
        debug_assert!(self.publication_job.is_empty());
        self.publication_job.spawn(job.run());
    }

    // Continue the current batch before starting the next queued publication.
    fn publish_events(
        &mut self,
        kind: TurnPublication,
        events: Vec<forge_protocol::message::SessionEvent>,
    ) {
        debug_assert!(self.publication_job.is_empty());
        let publisher = self.publisher.clone();
        self.publication_job.spawn(async move {
            Ok(kind.published(publisher.publish_batch(events).map_err(Into::into)))
        });
    }
}
