use super::*;

#[derive(Clone)]
enum HoldState {
    Armed,
    Pending(PendingTestResponse),
    Released,
    Cancelled,
}

pub(super) struct ResponseHold {
    scripted: bool,
    id: TestHoldId,
    owner: ThreadId,
    any_owner: bool,
    mode: Option<ExecutionMode>,
    operation: HeldOperation,
    state: watch::Sender<HoldState>,
}

/// Name the native operation a test hold stops at.
#[derive(Clone, Copy, Eq, PartialEq)]
enum HeldOperation {
    Prompt,
    Rewind,
}

pub(super) type MockInputs = std::sync::Mutex<HashMap<ThreadId, Vec<testing::TestSubmittedInput>>>;

/// Share observed input across mock bindings in one history root, including managed children.
fn mock_inputs(runtime_root: std::path::PathBuf) -> Arc<MockInputs> {
    static INPUTS: std::sync::LazyLock<
        std::sync::Mutex<HashMap<std::path::PathBuf, std::sync::Weak<MockInputs>>>,
    > = std::sync::LazyLock::new(Default::default);
    let mut inputs = INPUTS.lock().unwrap();
    inputs.retain(|_, inputs| inputs.strong_count() != 0);
    if let Some(existing) = inputs.get(&runtime_root).and_then(std::sync::Weak::upgrade) {
        return existing;
    }
    let log = Arc::new(MockInputs::default());
    inputs.insert(runtime_root, Arc::downgrade(&log));
    log
}

#[derive(Default)]
pub(super) struct MockControl {
    holds: std::sync::Mutex<VecDeque<Arc<ResponseHold>>>,
    scripts: std::sync::Mutex<HashMap<ThreadId, VecDeque<testing::TestPromptScript>>>,
    pub(super) submitted_inputs: Arc<MockInputs>,
    pub(super) binding_model_catalog: std::sync::atomic::AtomicBool,
    /// Retain each owner's completed turn checkpoints across bindings, as durable native history.
    pub(super) histories: std::sync::Mutex<HashMap<ThreadId, Vec<CheckpointId>>>,
    /// Owners whose binding close fails until the binding is terminated.
    pub(super) failing_close: std::sync::Mutex<HashSet<ThreadId>>,
    /// Owners whose turn interrupt never settles.
    pub(super) held_interrupt: std::sync::Mutex<HashSet<ThreadId>>,
    pub(super) held_steer: std::sync::Mutex<HashSet<ThreadId>>,
    /// Owners whose next native compaction is declined, with the words the decline carries.
    pub(super) declined_compaction: std::sync::Mutex<HashMap<ThreadId, String>>,
    /// Wake held interrupts when a binding is terminated, as a killed process ends its requests.
    pub(super) terminated: tokio::sync::Notify,
}

/// Create a scripted adapter whose first prompt waits for an explicit release.
/// Arm the hold before exposing the adapter, even if dispatch begins immediately.
pub fn held_instance(
    root: std::path::PathBuf,
    owner: &ThreadId,
) -> Result<
    (
        forge_provider_api::registration::ProviderInstance,
        TestHoldId,
    ),
    ProviderError,
> {
    let provider = MockProvider::new(root)?;
    let id = provider.control.hold(owner, None, true)?;
    Ok((
        forge_provider_api::registration::ProviderInstance {
            test_control: Some(provider.fixture_control()),
            adapter: Arc::new(provider),
        },
        id,
    ))
}

impl MockControl {
    pub(super) fn new(runtime_root: std::path::PathBuf) -> Self {
        Self {
            submitted_inputs: mock_inputs(runtime_root),
            ..Self::default()
        }
    }

    fn hold(
        &self,
        owner: &ThreadId,
        mode: Option<ExecutionMode>,
        any_owner: bool,
    ) -> Result<TestHoldId, ProviderError> {
        let id = TestHoldId::new(uuid::Uuid::new_v4().to_string())
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown))?;
        let (state, _) = watch::channel(HoldState::Armed);
        self.holds.lock().unwrap().push_back(Arc::new(ResponseHold {
            scripted: false,
            id: id.clone(),
            owner: owner.clone(),
            any_owner,
            mode,
            operation: HeldOperation::Prompt,
            state,
        }));
        Ok(id)
    }

    /// Wait at an already selected native response barrier.
    pub(super) async fn arrive_hold(
        &self,
        hold: Arc<ResponseHold>,
        owner: &ThreadId,
        mode: ExecutionMode,
        prompt: String,
    ) -> Result<(), ProviderError> {
        let pending = PendingTestResponse {
            id: hold.id.clone(),
            thread_id: owner.clone(),
            mode,
            prompt,
        };
        hold.state.send_replace(HoldState::Pending(pending));
        let mut state = hold.state.subscribe();
        loop {
            match state.borrow_and_update().clone() {
                HoldState::Released => return Ok(()),
                HoldState::Cancelled => return Err(ProviderError::Cancelled),
                HoldState::Armed | HoldState::Pending(_) => {}
            }
            state
                .changed()
                .await
                .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown))?;
        }
    }

    pub(super) fn find(
        &self,
        owner: &ThreadId,
        id: &TestHoldId,
    ) -> Result<Arc<ResponseHold>, ProviderError> {
        self.holds
            .lock()
            .unwrap()
            .iter()
            .find(|hold| hold.owner == *owner && hold.id == *id)
            .cloned()
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))
    }

    fn remove(&self, id: &TestHoldId) {
        self.holds.lock().unwrap().retain(|hold| hold.id != *id);
    }

    /// Wait at the owner's armed rewind hold, if a test armed one.
    pub(super) async fn arrive_rewind(&self, owner: &ThreadId) -> Result<(), ProviderError> {
        let hold = self
            .holds
            .lock()
            .unwrap()
            .iter()
            .find(|hold| {
                hold.operation == HeldOperation::Rewind
                    && hold.owner == *owner
                    && matches!(*hold.state.borrow(), HoldState::Armed)
            })
            .cloned();
        let Some(hold) = hold else {
            return Ok(());
        };
        self.arrive_hold(hold, owner, ExecutionMode::Default, String::new())
            .await
    }
}

#[async_trait]
impl ProviderTestControl for MockControl {
    fn submitted_inputs(&self, thread_id: &ThreadId) -> Vec<testing::TestSubmittedInput> {
        self.submitted_inputs
            .lock()
            .unwrap()
            .get(thread_id)
            .cloned()
            .unwrap_or_default()
    }

    async fn dispatch(
        &self,
        owner: &ThreadId,
        command: TestControlCommand,
    ) -> Result<TestControlResult, ProviderError> {
        match command {
            TestControlCommand::Hold { mode, any_owner } => Ok(TestControlResult::Held {
                id: self.hold(owner, mode, any_owner)?,
            }),
            TestControlCommand::HoldRewind => {
                let id = TestHoldId::new(uuid::Uuid::new_v4().to_string()).map_err(|_| {
                    failure(
                        ProviderOperation::ThreadRewind,
                        ProviderFailureKind::Unknown,
                    )
                })?;
                let (state, _) = watch::channel(HoldState::Armed);
                self.holds.lock().unwrap().push_back(Arc::new(ResponseHold {
                    scripted: false,
                    id: id.clone(),
                    owner: owner.clone(),
                    any_owner: false,
                    mode: None,
                    operation: HeldOperation::Rewind,
                    state,
                }));
                Ok(TestControlResult::Held { id })
            }
            TestControlCommand::Wait { id } => {
                let mut state = self.find(owner, &id)?.state.subscribe();
                loop {
                    match state.borrow_and_update().clone() {
                        HoldState::Pending(response) => {
                            return Ok(TestControlResult::Pending { response });
                        }
                        HoldState::Cancelled => return Err(ProviderError::Cancelled),
                        HoldState::Armed | HoldState::Released => {}
                    }
                    state.changed().await.map_err(|_| {
                        failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown)
                    })?;
                }
            }
            TestControlCommand::Release { id } => {
                let hold = self.find(owner, &id)?;
                if !matches!(*hold.state.borrow(), HoldState::Pending(_)) {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Rejected,
                    ));
                }
                hold.state.send_replace(HoldState::Released);
                self.remove(&id);
                Ok(TestControlResult::Released { id })
            }
            TestControlCommand::Cancel { id } => {
                let hold = self.find(owner, &id)?;
                hold.state.send_replace(HoldState::Cancelled);
                self.remove(&id);
                Ok(TestControlResult::Cancelled { id })
            }
            TestControlCommand::CancelOwner => {
                self.cancel_thread(Some(owner));
                Ok(TestControlResult::OwnerCancelled)
            }
            TestControlCommand::Script { script } => {
                for step in &script.steps {
                    if let TestPromptStep::Barrier { id }
                    | TestPromptStep::CollectionBarrier { id } = step
                    {
                        let (state, _) = watch::channel(HoldState::Armed);
                        self.holds.lock().unwrap().push_back(Arc::new(ResponseHold {
                            scripted: true,
                            id: id.clone(),
                            owner: owner.clone(),
                            any_owner: false,
                            mode: None,
                            operation: HeldOperation::Prompt,
                            state,
                        }));
                    }
                }
                self.scripts
                    .lock()
                    .unwrap()
                    .entry(owner.clone())
                    .or_default()
                    .push_back(script);
                Ok(TestControlResult::Scripted)
            }
            TestControlCommand::RequireBindingModelCatalog => {
                self.binding_model_catalog
                    .store(true, std::sync::atomic::Ordering::Release);
                Ok(TestControlResult::Configured)
            }
            TestControlCommand::FailClose => {
                self.failing_close.lock().unwrap().insert(owner.clone());
                Ok(TestControlResult::Configured)
            }
            TestControlCommand::HoldInterrupt => {
                self.held_interrupt.lock().unwrap().insert(owner.clone());
                Ok(TestControlResult::Configured)
            }
            TestControlCommand::HoldSteer => {
                self.held_steer.lock().unwrap().insert(owner.clone());
                Ok(TestControlResult::Configured)
            }
            TestControlCommand::DeclineCompaction { explanation } => {
                self.declined_compaction
                    .lock()
                    .unwrap()
                    .insert(owner.clone(), explanation);
                Ok(TestControlResult::Configured)
            }
            TestControlCommand::History => Ok(TestControlResult::History {
                checkpoints: self
                    .histories
                    .lock()
                    .unwrap()
                    .get(owner)
                    .into_iter()
                    .flatten()
                    .map(|checkpoint| checkpoint.as_str().to_owned())
                    .collect(),
            }),
        }
    }

    async fn arrive(
        &self,
        owner: &ThreadId,
        mode: ExecutionMode,
        prompt: String,
    ) -> Result<(), ProviderError> {
        let hold = {
            let holds = self.holds.lock().unwrap();
            holds
                .iter()
                .find(|hold| {
                    !hold.scripted
                        && hold.operation == HeldOperation::Prompt
                        && (hold.any_owner || hold.owner == *owner)
                        && hold.mode.is_none_or(|expected| expected == mode)
                        && matches!(*hold.state.borrow(), HoldState::Armed)
                })
                .cloned()
        };
        let Some(hold) = hold else {
            return Ok(());
        };
        self.arrive_hold(hold, owner, mode, prompt).await
    }

    fn cancel_thread(&self, owner: Option<&ThreadId>) {
        self.holds.lock().unwrap().retain(|hold| {
            let matched_owner = owner.is_none_or(|owner| hold.owner == *owner
                || matches!(&*hold.state.borrow(), HoldState::Pending(PendingTestResponse { thread_id: actual, .. }) if actual == owner));
            if matched_owner {
                hold.state.send_replace(HoldState::Cancelled);
                false
            } else { true }
        });
        // Queued scripts describe future prompts, not work owned by the cancelled
        // invocation. Only provider shutdown discards those unconsumed scenarios.
        if owner.is_none() {
            self.scripts.lock().unwrap().clear();
        }
    }

    fn take_script(&self, owner: &ThreadId) -> Option<testing::TestPromptScript> {
        let mut scripts = self.scripts.lock().unwrap();
        let queue = scripts.get_mut(owner)?;
        let script = queue.pop_front();
        if queue.is_empty() {
            scripts.remove(owner);
        }
        script
    }
}
