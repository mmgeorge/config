//! Hold prepared Git writes until submission, cancellation or shutdown.

use std::{collections::BTreeMap, path::PathBuf, sync::Mutex, time::Instant};

use crate::error::{Context, Result, ensure};
use crate::writer::{GitWriteAction, GitWriteIntent, GitWriteService};

/// Identify a reservation awaiting submission.
#[derive(serde::Serialize)]
pub struct WriteReservation {
    /// Single-use token scoped to the issuing writer.
    pub intent: String,
    /// Operation identity assigned by the queue.
    pub operation_id: u64,
    /// Reservation timings including repository discovery.
    pub timing_us: BTreeMap<&'static str, u128>,
}

/// Keep one-use write reservations for a single connection.
pub struct WriteReservations {
    /// Prefix shared by tokens and mutation traces.
    pub epoch: String,
    state: Mutex<Reservations>,
}

impl WriteReservations {
    /// Create an empty registry for the supplied connection epoch.
    pub fn new(epoch: String) -> Self {
        Self {
            epoch,
            state: Mutex::default(),
        }
    }

    /// Reserve an operation without holding the registry lock during Git work.
    pub async fn reserve(
        &self,
        writer: &GitWriteService,
        workspace: PathBuf,
        action: GitWriteAction,
    ) -> Result<WriteReservation> {
        self.lock().check_admission()?;
        let opening = Instant::now();
        let repository = writer
            .store
            .open(workspace)
            .await?
            .context("workspace is not a Git repository")?;
        let repository_open_us = opening.elapsed().as_micros();
        let intent = writer.reserve_with_preconditions(repository, action).await?;
        let mut state = self.lock();
        state.check_admission()?;
        state.sequence = state
            .sequence
            .checked_add(1)
            .context("prepared intent sequence exhausted")?;
        let token = format!("{}:{}", self.epoch, state.sequence);
        let mut timing_us = intent.capture_timing_us().clone();
        timing_us.insert("repository_open", repository_open_us);
        let operation_id = intent.operation().value();
        state.intent.insert(token.clone(), intent);
        Ok(WriteReservation {
            intent: token,
            operation_id,
            timing_us,
        })
    }

    /// Consume the reservation once. Dropping it without submission releases admission.
    pub fn take(&self, token: &str) -> Option<GitWriteIntent> {
        self.lock().intent.remove(token)
    }

    /// Stop new reservations and release all unsubmitted intents.
    pub fn close(&self) {
        let mut state = self.lock();
        state.closed = true;
        let intent = std::mem::take(&mut state.intent);
        drop(state);
        drop(intent);
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, Reservations> {
        self.state.lock().expect("prepared Git intent lock")
    }
}

#[derive(Default)]
struct Reservations {
    sequence: u64,
    closed: bool,
    intent: BTreeMap<String, GitWriteIntent>,
}

impl Reservations {
    fn check_admission(&self) -> Result<()> {
        ensure!(
            !self.closed && self.intent.len() < 64,
            "prepared Git intent admission is closed or full"
        );
        Ok(())
    }
}
