use crate::session::provider::lifecycle_error::turn_protocol_error;
use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use super::SettlementTicket;
use crate::session::provider::{ProviderError, TurnReport, TurnUpdate};

/// Retain one noncloneable ticket across cancellable host and provider futures.
#[derive(Default)]
pub(crate) struct SettlementCell {
    state: Mutex<SettlementCellState>,
    batches: Mutex<Vec<TurnUpdate>>,
    mutations: Mutex<MutationLog>,
}

/// Select what the session must commit for a turn update.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum TurnMutationKind {
    /// An authenticated host callback committed file operations independently of native item reports.
    FileChange,
    /// A validated plan submission.
    PlanSubmit,
}

/// Identify a mutation within one revision of the turn report.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) struct TurnMutationId {
    pub(crate) batch_revision: u64,
    pub(crate) kind: TurnMutationKind,
    pub(crate) ordinal: usize,
}

#[derive(Default)]
struct MutationLog {
    receipts: HashMap<TurnMutationId, MutationState>,
    document: Option<(String, u64, String)>,
    sealed: bool,
}

enum MutationState {
    Applying,
    Applied { editor_updated: bool },
    Ambiguous,
}

/// Report an applied mutation or grant an exclusive reservation to apply it.
pub(crate) enum MutationAdmission {
    Applied,
    Apply(TurnMutationGuard),
}

/// Mark a partial host mutation ambiguous if application exits before recording its receipt.
pub(crate) struct TurnMutationGuard {
    cell: Arc<SettlementCell>,
    id: TurnMutationId,
    complete: bool,
    mutation_started: bool,
}

impl TurnMutationGuard {
    /// Fence retries before the first potentially irreversible mutation.
    pub(crate) fn begin_mutation(&mut self) {
        self.mutation_started = true;
    }
    /// Release a reservation when validation failed before any mutation began.
    pub(crate) fn cancel_definite(mut self) -> Result<(), ProviderError> {
        let mut ledger = self
            .cell
            .mutations
            .lock()
            .map_err(|_| turn_protocol_error())?;
        ledger.receipts.remove(&self.id);
        self.complete = true;
        Ok(())
    }

    /// Record an applied file change that needs no editor acknowledgement.
    pub(crate) fn record_file_change(mut self) -> Result<(), ProviderError> {
        self.record_applied(true, None)
    }

    /// Record the submitted plan document until the editor shows its review.
    pub(crate) fn record_plan(
        mut self,
        document: (String, u64, String),
    ) -> Result<(), ProviderError> {
        self.record_applied(false, Some(document))
    }

    fn record_applied(
        &mut self,
        editor_updated: bool,
        document: Option<(String, u64, String)>,
    ) -> Result<(), ProviderError> {
        let mut ledger = self
            .cell
            .mutations
            .lock()
            .map_err(|_| turn_protocol_error())?;
        if document.is_some() {
            ledger.document = document;
        }
        ledger
            .receipts
            .insert(self.id, MutationState::Applied { editor_updated });
        self.complete = true;
        Ok(())
    }
}

impl Drop for TurnMutationGuard {
    fn drop(&mut self) {
        if !self.complete {
            let mut ledger = self
                .cell
                .mutations
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if self.mutation_started {
                ledger.receipts.insert(self.id, MutationState::Ambiguous);
            } else {
                ledger.receipts.remove(&self.id);
            }
        }
    }
}

#[derive(Default)]
enum SettlementCellState {
    #[default]
    Empty,
    Available(SettlementTicket),
    CheckedOut,
}

/// Return the current ticket to the settlement cell when a cancellable operation ends.
pub(crate) struct SettlementCheckout {
    cell: Arc<SettlementCell>,
    ticket: Option<SettlementTicket>,
}

impl SettlementCell {
    /// Reserve a mutation, or report that it was already applied.
    pub(crate) fn reserve_mutation(
        self: &Arc<Self>,
        id: TurnMutationId,
    ) -> Result<MutationAdmission, ProviderError> {
        self.reserve_mutation_with_document(id, None)
    }

    /// Reserve a planning result only while the last recorded working document still matches.
    pub(crate) fn reserve_plan_mutation(
        self: &Arc<Self>,
        id: TurnMutationId,
        plan: &str,
        version: u64,
        digest: &str,
    ) -> Result<MutationAdmission, ProviderError> {
        self.reserve_mutation_with_document(id, Some((plan, version, digest)))
    }

    /// Validate optional document evidence and reserve under one ledger lock.
    fn reserve_mutation_with_document(
        self: &Arc<Self>,
        id: TurnMutationId,
        document: Option<(&str, u64, &str)>,
    ) -> Result<MutationAdmission, ProviderError> {
        let mut ledger = self.mutations.lock().map_err(|_| turn_protocol_error())?;
        match ledger.receipts.get(&id) {
            Some(MutationState::Applied { .. }) => return Ok(MutationAdmission::Applied),
            Some(MutationState::Applying | MutationState::Ambiguous) => {
                return Err(turn_protocol_error());
            }
            None => {}
        }
        if let (
            Some((plan, version, digest)),
            Some((previous_plan, previous_version, previous_digest)),
        ) = (document, &ledger.document)
            && (previous_plan != plan || *previous_version != version || previous_digest != digest)
        {
            return Err(turn_protocol_error());
        }
        ledger.receipts.insert(id, MutationState::Applying);
        ledger.sealed = false;
        Ok(MutationAdmission::Apply(TurnMutationGuard {
            cell: self.clone(),
            id,
            complete: false,
            mutation_started: false,
        }))
    }

    /// Record that the editor received an applied mutation.
    pub(crate) fn acknowledge_mutation(&self, id: TurnMutationId) -> Result<(), ProviderError> {
        let mut ledger = self.mutations.lock().map_err(|_| turn_protocol_error())?;
        match ledger.receipts.get_mut(&id) {
            Some(MutationState::Applied { editor_updated }) => {
                *editor_updated = true;
                Ok(())
            }
            _ => Err(turn_protocol_error()),
        }
    }

    /// Report only a mutation whose ordered presentation was acknowledged.
    pub(crate) fn mutation_published(&self, id: TurnMutationId) -> Result<bool, ProviderError> {
        let ledger = self.mutations.lock().map_err(|_| turn_protocol_error())?;
        Ok(match ledger.receipts.get(&id) {
            Some(MutationState::Applied { editor_updated }) => *editor_updated,
            Some(MutationState::Applying | MutationState::Ambiguous) | None => false,
        })
    }

    /// Reject final settlement while a mutation or its editor update remains unresolved.
    pub(crate) fn validate_mutations(&self) -> Result<(), ProviderError> {
        let ledger = self.mutations.lock().map_err(|_| turn_protocol_error())?;
        if !ledger.sealed
            || ledger.receipts.values().any(|state| match state {
                MutationState::Applying | MutationState::Ambiguous => true,
                MutationState::Applied { editor_updated } => !editor_updated,
            })
        {
            return Err(turn_protocol_error());
        }
        Ok(())
    }

    /// Seal the exact applicable effect identities after their host mutations have succeeded.
    pub(crate) fn seal_mutations(&self, expected: &[TurnMutationId]) -> Result<(), ProviderError> {
        let mut ledger = self.mutations.lock().map_err(|_| turn_protocol_error())?;
        if expected
            .iter()
            .any(|id| !matches!(ledger.receipts.get(id), Some(MutationState::Applied { .. })))
            || ledger
                .receipts
                .values()
                .any(|state| matches!(state, MutationState::Applying | MutationState::Ambiguous))
        {
            return Err(turn_protocol_error());
        }
        ledger.sealed = true;
        Ok(())
    }

    /// Retain the latest cumulative batch provenance for host application.
    pub(crate) fn set_batches(&self, batches: Vec<TurnUpdate>) -> Result<(), ProviderError> {
        let mut current = self.batches.lock().map_err(|_| turn_protocol_error())?;
        if current
            .iter()
            .map(|batch| batch.revision)
            .ne(batches.iter().map(|batch| batch.revision))
        {
            self.mutations
                .lock()
                .map_err(|_| turn_protocol_error())?
                .sealed = false;
        }
        *current = batches;
        Ok(())
    }

    /// Merge completed tool work while retaining the interrupted turn's thread metadata.
    pub(crate) fn interrupted_report(
        &self,
        mut report: TurnReport,
    ) -> Result<TurnReport, ProviderError> {
        let native = std::mem::take(&mut report.native);
        for batch in self.batches()? {
            report.merge(batch.into_report());
        }
        report.merge_native(native);
        Ok(report)
    }

    /// Share the reports recorded before the provider turn settled.
    pub(crate) fn batches(&self) -> Result<Vec<TurnUpdate>, ProviderError> {
        Ok(self
            .batches
            .lock()
            .map_err(|_| turn_protocol_error())?
            .clone())
    }

    /// Check whether no settlement token remains retained or checked out.
    pub(crate) fn is_empty(&self) -> Result<bool, ProviderError> {
        let state = self.state.lock().map_err(|_| turn_protocol_error())?;
        Ok(matches!(*state, SettlementCellState::Empty))
    }

    /// Exclusively borrow the current ticket, including across an awaited operation.
    pub(crate) fn checkout(self: &Arc<Self>) -> Result<SettlementCheckout, ProviderError> {
        let mut state = self.state.lock().map_err(|_| turn_protocol_error())?;
        let ticket = match std::mem::replace(&mut *state, SettlementCellState::CheckedOut) {
            SettlementCellState::Empty => None,
            SettlementCellState::Available(ticket) => Some(ticket),
            SettlementCellState::CheckedOut => {
                return Err(turn_protocol_error());
            }
        };
        Ok(SettlementCheckout {
            cell: self.clone(),
            ticket,
        })
    }
}

impl SettlementCheckout {
    /// Get the retained token without transferring its ownership.
    pub(crate) fn ticket(&self) -> Option<&SettlementTicket> {
        self.ticket.as_ref()
    }

    /// Retain a newer token after a same-invocation attempt completes.
    pub(crate) fn replace(&mut self, ticket: SettlementTicket) {
        self.ticket = Some(ticket);
    }

    /// Transfer the token to an explicit host commit operation.
    pub(crate) fn take(&mut self) -> Option<SettlementTicket> {
        self.ticket.take()
    }
}

impl Drop for SettlementCheckout {
    fn drop(&mut self) {
        let mut state = self
            .cell
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *state = match self.ticket.take() {
            Some(ticket) => SettlementCellState::Available(ticket),
            None => SettlementCellState::Empty,
        };
    }
}
