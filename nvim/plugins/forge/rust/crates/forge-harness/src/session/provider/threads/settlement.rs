use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use super::{SettlementTicket, protocol};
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
    /// Goal or task continuation evidence derived from a completed native turn.
    GoalEvidence,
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
    Applied(Box<CommittedMutation>),
    Ambiguous,
}

/// Keep the document and events produced by a committed mutation.
#[derive(Clone)]
pub(crate) struct CommittedMutation {
    pub(crate) nodes: Vec<crate::session::ExchangeNode>,
    pub(crate) events: Vec<forge_protocol::message::SessionEvent>,
    pub(crate) elicitation: Option<crate::session::planning::PlanElicitation>,
    pub(crate) awaiting_input: bool,
    pub(crate) publication_drained: bool,
    pub(crate) plan_document: Option<(String, u64, String)>,
    pub(crate) plan_record: Option<crate::session::planning::PlanRecord>,
}

/// Return either a retained result or an exclusive new mutation reservation.
pub(crate) enum MutationAdmission {
    Applied(Box<CommittedMutation>),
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
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        ledger.receipts.remove(&self.id);
        self.complete = true;
        Ok(())
    }

    /// Retain an applied mutation's exact output until the editor publication is acknowledged.
    pub(crate) fn record_output(mut self, output: CommittedMutation) -> Result<(), ProviderError> {
        let mut ledger = self
            .cell
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        if let Some(document) = &output.plan_document {
            ledger.document = Some(document.clone());
        }
        ledger
            .receipts
            .insert(self.id, MutationState::Applied(Box::new(output)));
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
    /// Retrieve a committed result before validating mutable document evidence.
    pub(crate) fn committed_mutation(
        &self,
        id: TurnMutationId,
    ) -> Result<Option<Box<CommittedMutation>>, ProviderError> {
        let ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        match ledger.receipts.get(&id) {
            Some(MutationState::Applied(output)) => Ok(Some(output.clone())),
            Some(MutationState::Applying | MutationState::Ambiguous) => Err(protocol(
                "host effect application is incomplete or ambiguous",
            )),
            None => Ok(None),
        }
    }
    /// Check whether a failed effect left its commit result uncertain.
    pub(crate) fn mutation_is_uncertain(&self, id: TurnMutationId) -> Result<bool, ProviderError> {
        let ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        Ok(matches!(
            ledger.receipts.get(&id),
            Some(MutationState::Ambiguous)
        ))
    }

    /// Reconcile a terminal effect only after its transactional receipt has been read.
    /// `None` proves the domain transaction did not commit; output proves that it did.
    pub(crate) fn reconcile_mutation(
        &self,
        id: TurnMutationId,
        output: Option<CommittedMutation>,
    ) -> Result<(), ProviderError> {
        let mut ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        if matches!(ledger.receipts.get(&id), Some(MutationState::Applied(_))) {
            return Ok(());
        }
        if let Some(output) = output {
            ledger
                .receipts
                .insert(id, MutationState::Applied(Box::new(output)));
        } else if matches!(ledger.receipts.get(&id), Some(MutationState::Ambiguous)) {
            ledger.receipts.remove(&id);
        }
        Ok(())
    }

    /// Reserve a mutation or get its previously committed result.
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
        let mut ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        match ledger.receipts.get(&id) {
            Some(MutationState::Applied(output)) => {
                return Ok(MutationAdmission::Applied(output.clone()));
            }
            Some(MutationState::Applying | MutationState::Ambiguous) => {
                return Err(protocol(
                    "host effect application is incomplete or ambiguous",
                ));
            }
            None => {}
        }
        if let (
            Some((plan, version, digest)),
            Some((previous_plan, previous_version, previous_digest)),
        ) = (document, &ledger.document)
            && (previous_plan != plan || *previous_version != version || previous_digest != digest)
        {
            return Err(protocol(
                "plan document changed after a retained host effect",
            ));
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

    /// Record that an applied mutation's output was published successfully.
    pub(crate) fn acknowledge_mutation(
        &self,
        id: TurnMutationId,
    ) -> Result<(), ProviderError> {
        let mut ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        match ledger.receipts.get_mut(&id) {
            Some(MutationState::Applied(output)) => {
                output.publication_drained = true;
                Ok(())
            }
            _ => Err(protocol("turn mutation has no retained output")),
        }
    }

    /// Report only a mutation whose ordered presentation was acknowledged.
    pub(crate) fn mutation_published(&self, id: TurnMutationId) -> Result<bool, ProviderError> {
        let ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        Ok(match ledger.receipts.get(&id) {
            Some(MutationState::Applied(output)) => output.publication_drained,
            Some(MutationState::Applying | MutationState::Ambiguous) | None => false,
        })
    }

    /// Reject final settlement while a mutation or its publication remains unresolved.
    pub(crate) fn validate_mutations(&self) -> Result<(), ProviderError> {
        let ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        if !ledger.sealed
            || ledger.receipts.values().any(|state| match state {
                MutationState::Applying | MutationState::Ambiguous => true,
                MutationState::Applied(output) => !output.publication_drained,
            })
        {
            return Err(protocol(
                "host effect mutation or publication is not settled",
            ));
        }
        Ok(())
    }

    /// Seal the exact applicable effect identities after their host mutations have succeeded.
    pub(crate) fn seal_mutations(&self, expected: &[TurnMutationId]) -> Result<(), ProviderError> {
        let mut ledger = self
            .mutations
            .lock()
            .map_err(|_| protocol("turn mutation record unavailable"))?;
        if expected
            .iter()
            .any(|id| !matches!(ledger.receipts.get(id), Some(MutationState::Applied(_))))
            || ledger.receipts.values().any(|state| {
                matches!(
                    state,
                    MutationState::Applying | MutationState::Ambiguous
                )
            })
        {
            return Err(protocol(
                "applicable host effects have not been fully applied",
            ));
        }
        ledger.sealed = true;
        Ok(())
    }

    /// Retain the latest cumulative batch provenance for host application.
    pub(crate) fn set_batches(
        &self,
        batches: Vec<TurnUpdate>,
    ) -> Result<(), ProviderError> {
        let mut current = self
            .batches
            .lock()
            .map_err(|_| protocol("settlement batch ledger poisoned"))?;
        if current
            .iter()
            .map(|batch| batch.revision)
            .ne(batches.iter().map(|batch| batch.revision))
        {
            self.mutations
                .lock()
                .map_err(|_| protocol("turn mutation record unavailable"))?
                .sealed = false;
        }
        *current = batches;
        Ok(())
    }

    /// Merge completed tool work while retaining the interrupted turn's thread metadata.
    pub(crate) fn interrupted_report(&self, mut report: TurnReport) -> Result<TurnReport, ProviderError> {
        let native = std::mem::take(&mut report.native);
        for batch in self.batches()? {
            report.merge(batch.into_report());
        }
        report.merge_native(native);
        Ok(report)
    }

    /// Share the reports recorded before the provider turn settled.
    pub(crate) fn batches(
        &self,
    ) -> Result<Vec<TurnUpdate>, ProviderError> {
        Ok(self
            .batches
            .lock()
            .map_err(|_| protocol("settlement batch ledger poisoned"))?
            .clone())
    }

    /// Check whether no settlement token remains retained or checked out.
    pub(crate) fn is_empty(&self) -> Result<bool, ProviderError> {
        let state = self
            .state
            .lock()
            .map_err(|_| protocol("settlement cell poisoned"))?;
        Ok(matches!(*state, SettlementCellState::Empty))
    }

    /// Exclusively borrow the current ticket, including across an awaited operation.
    pub(crate) fn checkout(self: &Arc<Self>) -> Result<SettlementCheckout, ProviderError> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| protocol("settlement cell poisoned"))?;
        let ticket = match std::mem::replace(&mut *state, SettlementCellState::CheckedOut) {
            SettlementCellState::Empty => None,
            SettlementCellState::Available(ticket) => Some(ticket),
            SettlementCellState::CheckedOut => {
                return Err(protocol("settlement ticket is already checked out"));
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
