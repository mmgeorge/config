//! Ordered progress and binding metadata for one native event stream.

use std::sync::{Arc, Mutex};

use crate::ownership::OwnershipRegistry;
use forge_provider_api::{
    CapabilityManifest, EventSequence, ExecutionError, OperationId, ProviderError, ProviderEvent,
    ProviderSessionId,
};
use forge_thread_identity::ThreadIdentity;

/// Track the relay and owner positions of one binding generation.
#[derive(Default)]
pub struct ObservationState {
    consumed: EventSequence,
    /// Highest native position handed to the owner channel; it advances only together with the
    /// send, so a relay failure between validation and forwarding cannot publish a position
    /// that no consumer will ever see.
    published: EventSequence,
    forwarded: EventSequence,
    /// End of a discarded child-event range and the last published position before it.
    discarded_children: std::collections::BTreeMap<EventSequence, EventSequence>,
    /// Highest native position the owner refused without consuming, such as an event that
    /// arrived after its execution was fenced. A refused position applies no metadata and ends
    /// every watermark wait through it as abandoned rather than leaving it unsatisfiable.
    rejected: EventSequence,
    closed: bool,
    capabilities: Option<CapabilityManifest>,
    identity: Option<ProviderSessionId>,
    last_configuration: Option<OperationId>,
    pending: std::collections::BTreeMap<EventSequence, BindingMetadata>,
    ownership: Option<Arc<Mutex<OwnershipRegistry>>>,
}

pub enum BindingMetadata {
    Capabilities(CapabilityManifest),
    Identity(ProviderSessionId),
}

/// Distinguish owner consumption through a watermark from an owner that will never reach it.
#[derive(Debug, PartialEq, Eq)]
pub enum WatermarkProgress {
    Consumed,
    Abandoned,
}

/// Retain only binding metadata until its source observation is durably consumed.
pub fn binding_metadata(event: &ProviderEvent, owner: &ThreadIdentity) -> Option<BindingMetadata> {
    match event {
        ProviderEvent::Provider { event } => match event {
            forge_provider_api::ProviderConnectionEvent::CapabilitiesChanged(capabilities) => {
                Some(BindingMetadata::Capabilities(capabilities.clone()))
            }
            forge_provider_api::ProviderConnectionEvent::Warning(_)
            | forge_provider_api::ProviderConnectionEvent::Unavailable(_) => None,
        },
        ProviderEvent::Thread { thread_id, event } => match event {
            forge_provider_api::ThreadEvent::IdentityResolved(identity) => (thread_id
                == &owner.thread_id())
                .then(|| BindingMetadata::Identity(identity.clone())),
            forge_provider_api::ThreadEvent::Error { .. }
            | forge_provider_api::ThreadEvent::ContextUsage(_)
            | forge_provider_api::ThreadEvent::TerminalsUpdated(_)
            | forge_provider_api::ThreadEvent::CompactionUpdated { .. } => None,
        },
        ProviderEvent::Turn { .. } | ProviderEvent::Item { .. } | ProviderEvent::Agent { .. } => {
            None
        }
    }
}

impl ObservationState {
    /// Attach open-time metadata and the native generation's ownership registry.
    pub fn initialize(
        &mut self,
        capabilities: CapabilityManifest,
        identity: Option<ProviderSessionId>,
        ownership: Arc<Mutex<OwnershipRegistry>>,
    ) {
        self.capabilities = Some(capabilities);
        self.identity = identity;
        self.ownership = Some(ownership);
    }

    pub fn ownership(&self) -> Option<&Arc<Mutex<OwnershipRegistry>>> {
        self.ownership.as_ref()
    }

    pub fn capabilities(&self) -> Option<&CapabilityManifest> {
        self.capabilities.as_ref()
    }

    pub fn identity(&self) -> Option<&ProviderSessionId> {
        self.identity.as_ref()
    }

    pub fn is_closed(&self) -> bool {
        self.closed
    }

    pub fn close(&mut self) {
        self.closed = true;
        self.clear_configuration();
    }

    pub fn begin_configuration(&mut self, operation: OperationId) {
        self.last_configuration = Some(operation);
    }

    pub fn clear_configuration(&mut self) {
        self.last_configuration = None;
    }

    pub fn configuration_consumed(
        &self,
        operation: &OperationId,
        watermark: EventSequence,
    ) -> bool {
        self.last_configuration.as_ref() == Some(operation) && self.consumed >= watermark
    }

    /// A late configuration reply must preserve a newer stream revision.
    pub fn update_capabilities(&mut self, capabilities: CapabilityManifest) {
        if self
            .capabilities
            .as_ref()
            .is_none_or(|current| current.effective_revision <= capabilities.effective_revision)
        {
            self.capabilities = Some(capabilities);
        }
    }

    pub fn published(&self) -> EventSequence {
        self.published
    }

    pub fn forwarded(&self) -> EventSequence {
        self.forwarded
    }

    /// Retain metadata immediately before handing the event to its owner.
    pub fn publish(&mut self, sequence: EventSequence, metadata: Option<BindingMetadata>) {
        self.published = sequence;
        if let Some(metadata) = metadata {
            self.pending.insert(sequence, metadata);
        }
    }

    /// Advance the stop boundary only after the owner channel accepted the event.
    pub fn mark_forwarded(&mut self, sequence: EventSequence) {
        self.forwarded = sequence;
    }

    /// A watermark inside a discarded range depends on the preceding owner event.
    pub fn discard_child(&mut self, sequence: EventSequence) {
        let predecessor = self.published;
        if self
            .discarded_children
            .last_key_value()
            .is_some_and(|(_, previous)| *previous == predecessor)
        {
            self.discarded_children.pop_last();
        }
        self.discarded_children.insert(sequence, predecessor);
        self.forwarded = sequence;
    }

    /// Apply metadata in stream order and report whether progress changed.
    pub fn consume(&mut self, sequence: EventSequence) -> Result<bool, ProviderError> {
        if sequence > self.published {
            return Err(ProviderError::Execution(ExecutionError::new(
                forge_provider_api::ExecutionErrorKind::UnpublishedEvent,
            )));
        }
        if sequence <= self.consumed {
            return Ok(false);
        }
        while self
            .pending
            .first_key_value()
            .is_some_and(|(position, _)| *position <= sequence)
        {
            let (_, event) = self
                .pending
                .pop_first()
                .expect("the checked pending prefix contains an event");
            match event {
                BindingMetadata::Capabilities(capabilities) => {
                    self.update_capabilities(capabilities);
                }
                BindingMetadata::Identity(identity) => self.identity = Some(identity),
            }
        }
        self.consumed = sequence;
        while self
            .discarded_children
            .first_key_value()
            .is_some_and(|(end, _)| *end <= sequence)
        {
            self.discarded_children.pop_first();
        }
        Ok(true)
    }

    /// Refused events cannot update binding metadata. Wake waiters on new refusals.
    pub fn reject(&mut self, sequence: EventSequence) -> Result<bool, ProviderError> {
        if sequence > self.published {
            return Err(ProviderError::Execution(ExecutionError::new(
                forge_provider_api::ExecutionErrorKind::UnpublishedEvent,
            )));
        }
        if sequence <= self.consumed || sequence <= self.rejected {
            return Ok(false);
        }
        self.pending.remove(&sequence);
        self.rejected = sequence;
        Ok(true)
    }

    /// Return pending while the owner can still consume the requested prefix.
    pub fn watermark_progress(
        &self,
        watermark: EventSequence,
    ) -> Result<Option<WatermarkProgress>, ProviderError> {
        let discarded = self
            .discarded_children
            .range(watermark..)
            .next()
            .filter(|(_, predecessor)| watermark > **predecessor);
        let required = discarded.map_or(watermark, |(_, predecessor)| *predecessor);
        if self.consumed >= required {
            return Ok(Some(WatermarkProgress::Consumed));
        }
        if self.closed && self.published < required {
            return Err(ProviderError::Execution(ExecutionError::EventStreamClosed));
        }
        if self.rejected >= required {
            return Ok(Some(WatermarkProgress::Abandoned));
        }
        Ok(None)
    }
}
