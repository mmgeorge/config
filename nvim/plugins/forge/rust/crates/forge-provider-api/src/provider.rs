//! Provider-neutral operations implemented by native provider owners.

use async_trait::async_trait;

use crate::{
    capability::{ProviderFeature, UnsupportedCapability},
    catalog::{InstructionSource, McpDefinition, McpQuery, QueryContext, SkillDefinition},
    terminal::{TerminalId, TerminalInventory},
    *,
};

/// Private operation identities owned only by one temporary text generation job.
#[derive(Default)]
pub struct TemporaryGenerationOperations {
    pub open: Option<OperationId>,
    pub models: Option<OperationId>,
    pub submit: Option<OperationId>,
    pub close: Option<OperationId>,
    pub binding: Option<BindingId>,
}

impl TemporaryGenerationOperations {
    /// Release each private record after its worker and interruption cleanup join.
    pub async fn release(
        &self,
        open: &retained_operation::Store<SessionRequestIdentity, OpenedSession>,
        models: &retained_operation::Store<QueryContext, Vec<ProviderModel>>,
        submit: &retained_operation::Store<(BindingId, PromptRequestIdentity), InputAcceptance>,
        close: &retained_operation::Store<BindingId, ()>,
    ) -> Result<(), ProviderError> {
        let outcomes = tokio::join!(
            open.release_utility_operation(self.open.as_ref()),
            models.release_utility_operation(self.models.as_ref()),
            submit.release_utility_operation(self.submit.as_ref()),
            close.release_utility_operation(self.close.as_ref()),
        );
        let mut failures = [outcomes.0, outcomes.1, outcomes.2, outcomes.3]
            .into_iter()
            .filter_map(Result::err);
        let Some(primary) = failures.next() else {
            return Ok(());
        };
        let secondary: Vec<_> = failures.collect();
        if secondary.is_empty() {
            Err(primary)
        } else {
            Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary,
            })
        }
    }
}

/// Own native resources behind exactly scoped provider-neutral operations.
///
/// Harness issues one immutable [`OperationContext`] per retained operation and reuses
/// its clone when observing that operation again. Validate the complete context and typed
/// request before effects. Replay recorded outcomes before checking expiry, reject changed
/// tuples, and never resolve unknown or stale identities to current work. These in-process
/// records do not promise automatic mutation recovery after a crash.
///
/// A dropped awaiter or cancellation source does not cancel work. An explicit cancellation
/// request or deadline can end observation while native work and cleanup remain owned.
/// Preserve the actual phase and effect disposition; timeout never proves non-consumption.
/// Later exact observation may obtain authoritative evidence which supersedes provisional
/// uncertainty. Every returned error path owns its required revocation and cleanup; a native
/// future returning cancellation may complete before an observation interruption hook runs.
/// Open transfers its sole stream once; a second completed transfer reports
/// [`ProviderFailureKind::OperationResultTaken`] without allocating another binding.
///
/// An operation future establishes its documented completion boundary. Stream observations
/// establish execution history; native settlement additionally proves foreground collection.
/// Publish required observations before resolving watermark-bearing results. The owner must
/// consume through each returned watermark; early stream closure is observation failure.
/// Native settlement does not await Harness-owned exchange jobs. Background terminals have
/// separate binding ownership until explicit termination or full close.
///
/// Fresh open, submit, cancel, automatic settlement, close, and shutdown are core
/// obligations. Optional operations or modes may reject as unsupported before mutation.
/// Resume, temporary text, configuration changes, fork, compact, steering, and retraction
/// require their full advertised contracts. Exact no-op configuration may succeed without
/// claiming unsupported changes. Catalog reads never become configuration writes.
#[async_trait]
pub trait Provider: Send + Sync + 'static {
    /// Report whether this instance can still admit new independent bindings.
    /// Shared adapters must fence this flag when their instance generation is lost.
    /// This is a local observation and must never wait on native I/O.
    fn instance_healthy(&self) -> bool {
        true
    }

    /// Read the registration baseline or one exact binding's negotiated capabilities.
    ///
    /// Never start a process or probe the provider here. A stale binding must fail even
    /// if the same conversation has since opened on a different binding.
    async fn capabilities(
        &self,
        _binding: Option<&BindingId>,
    ) -> Result<CapabilityManifest, ProviderError> {
        Err(ProviderFailure::new(ProviderOperation::Inspect, ProviderFailureKind::Rejected).into())
    }

    /// Select how the adapter receives verified images. Negotiated capability checks
    /// still run at native dispatch.
    fn image_attachment_delivery(&self) -> crate::input::ImageAttachmentDelivery {
        crate::input::ImageAttachmentDelivery::SourcePath
    }

    /// Select how the adapter receives images from earlier undelivered input.
    fn recovered_image_attachment_delivery(&self) -> crate::input::ImageAttachmentDelivery {
        self.image_attachment_delivery()
    }

    /// Open fresh or resumed history together with a fresh binding, negotiated support, and its sole reader.
    /// Create the reader before returning and retain cleanup across dropped awaits. The caller
    /// installs stream consumption before submission. Resume and temporary modes may be unsupported;
    /// reject them before allocation or dispatch. Close releases temporary bindings; native history
    /// deletion is required only when the provider supports ephemeral history.
    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError>;

    /// Request a native thread name without waiting for the provider.
    ///
    /// Adapters may ignore the request or defer it until the thread is ready.
    /// Keep only the latest pending name for this binding. An empty name
    /// withdraws a pending rename. Delivery and timing are best effort.
    fn thread_rename(&self, _binding: &BindingId, _name: &str) {}

    /// Apply complete defaults to the exact settled binding without interrupting execution.
    /// Preserve binding identity, its stream, and surviving resource ownership. Success contains
    /// the confirmed configuration, matching capabilities, and observation watermark. Reject busy
    /// or unsupported changes before writes; uncertain partial replacement invalidates the binding.
    /// Invocation overrides remain local to their invocation and do not replace these defaults.
    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError>;

    /// Create separate durable target history from the latest native history or a checkpoint.
    /// Leave the source unchanged, including any active execution, and do not
    /// open the target's live binding. Retain disposition under the context ID. An ambiguous target
    /// creation does not authorize a fresh fork; unsupported sources reject before target creation.
    async fn thread_fork(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadFork)?;
        let feature = match request.source {
            ForkSource::Binding(_) => ProviderFeature::LiveFork,
            ForkSource::BindingCheckpoint { .. } | ForkSource::Checkpoint { .. } => {
                ProviderFeature::NativeFork
            }
        };
        Err(UnsupportedCapability(feature).into())
    }

    /// Copy native history once and optionally transfer the resulting configured binding.
    ///
    /// History-only adapters release any native target writer before returning. Live
    /// adoption requires the complete target policy, independently scoped callbacks
    /// and cleanup under the retained operation. A live result transfers its reader
    /// once, and an ambiguous failure never authorizes a second native copy.
    async fn thread_fork_open(
        &self,
        context: OperationContext,
        request: ForkOpenRequest,
    ) -> Result<ForkOutcome, ProviderError> {
        let request = request.history_request()?;
        self.thread_fork(context, request)
            .await
            .map(ForkOutcome::History)
    }

    /// Prove that a checkpoint belongs to the exact binding and native history given by the caller.
    /// Return false when this adapter cannot establish membership. This read leaves history intact.
    async fn thread_contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &ProviderSessionId,
        checkpoint: &CheckpointId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::Inspect)?;
        let _ = (binding, history, checkpoint);
        Ok(false)
    }

    /// Compact settled history and return correlated completion evidence and its event watermark.
    /// Require SessionOperation scope with the same ID as the context; reject a mismatched scope,
    /// active execution, or unsupported compaction before effects. An RPC acknowledgement alone
    /// does not establish completion. Retain uncertain disposition so retry cannot compact twice.
    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadCompact)?;
        let _ = (binding, request);
        Err(UnsupportedCapability(ProviderFeature::NativeCompact).into())
    }

    /// Discard settled native history after the requested checkpoint on an idle binding.
    /// Reject active execution and an unknown checkpoint before mutation. Verify the resulting
    /// history ends at the checkpoint; after a possible mutation that cannot be verified, report an
    /// uncertain failure so the host repeats the same idempotent request instead of assuming success.
    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadRewind)?;
        let _ = (binding, request);
        Err(UnsupportedCapability(ProviderFeature::NativeConversationRewind).into())
    }

    /// Revoke admission and callback authority before transport waits, then collect the entire binding.
    /// Collect foreground workers, callbacks, readers, profiles, and owned terminals while retaining
    /// durable history. Success also deletes temporary history. Preserve the first failure and all
    /// unfinished ownership for later collection; failure never restores admission or touches a
    /// replacement generation. No caller fence, cancel, or cleanup preamble is required.
    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError>;

    /// End the binding's native process or connection at once, after a bounded close failed.
    ///
    /// The host calls this only for a binding it is abandoning: after `thread_close` retries
    /// failed or a cancellation never settled. It must not await native settlement, transcript
    /// flushing, or any reply from the native side. Success guarantees that nothing the binding
    /// owned can deliver output to the host or run a tool on its behalf, so a replacement binding
    /// can resume the same native conversation without two live writers. Each adapter documents
    /// whether it reaches that by ending a process the binding owns alone or, where a native
    /// process serves several bindings, by severing only this binding's session from it. Durable
    /// native history is retained; work the native side was doing has an unknown outcome. Success
    /// can leave cleanup that needs no native side, such as a private profile that could not be
    /// removed yet, retained for a later collection. Removes the binding's native side, so a
    /// later close of it has no native effects: it retries that retained cleanup and reports its
    /// failure, and succeeds once nothing remains.
    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        let _ = binding;
        Err(UnsupportedCapability(ProviderFeature::ForcedTermination).into())
    }

    /// End any provisional process owned by an open cancelled before it returned a binding.
    ///
    /// Return true only after the exact cancelled open has joined and all its resources ended.
    /// Adapters can leave collection to their existing opening operation.
    async fn thread_terminate_opening(
        &self,
        context: OperationContext,
        _thread: &ThreadId,
        _opening: &crate::OperationId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        Ok(false)
    }

    /// Interrupt the exact invocation and await its retained native foreground settlement.
    /// Leave the binding reusable only after successful collection, preserving independent background
    /// terminals. A completed target keeps its true terminal outcome; repeats observe that same
    /// invocation and cannot stop a successor. A stop acknowledgement alone is insufficient, and
    /// failed collection retains ownership for close rather than fabricating successful settlement.
    /// Serialize with queued input preparation, including cancellation before its first poll.
    /// WrongInvocation proves no matching preparation can still install native work: retain exact
    /// scope prevention and join its registration handoff before reporting absence. This never
    /// authorizes stopping another scope or treating unknown input delivery as not consumed.
    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError>;

    /// Admit journaled input into an idle execution slot with exact attempt and invocation authority.
    /// Install cancellation and collection ownership plus immutable configuration before dispatch;
    /// confirm transport handoff independently from acceptance, which may arrive only at turn end.
    /// Persist required receipts before acknowledging acceptance. Success proves delivery, not
    /// execution completion. Never steer, queue behind active work, or cancel another invocation.
    /// Admission/Preparation with Unchanged disposition is positive non-consumption evidence.
    /// After possible dispatch, preserve uncertainty unless native rejection proves non-consumption;
    /// represent that proven rejection as PreparationFailed with its original typed cause.
    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError>;

    /// Deliver new input only to the identified active invocation.
    /// Preserve journaled receipts and explicitly unjournaled contextual notifications. Success
    /// identifies the delivered class; positive NotConsumed evidence and uncertain delivery remain
    /// distinct errors. A late request never becomes a new prompt or targets a successor. Unsupported
    /// steering rejects before sending or changing provider history.
    /// A completed target rejected before delivery is not uncertain delivery. Preserve its
    /// Admission/Unchanged cause, or use PreparationFailed for a positively rejected native send;
    /// malformed acknowledgement after dispatch remains Observation/Uncertain.
    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnSteer)?;
        let _ = (binding, request);
        Err(UnsupportedCapability(ProviderFeature::NativeSteer).into())
    }

    /// Retract only the authorized cancelled submission at its checked settled history boundary.
    /// Require exact invocation, logical input, attempt, boundary, and host eligibility authorization.
    /// Never remove a newer history item or claim to undo filesystem/tool effects. Replay the same
    /// context's recorded outcome; after a possible mutation retain uncertainty and block unsafe reuse
    /// until disposition is established. Only proven retraction or non-consumption permits draft restoration.
    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        context.check_admission(ProviderOperation::InputRetract)?;
        let _ = (binding, request);
        Err(UnsupportedCapability(ProviderFeature::NativeTurnRollback).into())
    }

    /// Close provider admission and collect every binding, pending open, utility operation, and shared runtime.
    /// Use the same binding-close semantics, including temporary-history removal and independent
    /// phase attempts. Success requires actual native/resource collection, not merely joined wrapper
    /// futures. Retain failures and unfinished ownership when interruption or cleanup cannot complete.
    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError>;

    /// Join temporary operation workers and release their exact replay records.
    ///
    /// The utility owner calls this once after its final observation. No caller may
    /// replay these private identities afterward. Native cleanup remains adapter-owned.
    async fn release_temporary_generation(
        &self,
        _operations: TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        Ok(())
    }

    /// Read normalized opaque model choices for workspace discovery or the exact existing binding.
    /// Do not write configuration or implicitly open/restart a binding. Unsupported discovery
    /// rejects explicitly; an empty successful catalog means the provider reported no choices.
    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        context.check_admission(ProviderOperation::ModelList)?;
        let _ = query;
        Err(UnsupportedCapability(ProviderFeature::ModelSelection).into())
    }

    /// Read account and native session usage through an exact open binding.
    ///
    /// Return an empty observation when the provider exposes no reading. A read
    /// can run during a turn and may not open or reconfigure a conversation.
    async fn usage_read(
        &self,
        context: OperationContext,
        _binding: &BindingId,
    ) -> Result<Option<crate::usage::ProviderUsage>, ProviderError> {
        context.check_admission(ProviderOperation::UsageRead)?;
        Ok(None)
    }

    /// Read billing details through an open binding without opening a target conversation.
    async fn usage_breakdown(
        &self,
        context: OperationContext,
        _binding: &BindingId,
        _session: Option<&crate::ProviderSessionId>,
        _include_token_credits: bool,
    ) -> Result<Option<crate::usage::NativeUsageBreakdown>, ProviderError> {
        context.check_admission(ProviderOperation::UsageRead)?;
        Ok(None)
    }

    /// Return the provider's role catalog. None means the protocol cannot report
    /// definitions for this target. An empty list is an authoritative answer.
    async fn agent_definition_list(
        &self,
        context: OperationContext,
        _query: QueryContext,
    ) -> Result<Option<Vec<crate::catalog::AgentDefinition>>, ProviderError> {
        context.check_admission(ProviderOperation::Inspect)?;
        Ok(None)
    }

    /// Read normalized native skill definitions and availability for the explicit query target.
    /// Keep enablement writes exclusively in thread_configure; reading cannot mutate an active
    /// binding. Unsupported discovery rejects rather than claiming an empty successful catalog.
    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<SkillDefinition>, ProviderError> {
        context.check_admission(ProviderOperation::SkillList)?;
        let _ = query;
        Err(UnsupportedCapability(ProviderFeature::SkillCatalog).into())
    }

    /// Read discovered instruction paths for an exact binding without changing selection.
    async fn instruction_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        context.check_admission(ProviderOperation::Inspect)?;
        let _ = binding;
        Err(ProviderError::failure(
            ProviderOperation::Inspect,
            ProviderFailureKind::Rejected,
        ))
    }

    /// Inspect context accounting for the exact binding when the adapter supports it.
    async fn context_breakdown(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<crate::context::ContextBreakdown>, ProviderError> {
        let _ = binding;
        context.check_admission(ProviderOperation::Inspect)?;
        Ok(None)
    }

    /// Read definitions, current readiness, or one server's tool details on the explicit target.
    /// Status reads may await a native status reply but never request tool inventories.
    /// Discovery cannot open or reconfigure a binding.
    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<McpDefinition>, ProviderError> {
        context.check_admission(ProviderOperation::McpList)?;
        let _ = query;
        Err(UnsupportedCapability(ProviderFeature::McpCatalog).into())
    }

    /// Read ordered todos from an existing binding without starting a session.
    async fn get_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<crate::Todo>, ProviderError> {
        context.check_admission(ProviderOperation::GetTodos)?;
        let _ = binding;
        Err(UnsupportedCapability(ProviderFeature::Todos).into())
    }

    /// Read shells owned by the exact binding independently of foreground execution.
    /// Normal settlement and cancellation leave surviving terminals listable. A missing binding
    /// rejects instead of implicitly opening or restarting a session; unsupported inventory is explicit.
    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<TerminalInventory, ProviderError> {
        context.check_admission(ProviderOperation::TerminalList)?;
        let _ = binding;
        Err(UnsupportedCapability(ProviderFeature::BackgroundTerminals).into())
    }

    /// Stop the typed terminal belonging to the exact binding without cancelling unrelated work.
    /// Reject stale or unsupported identities before native effects. A terminal identity from a
    /// retired generation cannot target a shell in a replacement binding.
    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &TerminalId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::TerminalTerminate)?;
        let _ = (binding, terminal);
        Err(UnsupportedCapability(ProviderFeature::BackgroundTermination).into())
    }
}

/// Carry correlated compaction scope; the enclosing OperationContext owns its sole operation ID.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct CompactionRequest {
    /// Scope correlated observations to the matching operation context identity.
    pub scope: EventScope,
}

impl CompactionRequest {
    /// Validate the sole compaction identity before binding lookup, observation handoff, or native mutation.
    /// Binding and invocation scopes cannot identify a compaction operation. This check does
    /// not admit the operation or replace adapter validation of binding ownership and settlement.
    pub fn validate_context(&self, context: &OperationContext) -> Result<(), ProviderError> {
        match &self.scope {
            EventScope::SessionOperation { operation_id, .. } if operation_id == context.id() => {
                Ok(())
            }
            EventScope::SessionOperation { .. }
            | EventScope::Binding { .. }
            | EventScope::Invocation { .. } => Err(ProviderFailure::new(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::OperationConflict,
            )
            .into()),
        }
    }
}
