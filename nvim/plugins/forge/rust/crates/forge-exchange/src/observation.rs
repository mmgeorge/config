use crate::error::{Result, ensure};
use forge_provider_api::{InvocationScope, ItemEvent, TurnAddress};

use super::{
    Exchange, ExchangeInput, MessageUpdate, NativeInputHistoryEdit, TerminalTurn,
    ToolLifecycleUpdate, ToolMetadataUpdate, ToolOutputAppend, ToolOutputReplacement,
    UsageMutation, record::MessageAddress,
};
use crate::turn::{ToolAddress, TurnMetadataEdit};
use forge_thread_identity::ScopeOwner;

/// One accepted exchange operation, ready for projection after its storage boundary.
#[derive(Debug)]
pub enum ExchangeChange {
    Unchanged,
    Context(super::metrics::context::ContextChange),
    Compaction {
        position: usize,
        context: Option<super::metrics::context::ContextChange>,
    },
    Started {
        resumed_steering: bool,
    },
    Metadata(TurnMetadataEdit),
    Usage(UsageMutation),
    Terminal(Box<TerminalTurn>),
    Read {
        turn: TurnAddress,
        source_start: usize,
    },
    AgentInteraction {
        source_start: usize,
    },
    Message(MessageChange),
    Tool(ToolEdit),
}

/// The one projection that accounts for all fields changed by a tool observation.
#[derive(Debug)]
pub enum ToolEdit {
    Lifecycle(ToolLifecycleUpdate),
    Metadata(ToolMetadataUpdate),
    Append(ToolOutputAppend),
    Replace(ToolOutputReplacement),
}

/// A message and any input placement committed with it.
#[derive(Debug)]
pub struct MessageChange {
    pub update: MessageUpdate,
    pub input: Option<Box<NativeInputChange>>,
}

/// Placement evidence and the first acknowledgement of consumption, when available.
#[derive(Debug)]
pub struct NativeInputChange {
    pub edit: NativeInputHistoryEdit,
    pub consumed: Option<ExchangeInput>,
}

/// A synchronous edit restricted to one invocation of this exchange.
pub struct ExchangeEdit<'a> {
    record: &'a mut Exchange,
    scope: &'a InvocationScope,
}

impl<'a> ExchangeEdit<'a> {
    /// Bind an invocation to its original owner, including an admitted late turn.
    pub(super) fn new(record: &'a mut Exchange, scope: &'a InvocationScope) -> Result<Self> {
        ensure!(
            (record.id == scope.exchange_id.as_str() || record.has_invocation(scope))
                && record.session_id == scope.owner().session_id().as_str()
                && record.agent_id == scope.owner().agent_id().as_str(),
            "invocation belongs to another exchange"
        );
        Ok(Self { record, scope })
    }

    /// Save newly admitted instruction or skill reads from the original source boundary.
    pub fn apply_read<E: From<crate::error::ExchangeError>>(
        &mut self,
        address: &TurnAddress,
        evidence: crate::ReadEvidence<'_>,
        now_ms: i64,
        save: impl FnOnce(&Exchange, usize) -> Result<bool, E>,
    ) -> Result<ExchangeChange, E> {
        self.validate(address)?;
        super::turn_edit::apply_read(self.record, address, evidence, now_ms, save)
    }

    /// Append a child interaction to its running turn for display and settlement.
    pub fn apply_agent_interaction(
        &mut self,
        address: &TurnAddress,
        target_id: &forge_provider_api::AgentId,
        interaction: &forge_provider_api::agent::AgentInteraction,
        now_ms: i64,
    ) -> Result<ExchangeChange> {
        self.validate(address)?;
        ensure!(
            interaction.thread_id == address.thread_id && interaction.turn_id == address.turn_id,
            "agent interaction belongs to another turn"
        );
        let Some(turn) = self.record.turn_by_address(address) else {
            return Ok(ExchangeChange::Unchanged);
        };
        if turn.state() != crate::turn::TurnState::Running {
            return Ok(ExchangeChange::Unchanged);
        }
        let source_start = self.record.source_node_count();
        let turn_id = turn.id().to_owned();
        self.record
            .append_content_node(super::ExchangeNode::AgentInteraction {
                id: uuid::Uuid::new_v4().to_string(),
                turn_id,
                target_id: target_id.clone(),
                interaction: interaction.clone(),
                observed_at_ms: now_ms,
            });
        Ok(ExchangeChange::AgentInteraction { source_start })
    }

    /// Commit a resolved model or diagnostic change before runtime publication.
    pub fn apply_metadata<E: From<crate::error::ExchangeError>>(
        &mut self,
        address: &TurnAddress,
        event: &forge_provider_api::TurnEvent,
        now_ms: i64,
        save: impl FnOnce(&Exchange, &TurnMetadataEdit) -> Result<(), E>,
    ) -> Result<ExchangeChange, E> {
        self.validate(address)?;
        super::turn_edit::apply_metadata(self.record, address, event, now_ms, save)
    }

    /// Account for the accepted revision only once.
    pub fn apply_usage(
        &mut self,
        address: &TurnAddress,
        report: &forge_provider_api::TurnUsageReport,
        now_ms: i64,
    ) -> Result<ExchangeChange> {
        self.validate(address)?;
        super::turn_edit::apply_usage(self.record, address, report, now_ms)
    }

    /// Commit terminal evidence and install steering returned by the writer.
    pub fn apply_terminal<E: From<crate::error::ExchangeError>>(
        &mut self,
        address: &TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
        policy: super::TerminalCompactionPolicy,
        save: impl FnOnce(&Exchange, &TerminalTurn) -> Result<Option<Vec<super::PreparedInput>>, E>,
    ) -> Result<ExchangeChange, E> {
        self.validate(address)?;
        super::turn_edit::apply_terminal(self.record, address, completed, now_ms, policy, save)
    }

    /// Account for accepted model activity only after the writer succeeds.
    pub fn record_model_activity(
        &mut self,
        address: &TurnAddress,
        event: &forge_provider_api::ProviderEvent,
        at: std::time::Instant,
    ) -> Result<()> {
        self.validate(address)?;
        self.record.record_model_activity(address, event, at);
        Ok(())
    }

    /// Commit a message and any correlated input under the bound invocation.
    pub fn apply_message<E: From<crate::error::ExchangeError>>(
        &mut self,
        address: &MessageAddress,
        event: &ItemEvent,
        now_ms: i64,
        dependencies: crate::ResponseDependencies,
        save: impl FnOnce(&Exchange, &MessageChange) -> Result<(), E>,
    ) -> Result<ExchangeChange, E> {
        self.validate(address.turn())?;
        self.record
            .apply_message(address, event, now_ms, dependencies, save)
    }

    /// Commit one tool transition under the bound invocation.
    pub fn apply_tool<E: From<crate::error::ExchangeError>>(
        &mut self,
        call: &ToolAddress,
        event: &ItemEvent,
        now_ms: i64,
        save: impl FnOnce(&Exchange, &ToolEdit) -> Result<(), E>,
    ) -> Result<ExchangeChange, E> {
        self.validate(&call.turn)?;
        self.record.apply_tool(call, event, now_ms, save)
    }

    /// Admit one native start and undo the provisional turn on any write failure.
    pub fn apply_start<E: From<crate::error::ExchangeError>>(
        &mut self,
        address: &TurnAddress,
        start: &forge_provider_api::turn::TurnStarted,
        access_label: Option<&str>,
        save: impl FnOnce(&mut Exchange, &super::NativeTurnStart) -> Result<(bool, bool), E>,
    ) -> Result<ExchangeChange, E> {
        self.validate(address)?;
        if let Some(turn) = self.record.turn_by_address(address) {
            ensure!(
                turn.started_at_ms() == start.started_at_ms,
                "native start timestamp cannot change"
            );
            return Ok(ExchangeChange::Unchanged);
        }
        let edit = super::NativeTurnStart {
            address: address.clone(),
            observation: start.clone(),
            previous_cancellation_requested: self.record.cancellation_requested,
            previous_stop_unrecorded_provider_work: self.record.stop_unrecorded_provider_work,
        };
        self.record
            .start_turn(address.clone(), start.started_at_ms)?;
        self.record
            .turn
            .last_mut()
            .expect("admitted turn")
            .record_access_label(access_label);
        if self.record.collection.is_some() {
            self.record.cancellation_requested = edit.previous_cancellation_requested;
        }
        match save(self.record, &edit) {
            Ok((true, resumed_steering)) => Ok(ExchangeChange::Started { resumed_steering }),
            rejected => {
                self.record.restore_native_turn_start(&edit);
                rejected?;
                crate::error::bail!("native start lost its exchange owner")
            }
        }
    }

    /// Reject evidence addressed to another invocation before looking up its turn.
    fn validate(&self, address: &TurnAddress) -> Result<()> {
        ensure!(
            &address.scope == self.scope,
            "turn belongs to another invocation"
        );
        Ok(())
    }
}
