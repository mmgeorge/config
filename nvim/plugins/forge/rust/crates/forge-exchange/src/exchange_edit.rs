use crate::error::{Result, ensure};
use forge_provider_api::{InvocationScope, ItemEvent, TurnAddress};

use super::{Exchange, ExchangeNode, MessageChange, TerminalTurn};
use crate::turn::{ToolAddress, ToolLifecycle, TurnMetadataChange};
use forge_thread_identity::ThreadScope;

/// One accepted exchange operation, ready to display after its storage boundary.
#[derive(Debug)]
pub enum ExchangeChange {
    Unchanged,
    Started {
        resumed_steering: bool,
    },
    Metadata(TurnMetadataChange),
    Usage {
        totals_changed: bool,
    },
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

/// Describe the fields changed by a tool event.
#[derive(Debug)]
pub enum ToolEdit {
    /// Admission or execution state changed.
    Lifecycle(ToolLifecycleUpdate),
    /// Input changed without changing transcript rows.
    Input,
    /// Reported file changes changed.
    FileChanges(ToolAddress),
    /// Descriptor, title or outcome changed.
    Details(ToolAddress),
    /// New bytes were appended to the output.
    Append(ToolOutputAppend),
    /// The output was replaced.
    Replace(ToolAddress),
}

/// A change to the addressed tool's lifecycle.
#[derive(Debug)]
pub struct ToolLifecycleUpdate {
    /// The tool under its original turn.
    pub call: ToolAddress,
    /// The transition the exchange accepted.
    pub lifecycle: ToolLifecycle,
}

/// An output append for one addressed tool.
#[derive(Debug)]
pub struct ToolOutputAppend {
    /// The tool under its original turn.
    pub call: ToolAddress,
    /// Byte length before the append.
    pub offset: usize,
    /// Committed output through this append, shared with the exchange.
    pub(crate) output: crate::turn::ToolOutputText,
}

impl ToolOutputAppend {
    /// Borrow the committed stream at the end of this append.
    pub fn output(&self) -> &crate::turn::ToolOutputText {
        &self.output
    }

    /// Borrow the new UTF-8 bytes, rejecting an offset outside the committed tail.
    pub fn delta(&self) -> Option<&str> {
        self.output.tail_from(self.offset)
    }
}

/// A synchronous edit restricted to one invocation of this exchange.
pub struct ExchangeEdit<'a> {
    record: &'a mut Exchange,
    scope: &'a InvocationScope,
}

impl<'a> ExchangeEdit<'a> {
    /// Bind an invocation to the addressed exchange, including an admitted late turn.
    pub(super) fn new(record: &'a mut Exchange, scope: &'a InvocationScope) -> Result<Self> {
        ensure!(
            (record.id == scope.exchange_id.as_str() || record.has_invocation(scope))
                && record.session_id == scope.thread().session_id().as_str()
                && record.agent_id == scope.thread().agent_id().as_str(),
            "invocation belongs to another exchange"
        );
        Ok(Self { record, scope })
    }

    /// Append an instruction read to the addressed turn, once per source file.
    pub fn apply_instruction_read(
        &mut self,
        address: &TurnAddress,
        read: &forge_provider_api::InstructionRead,
        now_ms: i64,
    ) -> Result<ExchangeChange> {
        self.validate(address)?;
        let Some(turn) = self.record.turn_by_address(address) else {
            return Ok(ExchangeChange::Unchanged);
        };
        let source_start = self.record.source_node_count();
        ensure!(
            turn.completed().is_none(),
            "completed turn rejects instruction reads"
        );
        let node = ExchangeNode::instruction_read(turn.id(), read.clone());
        if !self.record.has_content_node(node.id()) {
            self.record.append_content_node(node);
        }
        if self.record.source_node_count() == source_start {
            return Ok(ExchangeChange::Unchanged);
        }
        self.record
            .metrics
            .record_elapsed(self.record.elapsed(now_ms));
        Ok(ExchangeChange::Read {
            turn: address.clone(),
            source_start,
        })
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
                received_at_ms: now_ms,
            });
        Ok(ExchangeChange::AgentInteraction { source_start })
    }

    /// Record a changed model confirmation or a new diagnostic for the addressed turn.
    pub fn apply_metadata(
        &mut self,
        address: &TurnAddress,
        event: &forge_provider_api::TurnEvent,
        now_ms: i64,
    ) -> Result<ExchangeChange> {
        self.validate(address)?;
        let Some(index) = self.record.turn_position(address) else {
            return Ok(ExchangeChange::Unchanged);
        };
        let Some(change) = self.record.turn[index].update_metadata(event)? else {
            return Ok(ExchangeChange::Unchanged);
        };
        self.record
            .metrics
            .record_elapsed(self.record.elapsed(now_ms));
        Ok(ExchangeChange::Metadata(change))
    }

    /// Account for the accepted revision only once.
    pub fn apply_usage(
        &mut self,
        address: &TurnAddress,
        report: &forge_provider_api::TurnUsageReport,
        now_ms: i64,
    ) -> Result<ExchangeChange> {
        self.validate(address)?;
        let before = (
            self.record.usage(),
            self.record.model_throughput_measurement(),
        );
        let elapsed_ms = self.record.elapsed(now_ms);
        if !self.record.apply_usage(address, report, elapsed_ms)? {
            return Ok(ExchangeChange::Unchanged);
        }
        Ok(ExchangeChange::Usage {
            totals_changed: before
                != (
                    self.record.usage(),
                    self.record.model_throughput_measurement(),
                ),
        })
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
        let Some(terminal) = self
            .record
            .prepare_terminal_turn_with_compactions(address, completed, now_ms, policy)?
        else {
            return Ok(ExchangeChange::Unchanged);
        };
        let Some(steering) = save(self.record, &terminal)? else {
            return Ok(ExchangeChange::Unchanged);
        };
        self.record.apply_terminal_turn(&terminal);
        for input in steering {
            self.record.apply_prepared_input(input);
        }
        Ok(ExchangeChange::Terminal(Box::new(terminal)))
    }

    /// Apply one message event and place the input it echoes.
    pub fn apply_message(
        &mut self,
        address: &TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &ItemEvent,
        now_ms: i64,
        pending_checks: Vec<String>,
    ) -> Result<ExchangeChange> {
        self.validate(address)?;
        let change =
            super::message::apply(self.record, address, item_id, event, now_ms, pending_checks)?;
        Ok(change.map_or(ExchangeChange::Unchanged, ExchangeChange::Message))
    }

    /// Apply one tool observation under the bound invocation.
    pub fn apply_tool(
        &mut self,
        call: &ToolAddress,
        event: &ItemEvent,
        now_ms: i64,
    ) -> Result<ExchangeChange> {
        self.validate(&call.turn)?;
        super::tool::apply(self.record, call, event, now_ms)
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
            started_at_ms: start.started_at_ms,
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
                crate::error::bail!("native start no longer belongs to the active exchange")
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
