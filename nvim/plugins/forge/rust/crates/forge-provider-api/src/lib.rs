//! Shared provider contracts, independent of provider SDKs and Harness
//! workflows.

pub mod access;
pub mod agent;
pub mod approval;
pub mod catalog;
pub mod change;
pub mod compaction;
pub mod context;
pub mod diagnostic;
pub mod discovery;
pub mod error;
pub mod event;
pub mod events;
pub mod forge;
pub mod host_tools;
pub mod identity;
pub mod input;
pub mod lifecycle;
pub mod message;
pub mod model;
pub(crate) mod operation_context;
pub mod operations;
pub mod permissions;
pub mod provider_session_id;
pub mod registration;
pub mod registry;
pub mod retry;
pub mod service_tier;
pub mod session;
pub mod submission;
pub mod terminal;
pub mod testing;
mod text_generation;
mod todo;
pub mod tool;
pub mod turn;
pub mod turn_guard;
pub(crate) mod turn_result;
pub(crate) mod turn_usage;
pub mod usage;
pub mod version;

pub use {
  agent::{
    AgentActiveState, AgentDelegation, AgentDescription, AgentEvent, AgentId, AgentInteraction,
    AgentLifecycleEvent, AgentOutcome, AgentProfile,
  },
  capability::CapabilityManifest,
  catalog::{McpQuery, QueryContext, WorkspaceContext},
  change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange},
  compaction::{Compaction, CompactionState},
  diagnostic::SanitizedMessage,
  error::{
    FailureDisposition, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase,
  },
  event::*,
  events::{
    AdapterActivityWriter, NativeTurnStart, ProviderEventSink, ProviderEventStream, TurnPublisher,
    TurnRegistrationReader,
  },
  identity::{
    ExchangeId, HostThreadIdentityError, IdentityError, ItemId, ModelCallId, TaskId, ThreadId,
    TurnId, UsageReportId,
  },
  input::{
    ExecutionMode, FileAttachment, PromptInput, QuestionReply, QuestionReplyOption,
    QuestionReplyResponse,
  },
  lifecycle::{ExecutionError, ExecutionErrorKind, SubmissionId},
  message::*,
  model::*,
  operation_context::*,
  operations::*,
  provider_session_id::{ProviderSessionId, ProviderSessionIdError},
  service_tier::ServiceTier,
  session::*,
  text_generation::{ReasoningSelection, TextGenerationRequest, TextValidator},
  todo::{Todo, TodoStatus},
  tool::{
    InspectableArguments, TextUpdate, ToolDescriptor, ToolDiagnostic, ToolItemEvent, ToolOutcome,
    ToolSnapshot, ToolStatus,
  },
  turn::{InvocationScope, TurnAddress},
  turn_result::{CompletedTurn, CoveredInput, TurnResult, TurnResultError},
  turn_usage::{TurnUsageReport, UsageReportError},
};

pub mod capability;
pub mod provider;
pub use {provider::CompactionRequest, testing::TestMessageContent};
