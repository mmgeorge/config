//! Shared provider contracts, independent of provider SDKs and Harness workflows.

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
pub mod operation_context;
pub mod operations;
pub mod permissions;
pub mod provider_session_id;
pub mod registration;
pub mod registry;
pub mod request_identity;
pub mod retained_operation;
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
pub mod turn_result;
pub mod turn_usage;
pub mod usage;
pub mod version;

pub use agent::{
    AgentActiveState, AgentDelegation, AgentDescription, AgentEvent, AgentId, AgentInteraction,
    AgentLifecycleEvent, AgentOutcome, AgentProfile,
};
pub use capability::{CapabilityManifest, CapabilityRestriction};
pub use catalog::{McpQuery, QueryContext, WorkspaceContext};
pub use change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
pub use compaction::{Compaction, CompactionState};
pub use diagnostic::{SanitizedMessage, SanitizedMessageError};
pub use error::{
    FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
pub use event::*;
pub use events::{
    AdapterActivityWriter, NativeTurnStart, ProviderEventSink, ProviderEventStream, TurnPublisher,
    TurnRegistrationReader,
};
pub use identity::{
    ExchangeId, HostThreadIdentityError, IdentityError, ItemId, ModelCallId, TaskId, ThreadId,
    TurnId, UsageReportId,
};
pub use input::{
    FileAttachment, MessageInput, PromptInput, QuestionReply, QuestionReplyOption,
    QuestionReplyResponse,
};
pub use lifecycle::{ExecutionError, ExecutionErrorKind, SubmissionId};
pub use message::*;
pub use model::*;
pub use operation_context::*;
pub use operations::*;
pub use provider_session_id::{ProviderSessionId, ProviderSessionIdError};
pub use request_identity::{
    PromptRequestIdentity, SessionRequestIdentity, SteeringRequestIdentity,
};
pub use service_tier::ServiceTier;
pub use session::*;
pub use text_generation::{ReasoningSelection, TextGenerationRequest, TextValidator};
pub use todo::{Todo, TodoStatus};
pub use tool::{
    InspectableArguments, TextUpdate, ToolSnapshot, ToolDescriptor, ToolDiagnostic,
    ToolInputUpdate, ToolItemEvent, ToolOutcome, ToolStatus,
};
pub use turn::{InvocationScope, TurnAddress};
pub use turn_result::{CompletedTurn, CoveredInput, TurnResult, TurnResultError};
pub use turn_usage::{TurnUsageReport, UsageReportError};

pub use input::ExecutionMode;


pub mod capability;
pub mod provider;
pub use provider::CompactionRequest;

pub use testing::TestMessageContent;
