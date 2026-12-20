use serde::{Deserialize, Serialize};

macro_rules! execution_identity {
    ($name:ident) => {
        #[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
        #[serde(transparent)]
        pub struct $name(String);
        impl $name {
            pub fn as_str(&self) -> &str {
                &self.0
            }
        }
        impl From<String> for $name {
            fn from(value: String) -> Self {
                Self(value)
            }
        }
        impl From<&str> for $name {
            fn from(value: &str) -> Self {
                Self(value.to_owned())
            }
        }
        impl std::fmt::Display for $name {
            fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                self.0.fmt(formatter)
            }
        }
    };
}

pub use crate::agent::AgentId;
execution_identity!(ExchangeId);
execution_identity!(TaskId);
pub use crate::identity::TurnId;

#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct InvocationScope {
    /// Identify the host conversation that owns this invocation.
    pub thread_id: crate::ThreadId,
    pub exchange_id: ExchangeId,
    /// Identify the host-admitted response cycle.
    pub turn_id: TurnId,
}

impl InvocationScope {
    /// Resolve the host response-cycle identity independently of native turn numbering.
    pub fn turn_id(&self) -> Result<crate::TurnId, crate::identity::IdentityError> {
        crate::TurnId::new(self.turn_id.as_str())
    }

    pub fn new(thread_id: impl Into<crate::ThreadId>, exchange_id: impl Into<ExchangeId>) -> Self {
        Self {
            thread_id: thread_id.into(),
            exchange_id: exchange_id.into(),
            turn_id: TurnId::new(uuid::Uuid::new_v4().to_string())
                .expect("generated UUID is nonempty"),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum EventScope {
    /// Observe a retained live binding without inventing an invocation or mutation operation.
    Binding {
        /// Identify the host conversation which owns this stream; the envelope identifies its generation.
        thread_id: crate::ThreadId,
    },
    Invocation {
        invocation: InvocationScope,
    },
    SessionOperation {
        thread_id: crate::ThreadId,
        operation_id: crate::OperationId,
    },
}

impl From<InvocationScope> for EventScope {
    fn from(invocation: InvocationScope) -> Self {
        Self::Invocation { invocation }
    }
}

impl EventScope {
    /// Get the host conversation that owns this scope.
    pub fn thread_id(&self) -> &crate::ThreadId {
        match self {
            Self::Invocation { invocation } => &invocation.thread_id,
            Self::Binding { thread_id } | Self::SessionOperation { thread_id, .. } => thread_id,
        }
    }

    pub fn invocation(&self) -> Option<&InvocationScope> {
        match self {
            Self::Invocation { invocation } => Some(invocation),
            Self::Binding { .. } | Self::SessionOperation { .. } => None,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct TurnAddress {
    pub scope: InvocationScope,
    pub thread_id: crate::ThreadId,
    pub turn_id: crate::TurnId,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TurnEvent {
    /// Replace or clear the live status without changing the turn outcome.
    Status(#[serde(with = "status_message")] Option<crate::SanitizedMessage>),
    /// Publish the retained result after provider-owned foreground cleanup succeeds.
    Completed(crate::CompletedTurn),
    /// Observe native failure explicitly correlated to this turn without completing it.
    Error {
        error: crate::ProviderFailure,
        /// Live explanation scoped to this turn notification.
        #[serde(skip)]
        message: Option<String>,
    },
    /// Request a fresh read of the binding's todos.
    TodosChanged,
    Started(crate::turn::TurnStarted),
    /// Report identified accounting without ending the turn.
    Usage(crate::TurnUsageReport),
    /// Preserve the positively confirmed model for this response cycle.
    ModelResolved(crate::model::ResolvedModel),
    /// Retain a confirmed instruction read under its original turn.
    InstructionRead(crate::InstructionRead),
}

// Internally tagged turn events need an object even when the status is cleared.
mod status_message {
    use crate::SanitizedMessage;
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    #[derive(Deserialize, Serialize)]
    struct Status<T> {
        message: T,
    }

    pub fn serialize<S: Serializer>(
        message: &Option<SanitizedMessage>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        Status { message }.serialize(serializer)
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<Option<SanitizedMessage>, D::Error> {
        Ok(Status::deserialize(deserializer)?.message)
    }
}
