//! Translate between Forge's session and agent IDs and a provider's thread ID.
//!
//! A session has one root thread. Its provider can derive child threads with
//! [`ThreadId::child`]. The ID encodes both parts so routing needs no lookup table.

use forge_provider_api::{AgentId, EventScope, InvocationScope, ThreadId, TurnAddress};
use serde::{Deserialize, Serialize};

/// Derive the persisted identity of a session's primary agent.
pub fn primary_agent_id(session_id: &str) -> String {
    format!("{session_id}:agent:primary")
}

/// Identify one visible Harness session shared by its root and child agents.
#[derive(Clone, Debug, Deserialize, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(transparent)]
pub struct SessionId(String);

impl SessionId {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl From<String> for SessionId {
    fn from(value: String) -> Self {
        Self(value)
    }
}

impl From<&str> for SessionId {
    fn from(value: &str) -> Self {
        Self(value.to_owned())
    }
}

impl std::fmt::Display for SessionId {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(formatter)
    }
}

/// A session and the agent that runs one of its provider threads.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(try_from = "RawThreadIdentity")]
pub struct ThreadIdentity {
    /// Visible session shared by the root and its children.
    session_id: SessionId,
    /// Agent within that session.
    agent_id: AgentId,
}

#[derive(Clone, Debug, thiserror::Error)]
pub enum ThreadIdentityError {
    #[error("thread has an empty session ID")]
    EmptySession,
    #[error("thread has an empty agent ID")]
    EmptyAgent,
    #[error("provider thread identity was not issued by Harness")]
    ForeignThread(#[source] forge_provider_api::identity::HostThreadIdentityError),
    /// A thread identity contains an invalid agent identity.
    #[error("provider thread identity contains an invalid agent identity")]
    InvalidAgent(#[source] forge_provider_api::agent::AgentIdError),
}

impl From<ThreadIdentityError> for forge_provider_api::ProviderError {
    fn from(error: ThreadIdentityError) -> Self {
        Self::failure(
            forge_provider_api::ProviderOperation::ThreadOpen,
            forge_provider_api::ProviderErrorKind::Protocol,
        )
        .with_source(error)
    }
}

#[derive(Deserialize)]
struct RawThreadIdentity {
    session_id: SessionId,
    agent_id: AgentId,
}

impl TryFrom<RawThreadIdentity> for ThreadIdentity {
    type Error = ThreadIdentityError;

    /// Validate identities loaded from storage or transport.
    fn try_from(raw: RawThreadIdentity) -> Result<Self, Self::Error> {
        let RawThreadIdentity {
            session_id,
            agent_id,
        } = raw;
        Self::new(session_id, agent_id)
    }
}

impl ThreadIdentity {
    /// Validate the session and agent IDs of a thread.
    pub fn new(session_id: SessionId, agent_id: AgentId) -> Result<Self, ThreadIdentityError> {
        if session_id.as_str().trim().is_empty() {
            return Err(ThreadIdentityError::EmptySession);
        }
        if agent_id.as_str().trim().is_empty() {
            return Err(ThreadIdentityError::EmptyAgent);
        }
        Ok(Self {
            session_id,
            agent_id,
        })
    }

    /// Decode a thread ID issued by Forge or derived for a child agent.
    pub fn from_thread_id(thread_id: &ThreadId) -> Result<Self, ThreadIdentityError> {
        let (session_id, agent_id) = thread_id
            .host_parts()
            .map_err(ThreadIdentityError::ForeignThread)?;
        Self::new(
            session_id.into(),
            AgentId::new(agent_id).map_err(ThreadIdentityError::InvalidAgent)?,
        )
    }

    /// Get the Harness session identity.
    pub fn session_id(&self) -> &SessionId {
        &self.session_id
    }

    /// Get the agent ID within this session.
    pub fn agent_id(&self) -> &AgentId {
        &self.agent_id
    }

    /// Encode the identity as a provider thread ID.
    pub fn thread_id(&self) -> ThreadId {
        ThreadId::host(self.session_id.as_str(), self.agent_id.as_str())
            .expect("validated session and agent IDs produce a nonempty thread ID")
    }

    /// Encode the session and agent IDs for storage.
    pub fn runtime_key(&self) -> String {
        let Self {
            session_id,
            agent_id,
        } = self;
        serde_json::to_string(&(session_id, agent_id))
            .expect("two string identities always have a JSON representation")
    }

    /// Get the root thread of a registered session.
    pub fn root(session_id: impl Into<String>) -> Self {
        Self::try_root(session_id).expect("registered session IDs are nonempty")
    }

    /// Validate the session ID before opening a root thread.
    pub fn try_root(session_id: impl Into<String>) -> Result<Self, ThreadIdentityError> {
        let session_id = session_id.into();
        let agent_id = AgentId::new(primary_agent_id(&session_id))
            .expect("the primary agent suffix is nonempty");
        Self::new(session_id.into(), agent_id)
    }

    /// Check whether this is the session's primary thread.
    pub fn is_root(&self) -> bool {
        self.agent_id.as_str() == primary_agent_id(self.session_id.as_str())
    }
}

impl From<ThreadIdentity> for ThreadId {
    fn from(thread: ThreadIdentity) -> Self {
        thread.thread_id()
    }
}

impl From<&ThreadIdentity> for ThreadId {
    fn from(thread: &ThreadIdentity) -> Self {
        thread.thread_id()
    }
}

/// Read the thread of a request or event already validated by Forge.
pub trait ThreadScope {
    /// Borrow the provider ID without decoding it.
    fn thread_id(&self) -> &ThreadId;

    /// Decode the session and agent for routing within Forge.
    fn thread(&self) -> ThreadIdentity {
        ThreadIdentity::from_thread_id(self.thread_id())
            .expect("validated provider events carry a Forge thread ID")
    }
}

impl ThreadScope for InvocationScope {
    fn thread_id(&self) -> &ThreadId {
        &self.thread_id
    }
}

impl ThreadScope for EventScope {
    fn thread_id(&self) -> &ThreadId {
        EventScope::thread_id(self)
    }
}

impl ThreadScope for forge_provider_api::SessionRequest {
    fn thread_id(&self) -> &ThreadId {
        &self.thread_id
    }
}

impl ThreadScope for forge_provider_api::ForkTarget {
    fn thread_id(&self) -> &ThreadId {
        &self.thread_id
    }
}

impl ThreadScope for forge_provider_api::testing::PendingTestResponse {
    fn thread_id(&self) -> &ThreadId {
        &self.thread_id
    }
}

impl ThreadScope for TurnAddress {
    fn thread_id(&self) -> &ThreadId {
        &self.scope.thread_id
    }
}
