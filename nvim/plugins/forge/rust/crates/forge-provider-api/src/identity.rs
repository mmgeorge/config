//! Host-assigned identities for normalized provider objects.
//!
//! A thread identity cannot be substituted for a turn identity.
//!
//! ```compile_fail
//! use forge_provider_api::{ThreadId, TurnId};
//! fn take_turn(_: TurnId) {}
//! let thread = ThreadId::new("thread:original").unwrap();
//! take_turn(thread);
//! ```

use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Reject an identity that cannot name a normalized object.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
#[error("normalized object identity is empty")]
pub struct IdentityError;

/// Preserve malformed host-thread encoding while keeping its contents out of diagnostics.
#[derive(Clone)]
pub enum HostThreadIdentityError {
    /// The identity is not a host-issued thread identity or contains an empty component.
    Invalid(IdentityError),
    /// The host-issued identity contains malformed JSON encoding.
    MalformedEncoding(Arc<serde_json::Error>),
}

impl std::fmt::Debug for HostThreadIdentityError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Invalid(_) => formatter.write_str("Invalid"),
            Self::MalformedEncoding(_) => formatter.write_str("MalformedEncoding(<redacted>)"),
        }
    }
}

impl std::fmt::Display for HostThreadIdentityError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("host thread identity is invalid")
    }
}

impl std::error::Error for HostThreadIdentityError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Invalid(error) => Some(error),
            Self::MalformedEncoding(error) => Some(error.as_ref()),
        }
    }
}

macro_rules! identity {
    ($name:ident, $description:literal) => {
        #[doc = $description]
        #[derive(Clone, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Deserialize)]
        #[serde(try_from = "String")]
        pub struct $name(String);

        impl Serialize for $name {
            fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                serializer.serialize_str(&self.0)
            }
        }

        impl $name {
            /// Create an identity without interpreting its opaque contents.
            pub fn new(value: impl Into<String>) -> Result<Self, IdentityError> {
                let value = value.into();
                if value.trim().is_empty() {
                    return Err(IdentityError);
                }
                Ok(Self(value))
            }

            /// Get the original identity text.
            pub fn as_str(&self) -> &str {
                &self.0
            }
        }

        impl TryFrom<String> for $name {
            type Error = IdentityError;

            /// Validate an identity received through serialization.
            fn try_from(value: String) -> Result<Self, Self::Error> {
                Self::new(value)
            }
        }

        impl From<$name> for String {
            /// Encode the identity without adding provider-specific prefixes.
            fn from(value: $name) -> Self {
                value.0
            }
        }

        impl std::fmt::Display for $name {
            /// Render the opaque identity at a presentation boundary.
            fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                self.0.fmt(formatter)
            }
        }
    };
}

identity!(
    ThreadId,
    "Identify a host-registered provider thread."
);
impl ThreadId {
    /// Derive the thread identity of an observed child agent of `self`.
    ///
    /// The host issues every root thread identity and resolves its own ownership from it.
    /// A child shares its parent's host namespace, so adapters mint child threads through this
    /// derivation instead of inventing identities the host cannot attribute. The result is
    /// stable for one parent namespace and agent, and distinct across agents.
    pub fn child(&self, agent_id: &crate::AgentId) -> Result<Self, HostThreadIdentityError> {
        let encoded = self
            .0
            .strip_prefix(HOST_THREAD_PREFIX)
            .ok_or(HostThreadIdentityError::Invalid(IdentityError))?;
        let (namespace, _): (String, String) = serde_json::from_str(encoded)
            .map_err(|error| HostThreadIdentityError::MalformedEncoding(Arc::new(error)))?;
        Self::host(&namespace, agent_id.as_str()).map_err(HostThreadIdentityError::Invalid)
    }

    /// Encode a host thread identity from its namespace and agent identity.
    ///
    /// The host's ownership registry is the only producer of root identities; adapter test
    /// fixtures use it to model a host-issued root.
    pub fn host(namespace: &str, agent_id: &str) -> Result<Self, IdentityError> {
        if namespace.trim().is_empty() || agent_id.trim().is_empty() {
            return Err(IdentityError);
        }
        let encoded = serde_json::to_string(&(namespace, agent_id))
            .expect("two string identities always have a JSON representation");
        Self::new(format!("{HOST_THREAD_PREFIX}{encoded}"))
    }

    /// Report whether two host thread identities belong to one host namespace.
    pub fn shares_namespace(&self, other: &Self) -> bool {
        matches!(
            (self.host_parts(), other.host_parts()),
            (Ok((left, _)), Ok((right, _))) if left == right
        )
    }

    /// Decode the host namespace and agent identity of a host-encoded thread identity.
    pub fn host_parts(&self) -> Result<(String, String), HostThreadIdentityError> {
        let encoded = self
            .0
            .strip_prefix(HOST_THREAD_PREFIX)
            .ok_or(HostThreadIdentityError::Invalid(IdentityError))?;
        let (namespace, agent_id): (String, String) = serde_json::from_str(encoded)
            .map_err(|error| HostThreadIdentityError::MalformedEncoding(Arc::new(error)))?;
        if namespace.trim().is_empty() || agent_id.trim().is_empty() {
            return Err(HostThreadIdentityError::Invalid(IdentityError));
        }
        Ok((namespace, agent_id))
    }
}

const HOST_THREAD_PREFIX: &str = "thread:";

identity!(
    TurnId,
    "Identify one host-admitted response cycle within a thread."
);
macro_rules! string_id {
    ($name:ident, $description:literal) => {
        #[doc = $description]
        #[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
        #[serde(transparent)]
        pub struct $name(String);
        impl $name {
            /// Get the original identity text.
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

string_id!(ExchangeId, "Identify an exchange in the session history.");
string_id!(TaskId, "Identify a task in the session.");

identity!(
    ItemId,
    "Identify one item retained under its original thread and turn."
);
impl std::borrow::Borrow<str> for ItemId {
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

identity!(
    UsageReportId,
    "Identify one native or adapter-local accounting report."
);
identity!(
    ModelCallId,
    "Identify one model-call occurrence within a normalized turn."
);
