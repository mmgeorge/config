use forge_provider_api::ProviderId;

/// Select a private implementation without exposing native variants in the shared API.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum AcpKind {
    Antigravity,
}

impl AcpKind {
    /// Get the canonical registry identity for this native implementation.
    pub(crate) fn id(self) -> ProviderId {
        match self {
            Self::Antigravity => super::REGISTRATION.identity(),
        }
    }
}
