//! Failures at the forge-plan boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum PlanError {
    /// The host could not load a requested source.
    #[error("{0}")]
    Callback(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// Captured paths need fresh baselines before submission.
    #[error("{0}")]
    CapturedSourceChanged(#[from] crate::CapturedSourceChanged),
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}")]
    Context { message: String, source: Box<Self> },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    #[error("{0}")]
    TryFromInt(#[from] std::num::TryFromIntError),
    #[error("{0}")]
    Contract(#[from] crate::validation::PlanValidationError),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Structure(#[from] crate::calls::DeclarationStructureError),
    #[error("{0}")]
    Timeout(#[from] crate::resolution_deadline::ResolutionTimeout),
    #[error("{0}")]
    Receive(#[from] tokio::sync::oneshot::error::RecvError),
    #[error("{0}")]
    Channel(#[from] std::sync::mpsc::RecvError),
    #[error("{0}")]
    Send(#[from] std::sync::mpsc::SendError<()>),
    /// A TOML declaration could not be parsed.
    #[error("{0}")]
    Toml(#[from] toml::de::Error),
    /// A generated declaration difference was not valid UTF-8.
    #[error("{0}")]
    Utf8(#[from] std::string::FromUtf8Error),
    /// A declaration path was outside the expected directory.
    #[error("{0}")]
    PathPrefix(#[from] std::path::StripPrefixError),
    /// A declaration failed validation.
    #[error("{0}")]
    Declaration(#[from] crate::declaration::DeclarationValidationError),
    /// A mutation of a plan document failed.
    #[error("{0}")]
    Mutation(#[source] Box<crate::edit::PlanMutationError>),
    /// A check selection or invocation was invalid.
    #[error("{0}")]
    Check(#[from] forge_checks::CheckError),
    /// The workspace owner could not load its effective check policy.
    #[error("could not load workspace check settings")]
    CheckSettings(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// A question deadline could not be computed.
    #[error("{0}")]
    InputTimeout(#[from] forge_protocol::timeout::InputTimeoutError),
    /// A plan revision could not construct a source version.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
    /// Syntax analysis failed while extracting or resolving a declaration.
    #[error("{0}")]
    Syntax(#[from] forge_syntax::syntax::SyntaxError),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = PlanError> = std::result::Result<T, E>;

impl From<crate::edit::PlanMutationError> for PlanError {
    fn from(error: crate::edit::PlanMutationError) -> Self {
        Self::Mutation(Box::new(error))
    }
}

impl PlanError {
    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<String>) -> Self {
        Self::Context {
            message: message.into(),
            source: Box::new(self),
        }
    }

    /// Get the classified failure beneath operation descriptions.
    pub fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } = failure {
            failure = source;
        }
        failure
    }

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| {
            error.source()
        })
    }
}

/// Record the operation that failed or the required value that was absent.
pub trait Context<T> {
    /// Describe the failed operation.
    fn context(self, message: impl Into<String>) -> Result<T>
    where
        Self: Sized,
    {
        self.with_context(|| message)
    }

    /// Build the description only on failure.
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}

impl<T, E: Into<PlanError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| PlanError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::PlanError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::PlanError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::PlanError::from($error))
    };
}

macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::error::bail!($($reason)+)
        }
    };
}

pub(crate) use {bail, ensure, rejected};
