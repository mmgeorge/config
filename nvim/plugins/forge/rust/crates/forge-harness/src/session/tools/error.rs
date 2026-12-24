use forge_tools::{ArgumentError, ControlToolArgumentError};
use std::error::Error;
use std::fmt;

/// The typed result returned by Harness tool handlers.
pub type ToolResult<T> = Result<T, ToolError>;

/// Preserve expected tool rejections and lower-level causes until response rendering.
#[derive(Debug)]
pub enum ToolError {
    /// The request does not satisfy the advertised input schema.
    InvalidArguments(Box<dyn Error + Send + Sync>),
    /// The requested plan differs from the active plan.
    PlanIdMismatch { requested: String, active: String },
    /// The current interaction lacks state required by the operation.
    MissingState(String),
    /// A valid request is rejected by the operation's state or policy.
    Rejected(String),
    /// An operation failed while decoding or encoding JSON.
    Json(serde_json::Error),
    /// An operation failed during filesystem or stream access.
    Io(std::io::Error),
    /// Retain an existing domain error without flattening its source chain.
    Operation(Box<dyn Error + Send + Sync>),
    /// Explain which operation failed while retaining its typed cause.
    Context {
        message: String,
        source: Box<ToolError>,
    },
}

crate::error::external_sources!(ToolError);

impl ToolError {
    /// Test the complete source chain without discarding a converted domain error.
    pub fn is<E: Error + 'static>(&self) -> bool {
        let mut source: Option<&(dyn Error + 'static)> = Some(self);
        while let Some(error) = source {
            if error.is::<E>() {
                return true;
            }
            source = error.source();
        }
        false
    }
}

impl fmt::Display for ToolError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidArguments(error) => fmt::Display::fmt(error, formatter),
            Self::PlanIdMismatch { requested, active } => write!(
                formatter,
                "requested plan {requested} does not match active plan {active}"
            ),
            Self::MissingState(message) | Self::Rejected(message) => formatter.write_str(message),
            Self::Json(error) => fmt::Display::fmt(error, formatter),
            Self::Io(error) => fmt::Display::fmt(error, formatter),
            Self::Operation(error) => fmt::Display::fmt(error, formatter),
            Self::Context { message, .. } => formatter.write_str(message),
        }
    }
}

impl Error for ToolError {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        match self {
            Self::InvalidArguments(error) => Some(error.as_ref()),
            Self::Json(error) => Some(error),
            Self::Io(error) => Some(error),
            Self::Operation(error) => Some(error.as_ref()),
            Self::Context { source, .. } => Some(source.as_ref()),
            Self::PlanIdMismatch { .. } | Self::MissingState(_) | Self::Rejected(_) => None,
        }
    }
}

impl From<ArgumentError> for ToolError {
    /// Keep the same error chain for response classification and provider diagnostics.
    fn from(error: ArgumentError) -> Self {
        match error {
            ArgumentError::Unknown(_) => Self::MissingState(error.to_string()),
            ArgumentError::Invalid(cause) => Self::from(cause),
            ArgumentError::Decode(message) => Self::Rejected(message),
        }
    }
}

impl From<ControlToolArgumentError> for ToolError {
    fn from(error: ControlToolArgumentError) -> Self {
        Self::InvalidArguments(Box::new(error))
    }
}

impl From<serde_json::Error> for ToolError {
    fn from(error: serde_json::Error) -> Self {
        Self::Json(error)
    }
}

impl From<std::io::Error> for ToolError {
    fn from(error: std::io::Error) -> Self {
        Self::Io(error)
    }
}

impl From<std::fmt::Error> for ToolError {
    fn from(error: std::fmt::Error) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<crate::error::HarnessError> for ToolError {
    fn from(error: crate::error::HarnessError) -> Self {
        // Preserve the classified Harness error and its typed source chain.
        Self::Operation(Box::new(error))
    }
}

impl From<crate::session::checkpoints::CheckpointGateError> for ToolError {
    fn from(error: crate::session::checkpoints::CheckpointGateError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<crate::session::TurnCancelledError> for ToolError {
    fn from(error: crate::session::TurnCancelledError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<crate::session::QuestionEventError> for ToolError {
    /// Preserve owner-event failures as typed tool causes for normalized response classification.
    fn from(error: crate::session::QuestionEventError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<crate::session::questions::QuestionWaitError> for ToolError {
    /// Preserve owner retirement and observation failures without flattening their cause.
    fn from(error: crate::session::questions::QuestionWaitError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<forge_tools::LspDecodeError> for ToolError {
    fn from(error: forge_tools::LspDecodeError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<forge_plan::PlanError> for ToolError {
    fn from(error: forge_plan::PlanError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<forge_plan_review::PlanReviewError> for ToolError {
    fn from(error: forge_plan_review::PlanReviewError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<forge_exchange::ExchangeError> for ToolError {
    fn from(error: forge_exchange::ExchangeError) -> Self {
        Self::Operation(Box::new(error))
    }
}

impl From<super::invocation::TaskReplacedError> for crate::error::HarnessError {
    fn from(error: super::invocation::TaskReplacedError) -> Self {
        Self::External(Box::new(error))
    }
}

/// Add operation context while preserving typed tool errors and domain causes.
pub(in crate::session::tools) trait ToolContext<T> {
    fn context(self, message: impl Into<String>) -> ToolResult<T>;
    fn with_context(self, message: impl FnOnce() -> String) -> ToolResult<T>;
}

impl<T> ToolContext<T> for Option<T> {
    fn context(self, message: impl Into<String>) -> ToolResult<T> {
        self.ok_or_else(|| ToolError::MissingState(message.into()))
    }
    fn with_context(self, message: impl FnOnce() -> String) -> ToolResult<T> {
        self.ok_or_else(|| ToolError::MissingState(message()))
    }
}

impl<T, E: Into<ToolError>> ToolContext<T> for Result<T, E> {
    fn context(self, message: impl Into<String>) -> ToolResult<T> {
        self.map_err(|error| ToolError::Context {
            message: message.into(),
            source: Box::new(error.into()),
        })
    }
    fn with_context(self, message: impl FnOnce() -> String) -> ToolResult<T> {
        self.map_err(|error| ToolError::Context {
            message: message(),
            source: Box::new(error.into()),
        })
    }
}

macro_rules! rejected {
    ($($argument:tt)*) => { $crate::session::tools::ToolError::Rejected(format!($($argument)*)) };
}

macro_rules! bail {
    ($($argument:tt)*) => { return Err($crate::session::tools::error::rejected!($($argument)*).into()) };
}

macro_rules! ensure {
    ($condition:expr, $($argument:tt)*) => {
        if !$condition { $crate::session::tools::error::bail!($($argument)*); }
    };
}

pub(in crate::session::tools) use {bail, ensure, rejected};
