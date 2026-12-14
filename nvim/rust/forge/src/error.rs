//! Failures at the editor connection boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum HostError {
    /// Diagram conversion failed in the font or image backend.
    #[error("{operation}: {source}")]
    Diagram {
        operation: &'static str,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
    },
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// A host-owned deadline expired before an operation settled.
    #[error("{operation} deadline expired")]
    Deadline { operation: &'static str },
    /// A host-owned synchronization primitive became poisoned.
    #[error("{owner} lock is poisoned")]
    LockPoisoned { owner: &'static str },
    /// Syntax analysis rejected or could not complete the requested source analysis.
    #[error(transparent)]
    Syntax(#[from] forge_syntax::syntax::SyntaxError),
    /// Diff analysis rejected or could not complete the requested comparison.
    #[error("diff analysis failed: {0:?}")]
    Diff(forge_diff::engine::EngineError),
    /// Markdown code styling failed while preserving the rendered source.
    #[error(transparent)]
    CodeDecoration(#[from] forge_diff_view::code::CodeDecorationError),
    /// The operation failed with a more specific cause.
    #[error("{message}")]
    Context {
        message: String,
        source: Box<Self>,
    },
    /// The operation and one or more independent follow-up operations failed.
    #[error("{primary}{additional}", additional = additional_failures(.secondary))]
    Combined {
        #[source]
        primary: Box<Self>,
        secondary: Vec<Self>,
    },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
    #[error("{0}")]
    Text(#[from] forge_spelling::TextError),
    #[error("{0}")]
    Clock(#[from] std::time::SystemTimeError),
    #[error("{0}")]
    TraceInstallation(#[from] tracing::subscriber::SetGlobalDefaultError),
    #[error("{0}")]
    Permit(#[from] tokio::sync::TryAcquireError),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("GitHub {service} worker failed during shutdown")]
    GithubWorker {
        service: &'static str,
        #[source]
        source: std::sync::Arc<tokio::task::JoinError>,
    },
    #[error("{0}")]
    Elapsed(#[from] tokio::time::error::Elapsed),
    #[error("{0}")]
    Receive(#[from] tokio::sync::oneshot::error::RecvError),
    #[error("{0}")]
    Base64(#[from] base64::DecodeError),
    #[error("{0}")]
    Trace(#[source] Box<forge_trace::TraceError>),
    #[error("{0}")]
    Harness(#[source] Box<forge_harness::HarnessError>),
    #[error("{0}")]
    Render(#[source] Box<merman::RenderError>),
    #[error("{0}")]
    Git(#[source] Box<forge_git::GitError>),
    #[error("{0}")]
    Status(#[source] Box<forge_git_status::StatusError>),
    #[error("{0}")]
    Github(#[source] Box<forge_github::error::GithubError>),
    #[error("{0}")]
    Walkthrough(#[source] Box<forge_walkthrough::WalkthroughError>),
    #[error("{0}")]
    SourceView(#[source] Box<forge_source_view::SourceViewError>),
    #[error("{0}")]
    Issue(#[source] Box<forge_github_issues::error::IssueDocumentError>),
    #[error("{0}")]
    Notification(#[source] Box<forge_github_notifications::error::NotificationDocumentError>),
    #[error("{0}")]
    Review(#[source] Box<forge_github_review::error::ReviewDocumentError>),
    #[error("{0}")]
    Contract(#[from] forge_buffer::ContractError),
}

fn additional_failures(errors: &[HostError]) -> String {
    let mut message = String::new();
    for error in errors {
        message.push_str("\nAdditional failure: ");
        message.push_str(&error.diagnostic_message());
    }
    message
}

impl From<forge_github::remote::RemoteFailure> for HostError {
    fn from(source: forge_github::remote::RemoteFailure) -> Self {
        forge_github::error::GithubError::from(source).into()
    }
}

impl From<forge_git::GitError> for HostError {
    fn from(source: forge_git::GitError) -> Self {
        Self::Git(Box::new(source))
    }
}

impl From<forge_git_status::StatusError> for HostError {
    fn from(source: forge_git_status::StatusError) -> Self {
        Self::Status(Box::new(source))
    }
}

impl From<forge_github::error::GithubError> for HostError {
    fn from(source: forge_github::error::GithubError) -> Self {
        Self::Github(Box::new(source))
    }
}

impl From<forge_walkthrough::WalkthroughError> for HostError {
    fn from(source: forge_walkthrough::WalkthroughError) -> Self {
        Self::Walkthrough(Box::new(source))
    }
}

impl From<forge_source_view::SourceViewError> for HostError {
    fn from(source: forge_source_view::SourceViewError) -> Self {
        Self::SourceView(Box::new(source))
    }
}

impl From<forge_github_issues::error::IssueDocumentError> for HostError {
    fn from(source: forge_github_issues::error::IssueDocumentError) -> Self {
        Self::Issue(Box::new(source))
    }
}

impl From<forge_github_notifications::error::NotificationDocumentError> for HostError {
    fn from(source: forge_github_notifications::error::NotificationDocumentError) -> Self {
        Self::Notification(Box::new(source))
    }
}

impl From<forge_github_review::error::ReviewDocumentError> for HostError {
    fn from(source: forge_github_review::error::ReviewDocumentError) -> Self {
        Self::Review(Box::new(source))
    }
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = HostError> = std::result::Result<T, E>;

impl HostError {
    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<String>) -> Self {
        Self::Context { message: message.into(), source: Box::new(self) }
    }

    /// Keep the primary failure and every independent failure from the same operation.
    pub fn combine(primary: Self, secondary: Self) -> Self {
        match primary {
            Self::Combined { primary, secondary: mut prior } => {
                prior.push(secondary);
                Self::Combined { primary, secondary: prior }
            }
            primary => Self::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            },
        }
    }

    /// Combine every collected failure in occurrence order.
    pub fn combine_all(mut failures: Vec<Self>) -> Option<Self> {
        if failures.is_empty() {
            return None;
        }
        let primary = failures.remove(0);
        Some(failures.into_iter().fold(primary, Self::combine))
    }

    /// Render every branch of an aggregate for a final diagnostic boundary.
    pub fn diagnostic_message(&self) -> String {
        match self {
            Self::Combined { primary, secondary } => {
                let mut message = primary.diagnostic_message();
                for error in secondary {
                    message.push_str("\nAdditional failure: ");
                    message.push_str(&error.diagnostic_message());
                }
                message
            }
            Self::Context { message, source } => {
                format!("{message}: {}", source.diagnostic_message())
            }
            Self::Harness(error) => format!("{error:#}"),
            _ => format!("{self:#}"),
        }
    }

    /// Get the classified failure beneath operation descriptions.
    pub fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } | Self::Combined { primary: source, .. } = failure {
            failure = source;
        }
        failure
    }

    /// Take the classified failure when recovery needs its payload.
    pub fn into_kind(mut self) -> Self {
        while let Self::Context { source, .. } | Self::Combined { primary: source, .. } = self {
            self = *source;
        }
        self
    }

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| error.source())
    }
}

impl From<forge_trace::TraceError> for HostError {
    fn from(source: forge_trace::TraceError) -> Self {
        Self::Trace(Box::new(source))
    }
}

impl From<forge_harness::HarnessError> for HostError {
    fn from(source: forge_harness::HarnessError) -> Self {
        Self::Harness(Box::new(source))
    }
}

impl From<merman::RenderError> for HostError {
    fn from(source: merman::RenderError) -> Self {
        Self::Render(Box::new(source))
    }
}

/// Record the operation that failed or the required value that was absent.
pub trait Context<T> {
    /// Describe the failed operation.
    fn context(self, message: impl Into<String>) -> Result<T> where Self: Sized {
        self.with_context(|| message)
    }

    /// Build the description only on failure.
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}

impl<T, E: Into<HostError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| HostError::Rejected(message().into()))
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::HostError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::HostError::from($error))
    };
}

macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::error::bail!($($reason)+)
        }
    };
}

pub(crate) use {bail, ensure};

#[cfg(test)]
mod tests {
    use super::HostError;

    #[derive(Debug, thiserror::Error)]
    #[error("primary cause")]
    struct PrimaryCause;

    #[derive(Debug, thiserror::Error)]
    #[error("cleanup cause")]
    struct CleanupCause;

    #[test]
    fn combined_failure_retains_typed_primary_and_secondary_causes() {
        let primary = HostError::Diagram {
            operation: "render",
            source: Box::new(PrimaryCause),
        };
        let cleanup = HostError::Diagram {
            operation: "close renderer",
            source: Box::new(CleanupCause),
        };
        let combined = HostError::combine(primary, cleanup);

        assert!(combined.diagnostic_message().contains("primary cause"));
        assert!(combined.diagnostic_message().contains("cleanup cause"));
        assert!(matches!(combined.kind(), HostError::Diagram { .. }));
        let HostError::Combined { primary, secondary } = combined else {
            unreachable!();
        };
        assert!(matches!(primary.as_ref(), HostError::Diagram { source, .. } if source.is::<PrimaryCause>()));
        assert!(matches!(&secondary[..], [HostError::Diagram { source, .. }] if source.is::<CleanupCause>()));
    }

    #[test]
    fn nested_context_keeps_combined_diagnostics() {
        let error = HostError::combine(
            HostError::Rejected("operation failed".into()),
            HostError::Rejected("cleanup failed".into()),
        )
        .context("session shutdown");

        assert_eq!(
            error.diagnostic_message(),
            "session shutdown: operation failed\nAdditional failure: cleanup failed"
        );
        assert!(matches!(error.kind(), HostError::Rejected(_)));
    }
}
