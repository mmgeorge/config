//! Failures at the forge-checkpoint boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum CheckpointError {
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}")]
    Context { message: String, source: Box<Self> },
    /// An operation failed with a source outside the checkpoint error conversions.
    #[error("{operation}: {source}")]
    External {
        operation: String,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
    },
    /// The reusable checkpoint cache lock was poisoned.
    #[error("checkpoint cache lock was poisoned")]
    CachePoisoned,
    /// The operation failed and one or more independent cleanup steps also failed.
    #[error("{primary} ({} additional failures)", .secondary.len())]
    Combined {
        #[source]
        primary: Box<Self>,
        secondary: Vec<Self>,
    },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Utf8(#[from] std::str::Utf8Error),
    #[error("{0}")]
    FromUtf8(#[from] std::string::FromUtf8Error),
    #[error("{0}")]
    ParseInt(#[from] std::num::ParseIntError),
    #[error("{0}")]
    TryFromInt(#[from] std::num::TryFromIntError),
    #[error("{0}")]
    Git(#[source] Box<forge_git::GitError>),
    /// The repository read pool could not admit the checkpoint operation.
    #[error("{0}")]
    ReadAdmission(#[from] forge_git::read_pool::ReadAdmissionError),
    /// Checkpoint bytes could not be represented as a source version.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
    /// The captured path did not belong to the expected root.
    #[error("{0}")]
    StripPrefix(#[from] std::path::StripPrefixError),
    /// The checkpoint buffer could not reserve space for the captured object.
    #[error("{0}")]
    Reserve(#[from] std::collections::TryReserveError),
    /// Windows could not provide file identity information for the captured object.
    #[cfg(windows)]
    #[error("{0}")]
    WindowsFileIdentity(#[from] windows::core::Error),
    /// A Git operation stopped after the checkpoint owner rejected further work.
    #[error("{source}\nGit operation: {git}")]
    CaptureInterrupted {
        source: Box<Self>,
        git: Box<forge_git::GitError>,
    },
    #[error("{0}")]
    Persist(#[from] tempfile::PersistError),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = CheckpointError> = std::result::Result<T, E>;

impl CheckpointError {
    /// Preserve an external failure while adding an operation label.
    pub(crate) fn external(
        operation: impl Into<String>,
        source: impl std::error::Error + Send + Sync + 'static,
    ) -> Self {
        Self::External {
            operation: operation.into(),
            source: Box::new(source),
        }
    }

    /// Keep the primary operation failure and every independent cleanup failure.
    pub(crate) fn combine<T>(result: Result<T>, mut secondary: Vec<Self>) -> Result<T> {
        match result {
            Err(primary) if secondary.is_empty() => Err(primary),
            Err(primary) => Err(Self::Combined {
                primary: Box::new(primary),
                secondary,
            }),
            Ok(value) if secondary.is_empty() => Ok(value),
            Ok(_) => {
                let primary = secondary.remove(0);
                if secondary.is_empty() {
                    Err(primary)
                } else {
                    Err(Self::Combined {
                        primary: Box::new(primary),
                        secondary,
                    })
                }
            }
        }
    }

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

    /// Visit the primary error and each independent cause retained by an aggregate.
    pub fn failures(&self) -> Vec<&(dyn std::error::Error + 'static)> {
        fn collect<'error>(
            error: &'error CheckpointError,
            failures: &mut Vec<&'error (dyn std::error::Error + 'static)>,
        ) {
            failures.push(error);
            match error {
                CheckpointError::Combined { primary, secondary } => {
                    collect(primary, failures);
                    for error in secondary {
                        collect(error, failures);
                    }
                }
                CheckpointError::Context { source, .. } => collect(source, failures),
                CheckpointError::CaptureInterrupted { source, git } => {
                    collect(source, failures);
                    failures.push(git.as_ref());
                }
                _ => {}
            }
        }
        let mut failures = Vec::new();
        collect(self, &mut failures);
        failures
    }
}

impl From<forge_git::GitError> for CheckpointError {
    fn from(source: forge_git::GitError) -> Self {
        Self::Git(Box::new(source))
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

impl<T, E: Into<CheckpointError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| CheckpointError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::CheckpointError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::CheckpointError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::CheckpointError::from($error))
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

#[cfg(test)]
mod test {
    use super::CheckpointError;

    #[test]
    fn combine_retains_primary_and_secondary_sources() {
        let primary = CheckpointError::Io(std::io::Error::other("capture failed"));
        let secondary = CheckpointError::Io(std::io::Error::other("receipt failed"));
        let result = CheckpointError::combine::<()>(Err(primary), vec![secondary]);
        let error = result.unwrap_err();
        let failures = error.failures();

        assert!(matches!(
            failures[1].downcast_ref::<CheckpointError>(),
            Some(CheckpointError::Io(_))
        ));
        assert!(matches!(
            failures[2].downcast_ref::<CheckpointError>(),
            Some(CheckpointError::Io(_))
        ));
        assert_eq!(failures[1].to_string(), "capture failed");
        assert_eq!(failures[2].to_string(), "receipt failed");
    }
}
