use std::error::Error;

/// Classify failures produced while reading or writing Forge history.
#[derive(Debug, thiserror::Error)]
pub enum StorageError {
    /// A persisted state code has no matching domain value.
    #[error("{0}")]
    UnknownState(#[from] crate::state_code::UnknownStateCode),
    #[error("{0}")]
    FromSql(#[from] rusqlite::types::FromSqlError),
    #[error("{0}")]
    Checkpoint(#[from] forge_checkpoint::CheckpointError),
    #[error("{0}")]
    Git(#[from] forge_git::GitError),
    #[error("{0}")]
    Reply(#[from] std::sync::mpsc::RecvError),
    #[error("{0}")]
    Identity(#[from] forge_provider_api::IdentityError),
    #[error("{0}")]
    HostThread(#[from] forge_provider_api::HostThreadIdentityError),
    #[error("{0}")]
    Usage(#[from] forge_provider_api::UsageReportError),
    #[error("{0}")]
    CheckpointId(#[from] forge_provider_api::CheckpointIdError),
    #[error("{0}")]
    ProviderId(#[from] forge_provider_api::ProviderIdError),
    #[error("{0}")]
    Persist(#[from] tempfile::PersistError),
    #[error("{0}")]
    Value(#[from] serde::de::value::Error),
    /// The application failed to attach its state to a writer or reader.
    #[error("{0}")]
    Owner(#[source] Box<dyn Error + Send + Sync>),
    /// A descendant still owns work that must settle before rollback.
    #[error(transparent)]
    DescendantUnsettled(#[from] crate::exchange::rollback::DescendantUnsettled),
    /// Another operation already owns compaction.
    #[error(transparent)]
    ExistingCompactionOwner(#[from] crate::compaction::ExistingCompactionOwner),
    /// A storage invariant or stored value was invalid.
    #[error("{0}")]
    InvalidState(String),
    /// A batch failed after one or more commands had completed inside its transaction.
    #[error("history batch failed: {source}{secondary}")]
    BatchFailure {
        #[source]
        source: Box<StorageError>,
        secondary: BatchSecondary,
    },
    /// Share one batch failure across every command waiting on that batch.
    #[error(transparent)]
    Shared(SharedStorageFailure),
    /// Add operation context while preserving the underlying storage error type.
    #[error("{message}: {source}")]
    Context {
        message: String,
        source: Box<StorageError>,
    },
    /// An SQLite operation failed.
    #[error("{0}")]
    Sqlite(#[source] rusqlite::Error),
    /// A filesystem operation failed.
    #[error("{0}")]
    Io(#[source] std::io::Error),
    /// A JSON operation failed.
    #[error(transparent)]
    Json(serde_json::Error),
    /// UTF-8 data was invalid when decoding a saved payload.
    #[error(transparent)]
    Utf8(std::string::FromUtf8Error),
    /// Lock acquisition failed before a state file could be inspected.
    #[error(transparent)]
    TryLock(std::fs::TryLockError),
    /// Integer conversion exceeded the destination range.
    #[error(transparent)]
    Integer(std::num::TryFromIntError),
    /// A decimal value could not be parsed.
    #[error(transparent)]
    ParseInteger(std::num::ParseIntError),
    /// A persisted exchange value failed validation.
    #[error(transparent)]
    Exchange(forge_exchange::ExchangeError),
    /// A writer command rollback could not be confirmed.
    #[error("{source}. Could not roll back history command: {rollback}")]
    RollbackFailure {
        rollback: rusqlite::Error,
        #[source]
        source: Box<StorageError>,
    },
    /// A previously unconfirmed write prevents retrying this scope.
    #[error(transparent)]
    HistoryWriteFailure(#[from] crate::writer::HistoryWriteFailure),
}

/// Render independent batch failures without losing their typed values.
#[derive(Debug)]
pub struct BatchSecondary(pub Vec<StorageError>);

/// Expose a shared failure's original type as its standard error source.
#[derive(Clone, Debug)]
pub struct SharedStorageFailure(pub std::sync::Arc<StorageError>);

impl std::fmt::Display for SharedStorageFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self.0.as_ref(), formatter)
    }
}

impl Error for SharedStorageFailure {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        Some(self.0.as_ref())
    }
}

impl From<std::sync::Arc<StorageError>> for StorageError {
    fn from(source: std::sync::Arc<StorageError>) -> Self {
        Self::Shared(SharedStorageFailure(source))
    }
}

impl std::fmt::Display for BatchSecondary {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for failure in &self.0 {
            write!(
                formatter,
                "\nAdditional batch failure: {}",
                failure.chain_display()
            )?;
        }
        Ok(())
    }
}

impl From<crate::database::DatabaseError> for StorageError {
    fn from(error: crate::database::DatabaseError) -> Self {
        match error {
            crate::database::DatabaseError::Sqlite(error) => Self::Sqlite(error),
            crate::database::DatabaseError::Initialization(error) => error,
        }
    }
}

impl From<StorageError> for forge_checkpoint::CheckpointError {
    fn from(error: StorageError) -> Self {
        Self::External {
            operation: "checkpoint storage callback failed".to_owned(),
            source: Box::new(error),
        }
    }
}

impl From<rusqlite::Error> for StorageError {
    fn from(error: rusqlite::Error) -> Self {
        Self::Sqlite(error)
    }
}

impl From<std::io::Error> for StorageError {
    fn from(error: std::io::Error) -> Self {
        Self::Io(error)
    }
}

impl From<serde_json::Error> for StorageError {
    fn from(error: serde_json::Error) -> Self {
        Self::Json(error)
    }
}

impl From<std::string::FromUtf8Error> for StorageError {
    fn from(error: std::string::FromUtf8Error) -> Self {
        Self::Utf8(error)
    }
}

impl From<std::fs::TryLockError> for StorageError {
    fn from(error: std::fs::TryLockError) -> Self {
        Self::TryLock(error)
    }
}

impl From<std::num::TryFromIntError> for StorageError {
    fn from(error: std::num::TryFromIntError) -> Self {
        Self::Integer(error)
    }
}

impl From<std::num::ParseIntError> for StorageError {
    fn from(error: std::num::ParseIntError) -> Self {
        Self::ParseInteger(error)
    }
}

impl From<forge_exchange::ExchangeError> for StorageError {
    fn from(error: forge_exchange::ExchangeError) -> Self {
        Self::Exchange(error)
    }
}

impl StorageError {
    /// Walk the typed source chain from this error to its original cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn Error + 'static)> {
        std::iter::successors(Some(self as &(dyn Error + 'static)), |error| {
            (*error).source()
        })
    }

    /// Render each source while preserving its diagnostic context.
    pub fn chain_display(&self) -> String {
        if let Self::BatchFailure { source, secondary } = self {
            let mut message = source.chain_display();
            for failure in &secondary.0 {
                message.push_str("\nAdditional batch failure: ");
                message.push_str(&failure.chain_display());
            }
            return message;
        }
        if let Self::Shared(source) = self {
            return source.0.chain_display();
        }
        self.chain()
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(": ")
    }
}

/// Add a display context while retaining the concrete storage failure underneath.
pub trait Context<T> {
    /// Attach a message to an error or absent value.
    fn context(self, message: impl Into<String>) -> std::result::Result<T, StorageError>;

    /// Attach lazily formatted context to an error or absent value.
    fn with_context(self, message: impl FnOnce() -> String)
    -> std::result::Result<T, StorageError>;
}

impl<T, E> Context<T> for std::result::Result<T, E>
where
    E: Into<StorageError>,
{
    fn context(self, message: impl Into<String>) -> std::result::Result<T, StorageError> {
        self.map_err(|error| StorageError::Context {
            message: message.into(),
            source: Box::new(error.into()),
        })
    }

    fn with_context(
        self,
        message: impl FnOnce() -> String,
    ) -> std::result::Result<T, StorageError> {
        self.map_err(|error| StorageError::Context {
            message: message(),
            source: Box::new(error.into()),
        })
    }
}

impl<T> Context<T> for Option<T> {
    fn context(self, message: impl Into<String>) -> std::result::Result<T, StorageError> {
        self.ok_or_else(|| StorageError::InvalidState(message.into()))
    }
    fn with_context(
        self,
        message: impl FnOnce() -> String,
    ) -> std::result::Result<T, StorageError> {
        self.ok_or_else(|| StorageError::InvalidState(message()))
    }
}

pub type Result<T, E = StorageError> = std::result::Result<T, E>;

/// Return a typed invalid-state error when a storage invariant fails.
#[macro_export]
macro_rules! ensure {
    ($condition:expr, $error:path) => {
        if !$condition {
            return Err($error.into());
        }
    };
    ($condition:expr, $($message:tt)+) => {
        if !$condition {
            return Err($crate::StorageError::InvalidState(format!($($message)+)));
        }
    };
}

/// Return a typed invalid-state error.
#[macro_export]
macro_rules! bail {
    ($($message:tt)+) => {
        return Err($crate::StorageError::InvalidState(format!($($message)+)))
    };
}

/// Construct a storage error from formatted diagnostic text.
#[macro_export]
macro_rules! storage_error {
    ($($message:tt)+) => {
        $crate::StorageError::InvalidState(format!($($message)+))
    }
}
