use super::CheckState;

#[derive(Debug)]
/// Retains a validated execution category across contextual error propagation.
pub(crate) struct CheckFailure {
    pub state: CheckState,
    detail: crate::error::HarnessError,
}

impl CheckFailure {
    /// Preserves the original diagnostic while assigning its terminal check state.
    pub fn classified(state: CheckState, detail: impl Into<crate::error::HarnessError>) -> crate::error::HarnessError {
        Self {
            state,
            detail: detail.into(),
        }
        .into()
    }

    /// Separates an unavailable executable from failures in process ownership or operating-system I/O.
    pub fn launch(error: std::io::Error) -> crate::error::HarnessError {
        let state = if error.kind() == std::io::ErrorKind::NotFound {
            CheckState::Blocked
        } else {
            CheckState::ExecutionError
        };
        Self::classified(state, error)
    }
}

impl std::fmt::Display for CheckFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{:#}", self.detail)
    }
}

impl std::error::Error for CheckFailure {}

/// Preserve an assigned check failure state or classify the receiving boundary's fallback.
pub(crate) fn classify(error: &crate::error::HarnessError, fallback: CheckState) -> CheckState {
    match error.kind() {
        crate::error::HarnessError::CheckFailure(failure) => failure.state,
        crate::error::HarnessError::Io(_) => CheckState::ExecutionError,
        _ => fallback,
    }
}
