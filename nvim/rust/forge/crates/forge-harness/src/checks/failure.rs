use super::CheckState;

#[derive(Debug)]
/// Retains a validated execution category across contextual error propagation.
pub struct CheckFailure {
    pub state: CheckState,
    detail: Box<crate::error::HarnessError>,
}

impl CheckFailure {
    /// Preserves the original diagnostic while assigning its terminal check state.
    pub fn classified(
        state: CheckState,
        detail: impl Into<crate::error::HarnessError>,
    ) -> crate::error::HarnessError {
        Self {
            state,
            detail: Box::new(detail.into()),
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
        std::fmt::Display::fmt(&self.detail, formatter)
    }
}

impl std::error::Error for CheckFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        Some(self.detail.as_ref())
    }
}

/// Preserve an assigned check failure state or classify the receiving boundary's fallback.
pub(crate) fn classify(error: &crate::error::HarnessError, fallback: CheckState) -> CheckState {
    match error.kind() {
        crate::error::HarnessError::CheckFailure(failure) => failure.state,
        crate::error::HarnessError::Io(_) => CheckState::ExecutionError,
        _ => fallback,
    }
}
