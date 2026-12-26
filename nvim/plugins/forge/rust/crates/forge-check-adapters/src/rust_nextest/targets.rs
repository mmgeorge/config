use super::super::AdapterError;
use nextest_metadata::RustTestBinaryKind;

/// Classify Cargo targets independently of library output crate types.
#[derive(Clone, Copy)]
pub(super) enum TargetKind {
    Library,
    ProcMacro,
    Binary,
    Test,
    Example,
    Bench,
}

impl TargetKind {
    /// Normalize metadata's library crate types while excluding build scripts.
    pub(super) fn parse(kinds: &[String]) -> Result<Option<Self>, AdapterError> {
        for kind in kinds {
            let kind = match kind.as_str() {
                "lib" | "rlib" | "dylib" | "cdylib" | "staticlib" => Self::Library,
                "proc-macro" => Self::ProcMacro,
                "bin" => Self::Binary,
                "test" => Self::Test,
                "example" => Self::Example,
                "bench" => Self::Bench,
                "custom-build" => return Ok(None),
                _ => continue,
            };
            return Ok(Some(kind));
        }
        Err(AdapterError::Protocol(format!(
            "unknown Cargo target kinds: {kinds:?}"
        )))
    }

    /// Get nextest's test-binary kind after normalizing Cargo library outputs.
    pub(super) fn binary_kind(self) -> RustTestBinaryKind {
        match self {
            Self::Library => RustTestBinaryKind::LIB,
            Self::ProcMacro => RustTestBinaryKind::PROC_MACRO,
            Self::Binary => RustTestBinaryKind::BIN,
            Self::Test => RustTestBinaryKind::TEST,
            Self::Example => RustTestBinaryKind::EXAMPLE,
            Self::Bench => RustTestBinaryKind::BENCH,
        }
    }
}
