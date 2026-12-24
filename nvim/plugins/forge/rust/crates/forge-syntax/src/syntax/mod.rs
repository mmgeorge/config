//! Exact-source syntax trees share native parsing between highlights and structural context.

mod algorithm;
mod algorithm_diff;
mod assets;
pub use algorithm::{
    AlgorithmDiagnostic, AlgorithmInvocation, AlgorithmReference, AlgorithmValidationError,
    algorithm_reference, algorithm_references, validate_algorithm,
};
pub use algorithm_diff::{
    AlgorithmDiffLine, AlgorithmDiffLineKind, algorithm_diff_reference, algorithm_diff_references,
    algorithm_diff_source_for_highlighting, classify_algorithm_diff_line, validate_algorithm_diff,
};
mod cache;
mod configuration;
mod context;
mod diff;
pub mod normalized;
mod rename;
pub use rename::{RenameReference, RenameReferences};
mod extraction;
pub use diff::{DiffToken, DiffUnit, StatementPair, delimiters_only};
pub use extraction::ExtractionCandidate;
mod declaration;
mod declaration_cache;
mod declaration_contract;
mod highlight;
mod query;
pub use declaration_contract::{ContractDeclaration, ContractDifference, DeclarationContract};
pub use declaration_cache::{Callables, DeclarationAnalysis, Indexed, Positions};
mod declaration_calls;
mod declaration_fold;
mod declaration_index;
mod declaration_summary;
mod evidence;
mod extract;
mod imports;
mod language;
mod plan_surrogate;
pub use declaration_calls::{DeclarationCallable, DeclarationCalls};
pub use declaration_fold::{DeclarationFold, DeclarationFolding};
pub use declaration_index::{
    DeclarationImport, DeclarationIndex, DeclarationIndexTiming, DeclarationMemberOwner,
    DeclarationModule, DeclarationReference, DeclarationRole, DeclarationSymbol, SymbolVisibility,
};
pub use declaration_summary::ReviewDeclarationInventory;
pub use extract::SourceDeclarationRole;
pub use language::{LanguageCapability, LanguageSpec, ModuleResolution};
mod visibility;
pub use configuration::ConfigurationFormat;
pub use declaration::{
    DeclarationComment, DeclarationOverview, DeclarationPosition, DeclarationPresentation,
};
pub use visibility::{DeclarationFilter, DeclarationVisibility};
mod outline;
mod service;
mod structure;
mod tree;
pub use outline::{SourceOutline, SourceScope};
pub use structure::{ReviewSymbol, SourceDeclaration, SourceSymbol, resolve_symbol};

pub use assets::SyntaxLanguage;
pub use context::HunkContext;
pub use highlight::{
    HighlightedSource, SyntaxCapture, SyntaxFamily, SyntaxInjection, SyntaxPoint, SyntaxRange,
};
pub use service::{ParseRequest, SourceAnalysis, SyntaxUsage};
pub use tree::{INPUTS, ParsedSource, SourceProvider};

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SyntaxError {
    Query(String),
    Closed,
    Busy,
    Cancelled,
    Deadline,
    WorkerFailed,
    Language(String),
    Source(crate::source::SourceError),
    Pool(crate::workers::PoolError),
}

impl From<crate::source::SourceError> for SyntaxError {
    fn from(source: crate::source::SourceError) -> Self {
        Self::Source(source)
    }
}

impl std::fmt::Display for SyntaxError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Query(message) | Self::Language(message) => formatter.write_str(message),
            Self::Source(error) => std::fmt::Display::fmt(error, formatter),
            Self::Closed => formatter.write_str("syntax analysis is closed"),
            Self::Busy => formatter.write_str("syntax analysis is busy"),
            Self::Cancelled => formatter.write_str("syntax analysis was cancelled"),
            Self::Deadline => formatter.write_str("syntax analysis deadline expired"),
            Self::WorkerFailed => formatter.write_str("syntax analysis worker failed"),
            Self::Pool(error) => write!(formatter, "syntax analysis pool failed: {error}"),
        }
    }
}

impl std::error::Error for SyntaxError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Pool(error) => Some(error),
            Self::Source(error) => Some(error),
            Self::Query(_)
            | Self::Closed
            | Self::Busy
            | Self::Cancelled
            | Self::Deadline
            | Self::WorkerFailed
            | Self::Language(_) => None,
        }
    }
}

#[cfg(test)]
mod error_tests {
    use super::SyntaxError;

    #[test]
    fn syntax_failures_have_stable_error_classification_and_sources() {
        let error = SyntaxError::Pool(crate::workers::PoolError::Busy);
        assert_eq!(
            error.to_string(),
            "syntax analysis pool failed: syntax worker pool is busy"
        );
        assert!(std::error::Error::source(&error).is_some());
    }
}
