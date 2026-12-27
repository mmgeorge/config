//! Exact-source syntax trees share native parsing between highlights and structural context.

mod algorithm;
mod algorithm_diff;
mod assets;
pub(crate) use algorithm::AlgorithmDiagnostic;
pub use algorithm::{
    AlgorithmReference, AlgorithmValidationError, algorithm_reference, algorithm_references,
    validate_algorithm,
};
pub use algorithm_diff::{
    AlgorithmDiffLineKind, algorithm_diff_reference, algorithm_diff_references,
    algorithm_diff_source_for_highlighting, classify_algorithm_diff_line, validate_algorithm_diff,
};
mod cache;
mod configuration;
mod diff;
pub mod normalized;
mod rename;
pub use rename::{RenameReference, RenameReferences};
mod extraction;
pub(crate) use diff::StatementPair;
pub use diff::delimiters_only;
pub use diff::{DiffToken, DiffUnit};
pub use extraction::ExtractionCandidate;
mod declaration;
mod declaration_cache;
mod declaration_contract;
mod highlight;
mod query;
pub use declaration_cache::{Callables, DeclarationAnalysis, Indexed, Positions};
pub use declaration_contract::{ContractDifference, DeclarationContract};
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
    DeclarationImport, DeclarationIndex, DeclarationReference, DeclarationRole, DeclarationSymbol,
    SymbolVisibility,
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
pub use structure::{SourceDeclaration, SourceSymbol, resolve_symbol};

pub use assets::SyntaxLanguage;
pub use highlight::{HunkContext, HighlightedSource, SyntaxCapture, SyntaxFamily, SyntaxPoint, SyntaxRange};
pub use service::{ParseRequest, SourceAnalysis, SyntaxUsage};
pub use tree::{INPUTS, ParsedSource, SourceProvider};

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SyntaxError {
    Query(String),
    Closed,
    Cancelled,
    Deadline,
    WorkerFailed,
    Language(String),
    Source(crate::source::SourceError),
    Pool(crate::workers::PoolError),
}

use crate::workers::JobError;

impl From<JobError> for SyntaxError {
    fn from(error: JobError) -> Self {
        match error {
            JobError::Closed => Self::Closed,
            JobError::Stopped(reason) => service::stop_error(reason),
            JobError::WorkerFailed => Self::WorkerFailed,
            JobError::Pool(error) => Self::Pool(error),
        }
    }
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
            | Self::Cancelled
            | Self::Deadline
            | Self::WorkerFailed
            | Self::Language(_) => None,
        }
    }
}
