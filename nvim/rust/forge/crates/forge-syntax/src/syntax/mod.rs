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
mod declaration;
mod declaration_contract;
mod highlight;
mod projections;
mod query;
pub use declaration_contract::{ContractDeclaration, ContractDifference, DeclarationContract};
pub use projections::{Callables, DeclarationAnalysis, Indexed, Positions};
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
pub use language::{LanguageCapability, LanguageSpec};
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
    Pool(crate::workers::PoolError),
}
