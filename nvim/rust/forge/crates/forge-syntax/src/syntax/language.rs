use std::sync::OnceLock;

use serde::Deserialize;

use super::SyntaxLanguage;
use super::assets::LANGUAGE_SPEC_ASSET;
use super::query::{CompiledQuery, has_assets, source};
use super::rename::BindingProfile;

/// Select a syntax capability provided by a language's bundled queries.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LanguageCapability {
    /// Normalize source rows for diff filters.
    DiffFilters,
    /// Identify lexical owners, bindings, and calls eligible for extraction matching.
    DiffExtractions,
    /// Capture semantic units and parent roles.
    Normalized,
    /// Identify declarations, signatures, and extents.
    Declarations,
    /// Extract module and import evidence.
    Imports,
    /// Extract scopes, bindings, and references for plan validation.
    References,
    /// Identify bodies and values omitted from declaration plans.
    PlanProjection,
}

impl LanguageCapability {
    /// Enumerate the query kinds used by the registry.
    pub(super) const ALL: [Self; 7] = [
        Self::DiffFilters,
        Self::DiffExtractions,
        Self::Normalized,
        Self::Declarations,
        Self::Imports,
        Self::References,
        Self::PlanProjection,
    ];

    /// Get the bundled query kind for this capability.
    pub(super) fn kind(self) -> &'static str {
        match self {
            Self::DiffFilters => "diff_filters",
            Self::DiffExtractions => "diff_extractions",
            Self::Normalized => "normalized",
            Self::Declarations => "declarations",
            Self::Imports => "imports",
            Self::References => "references",
            Self::PlanProjection => "design",
        }
    }
}

/// Language constants used when reading and presenting declaration records.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LanguageSpec {
    /// Select the lexical binding rules used for rename evidence, if supported.
    pub(super) rename_profile: Option<BindingProfile>,
    /// Neovim filetype for inspecting projected source.
    pub filetype: String,
    /// Separator used to join qualified declaration names.
    pub path_separator: String,
    /// Separators between segments of names captured from source.
    pub name_separator: Vec<String>,
    /// Visibility for declarations without explicit or inherited visibility.
    pub default_visibility: String,
    /// Prefixes of leading lines attached to a declaration.
    pub doc_line_prefix: Vec<String>,
    /// Trailing delimiters omitted from callable signatures.
    pub signature_trim_suffix: Vec<String>,
    /// Prefixes that introduce line comments.
    pub comment_line_prefix: Vec<String>,
    /// Delimiter appended to a callable signature to open its body.
    pub block_open: Option<String>,
    /// Token that closes a block.
    pub block_close: String,
    /// Space-separated words excluded from authored symbol names.
    pub keyword: String,
    /// Public row admission for unnamed and unmarked syntax.
    #[serde(default)]
    pub inspection_public_by_default: bool,
    /// Directory whose declarations belong to the test filter.
    pub test_path_component: Option<String>,
    /// Documentation tag that gives a callable parameter its declared type.
    pub parameter_annotation_prefix: Option<String>,
}

impl LanguageSpec {
    /// Get the constants registered for a source language.
    pub fn of(language: SyntaxLanguage) -> Option<&'static Self> {
        LanguageQueries::of(language)
            .spec
            .get_or_init(|| {
                let (_, asset) = LANGUAGE_SPEC_ASSET
                    .iter()
                    .find(|(registered, _)| *registered == language)?;
                match toml::from_str(asset) {
                    Ok(spec) => Some(spec),
                    Err(error) => {
                        eprintln!("Forge {} language spec: {error}", language.name());
                        None
                    }
                }
            })
            .as_ref()
    }
}

/// Cache each structural query independently of other capabilities and highlighting.
pub(super) struct LanguageQueries {
    language: SyntaxLanguage,
    spec: OnceLock<Option<LanguageSpec>>,
    query: [OnceLock<Option<CompiledQuery>>; LanguageCapability::ALL.len()],
}

impl LanguageQueries {
    /// Get the registry entry for a linked grammar.
    pub(super) fn of(language: SyntaxLanguage) -> &'static Self {
        static REGISTRY: OnceLock<Vec<LanguageQueries>> = OnceLock::new();
        let registry = REGISTRY.get_or_init(|| {
            SyntaxLanguage::ALL
                .iter()
                .copied()
                .map(|language| LanguageQueries {
                    language,
                    spec: OnceLock::new(),
                    query: std::array::from_fn(|_| OnceLock::new()),
                })
                .collect()
        });
        &registry[SyntaxLanguage::ALL
            .iter()
            .position(|candidate| *candidate == language)
            .expect("linked grammar is registered")]
    }

    /// Distinguish a resident query from a first compilation.
    pub(super) fn measured(
        &self,
        capability: LanguageCapability,
        budget: &crate::workers::WorkBudget,
    ) -> Option<&CompiledQuery> {
        use crate::profile::Outcome;
        if !budget.profile.enabled() {
            return self.get(capability);
        }
        let timer = budget.profile.measure("syntax.query");
        let slot = LanguageCapability::ALL.iter().position(|item| *item == capability)?;
        let hit = self.query[slot].get().is_some();
        let query = self.get(capability);
        let status = if hit {
            Outcome::Hit
        } else if query.is_some() {
            Outcome::Completed
        } else {
            Outcome::Fallback
        };
        timer.finish(status, usize::from(query.is_some()), 0);
        query
    }

    /// Compile a registered capability once and report an invalid query once.
    pub(super) fn get(&self, capability: LanguageCapability) -> Option<&CompiledQuery> {
        let slot = LanguageCapability::ALL
            .iter()
            .position(|candidate| *candidate == capability)
            .expect("capability is registered");
        self.query[slot]
            .get_or_init(|| {
                let text = source(self.language.name(), capability.kind());
                if text.is_empty() {
                    return None;
                }
                match CompiledQuery::new(&self.language.grammar(), &text) {
                    Ok(query) => Some(query),
                    Err(error) => {
                        eprintln!(
                            "Forge {} {} query: {error:?}",
                            self.language.name(),
                            capability.kind()
                        );
                        None
                    }
                }
            })
            .as_ref()
    }
}

impl SyntaxLanguage {
    /// Check whether a capability has an asset without compiling it.
    pub fn has_query(self, capability: LanguageCapability) -> bool {
        has_assets(self.name(), capability.kind())
    }

    /// Check whether this language supplies a compiled query for a capability.
    pub fn supports(self, capability: LanguageCapability) -> bool {
        LanguageQueries::of(self).get(capability).is_some()
    }
}
