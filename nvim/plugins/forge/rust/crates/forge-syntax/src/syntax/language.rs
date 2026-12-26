use std::sync::OnceLock;

use serde::Deserialize;

use super::assets::LANGUAGE_SPEC_ASSET;
use super::query::{CompiledQuery, has_assets, source};
use super::rename::BindingProfile;
use super::{SyntaxError, SyntaxLanguage};

/// Select a syntax capability provided by a language's bundled queries.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LanguageCapability {
    /// Highlight source tokens.
    Highlights,
    /// Identify embedded languages.
    Injections,
    /// Name enclosing scopes around edits.
    Context,
    /// Normalize source rows for diff filters.
    Filters,
    /// Identify lexical owners, bindings, and calls eligible for extraction matching.
    Extractions,
    /// Capture semantic units and parent roles.
    Units,
    /// Identify declarations, signatures, and extents.
    Declarations,
    /// Extract module and import evidence.
    Imports,
    /// Extract scopes, bindings, and references for plan validation.
    References,
    /// Identify bodies and values omitted from declaration plans.
    Plan,
}

impl LanguageCapability {
    /// Enumerate the query kinds used by the registry.
    pub(crate) const ALL: [Self; 10] = [
        Self::Highlights,
        Self::Injections,
        Self::Context,
        Self::Filters,
        Self::Extractions,
        Self::Units,
        Self::Declarations,
        Self::Imports,
        Self::References,
        Self::Plan,
    ];

    /// Get the bundled query kind for this capability.
    pub(crate) fn kind(self) -> &'static str {
        match self {
            Self::Highlights => "highlights",
            Self::Injections => "injections",
            Self::Context => "context",
            Self::Filters => "filters",
            Self::Extractions => "extractions",
            Self::Units => "units",
            Self::Declarations => "declarations",
            Self::Imports => "imports",
            Self::References => "references",
            Self::Plan => "plan",
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn registered_languages_have_consistent_capabilities() {
        for (index, capability) in LanguageCapability::ALL.into_iter().enumerate() {
            assert_eq!(capability as usize, index);
        }
        for &language in SyntaxLanguage::ALL {
            assert_eq!(SyntaxLanguage::from_name(language.name()), Some(language));
            assert_eq!(LanguageQueries::of(language).language, language);
            let registered = LANGUAGE_SPEC_ASSET
                .iter()
                .any(|(entry, _)| *entry == language);
            let spec = LanguageSpec::of(language);
            assert_eq!(spec.is_some(), registered, "{language:?}");
            if language.has_query(LanguageCapability::Declarations) {
                assert!(
                    spec.is_some(),
                    "{language:?} declarations require a language spec"
                );
            }
            if language.has_query(LanguageCapability::Plan) {
                assert!(
                    language.has_query(LanguageCapability::Declarations),
                    "{language:?}"
                );
            }
        }
    }
}

/// Grammar-specific repairs for declaration and plan parsing.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
pub(super) enum DeclarationProfile {
    Rust,
    Typescript,
    Lua,
}

/// Resolve imports using the source module or its package layout.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum ModuleResolution {
    #[default]
    SourceModule,
    Cargo,
}

impl ModuleResolution {
    /// Select the registered strategy for a repository path.
    pub fn for_path(path: &str) -> Self {
        SyntaxLanguage::for_path(path)
            .and_then(LanguageSpec::of)
            .map(|spec| spec.module_resolution)
            .unwrap_or_default()
    }
}

/// Language constants used when reading and presenting declaration records.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LanguageSpec {
    pub(super) declaration_profile: Option<DeclarationProfile>,
    #[serde(default)]
    module_resolution: ModuleResolution,
    /// Select the lexical binding rules used for rename evidence, if supported.
    pub(super) rename_profile: Option<BindingProfile>,
    /// Separator used to join qualified declaration names.
    pub path_separator: String,
    /// Separators between segments of names captured from source.
    pub(crate) name_separator: Vec<String>,
    /// Visibility for declarations without explicit or inherited visibility.
    pub(crate) default_visibility: String,
    /// Prefixes of leading lines attached to a declaration.
    pub(crate) doc_line_prefix: Vec<String>,
    /// Trailing delimiters omitted from callable signatures.
    pub(crate) signature_trim_suffix: Vec<String>,
    /// Prefixes that introduce line comments.
    pub(crate) comment_line_prefix: Vec<String>,
    /// Delimiter appended to a callable signature to open its body.
    pub block_open: Option<String>,
    /// Token that closes a block.
    pub block_close: String,
    /// Space-separated words excluded from authored symbol names.
    pub keyword: String,
    /// Public row admission for unnamed and unmarked syntax.
    #[serde(default)]
    pub(crate) inspection_public_by_default: bool,
    /// Directory whose declarations belong to the test filter.
    pub(crate) test_path_component: Option<String>,
    /// Documentation tag that gives a callable parameter its declared type.
    pub(crate) parameter_annotation_prefix: Option<String>,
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

/// Cache each registered query independently for a linked grammar.
pub(super) struct LanguageQueries {
    language: SyntaxLanguage,
    spec: OnceLock<Option<LanguageSpec>>,
    query: [OnceLock<Result<Option<CompiledQuery>, SyntaxError>>; LanguageCapability::ALL.len()],
    units_table: OnceLock<Option<super::normalized::UnitsTable>>,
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
                    units_table: OnceLock::new(),
                })
                .collect()
        });
        &registry[language as usize]
    }

    /// Distinguish a cached query from a first compilation.
    pub(super) fn measured(
        &self,
        capability: LanguageCapability,
        budget: &crate::workers::WorkBudget,
    ) -> Option<&CompiledQuery> {
        self.resolve(capability, Some((budget, "syntax.query")))
            .ok()
            .flatten()
    }

    pub(super) fn get(&self, capability: LanguageCapability) -> Option<&CompiledQuery> {
        self.resolve(capability, None).ok().flatten()
    }

    /// Return the precompiled `kind_id` / `field_id` normalization table for this language.
    pub(super) fn units_table(&self) -> Option<&super::normalized::UnitsTable> {
        self.units_table
            .get_or_init(|| {
                let text = source(self.language.name(), LanguageCapability::Units.kind());
                if text.is_empty() {
                    return None;
                }
                super::normalized::UnitsTable::compile(&self.language.grammar(), &text)
            })
            .as_ref()
    }

    /// Share the compiled grammar query across presentation and structural consumers.
    pub(super) fn resolve(
        &self,
        capability: LanguageCapability,
        profile: Option<(&crate::workers::WorkBudget, &'static str)>,
    ) -> Result<Option<&CompiledQuery>, SyntaxError> {
        use crate::profile::Outcome;
        let timer = profile
            .filter(|(budget, _)| budget.profile.enabled())
            .map(|(budget, label)| budget.profile.measure(label));
        let mut status = Outcome::Hit;
        let result = self.query[capability as usize].get_or_init(|| {
            let text = source(self.language.name(), capability.kind());
            if text.is_empty() {
                status = Outcome::Fallback;
                return Ok(None);
            }
            status = Outcome::Completed;
            CompiledQuery::new(&self.language.grammar(), &text)
                .map(Some)
                .inspect_err(|error| {
                    eprintln!(
                        "Forge {} {} query: {error:?}",
                        self.language.name(),
                        capability.kind()
                    );
                })
        });
        if let Some(timer) = timer {
            timer.finish(
                if result.is_err() {
                    Outcome::Failed
                } else {
                    status
                },
                usize::from(matches!(result, Ok(Some(_)))),
                0,
            );
        }
        result.as_ref().map(Option::as_ref).map_err(Clone::clone)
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
