use tree_sitter::Parser;

use super::declaration::declaration_surrogate;
use super::{ConfigurationFormat, DeclarationOverview, LanguageSpec, SyntaxError};

/// Locates a declaration body in the disposable inspection text.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DeclarationFold {
    /// First attached documentation, attribute, or signature row.
    pub heading: usize,
    /// Opening brace row retained as the native fold summary.
    pub start: usize,
    /// Closing brace row included in the fold.
    pub end: usize,
    /// Initial native fold state before an explicit inspection choice.
    pub closed: bool,
    /// Text appended to the opening row when the body is collapsed.
    pub collapsed_suffix: String,
}

/// Extracts native container folds without changing saved declarations or visibility.
pub struct DeclarationFolding;

impl DeclarationFolding {
    /// Locate multiline Rust and TypeScript declaration bodies in formatted text.
    pub fn analyze(path: &str, text: &str) -> Result<Vec<DeclarationFold>, SyntaxError> {
        DeclarationOverview::parse(path, text)?;
        if ConfigurationFormat::for_path(path).is_some() {
            return Ok(Vec::new());
        }
        let language = DeclarationOverview::language(path)
            .ok_or_else(|| SyntaxError::Language(path.into()))?;
        let Some(spec) = LanguageSpec::of(language) else {
            return Ok(Vec::new());
        };
        let mut parser = Parser::new();
        parser
            .set_language(&language.grammar())
            .map_err(|error| SyntaxError::Query(error.to_string()))?;
        let source = declaration_surrogate(language, text)?;
        let tree = parser
            .parse(&source, None)
            .ok_or_else(|| SyntaxError::Query("declaration fold parsing was cancelled".into()))?;
        let offsets = std::iter::once(0)
            .chain(source.match_indices('\n').map(|(offset, _)| offset + 1))
            .collect::<Vec<_>>();
        let lines = text.lines().collect::<Vec<_>>();
        let entries =
            super::structure::declarations(tree.root_node(), &source, language, &offsets, true);
        let folds = entries
            .into_iter()
            .filter_map(|entry| {
                let body = entry.body_bytes?;
                let closed = entry.fold_closed?;
                let row = |byte| {
                    offsets
                        .partition_point(|&offset| offset <= byte)
                        .saturating_sub(1)
                };
                let start = row(body.start);
                let end = row(body.end);
                if start >= end
                    || !lines
                        .get(start)
                        .is_some_and(|line| line.trim_end().ends_with('{'))
                    || !lines
                        .get(end)
                        .is_some_and(|line| line.trim_start().starts_with(&spec.block_close))
                {
                    return None;
                }
                Some(DeclarationFold {
                    heading: entry.start_line - 1,
                    start,
                    end,
                    closed,
                    collapsed_suffix: format!("...{}", lines[end].trim_start()),
                })
            })
            .collect();
        Ok(folds)
    }
}
