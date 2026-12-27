use super::SourceDeclarationRole;

/// Names a declaration and its inclusive, one-based range in a plan signature document.
#[derive(Debug)]
pub struct ReviewSymbol {
    /// Qualified name, including the callable ordinal when signatures repeat.
    pub name: String,
    /// First attached documentation, attribute, or declaration row.
    pub start: usize,
    /// First row of the declaration itself.
    pub signature: usize,
    /// Last row of the declaration.
    pub end: usize,
}

/// Names a declaration in a complete source snapshot by the zero-based rows a review anchors to.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SourceSymbol {
    /// Name qualified by its enclosing declarations, with a `#N` ordinal when an earlier
    /// declaration already has that name.
    pub name: String,
    /// First row, including attached documentation and attributes.
    pub first: usize,
    /// Last row of the signature, before any body or initializer.
    pub signature_last: usize,
    /// Last row of the declaration.
    pub last: usize,
}

/// Find the declaration an authored name refers to.
///
/// An exact qualified name wins when one declaration has it. Otherwise the name must equal the
/// final segment of exactly one declaration, ignoring a `#N` repeat ordinal.
pub fn resolve_symbol<'symbol, Symbol>(
    symbols: &'symbol [Symbol],
    name: &str,
    qualified: impl Fn(&Symbol) -> &str,
) -> Option<&'symbol Symbol> {
    let mut exact = symbols.iter().filter(|symbol| qualified(symbol) == name);
    if let Some(symbol) = exact.next() {
        return exact.next().is_none().then_some(symbol);
    }
    let mut matches = symbols.iter().filter(|symbol| {
        let short = qualified(symbol)
            .rsplit([':', '.'])
            .next()
            .unwrap_or_default();
        let short = short
            .rsplit_once('#')
            .filter(|(_, ordinal)| {
                !ordinal.is_empty() && ordinal.bytes().all(|byte| byte.is_ascii_digit())
            })
            .map_or(short, |(name, _)| name);
        short == name
    });
    let symbol = matches.next()?;
    matches.next().is_none().then_some(symbol)
}

/// One declaration in an exact source snapshot. Coordinates count Unicode code points from one.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SourceDeclaration {
    /// Initial fold state for a Semantic heading, absent for detail-only nodes.
    pub diff_fold_closed: Option<bool>,
    /// Query role used for structure and filtering.
    pub role: SourceDeclarationRole,
    /// Body extent used for declaration folds.
    pub(crate) body_bytes: Option<std::ops::Range<usize>>,
    /// Namespace that qualifies members without producing a review anchor.
    pub(crate) container: bool,
    /// Entry point visible even when its language has private defaults.
    pub entry: bool,
    /// Declaration gated by the language's test marker.
    pub(crate) test: bool,
    /// Include the declaration in review anchors in addition to the callable list.
    pub(crate) review: bool,
    /// Use normalized signature tokens as the declaration identity.
    pub(crate) signature_identity: bool,
    /// Fold a multiline body, initially closed when true.
    pub(crate) fold_closed: Option<bool>,
    /// Name of the declaration that controls visibility in the Public filter.
    pub(crate) visibility_of: Option<String>,
    /// A field whose parent binding makes it ineligible as an executable-body anchor.
    pub nested_binding: bool,
    /// Exact UTF-8 byte extent, including attached documentation and attributes.
    pub source_bytes: std::ops::Range<usize>,
    /// Signature bytes before the executable body or initializer.
    pub signature_bytes: std::ops::Range<usize>,
    /// Body or initializer bytes, including delimiters belonging to this declaration.
    pub detail_bytes: std::ops::Range<usize>,
    /// Native syntax identifies a function or a binding whose value is a function.
    pub callable: bool,
    /// False when parser recovery leaves malformed or missing syntax in this declaration.
    pub syntax_valid: bool,
    pub name: String,
    pub kind: String,
    pub signature: String,
    pub visibility: String,
    pub line: usize,
    pub column: usize,
    pub start_line: usize,
    pub end_line: usize,
    pub range_start_line: usize,
    pub range_start_column: usize,
    pub range_end_line: usize,
    pub range_end_column: usize,
    pub parent: Option<usize>,
    pub depth: usize,
}
