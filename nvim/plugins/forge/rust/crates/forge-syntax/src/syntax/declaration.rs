use std::collections::HashMap;

use std::sync::Arc;
use tree_sitter::Node;

use super::extract::{DeclarationFacts, attached_row};
use super::imports::{ImportSet, ImportStatement};
pub(super) use super::plan_surrogate::declaration_surrogate;
use super::plan_surrogate::{
    PlanSurrogate, declaration_tree, for_language, source_declaration_tree,
};

use super::structure::ReviewSymbol;
use super::{DeclarationCalls, ConfigurationFormat, SyntaxError, SyntaxLanguage};
use super::{LanguageCapability, LanguageSpec};

/// Extracts and validates body-free declarations using the bundled source grammars.
pub struct DeclarationOverview;

impl DeclarationOverview {
    /// Get type and callable anchors in source order using the plan's declaration grammar.
    pub fn review_symbols(path: &str, overview: &str) -> Option<Vec<ReviewSymbol>> {
        if super::ConfigurationFormat::for_path(path).is_some() {
            return Some(Vec::new());
        }
        let language = Self::language(path)?;
        let source = declaration_surrogate(language, overview).ok()?;
        let tree = declaration_tree(language, &source).ok()?;
        let root = tree.root_node();
        if root.has_error() {
            return None;
        }
        let entries = tree.signatures().ok()?;
        let separator = LanguageSpec::of(language)?.path_separator.as_str();
        let mut symbols = Vec::new();
        for entry in entries
            .iter()
            .filter(|entry| entry.role.is_review_type() || entry.review)
        {
            let mut names = vec![entry.name.as_str()];
            let mut parent = entry.parent;
            while let Some(index) = parent {
                let entry = &entries[index];
                if entry.callable || entry.role.is_review_type() || entry.container {
                    names.push(entry.name.as_str());
                }
                parent = entry.parent;
            }
            names.reverse();
            symbols.push(ReviewSymbol {
                name: names.join(separator),
                start: entry.start_line,
                signature: entry.range_start_line,
                end: entry.end_line,
            });
        }
        for callable in DeclarationCalls::from_tree(&source, language, &tree).ok()? {
            symbols.push(ReviewSymbol {
                name: callable.owner,
                start: callable.heading_line as usize,
                signature: callable.line as usize,
                end: callable.end_line as usize,
            });
        }
        symbols.sort_by_key(|symbol| symbol.start);
        Some(symbols)
    }

    /// Extract native comments without interpreting markers inside string values.
    /// Body-free signatures tolerate grammar errors. Unsupported paths yield no comments.
    pub fn comments(path: &str, text: &str) -> Result<Vec<DeclarationComment>, SyntaxError> {
        if ConfigurationFormat::for_path(path) == Some(ConfigurationFormat::Xml) {
            return xml_comments(text);
        }
        let Some(language) = Self::language(path) else {
            return Ok(Vec::new());
        };
        let tree = super::tree::acquire(language, text)?;
        let mut comment = Vec::new();
        let mut pending = vec![tree.root_node()];
        while let Some(node) = pending.pop() {
            if node.kind().contains("comment") {
                comment.push(DeclarationComment {
                    position: DeclarationPosition {
                        line: node.start_position().row as u32 + 1,
                        column: node.start_position().column as u32,
                    },
                    text: text[node.byte_range()].to_owned(),
                });
            } else {
                let mut cursor = node.walk();
                pending.extend(node.named_children(&mut cursor));
            }
        }
        comment.sort_unstable_by_key(|comment| (comment.position.line, comment.position.column));
        Ok(comment)
    }

    /// Locate a saved declaration token in the current inspection presentation.
    pub fn display_position(
        path: &str,
        saved: &str,
        source: DeclarationPosition,
    ) -> Result<DeclarationPosition, SyntaxError> {
        let presentation = Self::present(path, saved)?;
        let language = Self::language(path).ok_or_else(|| SyntaxError::Language(path.into()))?;
        let saved_tokens = layout_tokens(language, saved)?;
        let displayed_tokens = layout_tokens(language, &presentation.text)?;
        let identity = saved_tokens
            .iter()
            .find(|(_, (position, _))| *position == source)
            .map(|(identity, _)| identity)
            .ok_or_else(|| SyntaxError::Query("saved declaration token is unavailable".into()))?;
        displayed_tokens
            .get(identity)
            .map(|(position, _)| *position)
            .ok_or_else(|| {
                SyntaxError::Query("declaration token is hidden in the presentation".into())
            })
    }
    /// Match saved token starts to an existing declaration layout in one pass.
    /// Omit tokens that have no counterpart in the formatted text.
    pub fn display_positions(
        path: &str,
        saved: &str,
        displayed: &str,
    ) -> Result<HashMap<DeclarationPosition, DeclarationPosition>, SyntaxError> {
        let language = Self::language(path).ok_or_else(|| SyntaxError::Language(path.into()))?;
        let saved_tokens = layout_tokens(language, saved)?;
        let displayed_tokens = layout_tokens(language, displayed)?;
        Ok(saved_tokens
            .iter()
            .filter_map(|(identity, (source, _))| {
                let (position, _) = displayed_tokens.get(identity)?;
                Some((*source, *position))
            })
            .collect())
    }

    /// Map a selected rendered token to its saved declaration position.
    pub fn token_position(
        path: &str,
        saved: &str,
        anchor: DeclarationPosition,
        row: &str,
        column: usize,
    ) -> Result<DeclarationPosition, SyntaxError> {
        let presentation = Self::present(path, saved)?;
        let language = Self::language(path).ok_or_else(|| SyntaxError::Language(path.into()))?;
        let saved_tokens = layout_tokens(language, saved)?;
        let displayed_tokens = layout_tokens(language, &presentation.text)?;
        let display_row = presentation
            .source
            .iter()
            .enumerate()
            .find(|(index, position)| {
                **position == Some(anchor) && presentation.text.lines().nth(*index) == Some(row)
            })
            .or_else(|| {
                presentation
                    .source
                    .iter()
                    .enumerate()
                    .find(|(_, position)| **position == Some(anchor))
            })
            .map(|(index, _)| index as u32 + 1);
        if let Some(display_row) = display_row {
            for (identity, (position, token)) in displayed_tokens.iter() {
                if position.line == display_row
                    && position.column as usize <= column
                    && column < position.column as usize + token.len()
                    && let Some((source, _)) = saved_tokens.get(identity)
                {
                    return Ok(*source);
                }
            }
        }
        Err(SyntaxError::Query(
            "cursor is not on a mapped declaration token".into(),
        ))
    }
    /// Admit source declarations and complete configuration documents independently of highlighting.
    pub fn supports(path: &str) -> bool {
        ConfigurationFormat::for_path(path).is_some() || Self::language(path).is_some()
    }

    /// Identify the language of a supported declaration or configuration path.
    pub fn language_id(path: &str) -> &'static str {
        ConfigurationFormat::for_path(path)
            .map(ConfigurationFormat::name)
            .or_else(|| Self::language(path).map(SyntaxLanguage::name))
            .unwrap_or("text")
    }

    /// Return the bundled highlighting language when one exists for an admitted path.
    pub fn language(path: &str) -> Option<SyntaxLanguage> {
        if let Some(format) = ConfigurationFormat::for_path(path) {
            return match format {
                ConfigurationFormat::Json | ConfigurationFormat::Jsonc => {
                    Some(SyntaxLanguage::Json)
                }
                ConfigurationFormat::Toml => Some(SyntaxLanguage::Toml),
                ConfigurationFormat::Yaml => Some(SyntaxLanguage::Yaml),
                ConfigurationFormat::Xml | ConfigurationFormat::Gitignore => None,
            };
        }
        SyntaxLanguage::for_path(path)
            .filter(|language| language.supports(LanguageCapability::Plan))
    }

    /// Extract source declarations while excluding executable bodies and initializers.
    pub fn extract(path: &str, source: &str) -> Result<String, SyntaxError> {
        Self::extract_overview(path, source, false, source_declaration_tree)
    }

    fn extract_overview(
        path: &str,
        source: &str,
        formatted: bool,
        parse_tree: fn(
            SyntaxLanguage,
            &str,
        ) -> Result<std::sync::Arc<super::ParsedSource>, SyntaxError>,
    ) -> Result<String, SyntaxError> {
        if let Some(config) = ConfigurationFormat::for_path(path) {
            config.validate(path, source)?;
            return Ok(source.to_owned());
        }
        let language = Self::language(path).ok_or_else(|| {
            SyntaxError::Query(format!("unsupported declaration language: {path}"))
        })?;
        let tree = parse_tree(language, source)?;
        let mut invalid = tree.root_node();
        if invalid.has_error() {
            while !invalid.is_error() && !invalid.is_missing() {
                let mut cursor = invalid.walk();
                let Some(child) = invalid.children(&mut cursor).find(Node::has_error) else {
                    break;
                };
                invalid = child;
            }
            let position = invalid.start_position();
            let reason = if invalid.is_missing() {
                format!("missing `{}`", invalid.kind())
            } else {
                "unexpected syntax".to_owned()
            };
            return Err(SyntaxError::Query(format!(
                "{path}:{}:{}: {reason}",
                position.row + 1,
                position.column + 1,
            )));
        }
        Self::write_overview(source, formatted, language, &tree)
    }

    fn write_overview(
        source: &str,
        formatted: bool,
        language: SyntaxLanguage,
        tree: &super::ParsedSource,
    ) -> Result<String, SyntaxError> {
        let compiled = super::language::LanguageQueries::of(language)
            .get(LanguageCapability::Plan)
            .ok_or_else(|| SyntaxError::Language(language.name().into()))?;
        let query = &compiled.query;
        let budget = super::tree::budget();
        let root = tree.root_node();
        let mut design = HashMap::new();
        for matched in tree.overview_facts.matches(tree, compiled, &budget)? {
            budget.check().map_err(super::service::stop_error)?;
            let capture = |name| {
                matched
                    .captures()
                    .iter()
                    .find(|capture| query.capture_names()[capture.index as usize] == name)
                    .map(|capture| capture.node)
            };
            for role in ["design.callable", "design.value"] {
                if let Some(node) = capture(role) {
                    let entry = design
                        .entry(node.id())
                        .or_insert_with(DesignCapture::default);
                    entry.role = Some(role);
                    entry.body = capture("design.body").or(entry.body);
                    entry.value = capture("design.initializer").or(entry.value);
                }
            }
        }
        let imports = ImportSet::extract(tree, source, language, &super::tree::budget())?;
        let writer = OverviewWriter {
            source,
            facts: DeclarationFacts::read(tree, source, language, &super::tree::budget())?,
            design,
            imports: imports
                .statement
                .into_iter()
                .map(|entry| (entry.node.id(), entry))
                .collect(),
            surrogate: for_language(language),
            spec: LanguageSpec::of(language)
                .ok_or_else(|| SyntaxError::Language(language.name().into()))?,
        };
        let nodes = root
            .named_children(&mut root.walk())
            .filter(|node| {
                writer
                    .facts
                    .node
                    .get(&node.id())
                    .is_some_and(|record| record.flag("trivia") || record.flag("overview.root"))
                    || writer
                        .imports
                        .get(&node.id())
                        .is_some_and(|entry| entry.group_in_overview)
            })
            .collect::<Vec<_>>();
        let output = if formatted {
            writer.group(&nodes, None)
        } else {
            writer.unformatted(&nodes)
        };
        Ok(normalize(&output))
    }

    /// Admit signature-only text without changing its persisted layout.
    pub fn parse(path: &str, overview: &str) -> Result<String, SyntaxError> {
        if overview.contains('\0') {
            return Err(SyntaxError::Query(
                "declaration overview contains NUL".into(),
            ));
        }
        if let Some(config) = ConfigurationFormat::for_path(path) {
            config.validate(path, overview)?;
            return Ok(overview.to_owned());
        }
        let language = Self::language(path).ok_or_else(|| {
            SyntaxError::Query(format!("unsupported declaration language: {path}"))
        })?;
        let canonical = normalize(overview);
        let surrogate = declaration_surrogate(language, &canonical)?;
        let declarations = Self::extract_overview(path, &surrogate, false, declaration_tree)?;
        if declarations
            .chars()
            .filter(|character| !character.is_whitespace())
            .collect::<String>()
            != canonical
                .chars()
                .filter(|character| !character.is_whitespace())
                .collect::<String>()
        {
            return Err(SyntaxError::Query(format!(
                "{path}: only declarations, documentation, and signature-only functions are allowed. Remove function bodies, initializers, and executable statements. Expected:\n{declarations}"
            )));
        }
        Ok(overview.to_owned())
    }

    /// Format an admitted document and derive navigation positions without changing it.
    pub fn present(path: &str, overview: &str) -> Result<DeclarationPresentation, SyntaxError> {
        Self::parse(path, overview)?;
        if ConfigurationFormat::for_path(path).is_some() {
            return Ok(DeclarationPresentation {
                text: overview.to_owned(),
                source: overview
                    .lines()
                    .enumerate()
                    .map(|(row, _)| {
                        Some(DeclarationPosition {
                            line: row as u32 + 1,
                            column: 0,
                        })
                    })
                    .collect(),
            });
        }
        let language = Self::language(path).ok_or_else(|| {
            SyntaxError::Query(format!("unsupported declaration language: {path}"))
        })?;
        let text = Self::format(path, overview)?;
        let original = layout_tokens(language, overview)?;
        let formatted = layout_tokens(language, &text)?;
        let mut source = vec![None; text.lines().count()];
        let mut formatted = formatted.iter().collect::<Vec<_>>();
        formatted.sort_by_key(|(_, (position, _))| (position.line, position.column));
        for (identity, (position, contents)) in formatted {
            let Some((saved, saved_contents)) = original.get(identity) else {
                continue;
            };
            if contents != saved_contents {
                continue;
            }
            for offset in 0..contents.lines().count().max(1) {
                let row = position.line as usize - 1 + offset;
                let Some(target) = source.get_mut(row) else {
                    continue;
                };
                let mapped = DeclarationPosition {
                    line: saved.line + offset as u32,
                    column: if offset == 0 { saved.column } else { 0 },
                };
                if target.is_none() {
                    *target = Some(mapped);
                }
            }
        }
        Ok(DeclarationPresentation { text, source })
    }

    /// Canonicalize declarations using a preferred line width without modifying source files.
    /// Zero uses one column. Indivisible syntax and literal text may exceed the preference.
    pub fn format_with_width(
        path: &str,
        overview: &str,
        line_width: usize,
    ) -> Result<String, SyntaxError> {
        let line_width = line_width.max(1);
        Self::parse(path, overview)?;
        if ConfigurationFormat::for_path(path).is_some() {
            return Ok(overview.to_owned());
        }
        let language = Self::language(path).unwrap();
        let text = Self::format(path, overview)?;
        let text = wrap_parameters(language, &text, line_width)?;
        let text = format_indentation(language, &text)?;
        let text = wrap_comments(language, &text, line_width)?;
        Self::parse(path, &text)?;
        Ok(text)
    }

    fn format(path: &str, overview: &str) -> Result<String, SyntaxError> {
        let language = Self::language(path).unwrap();
        let text = Self::extract_overview(
            path,
            &declaration_surrogate(language, overview)?,
            true,
            declaration_tree,
        )?;
        format_indentation(language, &text)
    }
}

/// Locates a token in the saved declaration document, independently of display layout.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct DeclarationPosition {
    /// One-based line in the saved text.
    pub line: u32,
    /// Zero-based byte column in the saved text.
    pub column: u32,
}

/// Retains a source comment and its location independently of display formatting.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DeclarationComment {
    /// Start of the comment marker in the saved declaration text.
    pub position: DeclarationPosition,
    /// Complete comment text, including its native delimiters.
    pub text: String,
}

/// Holds disposable formatted text and its mapping to the saved declaration document.
pub struct DeclarationPresentation {
    /// Text formatted with the current inspection rules.
    pub text: String,
    /// Saved text positions for display rows, with no target for inserted blank rows.
    pub source: Vec<Option<DeclarationPosition>>,
}

fn xml_comments(text: &str) -> Result<Vec<DeclarationComment>, SyntaxError> {
    let document = roxmltree::Document::parse_with_options(
        text,
        roxmltree::ParsingOptions {
            allow_dtd: true,
            ..Default::default()
        },
    )
    .map_err(|error| SyntaxError::Query(error.to_string()))?;
    let line_start = std::iter::once(0)
        .chain(
            text.bytes()
                .enumerate()
                .filter_map(|(offset, byte)| (byte == b'\n').then_some(offset + 1)),
        )
        .collect::<Vec<_>>();
    let mut comment = Vec::new();
    for node in document.descendants().filter(|node| node.is_comment()) {
        let range = node.range();
        let line = line_start.partition_point(|offset| *offset <= range.start) - 1;
        comment.push(DeclarationComment {
            position: DeclarationPosition {
                line: line as u32 + 1,
                column: (range.start - line_start[line]) as u32,
            },
            text: text[range].to_owned(),
        });
    }
    Ok(comment)
}

fn formatting_tree(
    language: SyntaxLanguage,
    text: &str,
) -> Result<std::sync::Arc<super::ParsedSource>, SyntaxError> {
    let tree = declaration_tree(language, &declaration_surrogate(language, text)?)?;
    if tree.root_node().has_error() {
        return Err(SyntaxError::Query(
            "invalid declaration formatting input".into(),
        ));
    }
    Ok(tree)
}

fn wrap_parameters(
    language: SyntaxLanguage,
    text: &str,
    line_width: usize,
) -> Result<String, SyntaxError> {
    let tree = formatting_tree(language, text)?;
    let lines = text.lines().collect::<Vec<_>>();
    let mut offsets = Vec::new();
    let mut offset = 0;
    for line in &lines {
        offsets.push(offset);
        offset += line.len() + 1;
    }
    let mut replacement = Vec::new();
    collect_parameters(
        tree.root_node(),
        text,
        &lines,
        &offsets,
        line_width,
        &mut replacement,
    );
    replacement.sort_by_key(|(start, _, _)| std::cmp::Reverse(*start));
    let mut output = text.to_owned();
    for (start, end, contents) in replacement {
        output.replace_range(start..end, &contents);
    }
    Ok(output)
}

fn collect_parameters(
    node: Node<'_>,
    text: &str,
    lines: &[&str],
    offsets: &[usize],
    line_width: usize,
    replacement: &mut Vec<(usize, usize, String)>,
) {
    if matches!(node.kind(), "parameters" | "formal_parameters") {
        let first = node.start_position();
        let last = node.end_position();
        if first.row == last.row
            && lines
                .get(first.row)
                .is_some_and(|line| line.chars().count() > line_width)
        {
            let start = offsets[first.row] + first.column;
            let end = offsets[last.row] + last.column;
            if end <= text.len()
                && text.get(start..start + 1) == Some("(")
                && text.get(end - 1..end) == Some(")")
            {
                let mut walk = node.walk();
                let children = node.children(&mut walk).collect::<Vec<_>>();
                if !children
                    .iter()
                    .any(|child| child.kind().contains("comment"))
                {
                    let mut parts = Vec::new();
                    let mut cursor = start + 1;
                    for child in children.iter().filter(|child| child.kind() == ",") {
                        let comma = offsets[first.row] + child.start_position().column;
                        parts.push(text[cursor..comma + 1].trim());
                        cursor = comma + 1;
                    }
                    let final_part = text[cursor..end - 1].trim();
                    if !final_part.is_empty() {
                        parts.push(final_part);
                    }
                    if !parts.is_empty() {
                        replacement.push((start, end, format!("(\n{}\n)", parts.join("\n"))));
                    }
                }
            }
        }
        return;
    }
    if node.kind().contains("string")
        || node.kind().contains("template")
        || node.kind().contains("comment")
    {
        return;
    }
    let mut walk = node.walk();
    for child in node.children(&mut walk) {
        collect_parameters(child, text, lines, offsets, line_width, replacement);
    }
}

fn collect_comment_rows(node: Node<'_>, rows: &mut std::collections::HashSet<usize>) {
    if matches!(node.kind(), "line_comment" | "comment") {
        let first = node.start_position();
        let last = node.end_position();
        if first.row == last.row || last.row == first.row + 1 && last.column == 0 {
            rows.insert(first.row);
        }
        return;
    }
    if node.kind().contains("string")
        || node.kind().contains("template")
        || node.kind() == "block_comment"
    {
        return;
    }
    let mut walk = node.walk();
    for child in node.children(&mut walk) {
        collect_comment_rows(child, rows);
    }
}

fn wrap_comments(
    language: SyntaxLanguage,
    text: &str,
    line_width: usize,
) -> Result<String, SyntaxError> {
    let tree = formatting_tree(language, text)?;
    let mut rows = std::collections::HashSet::new();
    collect_comment_rows(tree.root_node(), &mut rows);
    let mut output = Vec::new();
    let mut paragraph = String::new();
    let mut prefix = String::new();
    let mut fenced = false;
    for (row, line) in text.lines().enumerate() {
        let trimmed = line.trim_start();
        let marker = ["///", "//!", "//", "--"]
            .into_iter()
            .find(|marker| trimmed.starts_with(marker));
        let Some(marker) = marker.filter(|_| rows.contains(&row)) else {
            flush_comment(&mut output, &mut paragraph, &prefix, line_width);
            output.push(line.to_owned());
            fenced = false;
            continue;
        };
        let contents = &trimmed[marker.len()..];
        let content = contents.trim();
        let next_prefix = format!("{}{} ", &line[..line.len() - trimmed.len()], marker);
        let fence = content.starts_with("```") || content.starts_with("~~~");
        let structured = content.is_empty()
            || fenced
            || fence
            || contents.starts_with("    ")
            || content.starts_with(['@', '#', '|', '-', '*', '>', '[', '<'])
            || content
                .chars()
                .next()
                .is_some_and(|character| character.is_ascii_digit());
        if prefix != next_prefix || structured {
            flush_comment(&mut output, &mut paragraph, &prefix, line_width);
        }
        prefix = next_prefix;
        if structured {
            output.push(line.to_owned());
            if fence {
                fenced = !fenced;
            }
        } else {
            if !paragraph.is_empty() {
                paragraph.push(' ');
            }
            paragraph.push_str(content);
        }
    }
    flush_comment(&mut output, &mut paragraph, &prefix, line_width);
    Ok(normalize(&output.join("\n")))
}

fn flush_comment(
    output: &mut Vec<String>,
    paragraph: &mut String,
    prefix: &str,
    line_width: usize,
) {
    if paragraph.is_empty() {
        return;
    }
    let mut line = prefix.to_owned();
    let mut inline_code = false;
    let mut word = String::new();
    let mut words = Vec::new();
    for part in paragraph.split_whitespace() {
        if !word.is_empty() {
            word.push(' ');
        }
        word.push_str(part);
        if part.chars().filter(|character| *character == '`').count() % 2 == 1 {
            inline_code = !inline_code;
        }
        if !inline_code {
            words.push(std::mem::take(&mut word));
        }
    }
    if !word.is_empty() {
        words.push(word);
    }
    for word in words {
        if line.len() > prefix.len() && line.chars().count() + 1 + word.chars().count() > line_width
        {
            output.push(line);
            line = prefix.to_owned();
        }
        if line.len() > prefix.len() {
            line.push(' ');
        }
        line.push_str(&word);
    }
    output.push(line);
    paragraph.clear();
}

pub(super) type LayoutTokenMap =
    std::collections::BTreeMap<Vec<(u16, usize)>, (DeclarationPosition, String)>;

fn layout_tokens(language: SyntaxLanguage, text: &str) -> Result<Arc<LayoutTokenMap>, SyntaxError> {
    let input = super::tree::acquire(language, text)?;
    input
        .layout
        .get_or_try_init(|| build_tokens(language, text).map(Arc::new))
        .cloned()
}

fn build_tokens(language: SyntaxLanguage, text: &str) -> Result<LayoutTokenMap, SyntaxError> {
    let surrogate = declaration_surrogate(language, text)?;
    let tree = declaration_tree(language, &surrogate)?;
    let lengths = text.lines().map(str::len).collect::<Vec<_>>();
    let mut tokens = std::collections::BTreeMap::new();
    collect_tokens(
        tree.root_node(),
        &surrogate,
        &lengths,
        &mut Vec::new(),
        &mut tokens,
    );
    Ok(tokens)
}

fn collect_tokens(
    node: Node<'_>,
    text: &str,
    lengths: &[usize],
    identity: &mut Vec<(u16, usize)>,
    tokens: &mut LayoutTokenMap,
) {
    if node.child_count() == 0
        || matches!(node.kind(), "line_comment" | "block_comment" | "comment")
        || node.kind().contains("string")
        || node.kind().contains("template")
    {
        let start = node.start_position();
        if start.column < lengths.get(start.row).copied().unwrap_or(0) {
            let contents = &text[node.byte_range()];
            let contents = if matches!(node.kind(), "line_comment" | "block_comment" | "comment") {
                contents
                    .lines()
                    .map(str::trim)
                    .collect::<Vec<_>>()
                    .join("\n")
            } else {
                contents.to_owned()
            };
            tokens.insert(
                identity.clone(),
                (
                    DeclarationPosition {
                        line: start.row as u32 + 1,
                        column: start.column as u32,
                    },
                    contents,
                ),
            );
        }
        return;
    }
    let mut occurrence = HashMap::<u16, usize>::new();
    let mut walk = node.walk();
    for child in node.children(&mut walk) {
        let ordinal = occurrence.entry(child.kind_id()).or_default();
        identity.push((child.kind_id(), *ordinal));
        *ordinal += 1;
        collect_tokens(child, text, lengths, identity, tokens);
        identity.pop();
    }
}

fn format_indentation(language: SyntaxLanguage, text: &str) -> Result<String, SyntaxError> {
    let surrogate = declaration_surrogate(language, text)?;
    let tree = declaration_tree(language, &surrogate)?;
    if tree.root_node().has_error() {
        return Err(SyntaxError::Query(
            "invalid formatted declaration syntax".into(),
        ));
    }
    let mut delimiters = Vec::new();
    let mut literal_rows = std::collections::HashSet::new();
    collect_layout(tree.root_node(), &mut delimiters, &mut literal_rows);
    delimiters.sort_unstable();
    let mut depth = 0usize;
    let mut cursor = 0usize;
    let mut output = String::new();
    for (row, line) in text.lines().enumerate() {
        while cursor < delimiters.len() && delimiters[cursor].0 < row {
            depth = depth.saturating_add_signed(delimiters[cursor].2);
            cursor += 1;
        }
        if !literal_rows.contains(&row) && line.trim().is_empty() && output.ends_with("\n\n") {
            continue;
        }
        if literal_rows.contains(&row) {
            output.push_str(line);
        } else if !line.trim().is_empty() {
            let closing = line
                .trim_start()
                .chars()
                .take_while(|character| matches!(character, '}' | ')' | ']' | '>'))
                .count();
            output.push_str(&"  ".repeat(depth.saturating_sub(closing)));
            output.push_str(line.trim_start());
        }
        output.push('\n');
    }
    Ok(normalize(&output))
}

fn collect_layout(
    node: Node<'_>,
    delimiters: &mut Vec<(usize, usize, isize)>,
    literal_rows: &mut std::collections::HashSet<usize>,
) {
    if node.kind().contains("string")
        || node.kind().contains("template")
        || node.kind() == "char_literal"
    {
        literal_rows.extend(node.start_position().row + 1..=node.end_position().row);
        return;
    }
    if let Some(change) = match node.kind() {
        "{" | "(" | "[" | "<" => Some(1),
        "}" | ")" | "]" | ">" => Some(-1),
        _ => None,
    } {
        delimiters.push((
            node.start_position().row,
            node.start_position().column,
            change,
        ));
    }
    let mut walk = node.walk();
    for child in node.children(&mut walk) {
        collect_layout(child, delimiters, literal_rows);
    }
}

struct OverviewWriter<'source> {
    source: &'source str,
    facts: DeclarationFacts<'static, 'source>,
    design: HashMap<usize, DesignCapture<'source>>,
    imports: HashMap<usize, ImportStatement<'source>>,
    surrogate: &'static dyn PlanSurrogate,
    spec: &'static LanguageSpec,
}

#[derive(Default)]
struct DesignCapture<'source> {
    role: Option<&'static str>,
    body: Option<Node<'source>>,
    value: Option<Node<'source>>,
}

impl OverviewWriter<'_> {
    fn unformatted(&self, nodes: &[Node<'_>]) -> String {
        let mut output = String::new();
        let mut trivia_row = None;
        for &node in nodes {
            let text = self.node(node, false);
            let text = text.trim_end_matches(['\r', '\n']);
            if text.trim().is_empty() {
                continue;
            }
            let trivia = self
                .facts
                .node
                .get(&node.id())
                .is_some_and(|record| record.flag("trivia"));
            if !output.is_empty() {
                output.push('\n');
                if !trivia
                    && trivia_row
                        .is_some_and(|row| row < attached_row(node, self.source, self.spec))
                {
                    output.push('\n');
                }
            }
            output.push_str(text);
            trivia_row = trivia.then(|| node.start_position().row);
        }
        output
    }

    fn group(&self, nodes: &[Node<'_>], separator: Option<char>) -> String {
        let mut output = String::new();
        let mut attachment = Vec::new();
        let mut previous = "";
        for node in nodes {
            let facts = self.facts.node.get(&node.id());
            if facts.is_some_and(|record| record.flag("trivia")) {
                attachment.push((
                    node.start_position().row,
                    facts.is_some_and(|record| record.flag("overview.attribute")),
                    self.source[node.byte_range()].trim().to_owned(),
                ));
                continue;
            }
            let mut text = self.node(*node, true).trim().to_owned();
            if text.is_empty() {
                continue;
            }
            if node.kind() == "decorator" {
                attachment.push((node.start_position().row, true, text));
                continue;
            }
            let group = if self
                .imports
                .get(&node.id())
                .is_some_and(|entry| entry.group_in_overview)
            {
                "import"
            } else if facts.is_some_and(|record| record.flag("overview.field"))
                || separator == Some(',')
            {
                "field"
            } else {
                "declaration"
            };
            if !output.is_empty() {
                output.push('\n');
                if group == "declaration" || group != previous {
                    output.push('\n');
                }
            }
            let first_row = attached_row(*node, self.source, self.spec);
            let attached = attachment.partition_point(|(row, _, _)| *row < first_row);
            for (_, _, text) in attachment.drain(..attached) {
                output.push_str(&text);
                output.push('\n');
            }
            if attached > 0 {
                output.push('\n');
            }
            attachment.sort_by_key(|(_, attribute, _)| *attribute);
            for (_, _, text) in attachment.drain(..) {
                output.push_str(&text);
                output.push('\n');
            }
            if let Some(separator) = separator
                && !text.ends_with(separator)
            {
                text.push(separator);
            }
            output.push_str(&text);
            previous = group;
        }
        for (_, _, text) in attachment {
            if !output.is_empty() {
                output.push('\n');
            }
            output.push_str(&text);
        }
        output
    }

    fn node(&self, node: Node<'_>, formatted: bool) -> String {
        let source = self.source;
        let text = &source[node.byte_range()];
        let facts = self.facts.node.get(&node.id());
        let flag = |key| facts.is_some_and(|record| record.flag(key));
        let capture = |key| facts.and_then(|record| record.capture(key));
        let property = |key| facts.and_then(|record| record.property(key));

        if let Some(value) =
            self.surrogate
                .synthesize(node, source, &self.facts, self.imports.get(&node.id()))
        {
            return value;
        }
        if flag("overview.drop") {
            return String::new();
        }
        let terminal = if text.trim_end().ends_with(';') {
            ";"
        } else {
            ""
        };
        if let Some(body) = capture("overview.body") {
            return format!(
                "{}{terminal}",
                source[node.start_byte()..body.start_byte()].trim()
            );
        }
        if flag("overview.default_value") && !flag("overview.literal_export") {
            return String::new();
        }
        if let Some(design) = self.design.get(&node.id()) {
            if design.role == Some("design.callable")
                && let Some(body) = design.body
            {
                return format!("{};", source[node.start_byte()..body.start_byte()].trim());
            }
            if design.role == Some("design.value") {
                if let Some(body) = design.body {
                    return self
                        .value_prefix(node, body.start_byte(), formatted)
                        .trim()
                        .to_owned();
                }
                if let Some(value) = design.value {
                    let declaration = self.value_prefix(node, value.start_byte(), formatted);
                    let prefix = declaration.trim_end().trim_end_matches('=').trim_end();
                    return format!("{prefix}{terminal}");
                }
            }
        }
        if formatted && flag("overview.tuple") {
            let mut cursor = node.walk();
            let mut position = node.start_byte() + 1;
            let mut fields = Vec::new();
            for child in node.children(&mut cursor) {
                if child.kind() == "," || child.kind() == ")" {
                    let field = source[position..child.start_byte()].trim();
                    if !field.is_empty() {
                        let comma = if child.kind() == "," { "," } else { "" };
                        fields.push(format!("{field}{comma}"));
                    }
                    position = child.end_byte();
                }
            }
            return format!("(\n{}\n)", fields.join("\n"));
        }
        if formatted && flag("overview.group") {
            let separator = property("overview.group").and_then(|token| token.chars().next());
            let contents = self.group(
                &node.named_children(&mut node.walk()).collect::<Vec<_>>(),
                separator,
            );
            return if contents.is_empty() {
                "{}".into()
            } else {
                format!("{{\n{contents}\n}}")
            };
        }
        let mut result = String::new();
        let mut position = node.start_byte();
        let mut walk = node.walk();
        for child in node.named_children(&mut walk) {
            result.push_str(&source[position..child.start_byte()]);
            result.push_str(&self.node(child, formatted));
            position = child.end_byte();
        }
        result.push_str(&source[position..node.end_byte()]);
        result
    }

    /// Strip executable bodies from decorators before discarding the field initializer.
    fn value_prefix(&self, node: Node<'_>, end: usize, formatted: bool) -> String {
        let mut result = String::new();
        let mut position = node.start_byte();
        let mut cursor = node.walk();
        for decorator in node.children_by_field_name("decorator", &mut cursor) {
            result.push_str(&self.source[position..decorator.start_byte()]);
            result.push_str(&self.node(decorator, formatted));
            position = decorator.end_byte();
        }
        result.push_str(&self.source[position..end]);
        result
    }
}

fn normalize(text: &str) -> String {
    let mut result = text.replace("\r\n", "\n").trim().to_owned();
    if !result.is_empty() {
        result.push('\n');
    }
    result
}
