use std::collections::HashSet;
use std::sync::{Arc, OnceLock};

use super::assets::{QUERY_ASSET, QueryAsset};
use regex::Regex;
use tree_sitter::{Node, Query, QueryMatch, QueryPredicateArg};

use super::SyntaxError;

pub(super) struct CompiledQuery {
    pub(crate) query: Query,
    names: OnceLock<Vec<Arc<str>>>,
    predicate: Vec<Vec<Predicate>>,
    pub(super) pattern_meta: Vec<PatternMeta>,
    pub(super) capture_is_hidden: Vec<bool>,
    pub(super) injection_language_capture: Option<u32>,
    pub(super) injection_content_capture: Option<u32>,
}

pub(super) struct PatternMeta {
    pub(super) injected_language: Option<Arc<str>>,
    pub(super) include_children: bool,
    pub(super) combined: bool,
    pub(super) default_priority: u16,
    pub(super) default_conceal: Option<Arc<str>>,
    pub(super) default_conceal_line: bool,
    pub(super) capture_props: Vec<CaptureProp>,
    pub(super) directives: Vec<CaptureDirective>,
}

pub(super) struct CaptureProp {
    pub(super) capture_id: u32,
    pub(super) priority: Option<u16>,
    pub(super) conceal: Option<Arc<str>>,
    pub(super) conceal_line: bool,
}

pub(super) enum CaptureDirective {
    Offset { capture: u32, offset: [i32; 4] },
    ForgeUrl { capture: u32, target: u32 },
    SetLangFromInfoString { capture: u32 },
    SetLangFromMimetype { capture: u32 },
}

impl PatternMeta {
    pub(super) fn capture_style(&self, capture_id: u32) -> (u16, Option<Arc<str>>, bool) {
        if self.capture_props.is_empty() {
            return (
                self.default_priority,
                self.default_conceal.clone(),
                self.default_conceal_line,
            );
        }
        let mut priority = self.default_priority;
        let mut conceal = self.default_conceal.clone();
        let mut conceal_line = self.default_conceal_line;
        for prop in &self.capture_props {
            if prop.capture_id == capture_id {
                if let Some(value) = prop.priority {
                    priority = value;
                }
                if let Some(value) = &prop.conceal {
                    conceal = Some(Arc::clone(value));
                }
                if prop.conceal_line {
                    conceal_line = true;
                }
            }
        }
        (priority, conceal, conceal_line)
    }
}

enum Predicate {
    Pattern {
        capture: u32,
        pattern: Regex,
        negative: bool,
    },
    Contains {
        capture: u32,
        text: Vec<String>,
    },
    Parent {
        capture: u32,
        kind: Vec<String>,
        recursive: bool,
        negative: bool,
    },
    Directive,
}

impl CompiledQuery {
    pub(super) fn names(&self) -> &[Arc<str>] {
        self.names.get_or_init(|| {
            self.query
                .capture_names()
                .iter()
                .copied()
                .map(Arc::from)
                .collect()
        })
    }

    pub(crate) fn new(language: &tree_sitter::Language, source: &str) -> Result<Self, SyntaxError> {
        let url_directive = Regex::new(r"\(#set!\s+(@[\w.]+)\s+url\s+(@[\w.]+)\s*\)").unwrap();
        let source = url_directive.replace_all(source, "(#forge-url! $1 $2)");
        let query =
            Query::new(language, &source).map_err(|error| SyntaxError::Query(error.to_string()))?;
        let mut predicate = Vec::with_capacity(query.pattern_count());
        let mut pattern_meta = Vec::with_capacity(query.pattern_count());
        for index in 0..query.pattern_count() {
            if !query.property_predicates(index).is_empty() {
                return Err(SyntaxError::Query("unsupported property predicate".into()));
            }
            let mut compiled = Vec::new();
            let mut directives = Vec::new();
            for requested in query.general_predicates(index) {
                if requested.operator.as_ref() == "forge-url!"
                    && requested.args.len() == 2
                    && let (QueryPredicateArg::Capture(capture), QueryPredicateArg::Capture(target)) =
                        (&requested.args[0], &requested.args[1])
                {
                    compiled.push(Predicate::Directive);
                    directives.push(CaptureDirective::ForgeUrl {
                        capture: *capture,
                        target: *target,
                    });
                    continue;
                }
                let capture = match requested.args.first() {
                    Some(QueryPredicateArg::Capture(capture)) => *capture,
                    _ => {
                        return Err(SyntaxError::Query(format!(
                            "{} requires a capture",
                            requested.operator
                        )));
                    }
                };
                let text: Result<Vec<_>, _> = requested
                    .args
                    .iter()
                    .skip(1)
                    .map(|argument| match argument {
                        QueryPredicateArg::String(text) => Ok(text.to_string()),
                        _ => Err(SyntaxError::Query(
                            "predicate expects string argument".into(),
                        )),
                    })
                    .collect();
                let text = text?;
                compiled.push(match requested.operator.as_ref() {
                    "lua-match?" | "not-lua-match?" if text.len() == 1 => Predicate::Pattern {
                        capture,
                        pattern: lua_pattern(&text[0])?,
                        negative: requested.operator.starts_with("not-"),
                    },
                    "contains?" if !text.is_empty() => Predicate::Contains { capture, text },
                    "has-parent?" | "not-has-parent?" | "has-ancestor?" | "not-has-ancestor?"
                        if !text.is_empty() =>
                    {
                        Predicate::Parent {
                            capture,
                            kind: text,
                            recursive: requested.operator.contains("ancestor"),
                            negative: requested.operator.starts_with("not-"),
                        }
                    }
                    "offset!"
                        if text.len() == 4
                            && text.iter().all(|value| value.parse::<i32>().is_ok()) =>
                    {
                        let offset = [
                            text[0].parse().unwrap(),
                            text[1].parse().unwrap(),
                            text[2].parse().unwrap(),
                            text[3].parse().unwrap(),
                        ];
                        directives.push(CaptureDirective::Offset { capture, offset });
                        Predicate::Directive
                    }
                    "set-lang-from-info-string!" if text.is_empty() => {
                        directives.push(CaptureDirective::SetLangFromInfoString { capture });
                        Predicate::Directive
                    }
                    "set-lang-from-mimetype!" if text.is_empty() => {
                        directives.push(CaptureDirective::SetLangFromMimetype { capture });
                        Predicate::Directive
                    }
                    _ => {
                        return Err(SyntaxError::Query(format!(
                            "unsupported predicate {}",
                            requested.operator
                        )));
                    }
                });
            }
            let properties = query.property_settings(index);
            let mut injected_language = None;
            let mut include_children = false;
            let mut combined = false;
            let mut default_priority = 100u16;
            let mut default_conceal = None;
            let mut default_conceal_line = false;
            let mut capture_props: Vec<CaptureProp> = Vec::new();
            for property in properties {
                match property.key.as_ref() {
                    "injection.language" => {
                        if injected_language.is_none() {
                            injected_language = property.value.as_deref().map(Arc::from);
                        }
                    }
                    "injection.include-children" => include_children = true,
                    "injection.combined" => combined = true,
                    "priority" => {
                        if let Some(value) = property
                            .value
                            .as_deref()
                            .and_then(|value| value.parse::<u16>().ok())
                        {
                            if let Some(capture_id) = property.capture_id {
                                capture_props.push(CaptureProp {
                                    capture_id: capture_id as u32,
                                    priority: Some(value),
                                    conceal: None,
                                    conceal_line: false,
                                });
                            } else {
                                default_priority = value;
                            }
                        }
                    }
                    "conceal" => {
                        if let Some(value) = property.value.as_deref() {
                            if let Some(capture_id) = property.capture_id {
                                capture_props.push(CaptureProp {
                                    capture_id: capture_id as u32,
                                    priority: None,
                                    conceal: Some(Arc::from(value)),
                                    conceal_line: false,
                                });
                            } else if default_conceal.is_none() {
                                default_conceal = Some(Arc::from(value));
                            }
                        }
                    }
                    "conceal_lines" | "conceal_line" => {
                        if let Some(capture_id) = property.capture_id {
                            capture_props.push(CaptureProp {
                                capture_id: capture_id as u32,
                                priority: None,
                                conceal: None,
                                conceal_line: true,
                            });
                        } else {
                            default_conceal_line = true;
                        }
                    }
                    _ => {}
                }
            }
            pattern_meta.push(PatternMeta {
                injected_language,
                include_children,
                combined,
                default_priority,
                default_conceal,
                default_conceal_line,
                capture_props,
                directives,
            });
            predicate.push(compiled);
        }
        let capture_is_hidden = query
            .capture_names()
            .iter()
            .map(|name| name.starts_with('_'))
            .collect();
        let injection_language_capture = query
            .capture_names()
            .iter()
            .position(|name| *name == "injection.language")
            .map(|index| index as u32);
        let injection_content_capture = query
            .capture_names()
            .iter()
            .position(|name| *name == "injection.content")
            .map(|index| index as u32);
        Ok(Self {
            query,
            predicate,
            names: OnceLock::new(),
            pattern_meta,
            capture_is_hidden,
            injection_language_capture,
            injection_content_capture,
        })
    }

    pub(crate) fn accepts(&self, matched: &QueryMatch<'_, '_>, source: &[u8]) -> bool {
        self.predicate[matched.pattern_index]
            .iter()
            .all(|predicate| {
                let capture = match predicate {
                    Predicate::Pattern { capture, .. }
                    | Predicate::Contains { capture, .. }
                    | Predicate::Parent { capture, .. } => *capture,
                    Predicate::Directive => return true,
                };
                matched
                    .captures()
                    .iter()
                    .filter(|matched| matched.index == capture)
                    .all(|matched| {
                        let text = std::str::from_utf8(&source[matched.node.byte_range()])
                            .unwrap_or_default();
                        match predicate {
                            Predicate::Pattern {
                                pattern, negative, ..
                            } => pattern.is_match(text) != *negative,
                            Predicate::Contains { text: needle, .. } => {
                                needle.iter().any(|needle| text.contains(needle))
                            }
                            Predicate::Parent {
                                kind,
                                recursive,
                                negative,
                                ..
                            } => has_parent(matched.node, kind, *recursive) != *negative,
                            Predicate::Directive => true,
                        }
                    })
            })
    }
}

fn has_parent(mut node: Node<'_>, kind: &[String], recursive: bool) -> bool {
    while let Some(parent) = node.parent() {
        if kind.iter().any(|kind| parent.kind() == kind) {
            return true;
        }
        if !recursive {
            break;
        }
        node = parent;
    }
    false
}

fn lua_pattern(pattern: &str) -> Result<Regex, SyntaxError> {
    let mut output = String::from("(?s)");
    let mut characters = pattern.chars().peekable();
    let mut class = false;
    while let Some(character) = characters.next() {
        match character {
            '%' => {
                let escaped = characters
                    .next()
                    .ok_or_else(|| SyntaxError::Query("unfinished Lua escape".into()))?;
                let range = match escaped {
                    'u' => Some("A-Z"),
                    'l' => Some("a-z"),
                    'a' => Some("A-Za-z"),
                    'd' => Some("0-9"),
                    'w' => Some("A-Za-z0-9"),
                    's' => Some("\\t\\n\\r\\x0B\\x0C "),
                    'x' => Some("A-Fa-f0-9"),
                    _ => None,
                };
                if let Some(range) = range {
                    if !class {
                        output.push('[');
                    }
                    output.push_str(range);
                    if !class {
                        output.push(']');
                    }
                } else if escaped.is_ascii_alphabetic() {
                    return Err(SyntaxError::Query(format!(
                        "unsupported Lua class %{escaped}"
                    )));
                } else {
                    output.push_str(&regex::escape(&escaped.to_string()));
                }
            }
            '[' => {
                class = true;
                output.push('[');
            }
            ']' => {
                class = false;
                output.push(']');
            }
            '-' if !class => output.push_str("*?"),
            '\\' => output.push_str("\\\\"),
            '{' | '}' | '|' => output.push_str(&regex::escape(&character.to_string())),
            _ => output.push(character),
        }
    }
    Regex::new(&output).map_err(|error| SyntaxError::Query(error.to_string()))
}

pub(super) fn source(language: &str, kind: &str) -> String {
    let mut output = String::new();
    for asset in selected_assets(QUERY_ASSET, language, kind) {
        output.push_str(asset.text);
        output.push('\n');
    }
    output
}

/// Check whether the language has a root asset for this query kind.
pub(super) fn has_assets(language: &str, kind: &str) -> bool {
    QUERY_ASSET
        .iter()
        .any(|asset| asset.language == language && asset.kind == kind)
}

fn selected_assets<'asset>(
    assets: &'asset [QueryAsset],
    language: &str,
    kind: &str,
) -> Vec<&'asset QueryAsset> {
    let mut selected = Vec::new();
    append_assets(assets, language, kind, &mut HashSet::new(), &mut selected);
    selected
}

fn append_assets<'asset>(
    catalog: &'asset [QueryAsset],
    language: &str,
    kind: &str,
    visited: &mut HashSet<String>,
    output: &mut Vec<&'asset QueryAsset>,
) {
    if !visited.insert(language.to_owned()) {
        return;
    }
    let selected = catalog
        .iter()
        .filter(|asset| asset.language == language && asset.kind == kind);
    let assets: Vec<_> = selected.collect();
    let replacement = assets.iter().find(|asset| {
        asset.origin == "repository" && !asset.text.lines().any(|line| line.trim() == "; extends")
    });
    let ordered: Vec<_> = if let Some(replacement) = replacement {
        vec![*replacement]
    } else {
        ["upstream", "repository", "forge"]
            .into_iter()
            .flat_map(|origin| {
                assets
                    .iter()
                    .copied()
                    .filter(move |asset| asset.origin == origin)
            })
            .collect()
    };
    for asset in ordered {
        for line in asset.text.lines() {
            if let Some(inherited) = line
                .trim_start_matches(';')
                .trim()
                .strip_prefix("inherits:")
            {
                for parent in inherited.split(',') {
                    append_assets(
                        catalog,
                        parent.trim().trim_matches(['(', ')']),
                        kind,
                        visited,
                        output,
                    );
                }
            }
        }
        output.push(asset);
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;
    use std::path::Path;

    use super::*;
    use crate::syntax::{LanguageCapability, SyntaxLanguage};

    fn bundled_paths(root: &Path) -> BTreeSet<String> {
        let mut paths = BTreeSet::new();
        let mut directories = vec![root.join("query")];
        while let Some(directory) = directories.pop() {
            for entry in directory.read_dir().unwrap() {
                let path = entry.unwrap().path();
                if path.is_dir() {
                    directories.push(path);
                } else if path.extension().is_some_and(|extension| extension == "scm") {
                    paths.insert(
                        path.strip_prefix(root)
                            .unwrap()
                            .to_str()
                            .unwrap()
                            .replace('\\', "/"),
                    );
                }
            }
        }
        paths
    }

    fn reached_paths(
        assets: &[QueryAsset],
        roots: impl IntoIterator<Item = (&'static str, &'static str)>,
    ) -> BTreeSet<String> {
        roots
            .into_iter()
            .flat_map(|(language, kind)| selected_assets(assets, language, kind))
            .map(|asset| asset.path.to_owned())
            .collect()
    }

    #[test]
    fn bundled_queries_are_reachable() {
        let reached = reached_paths(
            QUERY_ASSET,
            registered_roots().map(|(language, kind)| (language.name(), kind)),
        );
        let bundled = bundled_paths(Path::new(env!("CARGO_MANIFEST_DIR")));
        let unreachable = bundled.difference(&reached).collect::<Vec<_>>();
        let missing = reached.difference(&bundled).collect::<Vec<_>>();
        assert!(
            unreachable.is_empty() && missing.is_empty(),
            "unreachable: {unreachable:?}, missing: {missing:?}"
        );
    }

    fn registered_roots() -> impl Iterator<Item = (SyntaxLanguage, &'static str)> {
        SyntaxLanguage::ALL.iter().copied().flat_map(|language| {
            LanguageCapability::ALL
                .into_iter()
                .filter(move |&capability| language.has_query(capability))
                .map(move |capability| (language, capability.kind()))
        })
    }

    mod every_registered_query_compiles {
        use super::*;

        #[test]
        fn rust() {
            compile(Some(SyntaxLanguage::Rust));
        }

        #[test]
        fn typescript() {
            compile(Some(SyntaxLanguage::Typescript));
        }

        #[test]
        fn tsx() {
            compile(Some(SyntaxLanguage::Tsx));
        }

        #[test]
        fn cpp() {
            compile(Some(SyntaxLanguage::Cpp));
        }

        #[test]
        fn c_sharp() {
            compile(Some(SyntaxLanguage::CSharp));
        }

        #[test]
        fn swift() {
            compile(Some(SyntaxLanguage::Swift));
        }

        #[test]
        fn javascript() {
            compile(Some(SyntaxLanguage::Javascript));
        }

        #[test]
        fn kotlin() {
            compile(Some(SyntaxLanguage::Kotlin));
        }

        #[test]
        fn python() {
            compile(Some(SyntaxLanguage::Python));
        }

        #[test]
        fn java() {
            compile(Some(SyntaxLanguage::Java));
        }

        #[test]
        fn bash() {
            compile(Some(SyntaxLanguage::Bash));
        }

        #[test]
        fn powershell() {
            compile(Some(SyntaxLanguage::PowerShell));
        }

        #[test]
        fn dart() {
            compile(Some(SyntaxLanguage::Dart));
        }

        #[test]
        fn sql() {
            compile(Some(SyntaxLanguage::Sql));
        }

        #[test]
        fn other() {
            compile(None);
        }

        fn compile(selected: Option<SyntaxLanguage>) {
            for (language, kind) in registered_roots() {
                let group = match language {
                    SyntaxLanguage::Rust
                    | SyntaxLanguage::Typescript
                    | SyntaxLanguage::Tsx
                    | SyntaxLanguage::CSharp
                    | SyntaxLanguage::Swift
                    | SyntaxLanguage::Javascript
                    | SyntaxLanguage::Kotlin
                    | SyntaxLanguage::Python
                    | SyntaxLanguage::Java
                    | SyntaxLanguage::Bash
                    | SyntaxLanguage::PowerShell
                    | SyntaxLanguage::Dart
                    | SyntaxLanguage::Sql
                    | SyntaxLanguage::Cpp => Some(language),
                    _ => None,
                };
                if group != selected {
                    continue;
                }
                let query = source(language.name(), kind);
                if !query.is_empty() {
                    CompiledQuery::new(&language.grammar(), &query).unwrap_or_else(|error| {
                        panic!("{} {kind}: {error:?}", language.name());
                    });
                }
            }
        }
    }

    #[test]
    fn reachability_follows_replacement_and_inheritance() {
        let assets = [
            QueryAsset {
                language: "hlsl",
                kind: "highlights",
                origin: "upstream",
                path: "hlsl",
                text: "",
            },
            QueryAsset {
                language: "typescript",
                kind: "highlights",
                origin: "upstream",
                path: "shadowed",
                text: "",
            },
            QueryAsset {
                language: "typescript",
                kind: "highlights",
                origin: "repository",
                path: "replacement",
                text: "; inherits: ecma",
            },
            QueryAsset {
                language: "ecma",
                kind: "highlights",
                origin: "upstream",
                path: "base",
                text: "",
            },
        ];
        let bundled = assets
            .iter()
            .map(|asset| asset.path.to_owned())
            .collect::<BTreeSet<_>>();
        let reached = reached_paths(&assets, [("typescript", "highlights")]);
        assert_eq!(
            reached,
            BTreeSet::from(["base".into(), "replacement".into()])
        );
        assert_eq!(
            bundled
                .difference(&reached)
                .map(String::as_str)
                .collect::<Vec<_>>(),
            ["hlsl", "shadowed"]
        );
    }
}
