use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{
    DeclarationContract, DeclarationOverview, ParseRequest, ReviewDeclarationInventory,
    SourceAnalysis, SyntaxError, SyntaxLanguage,
};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority};
use std::collections::HashMap;
use std::sync::Arc;
use tree_sitter::{Node, Parser};

#[test]
fn declaration_overview_validates_and_preserves_complete_configuration() {
    for (path, source, filetype, language) in [
        (".gitignore", "# Keep\n!/src\n", "gitignore", None),
        ("app.csproj", "<Project/>\r\n", "xml", None),
        (
            "settings.jsonc",
            "// note\n{ \"enabled\": true, }\n",
            "jsonc",
            Some(SyntaxLanguage::Json),
        ),
        (
            "tsconfig.json",
            "// note\n{}\n",
            "jsonc",
            Some(SyntaxLanguage::Json),
        ),
        (
            "Cargo.toml",
            "[package]\nname = 'sample'\n",
            "toml",
            Some(SyntaxLanguage::Toml),
        ),
        (
            "settings.yml",
            "options:\n  enabled: true\n",
            "yaml",
            Some(SyntaxLanguage::Yaml),
        ),
    ] {
        assert!(DeclarationOverview::supports(path));
        assert_eq!(DeclarationOverview::language_id(path), filetype);
        assert_eq!(DeclarationOverview::language(path), language);
        assert_eq!(DeclarationOverview::extract(path, source).unwrap(), source);
    }
    let error = DeclarationOverview::extract("app.csproj", "<Project>").unwrap_err();
    assert!(
        matches!(error, SyntaxError::Query(message) if message.contains("invalid xml configuration"))
    );
    assert!(DeclarationOverview::supports("component.tsx"));
    assert_eq!(
        DeclarationOverview::language_id("component.tsx"),
        "tsx"
    );
    assert!(!DeclarationOverview::supports("component.js"));
}

fn contract(source: &str) -> DeclarationContract {
    let overview = DeclarationOverview::extract("lib.rs", source).unwrap();
    DeclarationContract::parse("lib.rs", &overview).unwrap()
}

#[test]
fn all_contract_changes_and_new_exports_are_reported() {
    let expected = contract("pub struct State { pub value: i32 } pub fn run(value: i32) {}");
    let actual = contract(
        "pub struct State { pub value: bool } pub fn run(value: bool) {} pub fn added() {}",
    );
    let changes = expected.changes(&actual);
    assert_eq!(changes.len(), 3);
    for name in ["State", "run", "added"] {
        assert!(
            changes.iter().any(|change| change.identity.contains(name)),
            "{name}"
        );
    }
}

#[test]
fn declaration_summary_counts_members_and_behavior_once() {
    let old = "struct Ui { count: u32 }\nimpl Ui {\n /// Old constructor.\n fn new(name: String) -> Self;\n fn clear();\n fn repaint();\n}\nimpl Default for Ui { fn default() -> Self; }\n";
    let new = "struct Ui { count: u64, visible: bool }\nimpl Ui {\n /// New constructor.\n fn new() -> Self;\n fn repaint();\n}\nimpl Default for Ui { fn default() -> Self; }\n";
    let before = ReviewDeclarationInventory::parse("ui.rs", old, HashMap::new()).unwrap();
    let after = ReviewDeclarationInventory::parse(
        "ui.rs",
        new,
        HashMap::from([
            ("Ui::new", ("Change", "Install defaults.")),
            ("Ui::repaint", ("Change", "Defer the repaint.")),
        ]),
    )
    .unwrap();
    assert_eq!(before.counts(&after), Some([1, 3, 1]));
}

#[test]
fn declaration_summary_handles_documentation_enum_members_and_new_or_deleted_files() {
    let parse = |text| ReviewDeclarationInventory::parse("lib.ts", text, HashMap::new()).unwrap();
    assert_eq!(
        parse("enum Color { Red, Blue }").counts(&parse("enum Color { Red = 1, Green }")),
        Some([1, 1, 1])
    );
    let parse = |text| ReviewDeclarationInventory::parse("lib.lua", text, HashMap::new()).unwrap();
    let old = parse("--- Old description.\nlocal function open()\n");
    let new = parse("--- New description.\nlocal function open()\n");
    assert_eq!(old.counts(&new), Some([0, 0, 0]));
    assert_eq!(parse("").counts(&new), Some([1, 0, 0]));
    assert_eq!(
        ReviewDeclarationInventory::default().counts(&new),
        Some([1, 0, 0])
    );
    assert_eq!(
        old.counts(&ReviewDeclarationInventory::default()),
        Some([0, 0, 1])
    );
}

#[test]
fn declaration_summary_ignores_imports_and_comments_and_rejects_ambiguous_overloads() {
    let parse = |text| ReviewDeclarationInventory::parse("lib.rs", text, HashMap::new()).unwrap();
    assert_eq!(
        parse("use a::Item;\nfn old();").counts(&parse("use b::Item;\nfn new();")),
        Some([1, 0, 1])
    );
    let old = "use a::Item;\nstruct Ui;\nimpl Ui {\n /// Old docs.\n fn new(item: Item);\n fn clear();\n}\n";
    let new = "use b::Item;\nstruct Ui;\nimpl Ui {\n /// New docs.\n fn new();\n}\n";
    assert_eq!(parse(old).counts(&parse(new)), Some([0, 1, 1]));
    let docs = old
        .replace("Old docs.", "New docs.")
        .replace("a::Item", "b::Item");
    assert_eq!(parse(old).counts(&parse(&docs)), Some([0, 0, 0]));
    let parse = |text| ReviewDeclarationInventory::parse("lib.ts", text, HashMap::new()).unwrap();
    assert_eq!(
        parse("interface Api { run(x: string): void; run(x: number): void; }").counts(&parse(
            "interface Api { run(x: boolean): void; run(x: object): void; }"
        )),
        None
    );
    assert_eq!(
        parse("interface Api { count: number; }")
            .counts(&parse("interface Api { count: string; ready: boolean; }")),
        Some([1, 1, 0])
    );
}

use forge_syntax::syntax::{
    AlgorithmValidationError, algorithm_diff_reference, algorithm_diff_references,
    validate_algorithm, validate_algorithm_diff,
};

fn messages(source: &str) -> Vec<String> {
    match validate_algorithm(source) {
        Ok(_) => Vec::new(),
        Err(AlgorithmValidationError::Invalid(diagnostics)) => diagnostics
            .into_iter()
            .map(|diagnostic| diagnostic.to_string())
            .collect(),
        Err(AlgorithmValidationError::Syntax(error)) => panic!("parser failed: {error:?}"),
    }
}

#[test]
fn operators_and_loop_headers_accept_supported_spellings_in_context() {
    for source in [
        "speed <- base * 2",
        "speed ← base * 2",
        "if wave mod interval = 0\n  spawn(wave)",
        "if wave % interval = 0\n  spawn(wave)",
        "mod ← 3",
        "if target is none\n  return\nif target is not none\n  attack(target)",
        "alive ← enemy.health is some\nis ← 3",
        "for projectile in projectiles:\n  advance(projectile)",
        "for each projectile in projectiles\n  advance(projectile)",
        "if speed <-1\n  stop(speed)",
    ] {
        assert!(messages(source).is_empty(), "{source}");
    }
}

#[test]
fn one_parse_error_is_reported_per_line() {
    let reported = messages(
        "destroyed ? ? overlapping the enemy
score ← 1",
    );
    assert_eq!(reported.len(), 1, "{reported:#?}");
}

#[test]
fn every_independent_violation_is_reported_with_its_text() {
    let reported = messages("score ← 1\nprocess candidate now\nlimit ← ← 2");
    assert_eq!(reported.len(), 2, "{reported:#?}");
    assert!(reported[0].starts_with("Algorithm line 2"), "{reported:#?}");
    assert!(
        reported[0].contains("`process candidate now`"),
        "{reported:#?}"
    );
    assert!(reported[0].contains("# comments"), "{reported:#?}");
    assert!(reported[1].starts_with("Algorithm line 3"), "{reported:#?}");
    assert!(reported[1].contains("unexpected `←`"), "{reported:#?}");
}

#[test]
fn structural_violations_are_collected_together() {
    let reported = messages("break\nscore ← 1\n    total ← 2");
    assert_eq!(reported.len(), 2, "{reported:#?}");
    assert!(reported[0].contains("break and continue require an enclosing loop"));
    assert!(reported[1].contains("only if, otherwise, for each, and while open"));
}

#[test]
fn validates_independent_before_and_after_hunks() {
    for source in [
        "- return old\n+ return new",
        "- if old\n+ if new\n    process(item)",
        "  prepare(item)\n+ record(item)",
        "- discard(item)",
        "...\n# first region\n- discard(item)\n... # next region\n...\n+ retain(item)\n...",
        "+ if ready\n    ... # existing body",
        "- if ready\n    ... # existing body",
        "  for each item in items\n+   if done(item)\n+     break\n    ...",
    ] {
        assert!(validate_algorithm_diff(source).is_ok(), "{source}");
    }
    let calls =
        validate_algorithm_diff("...\n- old()\n+ if ready\n+   ...\n...\n  shared()\n+ new()")
            .unwrap();
    assert_eq!(
        calls
            .iter()
            .map(|call| (call.name.as_str(), call.line, call.column, call.end_column))
            .collect::<Vec<_>>(),
        [("old", 2, 3, 6), ("shared", 6, 3, 9), ("new", 7, 3, 6)],
    );
}

#[test]
fn rejects_invalid_lines_and_control_structure_on_either_side() {
    for source in [
        "",
        "# anchor\n  process(item)\n...",
        "Update the item.",
        "-",
        "+",
        "+ ",
        "- malformed prose\n+ process(item)",
        "- process(item)\n+ malformed prose",
        "- otherwise\n-   return\n+ return",
        "- return\n+ otherwise\n+   return",
        "- break\n+ continue",
        "+ ...",
        "+ record(item)\n...\n    ...",
        "+ if ready\n+ \t...",
    ] {
        assert!(
            matches!(
                validate_algorithm_diff(source),
                Err(AlgorithmValidationError::Invalid(_))
            ),
            "{source:?}"
        );
    }
}

#[test]
fn reports_original_byte_columns_and_deduplicates_context_errors() {
    let source = "- return old\n+ return new\n\n...\n# anchor\n  name ← café }\n+ process(item)";
    let Err(AlgorithmValidationError::Invalid(diagnostics)) = validate_algorithm_diff(source)
    else {
        panic!("expected syntax diagnostics");
    };
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(
        (diagnostics[0].line, diagnostics[0].column),
        (6, source.lines().nth(5).unwrap().find('}').unwrap() + 1)
    );
}

#[test]
fn preserves_reference_columns_across_markers_and_elisions() {
    let source = "# Café.hidden\n- old ← Café::first()\n+ new ← Café::second()\n  Café::shared()\n... # Café.hidden\n+ if ready\n    ... # Café.hidden";
    let references = algorithm_diff_references(source).unwrap();
    assert_eq!(
        references
            .iter()
            .filter(|reference| reference.name.starts_with("Café::") && reference.last)
            .map(|reference| (reference.line, reference.column, reference.segment.as_str()))
            .collect::<Vec<_>>(),
        [(2, 18, "first"), (3, 18, "second"), (4, 10, "shared")],
    );
    assert!(
        references
            .iter()
            .all(|reference| ![1, 5, 7].contains(&reference.line))
    );
    assert_eq!(
        algorithm_diff_reference(source, 3, 18)
            .unwrap()
            .unwrap()
            .segment,
        "second"
    );
    assert!(algorithm_diff_reference(source, 3, 1).unwrap().is_none());
}

#[tokio::test]
async fn structure_and_highlighting_share_the_same_version_until_admission_closes() {
    let pool = Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 1,
    }));
    let analysis = SourceAnalysis::new(pool.clone());
    let input = ParseRequest {
        source: SourceVersion::new("pub fn café() {}".as_bytes().to_vec(), Representation::Raw)
            .unwrap(),
        language: SyntaxLanguage::Rust,
        priority: WorkPriority::Foreground,
        deadline: None,
    };
    let (parsed, declarations) = tokio::join!(
        analysis.parse(input.clone()),
        analysis.declarations(input.clone())
    );
    let root = parsed.unwrap();
    assert!(Arc::ptr_eq(&root, &declarations.unwrap()));
    assert_eq!(root.declarations()[0].name, "café");
    assert_eq!(analysis.usage().outlines, 0);
    let outline = root.outline();
    assert_eq!(analysis.usage().highlights, 0);
    let (left, right) = tokio::join!(
        analysis.analyze(input.clone()),
        analysis.analyze(input.clone())
    );
    let rendered = left.unwrap();
    assert!(!rendered.captures().is_empty());
    assert!(Arc::ptr_eq(&outline, &rendered.outline()));
    assert!(Arc::ptr_eq(&root, &right.unwrap().into_root()));
    assert_eq!(analysis.usage().highlights, 1);

    let mut other = input.clone();
    other.language = SyntaxLanguage::Typescript;
    assert!(!Arc::ptr_eq(&root, &analysis.parse(other).await.unwrap()));
    analysis.close();
    assert!(matches!(
        analysis.parse(input.clone()).await,
        Err(SyntaxError::Closed)
    ));
    assert!(SourceAnalysis::new(pool).parse(input).await.is_ok());
}

#[test]
fn rust_declaration_formatting_preserves_syntax_and_comments_across_line_endings() {
    let normalized =
        include_str!("fixtures/declaration_formatting/rust.rs.txt").replace("\r\n", "\n");
    let corpus = normalized.as_str();
    let expected = meaning(corpus);
    for (width, input) in [(40, corpus.to_owned()), (120, corpus.replace('\n', "\r\n"))] {
        let formatted = DeclarationOverview::format_with_width("corpus.rs", &input, width).unwrap();
        assert_eq!(meaning(&formatted), expected, "width {width}");
        assert_eq!(
            DeclarationOverview::format_with_width("corpus.rs", &formatted, width).unwrap(),
            formatted,
        );
    }
    let presentation = DeclarationOverview::present("corpus.rs", corpus).unwrap();
    assert_eq!(meaning(&presentation.text), expected);
}

#[derive(Debug, PartialEq)]
struct Meaning {
    syntax: Vec<String>,
    comments: Vec<String>,
}

fn meaning(source: &str) -> Meaning {
    let mut parser = Parser::new();
    parser
        .set_language(&SyntaxLanguage::Rust.grammar())
        .unwrap();
    let tree = parser.parse(source, None).unwrap();
    if tree.root_node().has_error() {
        let mut pending = vec![tree.root_node()];
        let mut errors = Vec::new();
        while let Some(node) = pending.pop() {
            if node.is_error() || node.is_missing() {
                errors.push(format!(
                    "{} at {:?}: {:?}",
                    node.kind(),
                    node.start_position(),
                    &source[node.byte_range()]
                ));
            }
            let mut cursor = node.walk();
            pending.extend(node.children(&mut cursor));
        }
        panic!("invalid fixture or formatted syntax: {}", errors.join("\n"));
    }
    let mut result = Meaning {
        syntax: Vec::new(),
        comments: Vec::new(),
    };
    visit(tree.root_node(), source, &mut result);
    result
}

fn visit(node: Node<'_>, source: &str, result: &mut Meaning) {
    if node.kind().contains("comment") {
        for line in source[node.byte_range()].lines() {
            let content = line
                .trim()
                .trim_start_matches('/')
                .trim_start_matches('!')
                .trim_start_matches('-')
                .trim_start_matches('*')
                .trim_end_matches("*/");
            result
                .comments
                .extend(content.split_whitespace().map(str::to_owned));
        }
        return;
    }
    // Optional separators can be inserted by formatting. The tree still distinguishes
    // tuple fields, type arguments, statements, and every enclosing declaration.
    if matches!(node.kind(), "," | ";") {
        return;
    }
    result.syntax.push(format!("({}", node.kind()));
    if node.child_count() == 0 {
        result.syntax.push(source[node.byte_range()].to_owned());
    } else {
        let mut cursor = node.walk();
        for child in node.children(&mut cursor) {
            visit(child, source, result);
        }
    }
    result.syntax.push(")".into());
}
