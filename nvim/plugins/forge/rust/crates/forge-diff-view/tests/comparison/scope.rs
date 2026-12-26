//! A body edit should explain where it happened, even when neither
//! the member nor its owner changed within the ordinary three-line window.
use super::{DiffViewOptions, PAIR, SyntaxLanguage, compare, engine, frame, one_row, rows};
use forge_diff::test_support::assert_inverse;
use forge_syntax::syntax::LanguageCapability;
use std::path::Path;

macro_rules! scopes {
    ($($name:ident => $file:literal, [$($header:literal),+];)+) => {
        $(#[tokio::test]
        async fn $name() {
            check($file, &[$($header),+]).await;
        })+

        #[test]
        fn every_parsed_suite_has_context() {
            let mut registered = [$(stringify!($name)),+];
            registered.sort_unstable();
            let languages: Vec<_> = forge_diff::test_support::fixture_languages().into_iter()
                .filter(|language| language != "text").collect();
            assert_eq!(languages, registered);
        }
    };
}

// One-based source lines, outermost owner first. Line one is a different scope.
scopes! {
    bash => "bash.bash", [2];
    c => "c.c", [2];
    common_lisp => "common_lisp.lisp", [2];
    cpp => "cpp.cpp", [2, 4];
    csharp => "csharp.cs", [2, 4];
    css => "css.css", [2];
    cue => "cue.cue", [3, 4];
    dart => "dart.dart", [2, 3];
    glsl => "glsl.glsl", [2];
    go => "go.go", [4];
    hlsl => "hlsl.hlsl", [2];
    html => "html.html", [2, 3];
    java => "java.java", [2, 3];
    javascript => "javascript.js", [2, 3];
    json => "json.json", [3, 4];
    jsx => "jsx.jsx", [2];
    kotlin => "kotlin.kt", [4, 5];
    lua => "lua.lua", [2];
    markdown => "markdown.md", [3, 4];
    nushell => "nushell.nu", [2];
    powershell => "powershell.ps1", [2];
    python => "python.py", [4, 5];
    r => "r.R", [2];
    rust => "rust.rs", [4, 5];
    slang => "slang.slang", [2];
    sql => "sql.sql", [2];
    swift => "swift.swift", [2, 3];
    toml => "toml.toml", [4];
    tsx => "tsx.tsx", [3];
    typescript => "typescript.ts", [4, 5];
    vue => "vue.vue", [3, 4];
    wgsl => "wgsl.wgsl", [2];
    yaml => "yaml.yaml", [3, 4];
    zsh => "zsh.zsh", [2];
}

async fn check(file: &str, headers: &[usize]) {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/comparison/context")
        .join(file);
    let source = std::fs::read_to_string(path).unwrap();
    let revised = source.replace("75", "80");
    let language = SyntaxLanguage::for_path(file).unwrap();
    assert!(language.supports(LanguageCapability::Context));
    let edit = source.lines().position(|line| line.contains("75")).unwrap() + 1;
    assert!(edit > headers.last().unwrap() + 3);
    let result = compare(
        &engine(Default::default()),
        &source,
        &revised,
        Some(language),
    )
    .await;
    assert_inverse(&result.diff, &source, &revised);
    let [hunk] = result.diff.document(PAIR).unwrap().hunks() else {
        panic!("{file}")
    };
    assert_eq!(hunk.old_lines, edit - 1..edit);
    assert_eq!(hunk.new_lines, edit - 1..edit);
    for syntax in [&result.before, &result.after] {
        let syntax = syntax.as_ref().unwrap();
        assert!(!syntax.has_errors(), "{file} has syntax errors");
        let context = syntax.hunk_context(edit - 1).expect(file);
        for &header in headers {
            assert!(
                context.before.contains(&(header - 1)),
                "{file}: {context:?}"
            );
        }
        assert!(!context.before.contains(&0), "{file}: {context:?}");
    }

    let compact = result.combined();
    let mut full = compact
        .reconfigure(DiffViewOptions {
            compact_context: false,
            ..compact.options()
        })
        .unwrap();
    let rendered = frame(&mut full.clone(), one_row());
    assert_eq!(rendered, frame(&mut full, Default::default()));
    let visible = rows(&rendered, 0);
    let shown: Vec<_> = visible.iter().filter_map(|row| row.new).collect();
    assert!(
        shown.is_sorted() && shown.contains(&edit) && !shown.contains(&1),
        "{shown:?}"
    );
    for &header in headers {
        let header_rows: Vec<_> = visible
            .iter()
            .filter(|row| row.new == Some(header))
            .collect();
        let [row] = header_rows.as_slice() else {
            panic!("header {header}: {shown:?}")
        };
        assert_eq!(row.old, Some(header));
        assert_eq!(row.text, source.lines().nth(header - 1).unwrap());
        assert_eq!(row.kind, '=');
        assert!(row.added.is_empty() && row.removed.is_empty());
    }

    let mut compact = full.reconfigure(compact.options()).unwrap();
    let nearby = rows(&frame(&mut compact, one_row()), 0);
    assert!(nearby.iter().any(|row| row.new == Some(edit)));
    assert!(
        !nearby
            .iter()
            .any(|row| row.new.is_some_and(|line| headers.contains(&line)))
    );
}

#[tokio::test]
async fn body_only_changes_survive_outline_expansion() {
    use forge_diff_view::{source_diff::SourceDiffElement, view::DiffPresentation};

    for (file, owner) in [
        ("rust.rs", "impl Survey"),
        ("typescript.ts", "class Survey"),
    ] {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/comparison/context")
            .join(file);
        let source = std::fs::read_to_string(path).unwrap();
        let modified = source.replace("75", "80");
        let result = compare(
            &engine(Default::default()),
            &source,
            &modified,
            SyntaxLanguage::for_path(file),
        )
        .await;
        let mut view = result
            .combined()
            .into_reconfigured(DiffViewOptions {
                presentation: DiffPresentation::Semantic,
                tree_sitter_diff: true,
                ..Default::default()
            })
            .unwrap();
        let mut headers = Vec::new();
        while view.more() {
            view.demand(one_row()).unwrap();
        }
        view.render(file, |element, block| {
            if let SourceDiffElement::Declaration(signature) = element
                && !block.metadata.section.is_empty()
            {
                headers.push((signature.text.to_string(), signature.identity.clone()));
            }
            Ok(())
        })
        .unwrap();
        let [(outer, _), (inner, method)] = headers.as_slice() else {
            panic!("expected just the changed member and its owner: {headers:?}")
        };
        assert!(
            outer.contains(owner) && inner.contains("score("),
            "{headers:?}"
        );
        view.declaration(method, true, Default::default()).unwrap();
        let blocks = frame(&mut view, one_row());
        let rendered: Vec<_> = blocks
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect();
        for fragment in [owner, "score(", "80"] {
            assert_eq!(
                rendered
                    .iter()
                    .filter(|line| line.contains(fragment))
                    .count(),
                1,
                "{file} {fragment}: {rendered:?}"
            );
        }
        assert!(!rendered.iter().any(|line| line.contains("Preview")));
    }
}
