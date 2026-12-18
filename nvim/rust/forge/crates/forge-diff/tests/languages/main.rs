//! One filterable round trip per language, with optional focused assertions.
use forge_diff::test_support::{assert_inverse, fixture_languages, fixtures, standalone};
use forge_syntax::syntax::{LanguageCapability, SyntaxLanguage};

macro_rules! languages {
    ($($name:ident => $parser:expr $(, $tests:literal)?;)*) => {
        #[test]
        fn every_language_has_a_runner() {
            let mut registered = [$(stringify!($name),)*];
            registered.sort_unstable();
            assert_eq!(fixture_languages(), registered);
        }

        $(
            mod $name {
                #[tokio::test]
                async fn source_pairs_round_trip() {
                    super::round_trip(stringify!($name), $parser).await;
                }

                $(include!($tests);)?
            }
        )*
    };
}

languages! {
    bash => Some(super::SyntaxLanguage::Bash), "bash.rs";
    c => Some(super::SyntaxLanguage::C), "c.rs";
    common_lisp => Some(super::SyntaxLanguage::CommonLisp), "common_lisp.rs";
    cpp => Some(super::SyntaxLanguage::Cpp), "cpp.rs";
    csharp => Some(super::SyntaxLanguage::CSharp), "csharp.rs";
    css => Some(super::SyntaxLanguage::Css), "css.rs";
    cue => Some(super::SyntaxLanguage::Cue), "cue.rs";
    dart => Some(super::SyntaxLanguage::Dart), "dart.rs";
    glsl => Some(super::SyntaxLanguage::Glsl), "glsl.rs";
    go => Some(super::SyntaxLanguage::Go), "go.rs";
    hlsl => Some(super::SyntaxLanguage::Hlsl), "hlsl.rs";
    html => Some(super::SyntaxLanguage::Html), "html.rs";
    java => Some(super::SyntaxLanguage::Java), "java.rs";
    javascript => Some(super::SyntaxLanguage::Javascript), "javascript.rs";
    json => Some(super::SyntaxLanguage::Json), "json.rs";
    jsx => Some(super::SyntaxLanguage::Javascript), "jsx.rs";
    kotlin => Some(super::SyntaxLanguage::Kotlin), "kotlin.rs";
    lua => Some(super::SyntaxLanguage::Lua), "lua.rs";
    markdown => Some(super::SyntaxLanguage::Markdown), "markdown.rs";
    nushell => Some(super::SyntaxLanguage::Nu), "nushell.rs";
    powershell => Some(super::SyntaxLanguage::PowerShell), "powershell.rs";
    python => Some(super::SyntaxLanguage::Python), "python.rs";
    r => Some(super::SyntaxLanguage::R), "r.rs";
    rust => Some(super::SyntaxLanguage::Rust), "rust.rs";
    slang => Some(super::SyntaxLanguage::Slang), "slang.rs";
    sql => Some(super::SyntaxLanguage::Sql), "sql.rs";
    swift => Some(super::SyntaxLanguage::Swift), "swift.rs";
    text => None;
    toml => Some(super::SyntaxLanguage::Toml), "toml.rs";
    tsx => Some(super::SyntaxLanguage::Tsx), "tsx.rs";
    typescript => Some(super::SyntaxLanguage::Typescript), "typescript.rs";
    vue => Some(super::SyntaxLanguage::Vue), "vue.rs";
    wgsl => Some(super::SyntaxLanguage::Wgsl), "wgsl.rs";
    yaml => Some(super::SyntaxLanguage::Yaml), "yaml.rs";
    zsh => Some(super::SyntaxLanguage::Zsh), "zsh.rs";
}

async fn round_trip(language: &str, expected: Option<SyntaxLanguage>) {
    if let Some(parser) = expected {
        assert!(parser.supports(LanguageCapability::Units), "{language} needs structural queries");
    }
    let (engine, _) = standalone(Default::default(), 2);
    for (name, input) in fixtures(language) {
        eprintln!("comparing {language}/{name}");
        assert_eq!(input.language, expected, "{language}/{name}");
        let diff = input.compare(&engine).await;
        assert_inverse(&diff, &input.before, &input.after);
    }
}
