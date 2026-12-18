//! One filterable round trip per language, with optional focused assertions.
use forge_diff::test_support::{assert_inverse, fixture_languages, fixtures, standalone};
use forge_syntax::syntax::SyntaxLanguage;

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
    json => Some(super::SyntaxLanguage::Json), "json.rs";
    markdown => Some(super::SyntaxLanguage::Markdown);
    rust => Some(super::SyntaxLanguage::Rust);
    text => None;
    typescript => Some(super::SyntaxLanguage::Typescript), "typescript.rs";
}

async fn round_trip(language: &str, expected: Option<SyntaxLanguage>) {
    let (engine, _) = standalone(Default::default(), 2);
    for (name, input) in fixtures(language) {
        eprintln!("comparing {language}/{name}");
        assert_eq!(input.language, expected, "{language}/{name}");
        let diff = input.compare(&engine).await;
        assert_inverse(&diff, &input.before, &input.after);
    }
}
