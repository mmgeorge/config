//! Register native parsers and their independent query capabilities together.
//! Canonical names and aliases also select paths. Extensions are path-only.
//! Shared packs participate in query inheritance without registering a parser.

use tree_sitter::Language;
use tree_sitter_language::LanguageFn;

/// A query bundled with its language and precedence layer.
pub(crate) struct QueryAsset {
    pub(crate) language: &'static str,
    pub(crate) kind: &'static str,
    pub(crate) origin: &'static str,
    #[cfg(test)]
    pub(crate) path: &'static str,
    pub(crate) text: &'static str,
}

/// Link an entry point compiled from the local grammar sources by build.rs.
macro_rules! local_grammar {
    ($parser:ident) => {{
        unsafe extern "C" {
            fn $parser() -> *const ();
        }
        // SAFETY: Each entry point is a generated Tree-sitter grammar function.
        Language::new(unsafe { LanguageFn::from_raw($parser) })
    }};
}

/// Keep local queries in the Forge precedence layer.
macro_rules! query_asset {
    (local, $name:literal, $kind:ident) => {
        query_asset!(local, $name, $kind, forge)
    };
    ($directory:ident, $name:literal, $kind:ident) => {
        query_asset!($directory, $name, $kind, $directory)
    };
    ($directory:ident, $name:literal, $kind:ident, $origin:ident) => {
        query_asset!(@embed $name, $kind, $origin, concat!(
            "query/", stringify!($directory), "/", $name, "/", stringify!($kind), ".scm"
        ))
    };
    (@embed $name:literal, $kind:ident, $origin:ident, $path:expr) => {
        QueryAsset {
            language: $name,
            kind: stringify!($kind),
            origin: stringify!($origin),
            #[cfg(test)]
            path: $path,
            text: include_str!(concat!("../../", $path)),
        }
    };
}

/// Generate direct lookups and immutable asset tables from the same entries.
macro_rules! registry {
    (
        languages {
            $(
                $variant:ident($name:literal, $grammar:expr) {
                    $(aliases: [$($alias:literal),+],)?
                    $(extensions: [$($extension:literal),+],)?
                    $(spec: $spec:literal,)?
                    queries: { $($origin:ident: [$($kind:ident),+],)* }
                }
            )*
        }
        shared {
            $(
                $parent:literal { $($layer:ident: [$($inherited:ident),+],)* }
            )*
        }
    ) => {
        /// Embedded constants for languages with a declaration specification.
        pub(super) const LANGUAGE_SPEC_ASSET: &[(SyntaxLanguage, &str)] = &[
            $($((
                SyntaxLanguage::$variant,
                include_str!(concat!("../../query/forge/", $name, "/", $spec)),
            ),)?)*
        ];

        /// Query selection resolves inheritance and precedence within each language and kind.
        pub(super) const QUERY_ASSET: &[QueryAsset] = &[
            $($($(query_asset!($origin, $name, $kind),)*)*)*
            $($($(query_asset!($layer, $parent, $inherited),)*)*)*
        ];

        /// A language with a native parser linked into Forge.
        #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
        pub enum SyntaxLanguage {
            $($variant,)*
        }

        impl SyntaxLanguage {
            /// Enumerate linked grammars in registration order.
            pub const ALL: &[Self] = &[$(Self::$variant,)*];

            /// Get the canonical query directory name.
            pub fn name(self) -> &'static str {
                match self {
                    $(Self::$variant => $name,)*
                }
            }

            /// Select a grammar from the case-sensitive final extension.
            pub fn for_path(path: &str) -> Option<Self> {
                let name = path.rsplit(['/', '\\']).next()?;
                let extension = name.rsplit_once('.')?.1;
                match extension {
                    $($($($extension)|+ => Some(Self::$variant),)?)*
                    _ => Self::from_name(extension),
                }
            }

            /// Resolve a canonical name or an explicit language alias.
            pub fn from_name(name: &str) -> Option<Self> {
                match name {
                    $($name $($(| $alias)+)? => Some(Self::$variant),)*
                    _ => None,
                }
            }

            /// Get the upstream or locally compiled grammar.
            pub fn grammar(self) -> Language {
                match self {
                    $(Self::$variant => $grammar,)*
                }
            }
        }
    };
}

registry! {
    languages {
        Rust("rust", tree_sitter_rust::LANGUAGE.into()) {
            extensions: ["rs"],
            spec: "language.toml",
            queries: {
                forge: [
                    units, extractions, filters, references,
                    imports, declarations, plan, context
                ],
                repository: [highlights],
                upstream: [highlights, injections],
            }
        }
        Typescript("typescript", tree_sitter_typescript::LANGUAGE_TYPESCRIPT.into()) {
            aliases: ["ts"],
            extensions: ["mts", "cts"],
            spec: "language.toml",
            queries: {
                forge: [
                    units, extractions, filters, references,
                    imports, declarations, plan, context
                ],
                repository: [highlights],
                upstream: [highlights, injections],
            }
        }
        Tsx("tsx", tree_sitter_typescript::LANGUAGE_TSX.into()) {
            aliases: ["typescriptreact"],
            spec: "language.toml",
            queries: {
                forge: [
                    units, extractions, filters, references,
                    imports, declarations, plan, context
                ],
                upstream: [highlights, injections],
            }
        }
        Lua("lua", tree_sitter_lua::LANGUAGE.into()) {
            spec: "language.toml",
            queries: {
                forge: [units, filters, references, imports, declarations, plan, context],
                upstream: [highlights, injections],
            }
        }
        Python("python", tree_sitter_python::LANGUAGE.into()) {
            aliases: ["py", "pyi", "pyw"],
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        C("c", tree_sitter_c::LANGUAGE.into()) {
            extensions: ["h"],
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Cpp("cpp", tree_sitter_cpp::LANGUAGE.into()) {
            aliases: ["c++"],
            extensions: ["C", "cc", "cxx", "hpp", "hh", "hxx", "h++", "ipp", "tpp"],
            spec: "language.toml",
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Vim("vim", tree_sitter_vim::language()) {
            queries: {
                upstream: [highlights, injections],
            }
        }
        Vimdoc("vimdoc", tree_sitter_vimdoc::language()) {
            aliases: ["help"],
            queries: {
                upstream: [highlights, injections],
            }
        }
        Json("json", tree_sitter_json::LANGUAGE.into()) {
            queries: {
                upstream: [highlights],
                forge: [units, context],
            }
        }
        Query("query", tree_sitter_query::LANGUAGE.into()) {
            aliases: ["scm"],
            queries: {
                upstream: [highlights, injections],
            }
        }
        Javascript("javascript", tree_sitter_javascript::LANGUAGE.into()) {
            aliases: ["js", "javascriptreact"],
            extensions: ["jsx", "mjs", "cjs"],
            spec: "language.toml",
            queries: {
                forge: [
                    units, extractions, filters, imports,
                    declarations, context
                ],
                upstream: [highlights, injections],
            }
        }
        Css("css", tree_sitter_css::LANGUAGE.into()) {
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Html("html", tree_sitter_html::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
                upstream: [highlights, injections],
            }
        }
        Wgsl("wgsl", local_grammar!(tree_sitter_wgsl)) {
            aliases: ["wgslx"],
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Glsl("glsl", tree_sitter_glsl::LANGUAGE_GLSL.into()) {
            aliases: ["frag", "vert"],
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        CSharp("c_sharp", tree_sitter_c_sharp::LANGUAGE.into()) {
            aliases: ["cs", "csharp"],
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Toml("toml", tree_sitter_toml_ng::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
                upstream: [highlights, injections],
            }
        }
        Slang("slang", tree_sitter_slang::LANGUAGE_SLANG.into()) {
            aliases: ["shaderslang"],
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Yaml("yaml", tree_sitter_yaml::LANGUAGE.into()) {
            extensions: ["yml"],
            queries: {
                forge: [units, context],
                upstream: [highlights, injections],
            }
        }
        Nu("nu", tree_sitter_nu::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
                upstream: [highlights, injections],
            }
        }
        Markdown("markdown", tree_sitter_md::LANGUAGE.into()) {
            extensions: ["md"],
            queries: {
                forge: [units, context],
                upstream: [highlights, injections],
            }
        }
        MarkdownInline("markdown_inline", tree_sitter_md::INLINE_LANGUAGE.into()) {
            queries: {
                upstream: [highlights, injections],
            }
        }
        Latex("latex", local_grammar!(tree_sitter_latex)) {
            aliases: ["tex"],
            queries: {
                upstream: [highlights, injections],
            }
        }
        Cue("cue", local_grammar!(tree_sitter_cue)) {
            queries: {
                forge: [units, filters, context],
                upstream: [highlights, injections],
            }
        }
        Bash("bash", tree_sitter_bash::LANGUAGE.into()) {
            extensions: ["sh"],
            spec: "language.toml",
            queries: {
                forge: [units, context],
            }
        }
        CommonLisp("common_lisp", tree_sitter_commonlisp::LANGUAGE_COMMONLISP.into()) {
            extensions: ["lisp", "cl", "lsp", "asd"],
            queries: {
                forge: [units, context],
            }
        }
        Dart("dart", tree_sitter_dart::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
            }
        }
        Go("go", tree_sitter_go::LANGUAGE.into()) {
            spec: "language.toml",
            queries: {
                forge: [units, context],
            }
        }
        Hlsl("hlsl", tree_sitter_hlsl::LANGUAGE_HLSL.into()) {
            extensions: ["hlsli"],
            queries: {
                forge: [units, context],
            }
        }
        Java("java", tree_sitter_java::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
            }
        }
        Kotlin("kotlin", tree_sitter_kotlin_sg::LANGUAGE.into()) {
            extensions: ["kt", "kts"],
            spec: "language.toml",
            queries: {
                forge: [units, context],
            }
        }
        PowerShell("powershell", tree_sitter_powershell::LANGUAGE.into()) {
            extensions: ["ps1", "psm1", "psd1"],
            queries: {
                forge: [units, context],
            }
        }
        R("r", tree_sitter_r::LANGUAGE.into()) {
            extensions: ["R"],
            queries: {
                forge: [units, context],
            }
        }
        Sql("sql", tree_sitter_sequel::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
            }
        }
        Swift("swift", tree_sitter_swift::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
            }
        }
        Vue("vue", tree_sitter_vue_next::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
            }
        }
        Zsh("zsh", tree_sitter_zsh::LANGUAGE.into()) {
            queries: {
                forge: [units, context],
            }
        }
        Algorithm("algorithm", local_grammar!(tree_sitter_algorithm)) {
            aliases: ["pseudocode"],
            queries: {
                local: [highlights],
            }
        }
    }
    shared {
        "ecma" {
            forge: [units, extractions, filters, imports, declarations],
            upstream: [highlights, injections],
        }
        "html_tags" {
            upstream: [highlights],
        }
        "jsx" {
            upstream: [highlights, injections],
        }
    }
}
