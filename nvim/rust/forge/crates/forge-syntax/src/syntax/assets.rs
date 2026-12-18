use tree_sitter::Language;
use tree_sitter_language::LanguageFn;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum SyntaxLanguage {
    Rust,
    Typescript,
    Tsx,
    Lua,
    Python,
    C,
    Cpp,
    Vim,
    Vimdoc,
    Json,
    Query,
    Javascript,
    Css,
    Html,
    Wgsl,
    Glsl,
    CSharp,
    Toml,
    Slang,
    Yaml,
    Nu,
    Markdown,
    MarkdownInline,
    Latex,
    Cue,
    Algorithm,
}

impl SyntaxLanguage {
    pub const ALL: &[Self] = &[
        Self::Rust,
        Self::Typescript,
        Self::Tsx,
        Self::Lua,
        Self::Python,
        Self::C,
        Self::Cpp,
        Self::Vim,
        Self::Vimdoc,
        Self::Json,
        Self::Query,
        Self::Javascript,
        Self::Css,
        Self::Html,
        Self::Wgsl,
        Self::Glsl,
        Self::CSharp,
        Self::Toml,
        Self::Slang,
        Self::Yaml,
        Self::Nu,
        Self::Markdown,
        Self::MarkdownInline,
        Self::Latex,
        Self::Cue,
        Self::Algorithm,
    ];
    pub fn name(self) -> &'static str {
        match self {
            Self::Rust => "rust",
            Self::Typescript => "typescript",
            Self::Tsx => "tsx",
            Self::Lua => "lua",
            Self::Python => "python",
            Self::C => "c",
            Self::Cpp => "cpp",
            Self::Vim => "vim",
            Self::Vimdoc => "vimdoc",
            Self::Json => "json",
            Self::Query => "query",
            Self::Javascript => "javascript",
            Self::Css => "css",
            Self::Html => "html",
            Self::Wgsl => "wgsl",
            Self::Glsl => "glsl",
            Self::CSharp => "c_sharp",
            Self::Toml => "toml",
            Self::Slang => "slang",
            Self::Yaml => "yaml",
            Self::Nu => "nu",
            Self::Markdown => "markdown",
            Self::MarkdownInline => "markdown_inline",
            Self::Latex => "latex",
            Self::Cue => "cue",
            Self::Algorithm => "algorithm",
        }
    }
    pub fn for_path(path: &str) -> Option<Self> {
        let name = path.rsplit(['/', '\\']).next()?;
        let extension = name.rsplit_once('.')?.1;
        Self::from_name(match extension {
            "rs" => "rust",
            "md" => "markdown",
            "scm" => "query",
            "h" => "c",
            "C" | "cc" | "cxx" | "c++" | "hpp" | "hh" | "hxx" | "h++" | "ipp" | "tpp" => "cpp",
            "yml" => "yaml",
            "jsx" | "mjs" | "cjs" => "javascript",
            "mts" | "cts" => "typescript",
            _ => extension,
        })
    }

    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            "rust" => Some(Self::Rust),
            "typescript" | "ts" => Some(Self::Typescript),
            "tsx" | "typescriptreact" => Some(Self::Tsx),
            "lua" => Some(Self::Lua),
            "python" | "py" | "pyi" | "pyw" => Some(Self::Python),
            "c" => Some(Self::C),
            "cpp" | "c++" => Some(Self::Cpp),
            "vim" => Some(Self::Vim),
            "vimdoc" | "help" => Some(Self::Vimdoc),
            "json" => Some(Self::Json),
            "query" | "scm" => Some(Self::Query),
            "javascript" | "js" | "javascriptreact" => Some(Self::Javascript),
            "css" => Some(Self::Css),
            "html" => Some(Self::Html),
            "wgsl" | "wgslx" => Some(Self::Wgsl),
            "glsl" | "frag" | "vert" => Some(Self::Glsl),
            "c_sharp" | "cs" | "csharp" => Some(Self::CSharp),
            "toml" => Some(Self::Toml),
            "slang" | "shaderslang" => Some(Self::Slang),
            "yaml" => Some(Self::Yaml),
            "nu" => Some(Self::Nu),
            "markdown" => Some(Self::Markdown),
            "markdown_inline" => Some(Self::MarkdownInline),
            "latex" | "tex" => Some(Self::Latex),
            "cue" => Some(Self::Cue),
            "algorithm" | "pseudocode" => Some(Self::Algorithm),
            _ => None,
        }
    }
    /// Returns the selected upstream or locally compiled grammar.
    pub fn grammar(self) -> Language {
        unsafe extern "C" {
            fn tree_sitter_wgsl() -> *const ();
            fn tree_sitter_latex() -> *const ();
            fn tree_sitter_cue() -> *const ();
            fn tree_sitter_algorithm() -> *const ();
        }
        match self {
            Self::Rust => tree_sitter_rust::LANGUAGE.into(),
            Self::Typescript => tree_sitter_typescript::LANGUAGE_TYPESCRIPT.into(),
            Self::Tsx => tree_sitter_typescript::LANGUAGE_TSX.into(),
            Self::Lua => tree_sitter_lua::LANGUAGE.into(),
            Self::Python => tree_sitter_python::LANGUAGE.into(),
            Self::C => tree_sitter_c::LANGUAGE.into(),
            Self::Cpp => tree_sitter_cpp::LANGUAGE.into(),
            Self::Vim => tree_sitter_vim::language(),
            Self::Vimdoc => tree_sitter_vimdoc::language(),
            Self::Json => tree_sitter_json::LANGUAGE.into(),
            Self::Query => tree_sitter_query::LANGUAGE.into(),
            Self::Javascript => tree_sitter_javascript::LANGUAGE.into(),
            Self::Css => tree_sitter_css::LANGUAGE.into(),
            Self::Html => tree_sitter_html::LANGUAGE.into(),
            Self::Glsl => tree_sitter_glsl::LANGUAGE_GLSL.into(),
            Self::CSharp => tree_sitter_c_sharp::LANGUAGE.into(),
            Self::Toml => tree_sitter_toml_ng::LANGUAGE.into(),
            Self::Slang => tree_sitter_slang::LANGUAGE_SLANG.into(),
            Self::Yaml => tree_sitter_yaml::LANGUAGE.into(),
            Self::Nu => tree_sitter_nu::LANGUAGE.into(),
            Self::Markdown => tree_sitter_md::LANGUAGE.into(),
            Self::MarkdownInline => tree_sitter_md::INLINE_LANGUAGE.into(),
            Self::Wgsl => Language::new(unsafe { LanguageFn::from_raw(tree_sitter_wgsl) }),
            Self::Latex => Language::new(unsafe { LanguageFn::from_raw(tree_sitter_latex) }),
            Self::Cue => Language::new(unsafe { LanguageFn::from_raw(tree_sitter_cue) }),
            Self::Algorithm => {
                Language::new(unsafe { LanguageFn::from_raw(tree_sitter_algorithm) })
            }
        }
    }
}

pub(crate) struct QueryAsset {
    pub language: &'static str,
    pub kind: &'static str,
    pub origin: &'static str,
    #[cfg(test)]
    pub path: &'static str,
    pub text: &'static str,
}

/// Embedded constants for source languages with declaration capabilities.
pub(super) const LANGUAGE_SPEC_ASSET: &[(SyntaxLanguage, &str)] = &[
    (
        SyntaxLanguage::Rust,
        include_str!("../../query/forge/rust/language.toml"),
    ),
    (
        SyntaxLanguage::Typescript,
        include_str!("../../query/forge/typescript/language.toml"),
    ),
    (
        SyntaxLanguage::Tsx,
        include_str!("../../query/forge/tsx/language.toml"),
    ),
    (
        SyntaxLanguage::Javascript,
        include_str!("../../query/forge/javascript/language.toml"),
    ),
    (
        SyntaxLanguage::Lua,
        include_str!("../../query/forge/lua/language.toml"),
    ),
];

macro_rules! diff_filters {
    ($lang:literal) => {
        QueryAsset {
            language: $lang,
            kind: "diff_filters",
            origin: "forge",
            #[cfg(test)]
            path: concat!("query/forge/", $lang, "/diff_filters.scm"),
            text: include_str!(concat!("../../query/forge/", $lang, "/diff_filters.scm")),
        }
    };
}

pub(crate) const QUERY_ASSET: &[QueryAsset] = &[
    QueryAsset { language: "ecma", kind: "normalized", origin: "forge",
        #[cfg(test)] path: "query/forge/ecma/normalized.scm", text: include_str!("../../query/forge/ecma/normalized.scm") },
    QueryAsset { language: "typescript", kind: "normalized", origin: "forge",
        #[cfg(test)] path: "query/forge/typescript/normalized.scm", text: include_str!("../../query/forge/typescript/normalized.scm") },
    QueryAsset { language: "javascript", kind: "normalized", origin: "forge",
        #[cfg(test)] path: "query/forge/javascript/normalized.scm", text: include_str!("../../query/forge/javascript/normalized.scm") },
    QueryAsset { language: "tsx", kind: "normalized", origin: "forge",
        #[cfg(test)] path: "query/forge/tsx/normalized.scm", text: include_str!("../../query/forge/tsx/normalized.scm") },
    QueryAsset { language: "rust", kind: "normalized", origin: "forge",
        #[cfg(test)] path: "query/forge/rust/normalized.scm", text: include_str!("../../query/forge/rust/normalized.scm") },
    QueryAsset { language: "lua", kind: "normalized", origin: "forge",
        #[cfg(test)] path: "query/forge/lua/normalized.scm", text: include_str!("../../query/forge/lua/normalized.scm") },
    QueryAsset { language: "ecma", kind: "diff_extractions", origin: "forge",
        #[cfg(test)] path: "query/forge/ecma/diff_extractions.scm", text: include_str!("../../query/forge/ecma/diff_extractions.scm") },
    QueryAsset { language: "javascript", kind: "diff_extractions", origin: "forge",
        #[cfg(test)] path: "query/forge/javascript/diff_extractions.scm", text: include_str!("../../query/forge/javascript/diff_extractions.scm") },
    QueryAsset { language: "typescript", kind: "diff_extractions", origin: "forge",
        #[cfg(test)] path: "query/forge/typescript/diff_extractions.scm", text: include_str!("../../query/forge/typescript/diff_extractions.scm") },
    QueryAsset { language: "tsx", kind: "diff_extractions", origin: "forge",
        #[cfg(test)] path: "query/forge/tsx/diff_extractions.scm", text: include_str!("../../query/forge/tsx/diff_extractions.scm") },
    QueryAsset { language: "rust", kind: "diff_extractions", origin: "forge",
        #[cfg(test)] path: "query/forge/rust/diff_extractions.scm", text: include_str!("../../query/forge/rust/diff_extractions.scm") },
    diff_filters!("ecma"),
    diff_filters!("typescript"),
    diff_filters!("tsx"),
    diff_filters!("javascript"),
    diff_filters!("rust"),
    diff_filters!("lua"),
    diff_filters!("python"),
    diff_filters!("c"),
    diff_filters!("cpp"),
    diff_filters!("c_sharp"),
    diff_filters!("cue"),
    diff_filters!("wgsl"),
    diff_filters!("css"),
    diff_filters!("glsl"),
    diff_filters!("slang"),
    QueryAsset {
        language: "rust",
        kind: "references",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/rust/references.scm",
        text: include_str!("../../query/forge/rust/references.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "references",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/typescript/references.scm",
        text: include_str!("../../query/forge/typescript/references.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "references",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/tsx/references.scm",
        text: include_str!("../../query/forge/tsx/references.scm"),
    },
    QueryAsset {
        language: "lua",
        kind: "references",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/lua/references.scm",
        text: include_str!("../../query/forge/lua/references.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "imports",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/rust/imports.scm",
        text: include_str!("../../query/forge/rust/imports.scm"),
    },
    QueryAsset {
        language: "ecma",
        kind: "imports",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/ecma/imports.scm",
        text: include_str!("../../query/forge/ecma/imports.scm"),
    },
    QueryAsset {
        language: "lua",
        kind: "imports",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/lua/imports.scm",
        text: include_str!("../../query/forge/lua/imports.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "imports",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/typescript/imports.scm",
        text: include_str!("../../query/forge/typescript/imports.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "imports",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/tsx/imports.scm",
        text: include_str!("../../query/forge/tsx/imports.scm"),
    },
    QueryAsset {
        language: "javascript",
        kind: "imports",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/javascript/imports.scm",
        text: include_str!("../../query/forge/javascript/imports.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "declarations",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/rust/declarations.scm",
        text: include_str!("../../query/forge/rust/declarations.scm"),
    },
    QueryAsset {
        language: "lua",
        kind: "declarations",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/lua/declarations.scm",
        text: include_str!("../../query/forge/lua/declarations.scm"),
    },
    QueryAsset {
        language: "ecma",
        kind: "declarations",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/ecma/declarations.scm",
        text: include_str!("../../query/forge/ecma/declarations.scm"),
    },
    QueryAsset {
        language: "javascript",
        kind: "declarations",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/javascript/declarations.scm",
        text: include_str!("../../query/forge/javascript/declarations.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "declarations",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/typescript/declarations.scm",
        text: include_str!("../../query/forge/typescript/declarations.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "declarations",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/tsx/declarations.scm",
        text: include_str!("../../query/forge/tsx/declarations.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "design",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/tsx/design.scm",
        text: include_str!("../../query/forge/tsx/design.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "design",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/rust/design.scm",
        text: include_str!("../../query/forge/rust/design.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "design",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/typescript/design.scm",
        text: include_str!("../../query/forge/typescript/design.scm"),
    },
    QueryAsset {
        language: "lua",
        kind: "design",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/lua/design.scm",
        text: include_str!("../../query/forge/lua/design.scm"),
    },
    QueryAsset {
        language: "algorithm",
        kind: "highlights",
        origin: "forge",
        #[cfg(test)]
        path: "query/local/algorithm/highlights.scm",
        text: include_str!("../../query/local/algorithm/highlights.scm"),
    },
    QueryAsset {
        language: "python",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/python/highlights.scm",
        text: include_str!("../../query/upstream/python/highlights.scm"),
    },
    QueryAsset {
        language: "python",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/python/injections.scm",
        text: include_str!("../../query/upstream/python/injections.scm"),
    },
    QueryAsset {
        language: "javascript",
        kind: "diff_context",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/javascript/diff_context.scm",
        text: include_str!("../../query/forge/javascript/diff_context.scm"),
    },
    QueryAsset {
        language: "python",
        kind: "diff_context",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/python/diff_context.scm",
        text: include_str!("../../query/forge/python/diff_context.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "diff_context",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/rust/diff_context.scm",
        text: include_str!("../../query/forge/rust/diff_context.scm"),
    },
    QueryAsset {
        language: "slang",
        kind: "diff_context",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/slang/diff_context.scm",
        text: include_str!("../../query/forge/slang/diff_context.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "diff_context",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/tsx/diff_context.scm",
        text: include_str!("../../query/forge/tsx/diff_context.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "diff_context",
        origin: "forge",
        #[cfg(test)]
        path: "query/forge/typescript/diff_context.scm",
        text: include_str!("../../query/forge/typescript/diff_context.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "highlights",
        origin: "repository",
        #[cfg(test)]
        path: "query/repository/rust/highlights.scm",
        text: include_str!("../../query/repository/rust/highlights.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "highlights",
        origin: "repository",
        #[cfg(test)]
        path: "query/repository/typescript/highlights.scm",
        text: include_str!("../../query/repository/typescript/highlights.scm"),
    },
    QueryAsset {
        language: "c",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/c/highlights.scm",
        text: include_str!("../../query/upstream/c/highlights.scm"),
    },
    QueryAsset {
        language: "c",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/c/injections.scm",
        text: include_str!("../../query/upstream/c/injections.scm"),
    },
    QueryAsset {
        language: "c_sharp",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/c_sharp/highlights.scm",
        text: include_str!("../../query/upstream/c_sharp/highlights.scm"),
    },
    QueryAsset {
        language: "c_sharp",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/c_sharp/injections.scm",
        text: include_str!("../../query/upstream/c_sharp/injections.scm"),
    },
    QueryAsset {
        language: "cpp",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/cpp/highlights.scm",
        text: include_str!("../../query/upstream/cpp/highlights.scm"),
    },
    QueryAsset {
        language: "cpp",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/cpp/injections.scm",
        text: include_str!("../../query/upstream/cpp/injections.scm"),
    },
    QueryAsset {
        language: "css",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/css/highlights.scm",
        text: include_str!("../../query/upstream/css/highlights.scm"),
    },
    QueryAsset {
        language: "css",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/css/injections.scm",
        text: include_str!("../../query/upstream/css/injections.scm"),
    },
    QueryAsset {
        language: "cue",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/cue/highlights.scm",
        text: include_str!("../../query/upstream/cue/highlights.scm"),
    },
    QueryAsset {
        language: "cue",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/cue/injections.scm",
        text: include_str!("../../query/upstream/cue/injections.scm"),
    },
    QueryAsset {
        language: "ecma",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/ecma/highlights.scm",
        text: include_str!("../../query/upstream/ecma/highlights.scm"),
    },
    QueryAsset {
        language: "ecma",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/ecma/injections.scm",
        text: include_str!("../../query/upstream/ecma/injections.scm"),
    },
    QueryAsset {
        language: "glsl",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/glsl/highlights.scm",
        text: include_str!("../../query/upstream/glsl/highlights.scm"),
    },
    QueryAsset {
        language: "glsl",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/glsl/injections.scm",
        text: include_str!("../../query/upstream/glsl/injections.scm"),
    },
    QueryAsset {
        language: "html",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/html/highlights.scm",
        text: include_str!("../../query/upstream/html/highlights.scm"),
    },
    QueryAsset {
        language: "html",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/html/injections.scm",
        text: include_str!("../../query/upstream/html/injections.scm"),
    },
    QueryAsset {
        language: "html_tags",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/html_tags/highlights.scm",
        text: include_str!("../../query/upstream/html_tags/highlights.scm"),
    },
    QueryAsset {
        language: "javascript",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/javascript/highlights.scm",
        text: include_str!("../../query/upstream/javascript/highlights.scm"),
    },
    QueryAsset {
        language: "javascript",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/javascript/injections.scm",
        text: include_str!("../../query/upstream/javascript/injections.scm"),
    },
    QueryAsset {
        language: "json",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/json/highlights.scm",
        text: include_str!("../../query/upstream/json/highlights.scm"),
    },
    QueryAsset {
        language: "jsx",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/jsx/highlights.scm",
        text: include_str!("../../query/upstream/jsx/highlights.scm"),
    },
    QueryAsset {
        language: "jsx",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/jsx/injections.scm",
        text: include_str!("../../query/upstream/jsx/injections.scm"),
    },
    QueryAsset {
        language: "latex",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/latex/highlights.scm",
        text: include_str!("../../query/upstream/latex/highlights.scm"),
    },
    QueryAsset {
        language: "latex",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/latex/injections.scm",
        text: include_str!("../../query/upstream/latex/injections.scm"),
    },
    QueryAsset {
        language: "lua",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/lua/highlights.scm",
        text: include_str!("../../query/upstream/lua/highlights.scm"),
    },
    QueryAsset {
        language: "lua",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/lua/injections.scm",
        text: include_str!("../../query/upstream/lua/injections.scm"),
    },
    QueryAsset {
        language: "markdown",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/markdown/highlights.scm",
        text: include_str!("../../query/upstream/markdown/highlights.scm"),
    },
    QueryAsset {
        language: "markdown",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/markdown/injections.scm",
        text: include_str!("../../query/upstream/markdown/injections.scm"),
    },
    QueryAsset {
        language: "markdown_inline",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/markdown_inline/highlights.scm",
        text: include_str!("../../query/upstream/markdown_inline/highlights.scm"),
    },
    QueryAsset {
        language: "markdown_inline",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/markdown_inline/injections.scm",
        text: include_str!("../../query/upstream/markdown_inline/injections.scm"),
    },
    QueryAsset {
        language: "nu",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/nu/highlights.scm",
        text: include_str!("../../query/upstream/nu/highlights.scm"),
    },
    QueryAsset {
        language: "nu",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/nu/injections.scm",
        text: include_str!("../../query/upstream/nu/injections.scm"),
    },
    QueryAsset {
        language: "query",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/query/highlights.scm",
        text: include_str!("../../query/upstream/query/highlights.scm"),
    },
    QueryAsset {
        language: "query",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/query/injections.scm",
        text: include_str!("../../query/upstream/query/injections.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/rust/highlights.scm",
        text: include_str!("../../query/upstream/rust/highlights.scm"),
    },
    QueryAsset {
        language: "rust",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/rust/injections.scm",
        text: include_str!("../../query/upstream/rust/injections.scm"),
    },
    QueryAsset {
        language: "slang",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/slang/highlights.scm",
        text: include_str!("../../query/upstream/slang/highlights.scm"),
    },
    QueryAsset {
        language: "slang",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/slang/injections.scm",
        text: include_str!("../../query/upstream/slang/injections.scm"),
    },
    QueryAsset {
        language: "toml",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/toml/highlights.scm",
        text: include_str!("../../query/upstream/toml/highlights.scm"),
    },
    QueryAsset {
        language: "toml",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/toml/injections.scm",
        text: include_str!("../../query/upstream/toml/injections.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/tsx/highlights.scm",
        text: include_str!("../../query/upstream/tsx/highlights.scm"),
    },
    QueryAsset {
        language: "tsx",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/tsx/injections.scm",
        text: include_str!("../../query/upstream/tsx/injections.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/typescript/highlights.scm",
        text: include_str!("../../query/upstream/typescript/highlights.scm"),
    },
    QueryAsset {
        language: "typescript",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/typescript/injections.scm",
        text: include_str!("../../query/upstream/typescript/injections.scm"),
    },
    QueryAsset {
        language: "vim",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/vim/highlights.scm",
        text: include_str!("../../query/upstream/vim/highlights.scm"),
    },
    QueryAsset {
        language: "vim",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/vim/injections.scm",
        text: include_str!("../../query/upstream/vim/injections.scm"),
    },
    QueryAsset {
        language: "vimdoc",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/vimdoc/highlights.scm",
        text: include_str!("../../query/upstream/vimdoc/highlights.scm"),
    },
    QueryAsset {
        language: "vimdoc",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/vimdoc/injections.scm",
        text: include_str!("../../query/upstream/vimdoc/injections.scm"),
    },
    QueryAsset {
        language: "wgsl",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/wgsl/highlights.scm",
        text: include_str!("../../query/upstream/wgsl/highlights.scm"),
    },
    QueryAsset {
        language: "wgsl",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/wgsl/injections.scm",
        text: include_str!("../../query/upstream/wgsl/injections.scm"),
    },
    QueryAsset {
        language: "yaml",
        kind: "highlights",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/yaml/highlights.scm",
        text: include_str!("../../query/upstream/yaml/highlights.scm"),
    },
    QueryAsset {
        language: "yaml",
        kind: "injections",
        origin: "upstream",
        #[cfg(test)]
        path: "query/upstream/yaml/injections.scm",
        text: include_str!("../../query/upstream/yaml/injections.scm"),
    },
];
