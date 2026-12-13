use forge_tools::lsp::{self, FILE, SYMBOL, rename::parse, request::Arguments};
use serde::Serialize;
use serde_json::{Value, to_value};

#[derive(Serialize, Clone, Copy)]
struct Project<'a> {
    path: &'a str,
    language: &'a str,
}

const LUA: Project<'static> = Project {
    path: "nvim",
    language: "lua",
};

#[derive(Serialize)]
struct Selection<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    workspace: Option<Project<'a>>,
    #[serde(flatten)]
    operation: Query<'a>,
}

#[derive(Serialize, Clone, Copy)]
#[serde(untagged)]
enum Query<'a> {
    Empty {},
    Symbols {
        query: &'a str,
    },
    SourceSymbols {
        path: &'a str,
        query: &'a str,
    },
    Definition {
        path: &'a str,
        symbol: &'a str,
    },
    Context {
        path: &'a str,
        symbol: &'a str,
        include: [&'a str; 1],
    },
    References {
        symbol: &'a str,
    },
    Calls {
        symbol: &'a str,
        direction: &'a str,
    },
    Paths {
        from: Symbol<'a>,
        to: Symbol<'a>,
    },
}

#[derive(Serialize, Clone, Copy)]
struct Symbol<'a> {
    symbol: &'a str,
}

impl Query<'_> {
    fn select(self, workspace: Option<Project<'_>>) -> Value {
        to_value(Selection {
            workspace,
            operation: self,
        })
        .unwrap()
    }
}

#[test]
fn semantic_tools_require_project_selection() {
    let rust = Project {
        path: ".",
        language: "rust",
    };
    let query = Query::Symbols { query: "Store" };
    assert!(Arguments::parse(lsp::SYMBOLS, query.select(Some(rust))).is_ok());
    for input in invalid_selections() {
        assert!(Arguments::parse(lsp::SYMBOLS, input).is_err());
    }
    let empty = Query::Empty {};
    assert!(Arguments::parse(lsp::WORKSPACE_LIST, empty.select(None)).is_ok());
    let source = Query::SourceSymbols {
        path: "src",
        query: "Store",
    };
    assert!(Arguments::parse(lsp::SOURCE_SYMBOLS, source.select(None)).is_ok());
    let file = Query::Definition {
        path: "src/lib.rs",
        symbol: "Store",
    };
    assert!(Arguments::parse(lsp::CONTEXT, file.select(None)).is_ok());
    let related = Query::Context {
        path: "src/lib.rs",
        symbol: "Store",
        include: ["references"],
    };
    assert!(Arguments::parse(lsp::CONTEXT, related.select(None)).is_err());
}

fn invalid_selections() -> Vec<Value> {
    #[derive(Serialize)]
    struct InvalidProject {
        #[serde(skip_serializing_if = "Option::is_none")]
        path: Option<&'static str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        language: Option<&'static str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        server: Option<&'static str>,
    }
    #[derive(Serialize)]
    struct Symbols<T> {
        workspace: T,
        query: &'static str,
    }
    let mut cases = vec![
        to_value(Symbols {
            workspace: "src",
            query: "Store",
        })
        .unwrap(),
    ];
    for (path, language, server) in [
        (Some(""), Some("lua"), None),
        (Some("nvim"), Some("unknown"), None),
        (Some("nvim"), None, None),
        (None, Some("lua"), None),
        (Some("nvim"), Some("lua"), Some("lua_ls")),
    ] {
        let workspace = InvalidProject {
            path,
            language,
            server,
        };
        cases.push(
            to_value(Symbols {
                workspace,
                query: "Store",
            })
            .unwrap(),
        );
    }
    cases
}

/// Keep all semantic tool boundaries on the same path and language contract.
#[test]
fn every_semantic_tool_accepts_lua_selection() {
    let symbol = "sample";
    let path = "nvim/init.lua";
    for (tool, query) in [
        (lsp::SYMBOLS, Query::Symbols { query: symbol }),
        (lsp::DEFINITION, Query::Definition { path, symbol }),
        (
            lsp::CONTEXT,
            Query::Context {
                path,
                symbol,
                include: ["references"],
            },
        ),
        (lsp::REFERENCES, Query::References { symbol }),
        (
            lsp::CALLS,
            Query::Calls {
                symbol,
                direction: "incoming",
            },
        ),
        (
            lsp::PATHS,
            Query::Paths {
                from: Symbol { symbol },
                to: Symbol { symbol: "target" },
            },
        ),
        (lsp::DIAGNOSTICS, Query::Empty {}),
        (lsp::STATUS, Query::Empty {}),
    ] {
        assert!(
            Arguments::parse(tool, query.select(None)).is_err(),
            "{tool} accepted a missing project"
        );
        let parsed = Arguments::parse(tool, query.select(Some(LUA)))
            .expect("Lua project selection must parse");
        assert_eq!(to_value(parsed.workspace).unwrap(), to_value(LUA).unwrap());
    }
}

/// Keep both mutation tools on the same selector as read-only tools.
#[test]
fn rename_tools_accept_lua_project_selection() {
    #[derive(Serialize)]
    struct RenameSymbol {
        workspace: Project<'static>,
        path: &'static str,
        symbol: &'static str,
        new_name: &'static str,
    }
    #[derive(Serialize)]
    struct MoveFile<T> {
        workspace: T,
        old_path: &'static str,
        new_path: &'static str,
    }
    let symbol = RenameSymbol {
        workspace: LUA,
        path: "nvim/init.lua",
        symbol: "sample",
        new_name: "renamed",
    };
    let file = MoveFile {
        workspace: LUA,
        old_path: "nvim/old.lua",
        new_path: "nvim/new.lua",
    };
    let invalid = MoveFile {
        workspace: "nvim/.luarc.json",
        old_path: file.old_path,
        new_path: file.new_path,
    };
    assert!(parse(SYMBOL, to_value(symbol).unwrap()).is_ok());
    assert!(parse(FILE, to_value(file).unwrap()).is_ok());
    assert!(parse(FILE, to_value(invalid).unwrap()).is_err());
}

/// Keep every semantic tool and both renames on the same public selector schema.
#[test]
fn every_semantic_schema_uses_project_selection() {
    for definition in forge_tools::Catalog
        .definition_list()
        .into_iter()
        .filter(|tool| tool.name.starts_with("lsp_"))
    {
        let selection = &definition.input_schema["properties"]["workspace"];
        if matches!(
            definition.name,
            "lsp_overview" | "lsp_source_symbols" | "lsp_workspace_list"
        ) {
            assert!(
                selection.is_null(),
                "{} unexpectedly accepts workspace",
                definition.name
            );
        } else {
            assert_eq!(
                selection["properties"]["language"]["enum"],
                to_value(["rust", "typescript", "lua"]).unwrap(),
                "{} has a different selector",
                definition.name
            );
        }
    }
}
