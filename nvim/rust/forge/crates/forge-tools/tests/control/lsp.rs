use forge_tools::lsp::{FILE, SYMBOL, rename::parse, request::Arguments};
use serde_json::json;

#[test]
fn semantic_tools_require_project_selection() {
    assert!(
        Arguments::parse(
            "lsp_symbols",
            json!({"workspace":{"path":".","language":"rust"},"query":"Store"})
        )
        .is_ok()
    );
    assert!(Arguments::parse("lsp_symbols", json!({"workspace":"src","query":"Store"})).is_err());
    assert!(Arguments::parse("lsp_workspace_list", json!({})).is_ok());
    for selection in [
        json!({"path":"", "language":"lua"}),
        json!({"path":"nvim", "language":"unknown"}),
        json!({"path":"nvim"}),
        json!({"language":"lua"}),
        json!({"path":"nvim", "language":"lua", "server":"lua_ls"}),
    ] {
        assert!(
            Arguments::parse(
                "lsp_symbols",
                json!({"workspace":selection,"query":"Store"})
            )
            .is_err()
        );
    }
    assert!(Arguments::parse("lsp_source_symbols", json!({"path":"src","query":"Store"})).is_ok());
    assert!(Arguments::parse("lsp_context", json!({"path":"src/lib.rs","symbol":"Store"})).is_ok());
    assert!(
        Arguments::parse(
            "lsp_context",
            json!({"path":"src/lib.rs","symbol":"Store","include":["references"]})
        )
        .is_err()
    );
}

/// Keep all semantic tool boundaries on the same path and language contract.
#[test]
fn every_semantic_tool_accepts_lua_selection() {
    for (tool, mut arguments) in [
        ("lsp_symbols", json!({"query":"sample"})),
        (
            "lsp_definition",
            json!({"path":"nvim/init.lua","symbol":"sample"}),
        ),
        (
            "lsp_context",
            json!({"path":"nvim/init.lua","symbol":"sample","include":["references"]}),
        ),
        ("lsp_references", json!({"symbol":"sample"})),
        (
            "lsp_calls",
            json!({"symbol":"sample","direction":"incoming"}),
        ),
        (
            "lsp_paths",
            json!({"from":{"symbol":"sample"},"to":{"symbol":"target"}}),
        ),
        ("lsp_diagnostics", json!({})),
        ("lsp_status", json!({})),
    ] {
        assert!(
            Arguments::parse(tool, &arguments).is_err(),
            "{tool} accepted a missing project"
        );
        arguments["workspace"] = json!({"path":"nvim","language":"lua"});
        let parsed = Arguments::parse(tool, arguments).expect("Lua project selection must parse");
        assert_eq!(
            serde_json::to_value(parsed.workspace).unwrap(),
            json!({"path":"nvim","language":"lua"})
        );
    }
}

/// Keep the editor's replay fixture aligned with the serialized selector contract.
#[test]
fn lua_selection_matches_editor_recording() {
    let arguments = Arguments::parse(
        "lsp_symbols",
        json!({
            "workspace":{"path":"<workspace>","language":"lua"}, "query":"sample"
        }),
    )
    .expect("valid Lua selector");
    forge_test_support::protocol::assert_matches_recording(
        "lsp-lua-selection.json",
        &json!({
            "workspace":"<workspace>", "arguments":arguments
        }),
    );
}

/// Keep both mutation tools on the same selector as read-only tools.
#[test]
fn rename_tools_accept_lua_project_selection() {
    assert!(
        parse(
            SYMBOL,
            json!({"workspace":{"path":"nvim","language":"lua"},
        "path":"nvim/init.lua","symbol":"sample","new_name":"renamed"})
        )
        .is_ok()
    );
    assert!(
        parse(
            FILE,
            json!({"workspace":{"path":"nvim","language":"lua"},
        "old_path":"nvim/old.lua","new_path":"nvim/new.lua"})
        )
        .is_ok()
    );
    assert!(
        parse(
            FILE,
            json!({"workspace":"nvim/.luarc.json",
        "old_path":"nvim/old.lua","new_path":"nvim/new.lua"})
        )
        .is_err()
    );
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
                json!(["rust", "typescript", "lua"]),
                "{} has a different selector",
                definition.name
            );
        }
    }
}
