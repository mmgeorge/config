use forge_call_analysis::CallAnalyzer;
use forge_call_typescript::TypeScriptAnalyzer;

#[test]
fn disabled_adapter_claims_neither_sources_nor_project_metadata() {
    for extension in ["ts", "tsx", "mts", "cts", "js", "jsx", "mjs", "cjs"] {
        assert!(!TypeScriptAnalyzer.supports(&format!("src/app.{extension}")));
    }
    for path in ["package.json", "tsconfig.json", "jsconfig.json"] {
        assert!(!TypeScriptAnalyzer.metadata(path));
    }
}
