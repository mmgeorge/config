use std::collections::{BTreeMap, HashMap};
use std::fmt::Write as _;
use std::path::Path;

use forge_syntax::syntax::{
    DeclarationCalls, DeclarationContract, DeclarationFilter, DeclarationIndex,
    DeclarationOverview, DeclarationVisibility, ReviewDeclarationInventory,
};

const RUST: &str = concat!(
    "/// Job metadata.\npub struct Job<T: Trait> {\n    pub value: T,\n    hidden: bool,\n}\n",
    "pub trait Trait { type Key; fn key(&self) -> Self::Key; }\n",
    "impl<T: Trait> Job<T> {\n    pub fn submit(&self, value: T) -> bool { true }\n}\n",
    "impl<T: Trait> Trait for Job<T> { type Key = T; fn key(&self) -> T { todo!() } }\n",
    "#[cfg(test)]\nmod tests { fn example() {} }\n",
    "pub use a::{b, c::{d as e, self}, *};\n",
);
const TYPESCRIPT: &str = concat!(
    "/// <reference path=\"./globals.d.ts\" />\n",
    "import Default, { Value as Input } from \"./source\";\n",
    "export interface Shape { area(): number; value: Input; }\n",
    "export class Circle implements Shape {\n",
    "  private radius = 0;\n  value: Input;\n  area(): number { return 0; }\n}\n",
    "export type Keys<T> = { [K in keyof T]: T[K] };\n",
    "export const update = (item: Default): Input => item.value;\n",
);
const LUA: &str = concat!(
    "local source = require(\"source\")\n",
    "local M = { version = 1, run = function(value) return value end }\n",
    "---@param count number\n",
    "function M:apply(count) return source.apply(count) end\n",
    "local function hidden() end\nreturn M\n",
);

#[test]
fn capture_failure_query_source_round_trip() {
    let path = "file/query.rs";
    let source = concat!(
        "#[wasm_bindgen]\nextern \"C\" {\n",
        "  #[wasm_bindgen(typescript_type = \"(row: number) => boolean\")]\n",
        "  pub type Evaluator; pub(crate) type Handle;\n}\n",
        "pub struct Query;\nimpl Query { pub fn new() -> Self { Query } }\n",
    );
    let overview = DeclarationOverview::extract(path, source).unwrap();
    let formatted = DeclarationOverview::format_with_width(path, &overview, 80).unwrap();
    for declaration in [
        "pub type Evaluator;",
        "pub(crate) type Handle;",
        "pub fn new() -> Self;",
    ] {
        assert!(formatted.contains(declaration), "{formatted}");
    }
    assert!(!formatted.contains("=()"));
    DeclarationContract::parse(path, &formatted).unwrap();
    ReviewDeclarationInventory::parse(path, &formatted, HashMap::new()).unwrap();
    let index = DeclarationIndex::extract(path, source).unwrap();
    assert!(!index.incomplete);
    let handle = index
        .symbol
        .iter()
        .find(|symbol| symbol.name == "Handle")
        .unwrap();
    assert_eq!(handle.position.line, 4);
    assert_eq!(
        handle.position.column as usize,
        source.lines().nth(3).unwrap().find("Handle").unwrap()
    );
    for invalid in [
        "pub type Evaluator;",
        "extern \"C\" { pub type Evaluator }",
        "extern \"C\" { pub type Evaluator; pub fn broken( ; }",
    ] {
        assert!(
            DeclarationOverview::extract(path, invalid).is_err(),
            "{invalid}"
        );
    }
}

#[test]
fn typescript_decorated_methods_round_trip_through_plan_contract() {
    let path = "layer.ts";
    let source = r#"
export class Layer {
  @property({ readOnly: true })
  get capabilities(): boolean { return true }

  @property({ json: { overridePolicy(value: string) { return value } } })
  override set renderer(value: string) { record(value) }

  @writer()
  protected writeFields(firstValue: string, secondValue: string): void { record(firstValue, secondValue) }

  @property({ overridePolicy(value) { return value }, }) label: string = "default";
}
"#;
    let overview = DeclarationOverview::extract(path, source).unwrap();
    assert!(overview.contains("get capabilities(): boolean;"));
    assert!(overview.contains("overridePolicy(value: string);"));
    assert!(overview.contains("overridePolicy(value);,"));
    assert!(!overview.contains("return value"));
    assert!(!overview.contains("\"default\""));
    assert!(DeclarationOverview::extract(path, &overview).is_err());
    let index = DeclarationIndex::extract(path, &overview).unwrap();
    assert!(!index.incomplete);
    let label = index
        .symbol
        .iter()
        .find(|symbol| symbol.name == "label")
        .unwrap();
    let line = overview
        .lines()
        .nth(label.position.line as usize - 1)
        .unwrap();
    assert_eq!(
        usize::try_from(label.position.column).unwrap(),
        line.find("label").unwrap()
    );
    let formatted = DeclarationOverview::format_with_width(path, &overview, 55)
        .unwrap_or_else(|error| panic!("{error:?}\n{overview}"));
    assert!(!formatted.contains("{}"), "{formatted}");
    assert!(formatted.contains("writeFields(\n"), "{formatted}");
    DeclarationOverview::present(path, &formatted).unwrap();
    let expected = DeclarationContract::parse(path, &overview).unwrap();
    let actual = DeclarationContract::parse(path, &formatted).unwrap();
    assert!(expected.differences(&actual).is_empty());
    assert!(DeclarationOverview::parse(path, source).is_err());
}

#[test]
fn declaration_consumers_match_recordings() {
    let mut output = String::new();
    for (path, source, changed) in [
        (
            "job.rs",
            RUST,
            RUST.replace("-> bool", "-> usize")
                .replace("{ true }", "{ 1 }"),
        ),
        (
            "shape.ts",
            TYPESCRIPT,
            TYPESCRIPT.replace("area(): number", "area(): bigint"),
        ),
        (
            "module.lua",
            LUA,
            LUA.replace("apply(count)", "apply(count, flags)"),
        ),
    ] {
        let before = DeclarationOverview::extract(path, source).unwrap();
        let after = DeclarationOverview::extract(path, &changed).unwrap();
        writeln!(output, "{path}\nprojection:\n{before}").unwrap();
        let filters = DeclarationVisibility::analyze_modes(path, &before).unwrap();
        for filter in DeclarationFilter::modes() {
            let visibility = &filters[filter.index()];
            let replacement = visibility.replacement.iter().collect::<BTreeMap<_, _>>();
            writeln!(output, "{filter:?}: {:?} {replacement:?}", visibility.rows).unwrap();
        }
        let expected_contract = DeclarationContract::parse(path, &before).unwrap();
        let actual_contract = DeclarationContract::parse(path, &after).unwrap();
        for change in expected_contract.changes(&actual_contract) {
            writeln!(
                output,
                "contract: {:?} {:?} {:?} {:?}",
                change.identity, change.message, change.expected, change.observed
            )
            .unwrap();
        }
        let expected_inventory =
            ReviewDeclarationInventory::parse(path, &before, HashMap::new()).unwrap();
        let actual_inventory =
            ReviewDeclarationInventory::parse(path, &after, HashMap::new()).unwrap();
        writeln!(
            output,
            "counts: {:?}",
            expected_inventory.counts(&actual_inventory)
        )
        .unwrap();
        for callable in DeclarationCalls::extract(path, &before, true).unwrap() {
            writeln!(output, "callable: {callable:?}").unwrap();
        }
    }
    assert_recorded("declaration-consumers.txt", &output);
}

#[test]
fn lua_indexed_test_functions_round_trip_through_plan_contract() {
    let path = "harness.test.lua";
    let source = concat!(
        "local T = {}\n",
        "T[\"Routes\"] = route_group()\n",
        "T[\"Routes\"][\"A, key=I\"] = function(key) return key end\n",
        "return T\n",
    );
    let overview = DeclarationOverview::extract(path, source).unwrap();
    assert!(overview.contains("T[\"Routes\"] = nil"));
    assert!(overview.contains("T[\"Routes\"][\"A, key=I\"] = function(key) end"));
    assert!(!overview.contains("route_group"));
    assert!(!overview.contains("return key"));
    DeclarationContract::parse(path, &overview)
        .unwrap_or_else(|error| panic!("{error:?}: {overview}"));
}

#[test]
fn harness_editor_suite_has_a_readable_plan_contract() {
    let path = "lua/forge/tests/integration/views/harness/harness.test.lua";
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../..");
    let source = std::fs::read_to_string(root.join(path)).unwrap();
    let overview = DeclarationOverview::extract(path, &source).unwrap();
    DeclarationOverview::parse(path, &overview).unwrap();
    DeclarationContract::parse(path, &overview).unwrap();
}

#[test]
fn full_declaration_index_matches_recording() {
    let mut output = String::new();
    for (path, source) in [
        (
            "job.rs",
            concat!(
                "#![no_implicit_prelude]\n",
                "use root::Direct;\nuse a::{b,c};\nuse a::{b,c::{d as e,self},*};\n",
                "#[derive(derive_macro::Name)]\npub struct Job<T: Trait> { pub value: T }\n",
                "pub macro example($item:expr) {}\n",
            ),
        ),
        ("shape.ts", TYPESCRIPT),
        ("module.lua", LUA),
    ] {
        let index = DeclarationIndex::extract(path, source).unwrap();
        writeln!(output, "{path}\n{index:#?}").unwrap();
    }
    assert_recorded("declaration-index.txt", &output);
}

fn assert_recorded(name: &str, actual: &str) {
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/declarations")
        .join(name);
    if std::fs::read_to_string(&fixture).is_ok_and(|expected| expected == actual) {
        return;
    }
    let candidate = tempfile::tempdir().unwrap().keep().join(name);
    std::fs::write(&candidate, actual).unwrap();
    panic!(
        "Recording differs: compare {} with {}",
        fixture.display(),
        candidate.display()
    );
}
