//! Verify the rendered gutter and visible emphasis, independently of engine spans.
use super::{compare, engine, frame, one_row, rows};
use forge_diff::test_support::fixture;

async fn replacement(case: &str, number: usize, old: &str, new: &str) {
    let input = fixture(case);
    let after = input.after.lines().nth(number - 1).unwrap();
    let column = after.find(new).unwrap();
    check_spans(case, input, number, &[(column, old, new)]).await;
}

async fn check_spans(
    case: &str,
    input: forge_diff::test_support::ComparisonFixture,
    number: usize,
    changes: &[(usize, &str, &str)],
) {
    let before = input.before.lines().nth(number - 1).unwrap();
    let after = input.after.lines().nth(number - 1).unwrap();
    let mut restored = after.to_owned();
    for &(column, old, new) in changes.iter().rev() {
        let range = column..column + new.len();
        assert_eq!(&restored[range.clone()], new, "{case}");
        restored.replace_range(range, old);
    }
    assert_eq!(restored, before, "{case}");
    let comparison = compare(&engine(Default::default()), &input.before, &input.after, input.language).await;
    let actual = rows(&frame(&mut comparison.combined(), one_row()), 0);
    let matching: Vec<_> = actual.iter()
        .filter(|row| row.new == Some(number) || row.old == Some(number))
        .collect();
    let [row] = matching.as_slice() else { panic!("{case} expected one replacement: {matching:?}") };
    assert_eq!((row.old, row.new), (Some(number), Some(number)));
    assert_eq!(row.text, after);
    let removed: Vec<_> = changes.iter().filter(|(_, old, _)| !old.is_empty())
        .map(|&(column, old, _)| (column, old.to_owned())).collect();
    let added: Vec<_> = changes.iter().filter(|(_, _, new)| !new.is_empty())
        .map(|&(column, _, new)| (column, new.to_owned())).collect();
    assert_eq!(row.removed, removed, "{case}");
    assert_eq!(row.added, added, "{case}");
}

#[tokio::test]
async fn bash_nameref() {
    replacement("bash/nameref", 4, "output", "roster").await;
    replacement("bash/nameref", 5, "output", "roster").await;
}

#[tokio::test]
async fn cpp_span_overload() {
    replacement("cpp/span_overload", 8, "add", "ingest").await;
    replacement("cpp/span_overload", 15, "add", "ingest").await;
}

#[tokio::test]
async fn lua_live_ticker() {
    replacement("lua/live_ticker", 1, "ó", "ô").await;
}

#[tokio::test]
async fn lua_shadowed_upvalue() {
    replacement("lua/shadowed_upvalue", 1, "gain", "preset").await;
    let case = "lua/shadowed_upvalue";
    check_spans(case, fixture(case), 9, &[(16, "gain", "preset"), (42, "gain", "preset")]).await;
}

#[tokio::test]
async fn markdown_fenced_heading() {
    replacement("markdown/fenced_heading", 4, "Report", "Forecast").await;
}

#[tokio::test]
async fn rust_builder_state() {
    replacement("rust/builder_state", 2, "Option<String>", "A").await;
}

#[tokio::test]
async fn slang_associated_type() {
    for number in [3, 4, 9, 13] {
        replacement("slang/associated_type", number, "Output", "Result").await;
    }
}

#[tokio::test]
async fn vue_filter_ref_4() {
    replacement("vue/filter_ref", 4, "query", "term").await;
}

#[tokio::test]
async fn vue_filter_ref_9() {
    replacement("vue/filter_ref", 8, "query", "term").await;
    replacement("vue/filter_ref", 9, "query", "term").await;
}

#[tokio::test]
async fn zsh_empty_columns() {
    replacement("zsh/empty_columns", 6, "", "@").await;
}

#[tokio::test]
async fn python_combining_title() {
    replacement("python/combining_title", 2, "é", "é").await;
}

#[tokio::test]
async fn glsl_mask_binding() {
    replacement("glsl/mask_binding", 4, "1", "3").await;
}

#[tokio::test]
async fn text_changed_value() {
    replacement("text/changed_value", 2, "blue", "green").await;
}

#[tokio::test]
async fn swift_argument_label() {
    let case = "swift/argument_label";
    replacement(case, 1, "point", "target").await;
    check_spans(case, fixture(case), 2, &[(25, "point", "target"), (44, "point", "target")]).await;
}

#[tokio::test]
async fn rust_macro_separator() {
    let case = "rust/macro_separator";
    check_spans(case, fixture(case), 2, &[(19, ":", "=>")]).await;
    check_spans(case, fixture(case), 7, &[(12, ":", " =>"), (24, ":", " =>")]).await;
}

#[tokio::test]
async fn go_receiver_rename() {
    for line in [6, 10] {
        replacement("go/receiver_rename", line, "Open", "Staffed").await;
    }
}

#[tokio::test]
async fn javascript_shadowed_callback() {
    for line in [1, 3] {
        replacement("javascript/shadowed_callback", line, "prefix", "depot").await;
    }
}

#[tokio::test]
async fn kotlin_lambda_shadow() {
    for line in [1, 3] {
        replacement("kotlin/lambda_shadow", line, "rate", "baseRate").await;
    }
}

#[tokio::test]
async fn dart_stock_guard() {
    let case = "dart/stock_guard";
    check_spans(case, fixture(case), 2, &[(38, "", "=")]).await;
}

#[tokio::test]
async fn yaml_reparent() {
    let case = "yaml/reparent";
    check_spans(case, fixture(case), 3, &[(0, "", "  ")]).await;
}

#[tokio::test]
async fn json_probe_ids() {
    replacement("json/probe_ids", 3, "5", "8").await;
}
