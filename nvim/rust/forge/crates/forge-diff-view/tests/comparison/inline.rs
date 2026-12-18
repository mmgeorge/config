//! Verify the rendered gutter and visible emphasis, independently of engine spans.
use super::{compare, engine, frame, one_row, rows};
use forge_diff::test_support::fixture;

async fn replacement(case: &str, number: usize, old: &str, new: &str) {
    let input = fixture(case);
    let before = input.before.lines().nth(number - 1).unwrap();
    let after = input.after.lines().nth(number - 1).unwrap();
    let column = after.find(new).unwrap();
    assert_eq!(before, format!("{}{old}{}", &after[..column], &after[column + new.len()..]));
    let comparison = compare(&engine(Default::default()), &input.before, &input.after, input.language).await;
    let actual = rows(&frame(&mut comparison.combined(), one_row()), 0);
    let matching: Vec<_> = actual.iter()
        .filter(|row| row.new == Some(number) || row.old == Some(number))
        .collect();
    let [row] = matching.as_slice() else { panic!("{case} expected one replacement: {matching:?}") };
    assert_eq!((row.old, row.new), (Some(number), Some(number)));
    assert_eq!(row.text, after);
    let removed: Vec<_> = (!old.is_empty()).then(|| (column, old.to_string())).into_iter().collect();
    assert_eq!(row.removed, removed, "{case}");
    assert_eq!(row.added, [(column, new.to_string())], "{case}");
}

#[tokio::test]
async fn bash_nameref() {
    replacement("bash/nameref", 5, "output", "roster").await;
}

#[tokio::test]
async fn cpp_span_overload() {
    replacement("cpp/span_overload", 15, "add", "ingest").await;
}

#[tokio::test]
async fn lua_live_ticker() {
    replacement("lua/live_ticker", 1, "ó", "ô").await;
}

#[tokio::test]
async fn lua_shadowed_upvalue() {
    replacement("lua/shadowed_upvalue", 1, "gain", "preset").await;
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
    replacement("slang/associated_type", 3, "Output", "Result").await;
}

#[tokio::test]
async fn vue_filter_ref_4() {
    replacement("vue/filter_ref", 4, "query", "term").await;
}

#[tokio::test]
async fn vue_filter_ref_9() {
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
