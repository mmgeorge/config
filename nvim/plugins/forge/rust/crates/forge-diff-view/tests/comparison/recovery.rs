//! A damaged expression must not take a neighboring valid edit down with it.
use super::{PAIR, compare, engine, expanded_frame, one_row, rows};
use forge_diff::test_support::{assert_inverse, fixture};

macro_rules! recovery {
    ($($language:ident => [$($name:ident),+]),+ $(,)?) => {
        $($(#[tokio::test]
        async fn $name() {
            exercise(concat!(stringify!($language), "/", stringify!($name))).await;
        })+)+
    };
}

recovery! {
    cpp => [qualified_amount, nested_template, unfinished_qualifier],
    rust => [unfinished_turbofish, missing_match_arm],
    typescript => [missing_operand, broken_callback],
    tsx => [unfinished_prop],
    javascript => [unfinished_interpolation],
    go => [broken_selector],
    python => [partial_slice],
    lua => [missing_table_value],
    java => [broken_overload],
    c => [unclosed_group],
    kotlin => [missing_elvis_value],
}

async fn exercise(path: &str) {
    let input = fixture(path);
    let services = engine(Default::default());
    // Exercise the intermediate snapshots an editor produces while the
    // expression is being typed. Preserve complete UTF-8 code points.
    let (index, (_, expression)) = input
        .before
        .lines()
        .zip(input.after.lines())
        .enumerate()
        .filter(|(_, (a, b))| a != b)
        .last()
        .unwrap();
    let start: usize = input
        .after
        .split_inclusive('\n')
        .take(index)
        .map(str::len)
        .sum();
    for (column, character) in expression.char_indices() {
        if character.is_ascii_alphanumeric() || character.is_whitespace() {
            continue;
        }
        let partial = &input.after[..start + column];
        let comparison = compare(&services, &input.after, partial, input.language).await;
        assert_inverse(&comparison.diff, &input.after, partial);
        let rendered = expanded_frame(&mut comparison.combined(), one_row());
        assert!(
            !rows(&rendered, 0).is_empty(),
            "{path} truncated at {column}"
        );
    }
    for broken_before in [true, false] {
        let (before, after, old, new) = if broken_before {
            (&input.before, &input.after, "10", "20")
        } else {
            (&input.after, &input.before, "20", "10")
        };
        let comparison = compare(&services, before, after, input.language).await;
        assert_eq!(
            comparison.before.as_ref().unwrap().has_errors(),
            broken_before,
            "{path} before"
        );
        assert_eq!(
            comparison.after.as_ref().unwrap().has_errors(),
            !broken_before,
            "{path} after"
        );
        assert_inverse(&comparison.diff, before, after);

        let changes: Vec<_> = before
            .lines()
            .zip(after.lines())
            .enumerate()
            .filter(|(_, (a, b))| a != b)
            .collect();
        let [(control, (_, revised)), (damage, (left, right))] = changes.as_slice() else {
            panic!("{path}: expected a healthy and a damaged expression")
        };
        let column = revised.find(new).unwrap();
        let actual = rows(&expanded_frame(&mut comparison.combined(), one_row()), 0);
        let row = actual
            .iter()
            .find(|row| row.new == Some(control + 1))
            .unwrap();
        assert_eq!(row.old, Some(control + 1));
        assert_eq!(row.text, *revised);
        assert_eq!(row.removed, [(column, old.to_owned())]);
        assert_eq!(row.added, [(column, new.to_owned())]);

        // The damaged row can be paired or split. Either way both sides must
        // remain visible or recoverable and no token can be silently dropped.
        let target = actual
            .iter()
            .find(|row| row.new == Some(damage + 1))
            .unwrap();
        assert_eq!(target.text, *right);
        if target.old.is_some() {
            assert_eq!(target.old, Some(damage + 1));
            assert!(!target.removed.is_empty() || !target.added.is_empty());
            let mut view = comparison.combined();
            expanded_frame(&mut view, one_row());
            view.toggle_replacement(*damage).unwrap();
            let split = rows(&super::frame(&mut view, one_row()), 0);
            assert!(
                split
                    .iter()
                    .any(|r| r.old == Some(damage + 1) && r.text == *left)
            );
            view.toggle_replacement(*damage).unwrap();
            assert_eq!(rows(&super::frame(&mut view, one_row()), 0), actual);
        } else {
            assert_eq!(target.kind, '+');
            assert!(
                actual
                    .iter()
                    .any(|r| r.old == Some(damage + 1) && r.kind == '-' && r.text == *left)
            );
        }
    }
}

macro_rules! damaged {
    ($($name:ident => $path:literal),+ $(,)?) => {$(
        #[tokio::test]
        async fn $name() {
            check_recovery($path).await;
        }
    )+};
}

damaged! {
    bash_damage_loop => "bash/damage_loop",
    common_lisp_damage_predicate => "common_lisp/damage_predicate",
    csharp_damage_property => "csharp/damage_property",
    css_damage_media => "css/damage_media",
    cue_damage_bounds => "cue/damage_bounds",
    dart_damage_default => "dart/damage_default",
    glsl_damage_mix => "glsl/damage_mix",
    hlsl_damage_index => "hlsl/damage_index",
    html_damage_attribute => "html/damage_attribute",
    json_damage_target => "json/damage_target",
    jsx_damage_handler => "jsx/damage_handler",
    markdown_damage_fence => "markdown/damage_fence",
    nushell_damage_pipeline => "nushell/damage_pipeline",
    powershell_damage_filter => "powershell/damage_filter",
    r_damage_index => "r/damage_index",
    rust_damage_both_channel => "rust/damage_both_channel",
    rust_damage_both_crossfade => "rust/damage_both_crossfade",
    rust_damage_both_persistent => "rust/damage_both_persistent",
    rust_damage_eof_array => "rust/damage_eof_array",
    rust_damage_merge_markers => "rust/damage_merge_markers",
    rust_damage_moved_meter => "rust/damage_moved_meter",
    rust_damage_nested_bank => "rust/damage_nested_bank",
    rust_damage_renamed_scale => "rust/damage_renamed_scale",
    rust_damage_separate_faults => "rust/damage_separate_faults",
    rust_damage_swallowed_boundary => "rust/damage_swallowed_boundary",
    rust_damage_trailing_chain => "rust/damage_trailing_chain",
    rust_damage_unicode_label => "rust/damage_unicode_label",
    slang_damage_member => "slang/damage_member",
    sql_damage_having => "sql/damage_having",
    swift_damage_guard => "swift/damage_guard",
    toml_damage_inline_table => "toml/damage_inline_table",
    typescript_damage_both_channel => "typescript/damage_both_channel",
    typescript_damage_both_envelope => "typescript/damage_both_envelope",
    typescript_damage_both_sequencer => "typescript/damage_both_sequencer",
    typescript_damage_chain => "typescript/damage_chain",
    typescript_damage_cue_sheet => "typescript/damage_cue_sheet",
    typescript_damage_end_of_track => "typescript/damage_end_of_track",
    typescript_damage_generic_rack => "typescript/damage_generic_rack",
    typescript_damage_lost_boundary => "typescript/damage_lost_boundary",
    typescript_damage_merge => "typescript/damage_merge",
    typescript_damage_moved_fade => "typescript/damage_moved_fade",
    typescript_damage_renamed_gain => "typescript/damage_renamed_gain",
    typescript_damage_unicode_caption => "typescript/damage_unicode_caption",
    vue_damage_binding => "vue/damage_binding",
    wgsl_damage_vector => "wgsl/damage_vector",
    yaml_damage_flow => "yaml/damage_flow",
    zsh_damage_condition => "zsh/damage_condition",
}

async fn check_recovery(path: &str) {
    let input = fixture(path);
    let services = engine(Default::default());
    let both = path.contains("/damage_both_");
    for reverse in [false, true] {
        let (before, after, old, new) = if reverse {
            (&input.after, &input.before, "20", "10")
        } else {
            (&input.before, &input.after, "10", "20")
        };
        let result = compare(&services, before, after, input.language).await;
        assert_inverse(&result.diff, before, after);
        super::mutations::assert_visible_edits(&result, before, after);
        // Markdown permits a fence to extend through EOF.
        if path != "markdown/damage_fence" {
            assert_eq!(
                result.before.as_ref().unwrap().has_errors(),
                !reverse || both,
                "{path} before"
            );
            assert_eq!(
                result.after.as_ref().unwrap().has_errors(),
                reverse || both,
                "{path} after"
            );
        }
        let (line, (_, revised)) = before
            .lines()
            .zip(after.lines())
            .enumerate()
            .find(|(_, (a, b))| a.contains(old) && a.replacen(old, new, 1) == *b)
            .unwrap();
        let visible = rows(&expanded_frame(&mut result.combined(), one_row()), 0);
        // A repair can change how the parser groups the rest of the file.
        // Keep each revised source row once, regardless of how it was paired.
        let revised_lines: Vec<_> = after.lines().collect();
        for hunk in result.diff.document(PAIR).unwrap().hunks() {
            for index in hunk.new_lines.clone() {
                let mut matches = visible.iter().filter(|row| row.new == Some(index + 1));
                let row = matches
                    .next()
                    .unwrap_or_else(|| panic!("{path} lost revised line {}", index + 1));
                assert_eq!(row.text, revised_lines[index], "{path} line {}", index + 1);
                assert!(
                    matches.next().is_none(),
                    "{path} duplicated line {}",
                    index + 1
                );
            }
        }
        let control = visible
            .iter()
            .find(|row| row.new == Some(line + 1))
            .unwrap();
        assert_eq!(control.old, Some(line + 1), "{path}");
        assert_eq!(control.text, revised);
        let column = revised.find(new).unwrap();
        assert_eq!(control.removed, [(column, old.to_owned())], "{path}");
        assert_eq!(control.added, [(column, new.to_owned())], "{path}");
    }
}
