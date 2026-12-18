//! A damaged expression must not take a neighboring valid edit down with it.
use super::{compare, engine, expanded_frame, one_row, rows};
use forge_diff::test_support::{assert_inverse, fixture};
use forge_syntax::source::SourceSide;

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
    let (index, (_, expression)) = input.before.lines().zip(input.after.lines())
        .enumerate().filter(|(_, (a, b))| a != b).last().unwrap();
    let start: usize = input.after.split_inclusive('\n').take(index).map(str::len).sum();
    for (column, character) in expression.char_indices() {
        if character.is_ascii_alphanumeric() || character.is_whitespace() { continue; }
        let partial = &input.after[..start + column];
        let comparison = compare(&services, &input.after, partial, input.language).await;
        assert_inverse(&comparison.diff, &input.after, partial);
        let rendered = expanded_frame(&mut comparison.combined(), one_row());
        assert!(!rows(&rendered, 0).is_empty(), "{path} truncated at {column}");
    }
    for broken_before in [true, false] {
        let (before, after, old, new) = if broken_before {
            (&input.before, &input.after, "10", "20")
        } else {
            (&input.after, &input.before, "20", "10")
        };
        let comparison = compare(&services, before, after, input.language).await;
        assert_eq!(comparison.before.as_ref().unwrap().has_errors(), broken_before, "{path} before");
        assert_eq!(comparison.after.as_ref().unwrap().has_errors(), !broken_before, "{path} after");
        assert_inverse(&comparison.diff, before, after);
        for location in comparison.diff.locations() {
            let source = match location.side {
                SourceSide::Old => before,
                SourceSide::New => after,
            };
            assert!(source.get(location.bytes.clone()).is_some(), "{path}: {location:?}");
        }

        let changes: Vec<_> = before.lines().zip(after.lines()).enumerate()
            .filter(|(_, (a, b))| a != b).collect();
        let [(control, (_, revised)), (damage, (left, right))] = changes.as_slice() else {
            panic!("{path}: expected a healthy and a damaged expression")
        };
        let column = revised.find(new).unwrap();
        let actual = rows(&expanded_frame(&mut comparison.combined(), one_row()), 0);
        let row = actual.iter().find(|row| row.new == Some(control + 1)).unwrap();
        assert_eq!(row.old, Some(control + 1));
        assert_eq!(row.text, *revised);
        assert_eq!(row.removed, [(column, old.to_owned())]);
        assert_eq!(row.added, [(column, new.to_owned())]);

        // The damaged row can be paired or split. Either way both sides must
        // remain visible or recoverable and no token can be silently dropped.
        let target = actual.iter().find(|row| row.new == Some(damage + 1)).unwrap();
        assert_eq!(target.text, *right);
        if target.old.is_some() {
            assert_eq!(target.old, Some(damage + 1));
            assert!(!target.removed.is_empty() || !target.added.is_empty());
            let mut view = comparison.combined();
            expanded_frame(&mut view, one_row());
            view.toggle_replacement(*damage).unwrap();
            let split = rows(&super::frame(&mut view, one_row()), 0);
            assert!(split.iter().any(|r| r.old == Some(damage + 1) && r.text == *left));
            view.toggle_replacement(*damage).unwrap();
            assert_eq!(rows(&super::frame(&mut view, one_row()), 0), actual);
        } else {
            assert_eq!(target.kind, '+');
            assert!(actual.iter().any(|r| r.old == Some(damage + 1) && r.kind == '-' && r.text == *left));
        }
    }
}
