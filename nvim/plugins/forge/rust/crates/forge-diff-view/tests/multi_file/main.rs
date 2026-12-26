//! Compare each project through the production snapshot API with both matching scopes.
//!
//! The source trees come from the language integration directories in diff-test.
//! Before is fc98d1a6c6cf011268fbadabd422c11cdab9c752. After includes the
//! working-tree edits and the new TypeScript dispatch policy. The runner
//! reads these files as data and never requires the original checkout.
//! Projects without scope-specific expectations reject all cross-file links.
mod display;
mod project;

use forge_diff::test_support::multi_file_root;
use forge_diff::{
    comparison::{Diff, MatchingScope},
    test_support::{line_pairs, scope, standalone},
};
use project::Project;

macro_rules! projects {
    ($($language:ident { $($case:ident $([$single:ident, $multi:ident])?),+ $(,)? })+) => {
        // Compile the typed assertions alongside their native source snapshots.
        #[path = "../../../forge-diff/tests/fixtures/multi_file"]
        mod fixtures {
            $(pub(crate) mod $language {
                $(pub(crate) mod $case {
                    pub(crate) mod expectations {
                        mod shared;
                        $(mod $single;
                        mod $multi;)?

                        pub(crate) fn check(project: &crate::Project, scope: forge_diff::comparison::MatchingScope) {
                            use forge_diff::comparison::MatchingScope;
                            shared::check(project);
                            match scope {
                                MatchingScope::Document => {
                                    assert!(project.cross_links().is_empty());
                                    $($single::check(project);)?
                                }
                                MatchingScope::Snapshot => projects!(@snapshot project $($multi)?),
                            }
                        }
                    }
                })+
            })+
        }

        $(mod $language {
            $(#[tokio::test]
            async fn $case() {
                crate::exercise(
                    concat!(stringify!($language), "/", stringify!($case)),
                    crate::fixtures::$language::$case::expectations::check,
                ).await;
            })+
        })+

        #[test]
        fn every_project_is_registered() {
            let root = multi_file_root();
            let mut found = Vec::new();
            for language in std::fs::read_dir(&root).unwrap() {
                let language = language.unwrap().path();
                if !language.is_dir() { continue; }
                for entry in std::fs::read_dir(language).unwrap() {
                    let path = entry.unwrap().path();
                    if !path.is_dir() || std::fs::read_dir(&path).unwrap().next().is_none() { continue; }
                    for directory in ["before", "after", "expectations"] {
                        assert!(path.join(directory).is_dir(), "{path:?} missing {directory}");
                    }
                    found.push(path.strip_prefix(&root).unwrap().to_str().unwrap().replace('\\', "/"));
                }
            }
            found.sort();
            let mut registered = [$($(concat!(stringify!($language), "/", stringify!($case)),)+)+];
            registered.sort_unstable();
            assert_eq!(found, registered);
        }
    };
    (@snapshot $project:ident $multi:ident) => { $multi::check($project) };
    (@snapshot $project:ident) => {
        assert!($project.cross_links().is_empty(), "unexpected {:?}", $project.cross_links())
    };
}

projects! {
    bash { real_world [single_file, multi_file] }
    c { real_world }
    common_lisp { real_world [single_file, multi_file] }
    cpp { real_world }
    csharp { real_world }
    css { real_world }
    cue { real_world }
    dart { real_world }
    glsl { real_world }
    go { real_world [single_file, multi_file], move_with_edit [single_file, multi_file] }
    hlsl { real_world [single_file, multi_file] }
    html { real_world }
    java { real_world }
    javascript { real_world [single_file, multi_file] }
    json { real_world }
    jsx { real_world [single_file, multi_file] }
    kotlin { real_world }
    lua { real_world }
    markdown { real_world }
    nushell { real_world }
    powershell { real_world }
    python { real_world, unrelated_helpers }
    r { real_world }
    rust { real_world, move_and_rename [single_file, multi_file], competing_destinations, retained_original, extract_helper [single_file, multi_file] }
    slang { real_world }
    sql { real_world }
    swift { real_world }
    toml { real_world }
    tsx { real_world }
    typescript { real_world, move_between_modules [single_file, multi_file], rename_with_shadow }
    vue { real_world [single_file, multi_file] }
    wgsl { real_world }
    yaml { real_world }
    zsh { real_world [single_file, multi_file] }
}

#[tokio::test]
async fn competing_destinations_cancel_a_partial_transfer() {
    let (engine, _) = standalone(Default::default(), 2);
    let root = multi_file_root().join("bash/real_world");
    let mut project = Project::load(&root);
    // An unfinished caller must not interfere with the healthy transfer.
    project.create(
        "preview.bash",
        "preview() {\n  parse_height \"$1\" result\n".into(),
    );
    project.diff = project
        .analyze(&engine, MatchingScope::Snapshot, false)
        .await;
    fixtures::bash::real_world::expectations::check(&project, MatchingScope::Snapshot);
    project.check_edits();

    // A standalone utility now offers an equally exact destination.
    let source = std::fs::read_to_string(root.join("after/observations.bash")).unwrap();
    let start = source.find("parse_height() {").unwrap();
    let end = start + source[start..].find("\n}\n").unwrap() + 3;
    project.create("standalone.bash", source[start..end].to_owned());
    project.diff = project
        .analyze(&engine, MatchingScope::Snapshot, true)
        .await;
    assert!(
        project.cross_links().is_empty(),
        "{:?}",
        project.cross_links()
    );
    project.check_edits();
}

async fn exercise(name: &str, check: fn(&Project, MatchingScope)) {
    let (engine, syntax) = standalone(Default::default(), 2);
    let mut project = Project::load(&multi_file_root().join(name));
    project.diff = project
        .analyze(&engine, MatchingScope::Document, false)
        .await;
    project.check_edits();
    check(&project, MatchingScope::Document);
    let local = project.diff.clone();

    project.diff = project
        .analyze(&engine, MatchingScope::Snapshot, true)
        .await;
    project.check_edits();
    check(&project, MatchingScope::Snapshot);
    same_local_analysis(&local, &project.diff);
    assert!(
        local
            .relationships()
            .iter()
            .all(|link| project.diff.relationships().contains(link))
    );
    assert_eq!(
        project.diff.relationships().len(),
        local.relationships().len() + project.cross_links().len()
    );

    // Reverse the request order and then switch back on the same cache.
    for (scope, reverse, expected) in [
        (MatchingScope::Snapshot, false, &project.diff),
        (MatchingScope::Document, true, &local),
    ] {
        let result = project.analyze(&engine, scope, reverse).await;
        same_local_analysis(expected, &result);
        assert_eq!(result.relationships(), expected.relationships());
    }
    display::check(&project, &local, &syntax).await;
}

fn same_local_analysis(left: &Diff, right: &Diff) {
    assert_eq!(scope(left), scope(right));
    assert_eq!(left.spans(), right.spans());
    for &id in scope(left).keys() {
        assert_eq!(
            line_pairs(&left.handle(id).unwrap()),
            line_pairs(&right.handle(id).unwrap())
        );
        assert_eq!(
            left.document(id).unwrap().hunks(),
            right.document(id).unwrap().hunks()
        );
    }
}
