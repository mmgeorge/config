use super::*;

// Recorded rustc E0449 with its Cargo manifest rebased to the command directory.
const VISIBILITY: &str = include_str!("fixtures/visibility.json");

#[test]
fn compiler_note_and_edit_belong_to_one_repository_finding() {
    let repository = Path::new("repo");
    let directory = repository.join("rust/forge");
    let Some(CargoMessage::Diagnostic(diagnostic)) =
        decode(VISIBILITY, repository, &directory).unwrap()
    else {
        panic!("expected compiler diagnostic");
    };

    let path = "rust/forge/crates/forge-provider-mock/src/provider/fixtures.rs";
    assert_eq!(diagnostic.path.as_deref(), Some(path));
    assert_eq!(diagnostic.code.as_deref(), Some("E0449"));
    assert_eq!(diagnostic.severity, Severity::Error);
    let range = diagnostic.range.unwrap();
    let start = SourcePosition::new(360, 5).unwrap();
    let end = SourcePosition::new(360, 15).unwrap();
    assert_eq!(range, SourceRange::new(start, Some(end)).unwrap());
    assert_eq!(diagnostic.related.len(), 2);
    assert!(diagnostic.related[0].message.contains("trait items"));
    assert_eq!(diagnostic.related[0].path, None);
    assert_eq!(diagnostic.related[1].range, Some(range));
    let [fix] = diagnostic.fixes.as_slice() else {
        panic!("expected one suggestion");
    };
    assert_eq!(fix.applicability.as_deref(), Some("MachineApplicable"));
    assert_eq!(fix.edits.len(), 1);
    assert_eq!(fix.edits[0].path, path);
    assert_eq!(fix.edits[0].range, range);
    assert!(fix.edits[0].replacement.is_empty());
}

#[test]
fn external_package_preserves_the_error_without_suggesting_external_edits() {
    let Some(CargoMessage::Diagnostic(diagnostic)) =
        decode(VISIBILITY, Path::new("repo"), Path::new("external")).unwrap()
    else {
        panic!("expected compiler diagnostic");
    };
    assert_eq!(diagnostic.code.as_deref(), Some("E0449"));
    assert!(diagnostic.message.contains("visibility qualifiers"));
    assert!(diagnostic.rendered.is_some());
    assert!(diagnostic.path.is_none());
    assert!(diagnostic.range.is_none());
    assert!(diagnostic.related.iter().all(|note| note.path.is_none()));
    assert!(diagnostic.fixes.is_empty());
}

#[test]
fn compiler_columns_count_characters_through_the_exclusive_line_end() {
    let line = SourceLine {
        text: "aé🦀".into(),
    };
    assert_eq!(position(1, 3, Some(&line)).unwrap().column(), 4);
    assert_eq!(position(1, 4, Some(&line)).unwrap().column(), 8);
    assert!(position(1, 5, Some(&line)).is_err());
}

#[test]
fn package_local_paths_stay_inside_the_repository() {
    let paths = SourcePaths {
        workspace: Path::new("repo"),
        directory: Path::new("repo/rust"),
        package: Path::new("repo/rust/crates/example"),
    };
    assert_eq!(
        paths.resolve("src/lib.rs").as_deref(),
        Some("rust/crates/example/src/lib.rs")
    );
    assert!(paths.resolve("../../../../external.rs").is_none());
    assert!(paths.resolve("<macro expansion>").is_none());
}
