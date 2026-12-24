use super::{BlockId, FileChange, file_heading};

#[test]
fn file_heading_omits_each_zero_count() -> crate::error::Result<()> {
    use forge_plan::design::DeclarationDelta;
    let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
    for ([added, modified, removed], expected) in [
        ([0, 1, 0], "Modified lib.rs ~1"),
        ([0, 0, 2], "Modified lib.rs -2"),
        ([3, 0, 2], "Modified lib.rs +3 -2"),
        ([0, 0, 0], "Modified lib.rs"),
    ] {
        let heading = file_heading(
            &presenter,
            BlockId("file".into()),
            FileChange::Modified,
            "lib.rs",
            Some(DeclarationDelta {
                added,
                modified,
                removed,
            }),
            None,
        )?;
        assert_eq!(heading.text.row(0), Some(expected));
    }
    Ok(())
}
