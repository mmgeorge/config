use crate::error::Result;
use forge_diff::source::DocumentPair;
use forge_syntax::source::{Representation, SourceVersion};

pub fn write_file(
    before_path: &str,
    after_path: &str,
    before: Option<&str>,
    after: Option<&str>,
    patch: &mut Vec<u8>,
) -> Result<()> {
    if before == after && before_path == after_path {
        return Ok(());
    }
    let diff = DocumentPair::Both(
        SourceVersion::new(
            before.unwrap_or_default().as_bytes().to_vec(),
            Representation::DisplayOnly,
        )?,
        SourceVersion::new(
            after.unwrap_or_default().as_bytes().to_vec(),
            Representation::DisplayOnly,
        )?,
    )
    .exact();
    let before_name = format!("a/{before_path}");
    let after_name = format!("b/{after_path}");
    forge_diff::write_file_header(&before_name, &after_name, patch)?;
    if diff.hunks().is_empty() {
        if before.is_none() {
            patch.extend_from_slice(b"new file mode 100644\n");
        } else if after.is_none() {
            patch.extend_from_slice(b"deleted file mode 100644\n");
        }
    } else {
        forge_diff::write_unified(
            &diff,
            if before.is_some() {
                &before_name
            } else {
                "/dev/null"
            },
            if after.is_some() {
                &after_name
            } else {
                "/dev/null"
            },
            3,
            patch,
        )?;
    }
    Ok(())
}
