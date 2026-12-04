use std::borrow::Cow;

use forge_buffer::{ContractError, width::LayoutWidth};

pub(crate) const FILE_LABEL: &str = "File";
const BULLET: &str = "  • ";

/// Escape characters that cannot appear literally on a check row.
pub(crate) fn path_text(path: &str) -> Cow<'_, str> {
    if path.contains(['\r', '\n', '\t', '\0']) {
        Cow::Owned(
            path.replace('\r', "\\r")
                .replace('\n', "\\n")
                .replace('\t', "\\t")
                .replace('\0', "\\0"),
        )
    } else {
        Cow::Borrowed(path)
    }
}

/// Fit one file bullet within the available width without changing the execution path.
pub(crate) fn file_bullet(width: LayoutWidth<'_>, path: &str) -> Result<String, ContractError> {
    let bullet_width = width.cells(BULLET, 0)?;
    if width.columns() <= bullet_width {
        return width.clip_path_tail(&path_text(path));
    }
    let path = width.inset(bullet_width).clip_path_tail(&path_text(path))?;
    Ok(format!("{BULLET}{path}"))
}

/// Measure one unshortened file bullet to size the selection column.
pub(crate) fn file_bullet_width(
    width: LayoutWidth<'_>,
    path: &str,
) -> Result<usize, ContractError> {
    Ok(width.cells(BULLET, 0)? + width.cells(&path_text(path), 0)?)
}
