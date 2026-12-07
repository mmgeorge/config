use forge_buffer::{ContractError, block::TextChunk, width::LayoutWidth};

#[derive(Clone, Copy, Debug)]
/// The file-level change rendered by status and saved-patch views.
pub enum FileChange {
    Added,
    Deleted,
    Renamed,
    Copied,
    Conflicted,
    Modified,
    /// A retained file whose displayed inventory has no planned changes.
    Unchanged,
}

impl FileChange {
    /// Return the stable inventory change name.
    pub fn name(self) -> &'static str {
        match self {
            Self::Added => "added",
            Self::Deleted => "deleted",
            Self::Renamed => "renamed",
            Self::Copied => "copied",
            Self::Conflicted => "conflicted",
            Self::Modified => "modified",
            Self::Unchanged => "unchanged",
        }
    }

    /// Format one logical file row without applying prose wrapping to its path.
    pub fn header(self, path: &str, counts: Option<(u64, u64)>, untracked: bool) -> Vec<TextChunk> {
        let mut chunks = self.heading_prefix(path);
        if let Some((added, removed)) = counts {
            chunks.extend(line_count_suffix(added, removed));
        } else if untracked {
            chunks.push(TextChunk {
                text: " new".into(),
                capture: "ForgeStatusPath".into(),
            });
        }
        chunks
    }

    fn heading_prefix(self, path: &str) -> Vec<TextChunk> {
        let (label, capture) = match self {
            Self::Added => ("New", "ForgeStatusFileNew"),
            Self::Deleted => ("Deleted", "ForgeStatusFileDeleted"),
            Self::Renamed => ("Renamed", "ForgeStatusFileRenamed"),
            Self::Copied => ("Copied", "ForgeStatusFileNew"),
            Self::Conflicted => ("Conflict", "ForgeStatusFileDeleted"),
            Self::Modified => ("Modified", "ForgeStatusFileModified"),
            Self::Unchanged => ("Unchanged", "ForgeStatusPath"),
        };
        vec![
            TextChunk {
                text: label.into(),
                capture: capture.into(),
            },
            TextChunk {
                text: format!(
                    "{}{path}",
                    " ".repeat(9usize.saturating_sub(label.len()).max(1))
                ),
                capture: "ForgeStatusPath".into(),
            },
        ]
    }

    /// Fit a file heading in display cells, dropping decorations only when they crowd out the path.
    pub fn fitted_header(
        self,
        width: LayoutWidth<'_>,
        path: &str,
        suffix: Vec<TextChunk>,
    ) -> Result<Vec<TextChunk>, ContractError> {
        let mut chunks = self.heading_prefix("");
        let path = if path.contains(['\t', '\r', '\n', '\0']) {
            std::borrow::Cow::Owned(
                path.replace('\t', "\\t")
                    .replace('\r', "\\r")
                    .replace('\n', "\\n")
                    .replace('\0', "\\0"),
            )
        } else {
            std::borrow::Cow::Borrowed(path)
        };
        let prefix_cells = width.cells(&chunks[0].text, 0)? + width.cells(&chunks[1].text, 0)?;
        let suffix_cells = suffix.iter().try_fold(0, |cells, chunk| {
            width.cells(&chunk.text, 0).map(|width| cells + width)
        })?;
        let path_cells = width.cells(&path, 0)?;
        let minimum_path = path_cells.min(width.cells("…", 0)? + 1);
        let keep_suffix = prefix_cells + suffix_cells + minimum_path <= width.columns();
        let keep_prefix = prefix_cells + minimum_path <= width.columns();
        let reserved =
            if keep_prefix { prefix_cells } else { 0 } + if keep_suffix { suffix_cells } else { 0 };
        let path = width.inset(reserved).clip_path_tail(&path)?;
        if keep_prefix {
            chunks[1].text.push_str(&path);
        } else {
            chunks.remove(0);
            chunks[0].text = path;
        }
        if keep_suffix {
            chunks.extend(suffix);
        }
        Ok(chunks)
    }
}

/// Format the highlighted line counts and their separators after a file path.
pub fn line_count_suffix(added: u64, removed: u64) -> [TextChunk; 4] {
    [
        (" ".into(), "ForgeStatusPath"),
        (format!("+{added}"), "ForgeAddRange"),
        (" ".into(), "ForgeStatusPath"),
        (format!("-{removed}"), "ForgeDeleteRange"),
    ]
    .map(|(text, capture)| TextChunk {
        text,
        capture: capture.into(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::width::WidthProfile;

    #[test]
    fn file_header_fits_path_and_counts_in_display_cells() -> Result<(), ContractError> {
        let path = "workspace/project/src/界.rs";
        for (columns, expected) in [
            (80, "Modified workspace/project/src/界.rs +12 -3"),
            (27, "Modified …/src/界.rs +12 -3"),
            (4, "….rs"),
        ] {
            let profile = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let width = LayoutWidth::from(&profile);
            let chunks = FileChange::Modified.fitted_header(
                width,
                path,
                line_count_suffix(12, 3).to_vec(),
            )?;
            let row: String = chunks.iter().map(|chunk| chunk.text.as_str()).collect();
            assert_eq!(row, expected);
            assert!(width.cells(&row, 0)? <= columns);
        }
        Ok(())
    }
}
