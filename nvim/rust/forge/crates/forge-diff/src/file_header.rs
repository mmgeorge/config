use forge_buffer::block::TextChunk;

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
        let (label, capture) = match self {
            Self::Added => ("New", "ForgeStatusFileNew"),
            Self::Deleted => ("Deleted", "ForgeStatusFileDeleted"),
            Self::Renamed => ("Renamed", "ForgeStatusFileRenamed"),
            Self::Copied => ("Copied", "ForgeStatusFileNew"),
            Self::Conflicted => ("Conflict", "ForgeStatusFileDeleted"),
            Self::Modified => ("Modified", "ForgeStatusFileModified"),
            Self::Unchanged => ("Unchanged", "ForgeStatusPath"),
        };
        let mut chunks = vec![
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
        ];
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
