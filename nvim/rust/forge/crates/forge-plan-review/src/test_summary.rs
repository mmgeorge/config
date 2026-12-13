use forge_plan::{DesignTestChange, DesignTestFile};
/// Summarizes planned changes with foreground colors independent of the section label.
pub(super) fn summary(files: &[DesignTestFile]) -> Vec<forge_buffer::block::TextChunk> {
    let mut counts = [0usize; 4];
    for case in files.iter().flat_map(|file| &file.cases) {
        counts[match case.change {
            DesignTestChange::New => 0,
            DesignTestChange::Modified => 1,
            DesignTestChange::Removed => 2,
            DesignTestChange::Reused => 3,
        }] += 1;
    }
    let mut chunks = Vec::new();
    for ((count, label), capture) in counts
        .into_iter()
        .zip(["new", "modified", "removed", "reused"])
        .zip([
            "ForgeAddRange",
            "ForgeModifyRange",
            "ForgeDeleteRange",
            "Comment",
        ])
    {
        if count == 0 {
            continue;
        }
        if !chunks.is_empty() {
            chunks.push(forge_buffer::block::TextChunk {
                text: " · ".into(),
                capture: "Comment".into(),
            });
        }
        chunks.push(forge_buffer::block::TextChunk {
            text: format!("{count} {label}"),
            capture: capture.into(),
        });
    }
    if chunks.is_empty() {
        chunks.push(forge_buffer::block::TextChunk {
            text: "None planned".into(),
            capture: "Comment".into(),
        });
    }
    chunks
}
