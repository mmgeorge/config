use forge_plan::{PlanTestChange, PlanTestFile};
/// Summarizes planned changes with foreground colors independent of the section label.
pub(super) fn summary(files: &[PlanTestFile]) -> Vec<forge_buffer::block::TextChunk> {
    let mut counts = [0usize; 4];
    for case in files.iter().flat_map(|file| &file.cases) {
        counts[match case.change {
            PlanTestChange::New => 0,
            PlanTestChange::Modified => 1,
            PlanTestChange::Removed => 2,
            PlanTestChange::Reused => 3,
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
            "ForgeMuted",
        ])
    {
        if count == 0 {
            continue;
        }
        if !chunks.is_empty() {
            chunks.push(forge_buffer::block::TextChunk {
                text: " · ".into(),
                capture: "ForgeMuted".into(),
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
            capture: "ForgeMuted".into(),
        });
    }
    chunks
}
