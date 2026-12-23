//! Partition ordered placements independently of evidence acquisition.
use crate::presentation::file_review::{FileReviewSection, ReviewProgress};
use forge_buffer::block::BufferBlock;

/// Group files in unviewed and viewed order, preserving input order in each section.
pub fn review_sections<T>(
    files: impl IntoIterator<Item = T>,
    mut place: impl FnMut(T) -> [Option<T>; 2],
) -> [(FileReviewSection, Vec<T>); 2] {
    let mut sections = [
        (FileReviewSection::Unviewed, Vec::new()),
        (FileReviewSection::Viewed, Vec::new()),
    ];
    for file in files {
        for ((_, group), placement) in sections.iter_mut().zip(place(file)) {
            group.extend(placement);
        }
    }
    sections
}

/// Move whole headings without cloning, duplicating only a split placement.
pub fn review_heading<T: Clone>(
    progress: &ReviewProgress,
    item: T,
    path: impl FnOnce(&T) -> Option<&str>,
) -> [Option<T>; 2] {
    match path(&item) {
        Some(path) if progress.partial(path) => [Some(item.clone()), Some(item)],
        Some(path) if progress.includes(path, true) => [None, Some(item)],
        _ => [Some(item), None],
    }
}

/// Partition loaded groups using the same membership as the file listing.
pub fn review_body(
    progress: &ReviewProgress,
    identity: &str,
    blocks: Vec<BufferBlock>,
) -> [Option<Vec<BufferBlock>>; 2] {
    progress
        .split(identity, blocks)
        .map(|rows| (!rows.is_empty()).then_some(rows))
}
