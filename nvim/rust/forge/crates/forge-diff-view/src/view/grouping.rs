//! Partition ordered placements independently of evidence acquisition.
use crate::presentation::file_review::{FileReviewSection, ReviewProgress};
use forge_buffer::block::BufferBlock;

use super::{model::*, source::DiffFailure};

pub trait DiffGrouping {
    fn sections(&self, request: SectionRequest) -> Result<SectionPage, DiffFailure>;
    fn files(&self, request: FileRequest) -> Result<FilePage, DiffFailure>;
    fn updates(
        &self,
        _view: &ViewStamp,
        _changed: &[FileVersion],
    ) -> Result<Option<Vec<SectionUpdate>>, DiffFailure> {
        Ok(None)
    }
}

/// An authoritative, already acquired listing. Sections can share evidence but never placements.
pub struct Listing {
    view: ViewStamp,
    sections: Vec<(DiffSection, Vec<DiffFile>)>,
}

impl Listing {
    pub fn new(
        view: ViewStamp,
        mut sections: Vec<(DiffSection, Vec<DiffFile>)>,
    ) -> Result<Self, DiffFailure> {
        let mut identities = std::collections::HashSet::new();
        let mut versions = std::collections::HashMap::new();
        for (section, files) in &mut sections {
            if !identities.insert(section.id.clone()) {
                return Err(DiffFailure::InvalidEvidence(
                    "duplicate section identity".into(),
                ));
            }
            let mut members = std::collections::HashSet::new();
            for file in files.iter() {
                let version = &file.version;
                if !members.insert(&version.file)
                    || versions
                        .insert(version.file.clone(), version.comparison.clone())
                        .is_some_and(|previous| previous != version.comparison)
                {
                    return Err(DiffFailure::InvalidEvidence(
                        "conflicting file placement".into(),
                    ));
                }
            }
            section.file_count = Some(files.len());
        }
        Ok(Self { view, sections })
    }
}

impl DiffGrouping for Listing {
    fn sections(&self, request: SectionRequest) -> Result<SectionPage, DiffFailure> {
        if request.view != self.view || request.cursor.is_some() {
            return Err(DiffFailure::Superseded);
        }
        Ok(SectionPage {
            sections: self
                .sections
                .iter()
                .map(|(section, _)| section.clone())
                .collect(),
            next: None,
        })
    }

    fn files(&self, request: FileRequest) -> Result<FilePage, DiffFailure> {
        if request.view != self.view || request.cursor.is_some() {
            return Err(DiffFailure::Superseded);
        }
        let (_, files) = self
            .sections
            .iter()
            .find(|(section, _)| section.id == request.section)
            .ok_or(DiffFailure::Superseded)?;
        Ok(FilePage {
            files: files.clone(),
            next: None,
        })
    }
}

/// Group a prepared listing without fetching a body to discover membership.
pub trait Partition<T, const N: usize> {
    type Section;
    fn sections(&self, files: impl IntoIterator<Item = T>) -> [(Self::Section, Vec<T>); N];
}

/// A headingless comparison preserves the source order, including an empty listing.
pub struct Flat;

impl<T> Partition<T, 1> for Flat {
    type Section = ();

    fn sections(&self, files: impl IntoIterator<Item = T>) -> [((), Vec<T>); 1] {
        [((), files.into_iter().collect())]
    }
}

/// A file may contribute one occurrence to each review section.
pub struct ReviewGrouping<F>(pub F);

impl<T, F: Fn(T) -> [Option<T>; 2]> Partition<T, 2> for ReviewGrouping<F> {
    type Section = FileReviewSection;

    fn sections(&self, files: impl IntoIterator<Item = T>) -> [(Self::Section, Vec<T>); 2] {
        let mut sections = [
            (FileReviewSection::Unviewed, Vec::new()),
            (FileReviewSection::Viewed, Vec::new()),
        ];
        for file in files {
            for ((_, group), placement) in sections.iter_mut().zip((self.0)(file)) {
                group.extend(placement);
            }
        }
        sections
    }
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn review_grouping_preserves_order_across_sections() {
        use forge_buffer::change::{ChangeScope, ChangeTarget};
        let mut progress = ReviewProgress::from_files(["b".into()].into());
        progress.apply(
            &ChangeScope {
                file: "a".into(),
                target: ChangeTarget::File { total: None },
            },
            false,
            true,
        );
        let grouping =
            ReviewGrouping(|name: String| review_heading(&progress, name, |name| Some(name)));
        let files = ["c", "b", "a"].map(String::from);
        let sections = grouping.sections(files.clone());
        assert_eq!(sections[0].1, ["c"]);
        assert_eq!(sections[1].1, ["b", "a"]);
        assert_eq!(Flat.sections(files.clone())[0].1, files);
    }
}
