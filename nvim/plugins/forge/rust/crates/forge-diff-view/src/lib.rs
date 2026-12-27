//! Present comparison results and saved patches as versioned buffer blocks.

pub mod blocks;
pub mod code;
pub mod cursor;
pub mod file_header;
pub mod layout {
    //! Resolve a display row back to file-local, zero-context edits.
    use forge_diff::RawHunkId;
    use forge_syntax::source::SourceCoordinate;
    use std::ops::Range;

    /// A split row contributes one side. A combined row can have two distinct owners.
    #[derive(Clone)]
    pub struct EditTarget {
        pub hunk: RawHunkId,
        pub displaced: Option<RawHunkId>,
        pub coordinate: SourceCoordinate,
        pub replacement: Option<(Range<usize>, Range<usize>)>,
    }
}
pub mod navigation;
mod outline_groups;
pub mod presentation;
pub mod saved_diff;
pub mod source_diff;
pub mod source_filter;
pub mod source_view;
pub mod view;
