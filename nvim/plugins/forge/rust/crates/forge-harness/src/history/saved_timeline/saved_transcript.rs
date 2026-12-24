use crate::error::Result;
use crate::history::HistoryStore;
use forge_buffer::width::WidthProfile;
#[cfg(test)]
use forge_buffer::{identity::BlockId, patch::BufferSnapshot};
use forge_history::reader::{HistoryReader, HistorySource};
use forge_transcript::heading::HeadingDisplay;
use forge_transcript::history::entry::HistoryView;
use forge_transcript::history::{SavedDetailRead, SavedExpansion, SavedTranscriptSource};
#[cfg(test)]
use forge_transcript::history::SavedTranscriptDetail;

impl HistoryStore {
    /// Render the saved timeline and resolve an optional focus by its owning exchange and stream.
    #[cfg(test)]
    pub(crate) fn saved_transcript(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        focus: Option<(&str, &str)>,
    ) -> Result<(BufferSnapshot, Vec<SavedExpansion>, Option<BlockId>)> {
        self.saved_transcript_source(session_id, width, heading_display, focus)?
            .render(session_id)
            .map_err(Into::into)
    }

    /// Load entries, expansions and focus from a single committed snapshot.
    pub(crate) fn saved_transcript_source(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        focus: Option<(&str, &str)>,
    ) -> Result<SavedTranscriptSource> {
        self.read_snapshot(|| {
            let page = self.history_window(
                HistoryView {
                    session_id,
                    width,
                    heading_display,
                },
                HistorySource::Recorded,
                None,
                None,
            )?;
            Ok(SavedTranscriptSource::from_entries(
                &HistoryReader::new(&self.connection),
                session_id,
                page.entries,
                focus,
            )?)
        })
    }

    /// Resolve and validate a single expansion against the session's committed visibility.
    #[cfg(test)]
    pub(crate) fn saved_transcript_detail(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        expansion: SavedExpansion,
    ) -> Result<SavedTranscriptDetail> {
        self.saved_detail_source(session_id, width, heading_display, expansion)?
            .render()
            .map_err(Into::into)
    }

    /// Read the requested fold or text page and verify its revision in one snapshot.
    pub(crate) fn saved_detail_source(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        expansion: SavedExpansion,
    ) -> Result<SavedDetailRead> {
        self.read_snapshot(|| {
            Ok(expansion.load(
                &HistoryReader::new(&self.connection),
                &self.objects,
                HistoryView { session_id, width, heading_display },
            )?)
        })
    }
}

