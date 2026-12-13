//! Present saved questions in the picker and transcript.

use crate::error::Result;
use forge_exchange::question::QuestionMessageKind;
use forge_harness_storage::question::display::{
    Resolution, ResolutionSource, SavedQuestion, SavedQuestionDetails, SavedQuestionMessage,
};
use rusqlite::Connection;

pub(crate) trait SavedQuestionPresentation {
    fn status(&self) -> &str;
    fn discussion_label(&self, message: &SavedQuestionMessage) -> &str;
    fn historical(
        &self,
        connection: &Connection,
        details: &SavedQuestionDetails,
    ) -> Result<crate::buffer::projection::HistoricalQuestion>;
}

impl SavedQuestionPresentation for SavedQuestion {
    /// Get the label for the observed resolution of this question.
    fn status(&self) -> &str {
        match &self.resolution {
            Resolution::Pending => "Awaiting answer",
            Resolution::Answered {
                opening_exchange_id: Some(_),
                ..
            } => "Answered in a later exchange",
            Resolution::Answered {
                opening_exchange_id: None,
                ..
            } => "Answered",
            Resolution::Dismissed(_) => "Dismissed",
            Resolution::Withdrawn(reason) | Resolution::Retired(reason) => reason,
            Resolution::Skipped(ResolutionSource::Timeout) => "Skipped on automatic timeout",
            Resolution::Skipped(ResolutionSource::User) => "Skipped",
        }
    }

    /// Label an attributed discussion message at its saved resolution.
    fn discussion_label(&self, message: &SavedQuestionMessage) -> &str {
        match (&self.resolution, message.kind) {
            (
                Resolution::Answered {
                    source: ResolutionSource::Timeout,
                    answer_message_id,
                    ..
                },
                QuestionMessageKind::Answer,
            ) if answer_message_id == &message.id => "Automatic timeout",
            (_, QuestionMessageKind::Answer) => "You answered",
            (_, QuestionMessageKind::Clarification) => "You asked",
            (_, QuestionMessageKind::Reply) => "Explanation",
            (_, QuestionMessageKind::Correction) => "You corrected",
        }
    }

    /// Materialize read-only picker content and its exact saved discussion.
    fn historical(
        &self,
        connection: &Connection,
        details: &SavedQuestionDetails,
    ) -> Result<crate::buffer::projection::HistoricalQuestion> {
        let discussion = details
            .messages
            .iter()
            .map(|message| {
                Ok(format!(
                    "{}: {}",
                    self.discussion_label(message),
                    message.text.read(connection)?
                ))
            })
            .collect::<Result<_>>()?;
        Ok(crate::buffer::projection::HistoricalQuestion {
            question: self.question(connection, details)?,
            status: self.status().to_owned(),
            discussion,
        })
    }
}
