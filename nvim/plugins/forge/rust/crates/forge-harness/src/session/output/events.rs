//! Encode service changes at the point where session output accepts them.

use {
  super::{QuestionEventKey, SessionOutput},
  crate::{
    error::Result,
    session::{
      checks::CheckEvent, event::ProviderDiagnostic, input::InputUpdate,
      questions::QuestionEvent, service::ServiceEvent,
    },
  },
  forge_protocol::{contract::SessionEventName, message::SessionEvent},
};

impl ServiceEvent for CheckEvent {
  fn publish(self, output: &SessionOutput) -> Result<()> {
    let events = self
      .into_updates()
      .map(|update| update.output_update(output.session_id()))
      .collect::<std::result::Result<Vec<_>, _>>()?;
    output.send_batch(events)?;
    Ok(())
  }
}

impl ServiceEvent for &InputUpdate {
  fn publish(self, output: &SessionOutput) -> Result<()> {
    output.send(self.event(output.session_id())?)?;
    Ok(())
  }
}

impl ServiceEvent for QuestionEvent<'_> {
  fn publish(self, output: &SessionOutput) -> Result<()> {
    let session = output.session_id();
    let (key, event) = match self {
      Self::Changed(snapshot) => (
        QuestionEventKey::Questions(snapshot.revision),
        SessionEvent::new(session.into(), SessionEventName::QuestionsChanged, snapshot)?,
      ),
      Self::Answered { operation_id, receipt } => (
        QuestionEventKey::PlanQuestionAnswer(operation_id.to_owned()),
        receipt.notification(session)?,
      ),
    };
    output.send_question(key, event)?;
    Ok(())
  }
}

impl ServiceEvent for ProviderDiagnostic<'_> {
  fn publish(self, output: &SessionOutput) -> Result<()> {
    output.send(SessionEvent::new(
      output.session_id().into(),
      SessionEventName::ProviderEvent,
      self,
    )?)?;
    Ok(())
  }
}
