//! Select pending task work from committed task state at the exchange boundary.

use {
  super::context::SessionContext,
  crate::{
    session::{
      input::{InputKind, InputMessage, ScheduleError},
      questions::SessionQuestions,
    },
    task::{Task, TaskStatus},
  },
};

/// Select the task's exact pending instruction, ready for the shared native
/// receipt path.
pub(super) fn pending(
  services: &SessionContext,
  task: Option<&Task>,
) -> Result<Option<InputMessage>, ScheduleError> {
  let Some(task) = task.filter(|task| task.status() == TaskStatus::Running)
  else {
    return Ok(None);
  };
  if services.get::<SessionQuestions>().blocks_task_work().map_err(ScheduleError::Queue)? {
    return Ok(None);
  }
  let (id, instruction, display, kind) = if let Some(entry) = task.pending_entry() {
    (&entry.id, &entry.instruction, None, InputKind::TaskEntry {
      revision: task.revision.clone(),
      id: entry.id.clone(),
      start: (!entry.resumed).then(|| crate::session::TaskStart {
        kind: task.kind(),
        title: task.title().into(),
      }),
    })
  }
  else if let Some((turn, pending_input)) = task.pending_follow_up() {
    if !services
      .view
      .session
      .task_source_complete(turn)
      .map_err(ScheduleError::Queue)?
    {
      return Ok(None);
    }
    (
      &pending_input.id,
      pending_input.instruction(),
      pending_input.display.as_deref(),
      InputKind::TaskFollowUp {
        revision: task.revision.clone(),
        id: pending_input.id.clone(),
        completed_turn_id: turn.clone(),
        reason: pending_input.reason.clone(),
      },
    )
  }
  else {
    return Ok(None);
  };
  let starts_exchange = matches!(&kind, InputKind::TaskEntry { .. })
    && crate::plan::PlanPrompt::is_review_decision(instruction);
  Ok(Some(
    InputMessage::queued(crate::session::input::InputDraft {
      id: id.into(),
      text: display
        .map(str::to_owned)
        .unwrap_or_else(|| instruction.label()),
      kind,
      attachments: Vec::new(),
      config: None,
      can_steer: !starts_exchange,
    })
    .with_turn(instruction.clone()),
  ))
}
