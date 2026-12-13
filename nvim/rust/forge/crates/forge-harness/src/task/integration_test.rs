use crate::plan::WorkspaceDesign;
use anyhow::Result;
use serde_json::json;

use super::{SessionTaskController, Task, TaskChange, TaskEvent, TaskTurnId};

/// Prove that rejected gate bypasses leave both the database and published admission unchanged.
#[test]
fn implementation_observations_cannot_commit_completion() -> Result<()> {
    use crate::plan::PlanExecutionState;
    let (root, mut store, controller) = SessionTaskController::test_goal();
    let previous = controller.current()?.unwrap();
    let record = accepted_execution_fixture(root.path(), &mut store, &previous)?;
    let installed = controller
        .change(
            &mut store,
            Some(&previous.revision),
            TaskChange::Install(Box::new(Task::execute(
                "Implement accepted plan".into(),
                record.clone(),
                Default::default(),
                1,
            )?)),
            2,
        )?
        .unwrap();
    let mut invalid = record.clone();
    invalid.state = PlanExecutionState::Complete;
    assert!(
        controller
            .apply(
                &mut store,
                &installed.permit(),
                TaskEvent::ExecutionUpdated(Box::new(invalid)),
                3
            )
            .is_err()
    );
    let completed_turn = TaskTurnId {
        exchange_ordinal: 1,
        turn_ordinal: 1,
    };
    controller.observe_goal(
        &mut store,
        &installed.permit(),
        completed_turn.clone(),
        crate::goal::TurnEvidence::default(),
        5,
    )?;
    let observed = controller.current()?.unwrap();
    let super::WorkflowSnapshot::Implement { execution } = &observed.workflow else {
        unreachable!()
    };
    assert_eq!(
        execution.continuation.turn_count, 1,
        "a phase handoff evaded model turn accounting"
    );
    let (_, duplicate) = controller.observe_goal(
        &mut store,
        &installed.permit(),
        completed_turn,
        crate::goal::TurnEvidence::default(),
        6,
    )?;
    assert_eq!(duplicate, crate::goal::ContinuationDecision::Stop);
    let paused = controller
        .change(&mut store, Some(&observed.revision), TaskChange::Pause, 7)?
        .unwrap();
    let resumed = controller
        .change(&mut store, Some(&paused.revision), TaskChange::Resume, 8)?
        .unwrap();
    assert!(
        controller
            .observe_goal(
                &mut store,
                &installed.permit(),
                TaskTurnId {
                    exchange_ordinal: 2,
                    turn_ordinal: 1
                },
                crate::goal::TurnEvidence::default(),
                9
            )
            .is_err(),
        "late evidence affected resumed work"
    );
    let super::WorkflowSnapshot::Implement { execution } = &resumed.workflow else {
        unreachable!()
    };
    assert_eq!(execution.continuation.turn_count, 0);
    Ok(())
}

/// A goal that stops for want of progress says so in the transcript, with the commands that
/// continue or end it, because the winbar only reads `blocked`.
#[test]
fn a_stalled_goal_records_why_it_is_blocked() -> Result<()> {
    let (_root, mut store, controller) = SessionTaskController::test_goal();
    let task = controller.current()?.unwrap();
    let mut decision = crate::goal::ContinuationDecision::Continue;
    let mut ordinal = 0;
    while decision != crate::goal::ContinuationDecision::Stalled {
        ordinal += 1;
        assert!(ordinal <= 20, "the goal never stalled");
        decision = controller
            .observe_goal(
                &mut store,
                &task.permit(),
                TaskTurnId {
                    exchange_ordinal: ordinal,
                    turn_ordinal: 1,
                },
                crate::goal::TurnEvidence::default(),
                ordinal as i64,
            )?
            .1;
    }
    let rows: Vec<_> = store
        .list_session_event("session")?
        .into_iter()
        .filter_map(|event| match event.detail {
            crate::timeline::SessionEventKind::TaskAdvancement { message } => Some(message),
            _ => None,
        })
        .collect();
    assert_eq!(
        rows,
        vec![
            "Goal blocked: 5 consecutive exchanges changed no files. Run /task resume to continue \
             with a new allowance, or /task clear to end it."
                .to_owned()
        ]
    );
    Ok(())
}

/// A resume sends the task's first instruction again until one of its turns was observed.
///
/// Claude Code, interrupted two seconds into a plan's first turn, had accepted the request and
/// kept no record of it. The resume sent only its resume step, and the model asked which plan to
/// continue until planning stopped for lack of progress.
#[test]
fn an_accepted_entry_stays_the_resume_instruction_until_a_turn_is_observed() -> Result<()> {
    use super::TaskInputDelivery;
    let mut task = Task::goal("Fixture goal".into(), Default::default(), 1).draft();
    let instruction = crate::plan::task_step(forge_provider_api::forge::TaskStep::GoalResume);
    task.request_entry(instruction.clone(), 2)?;
    // An entry the provider has not accepted is resent by its own pending delivery.
    assert!(task.unobserved_entry().is_none());
    task.entry.as_mut().unwrap().delivery = TaskInputDelivery::Accepted;
    assert_eq!(
        task.unobserved_entry().map(|input| input.label()),
        Some(instruction.label())
    );
    let mut observed = task.clone();
    observed.observed_turn = Some(TaskTurnId {
        exchange_ordinal: 1,
        turn_ordinal: 1,
    });
    assert!(observed.unobserved_entry().is_none());
    // A resume's own entry carries the resume step, not the task's first instruction.
    task.request_resume_entry(instruction, 3)?;
    task.entry.as_mut().unwrap().delivery = TaskInputDelivery::Accepted;
    assert!(task.unobserved_entry().is_none());
    Ok(())
}

/// Admit a frozen plan under the fixture session before creating its execution record.
pub(crate) fn accepted_execution_fixture(
    root: &std::path::Path,
    store: &mut crate::storage::SqliteStore,
    previous: &Task,
) -> Result<crate::plan::PlanExecutionRecord> {
    use crate::plan::{
        DeclarationDesign, PlanFileStore, PlanLifecycleKind, PlanLifecycleRecord, PlanState,
    };
    let files = PlanFileStore::new(root, root)?;
    let mut document =
        crate::plan::test_fixture("accepted-plan", "Implement the accepted revision");
    let mut design = DeclarationDesign::open(root)?;
    design.document.objective = "Implement the accepted revision".into();
    design.document.background = "The user approved the implementation.".into();
    design.document.design = "Introduce a declaration for the workflow owner.".into();
    design.proposed_source.insert(
        "src/owner.rs".into(),
        "/// Own workflow state.\npub struct Owner;\n".into(),
    );
    design.parsed = DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
    document.design = Some(design);
    let mut plan = files
        .prepare_entry("session", "Implement the plan".into(), Some(document), 1)?
        .record;
    let (document, _, digest) =
        files.submit_document_revision("session", &plan.id, 1, plan.document_version)?;
    plan.document_version = document.version;
    plan.submitted_version = Some(document.version);
    plan.model_revision = 1;
    plan.accepted_revision = Some(1);
    plan.state = PlanState::Accepted;
    plan.review_digest = Some(digest.clone());
    plan.accepted_digest = Some(digest);
    let accepted = PlanLifecycleRecord {
        id: "accepted-revision".into(),
        title: plan.title.clone(),
        anchor: None,
        session_id: "session".into(),
        plan_id: plan.id.clone(),
        kind: PlanLifecycleKind::Accepted,
        model_revision: 1,
        user_revision: 0,
        overall_comment: None,
        annotation: Vec::new(),
        question: None,
        answer: None,
        created_at_ms: 1,
    };
    let execution = serde_json::from_value(json!({
        "id":"execution", "session_id":"session", "plan_id":plan.id,
        "state":"active", "phase":"implement", "original_revision":1,"revision":1,
        "generation":0, "lifecycle":[],"findings":[],"progress":crate::plan::execution::SemanticProgress::default(),
        "verification":[],"revision_history":[],"resume_after_review":false,
        "observed_source":{},"observed_document_version":0,"observed_check":[],"created_at_ms":1
    }))?;
    store.commit_task_effects("session", Some(&previous.revision), 1, |_| {
        Ok((
            (),
            crate::storage::TaskEffects {
                plan: vec![plan],
                lifecycle: vec![accepted],
                ..Default::default()
            },
        ))
    })?;
    Ok(execution)
}
