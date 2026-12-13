//! Commit revision-scoped plan decisions at the owner event boundary.

use super::{QuestionEventError, services::OwnerServices};
use crate::plan::{PlanQuestionAnswerCommit, PlanQuestionAnswerError, PlanQuestionAnswerRequest};

/// Commit an answer and its retained notification, then wake independent output delivery.
pub(super) fn commit(
    permit: &super::QuestionUpdatePermit<'_>,
    request: &PlanQuestionAnswerRequest,
    services: &OwnerServices,
) -> Result<PlanQuestionAnswerCommit, QuestionEventError> {
    let mut store = crate::storage::writer::HistoryWriter::lease_for(&services.root)
        .map_err(PlanQuestionAnswerError::State)
        .map_err(QuestionEventError::PlanAnswer)?;
    let result =
        services
            .publications
            .ordered_mutation(QuestionEventError::AdmissionClosed, || {
                store
                    .commit_question_answer(permit, request, &|answer, workspace, provider| {
                        answer.prepare_prompt(
                            services.observer.providers,
                            &services.root,
                            workspace,
                            permit.session(),
                            provider,
                        )
                    })
                    .map_err(QuestionEventError::PlanAnswer)
            })?;
    {
        let payload = result
            .notification_payload()
            .map_err(|error| QuestionEventError::State(error.into()))?;
        services
            .publications
            .publish_once(
                super::publication::PublicationOrigin::PlanQuestionAnswer(
                    request.operation_id().to_owned(),
                ),
                forge_protocol::message::SessionEvent {
                    session_id: permit.session().to_owned(),
                    event: "question_updated".into(),
                    payload,
                },
                None,
            )
            .map_err(|error| QuestionEventError::State(error.into()))?;
    }
    Ok(result)
}
