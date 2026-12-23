//! Admit explicit completion checks and their automatic repair exchanges.

use super::*;

impl SessionState {
    /// Start explicit checks with their own publication lifetime.
    pub(crate) fn begin_check_completion(
        &mut self,
        sink: publication::SessionUpdateSink,
    ) -> Result<(
        Option<check_admission::AutomaticCheckTransaction>,
        AutomaticCheckAction,
    )> {
        self.require_restore_recovered()?;
        self.with_publication_sink(&sink, |session_state| {
            let result = (
                CommandReply::snapshot(session_state.snapshot()?),
                Vec::new(),
            );
            session_state.begin_automatic_checks(result, PromptMode::Chat, None)
        })
    }

    /// Admit a later automatic repair as a new exchange under the original change owner.
    pub(crate) fn begin_check_repair(
        &mut self,
        request_id: u64,
        repair: forge_provider_api::forge::CheckRepair,
        change_owner: String,
        sink: publication::SessionUpdateSink,
    ) -> Result<TurnTransaction> {
        let scoped = sink.clone();
        let input =
            ProviderInput::kind(forge_provider_api::forge::TurnKind::CheckRepair { repair });
        let label = input.text();
        self.with_publication_sink(&scoped, |session_state| {
            let mut dispatch = session_state.begin_foreground_dispatch(
                Request::new(
                    request_id,
                    "session.active.prompt.submit",
                    PromptParameters { text: &label },
                )?,
                sink,
            )?;
            let TurnTransaction::Admitting(admission) = &mut dispatch else {
                unreachable!("new foreground dispatch is admitting");
            };
            let mut exchange_admission = ExchangeAdmission::chat(String::new());
            exchange_admission.check_owner = Some(change_owner.clone());
            exchange_admission.automatic_owner = Some(change_owner.clone());
            admission.staged_interaction = Some(session_state.stage_foreground_interaction(
                &label,
                PromptMode::Chat,
                Some(&exchange_admission),
                input,
            )?);
            admission.automatic_check_owner = Some(change_owner);
            Ok(dispatch)
        })
    }
}
