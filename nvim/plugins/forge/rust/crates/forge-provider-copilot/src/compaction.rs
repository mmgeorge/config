//! Name native compactions after the host operations that requested them.

use crate::events::decode::decode_compaction;
use copilot_sdk::SessionEvent;
use forge_provider_api::{
    AdapterActivity, Compaction, CompactionState, ProviderNoticeSeverity, ProviderWarning,
    ProviderWarningKind, SanitizedMessage, ThreadEvent, ThreadId, WarningScope,
};
use std::collections::HashMap;

/// Follow the root compactions of one native session.
///
/// Manual compaction runs only on an idle binding, one request at a time, and the CLI reports
/// every request it answers, a declined one included, as a `session.compaction_start` followed
/// by a `session.compaction_complete`. The next native start therefore belongs to the oldest
/// registered request that no start has claimed yet.
#[derive(Default)]
pub(crate) struct Compactions {
    /// The last reported attempt, under its native identity.
    latest: Option<Compaction>,
    pending: Vec<String>,
    operation_by_native_id: HashMap<String, String>,
}

impl Compactions {
    /// Admit the Harness identity before issuing the native manual request.
    pub(crate) fn register(&mut self, id: String) {
        self.pending.push(id);
    }

    /// Release a request the CLI never answered, which therefore has no notifications to claim
    /// it; identities already assigned keep correlating delayed completions.
    pub(crate) fn release_unanswered(&mut self, id: &str) {
        self.pending.retain(|pending| pending != id);
    }

    /// Decode a root compaction notification, or get `None` for any other event.
    pub(crate) fn decode(
        &mut self,
        event: &SessionEvent,
        thread_id: &ThreadId,
    ) -> Option<AdapterActivity> {
        if event.agent_id.is_some() {
            return None;
        }
        if !matches!(
            event.event_type.as_str(),
            "session.compaction_start" | "session.compaction_complete"
        ) {
            return None;
        }
        let Ok(mut update) = decode_compaction(event, thread_id.as_str(), self.latest.as_ref())
        else {
            return Some(incomplete_metadata(thread_id));
        };
        self.latest = Some(update.clone());
        self.correlate(&mut update);
        Some(AdapterActivity::Thread {
            thread_id: thread_id.clone(),
            event: ThreadEvent::compaction_updated(update),
        })
    }

    fn correlate(&mut self, compaction: &mut Compaction) {
        if compaction.state == CompactionState::Running
            && !self.pending.is_empty()
            && !self.operation_by_native_id.contains_key(&compaction.id)
        {
            let operation = self.pending.remove(0);
            self.operation_by_native_id
                .insert(compaction.id.clone(), operation);
        }
        if let Some(operation) = self.operation_by_native_id.get(&compaction.id) {
            compaction.id = operation.clone();
            compaction.manual = true;
        }
    }
}

fn incomplete_metadata(thread_id: &ThreadId) -> AdapterActivity {
    AdapterActivity::Warning(ProviderWarning {
        scope: WarningScope::Thread {
            thread_id: thread_id.clone(),
        },
        kind: ProviderWarningKind::IncompleteCompactionMetadata,
        severity: ProviderNoticeSeverity::Warning,
        message: SanitizedMessage::new("Provider compaction event could not be normalized")
            .expect("static warning is nonempty"),
    })
}
