use crate::provider::ScopeOwner;
use forge_provider_api::trace::{ProviderTrace, ProviderTraceRecord};
use forge_trace::TraceStore;

/// Route normalized provider events to their owning Harness conversation.
pub(super) struct BindingTrace(pub(super) std::sync::Arc<TraceStore>);

impl ProviderTrace for BindingTrace {
    fn record(&self, record: ProviderTraceRecord) {
        let owner = record
            .scope
            .as_ref()
            .map(|scope| scope.owner().session_id().to_string())
            .unwrap_or_else(|| record.binding_id.as_str().to_owned());
        if let Ok(payload) = serde_json::to_value(&record) {
            self.0.record(&owner, "provider.lifecycle", payload);
        }
    }
}
