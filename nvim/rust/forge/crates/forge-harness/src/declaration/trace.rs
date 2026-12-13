use forge_buffer::input::DocumentInput;
pub(crate) use forge_plan::declaration::trace::DeclarationTrace;
use forge_trace::TraceStore;
use serde_json::json;
use std::sync::Arc;
/// Bind a declaration query to its source document and session.
pub(crate) fn new(
    store: Arc<TraceStore>,
    session: &str,
    input: &DocumentInput,
) -> Option<DeclarationTrace> {
    if !store.is_enabled() {
        return None;
    }
    DeclarationTrace::new(
        crate::plan::diagnostics(store),
        session,
        json!({"document":input.document,"view":input.view,
                "sequence":input.sequence,"revision":input.revision,"block":input.block,
                "row":input.position.row,"column":input.position.column}),
    )
}
