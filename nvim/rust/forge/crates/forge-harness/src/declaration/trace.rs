use forge_buffer::input::DocumentInput;
use forge_plan::declaration::trace::DeclarationInput;
pub(crate) use forge_plan::declaration::trace::DeclarationTrace;
use forge_trace::TraceStore;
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
        DeclarationInput {
            document: input.document.0.clone(),
            view: input.view.0.clone(),
            sequence: input.sequence.0,
            revision: input.revision.0,
            block: input.block.0.clone(),
            row: input.position.row,
            column: input.position.column,
        },
    )
}
