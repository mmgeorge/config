/// Active execution clock and tool counts displayed by inline answer cards.
#[derive(Clone, Debug, Eq, PartialEq, serde::Serialize)]
pub struct CommentAnswerActivity {
    pub(crate) elapsed_ms: u64,
    pub(crate) running_since_ms: Option<i64>,
    successful_tools: usize,
    total_tools: usize,
}

impl CommentAnswerActivity {
    /// Capture the exchange's active clock and tool counts without reading tool output.
    pub fn from_exchange(exchange: &crate::Exchange) -> Self {
        Self {
            elapsed_ms: exchange.duration_ms(),
            running_since_ms: exchange.execution_started_at_ms(),
            successful_tools: exchange.tool_counter.completed,
            total_tools: exchange.tool_counter.total,
        }
    }
}
