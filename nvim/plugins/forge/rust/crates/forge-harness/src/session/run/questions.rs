//! Hold the session's question tools, their waits and the input their answers create.

use super::SESSION_QUEUE_CAPACITY;
use crate::session::{
    question_event::QuestionTool, question_input::QuestionInputs, questions::QuestionWaits,
    services::SessionServices,
};
use std::collections::VecDeque;
use tokio::sync::watch;

pub(super) struct QuestionWork {
    /// Updates to the session's questions.
    pub(super) changes: watch::Receiver<u64>,
    pub(super) inputs: QuestionInputs,
    pub(super) waits: QuestionWaits,
    /// Tool requests waiting for the session to accept them.
    pub(super) tools: VecDeque<QuestionTool>,
}

impl QuestionWork {
    pub(super) fn new(services: &SessionServices) -> Self {
        Self {
            changes: services.view.questions.changed.subscribe(),
            inputs: QuestionInputs::default(),
            waits: QuestionWaits::default(),
            tools: VecDeque::new(),
        }
    }

    /// Bound tool callbacks independently of caller commands and answer every rejected request.
    pub(super) fn queue_tool(&mut self, tool: QuestionTool) {
        if self.tools.len() >= SESSION_QUEUE_CAPACITY {
            tool.reject();
        } else {
            self.tools.push_back(tool);
        }
    }

    pub(super) fn tool_ready(&self, open: bool) -> bool {
        self.next_tool(open).is_some()
    }

    /// Take the first tool with capacity, or the first tool of any kind after closure.
    pub(super) fn take_tool(&mut self, open: bool) -> Option<QuestionTool> {
        self.tools.remove(self.next_tool(open)?)
    }

    fn next_tool(&self, open: bool) -> Option<usize> {
        self.tools
            .iter()
            .position(|tool| !open || !tool.waits_for_capacity(&self.waits))
    }

    /// Check whether any tool still needs an answer.
    pub(super) fn tools_idle(&self) -> bool {
        self.tools.is_empty() && self.waits.is_idle()
    }

    /// Drop work that a Stop ends. Open waits end with their own turn.
    pub(super) fn stop(&mut self) {
        for tool in self.tools.drain(..) {
            tool.reject();
        }
    }
}
