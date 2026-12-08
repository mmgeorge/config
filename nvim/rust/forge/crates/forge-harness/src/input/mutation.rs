use serde_json::Value;

use super::{
    InputMessage, InputSnapshot, InputUpdate,
    message::{ContentUndo, DeliveryUndo},
};

/// Stage addressed input changes under the queue lock until the journal commits.
pub(super) struct QueueMutation<'queue> {
    snapshot: &'queue mut InputSnapshot,
    undo: Vec<Undo>,
    revision: u64,
    suspended: bool,
    control_revision: u64,
    control_operation_id: Option<Option<String>>,
    committed: bool,
}

enum Undo {
    Replace(usize, Box<InputMessage>),
    Delivery(usize, Box<DeliveryUndo>),
    Content(usize, Box<ContentUndo>),
    Insert(usize, Box<InputMessage>, Option<String>),
    Remove(usize),
    Swap(usize, usize),
}

impl<'queue> QueueMutation<'queue> {
    pub(super) fn new(snapshot: &'queue mut InputSnapshot) -> Self {
        Self {
            revision: snapshot.revision,
            suspended: snapshot.suspended,
            control_revision: snapshot.control_revision,
            control_operation_id: None,
            snapshot,
            undo: Vec::new(),
            committed: false,
        }
    }

    pub(super) fn snapshot(&self) -> &InputSnapshot {
        self.snapshot
    }

    pub(super) fn removed_submissions(&self) -> std::collections::HashMap<&str, Option<&str>> {
        self.undo
            .iter()
            .filter_map(|edit| match edit {
                Undo::Insert(_, message, submission) => {
                    Some((message.id.as_str(), submission.as_deref()))
                }
                Undo::Replace(_, message) => Some((message.id.as_str(), None)),
                _ => None,
            })
            .collect()
    }

    pub(super) fn messages(&self) -> &[InputMessage] {
        &self.snapshot.messages
    }

    /// Set authored identities after the writer has committed them.
    pub(super) fn bind_authored(&mut self, prompts: Vec<(String, crate::storage::PromptId)>) {
        for (logical_id, prompt_id) in prompts {
            if let Some(message) = self
                .snapshot
                .messages
                .iter_mut()
                .find(|message| message.id == logical_id)
            {
                message.bind_prompt(prompt_id);
            }
        }
    }

    /// Save the addressed delivery facts before changing them.
    pub(super) fn delivery_mut(&mut self, index: usize) -> &mut InputMessage {
        let message = &mut self.snapshot.messages[index];
        self.undo
            .push(Undo::Delivery(index, Box::new(message.delivery_undo())));
        message
    }

    /// Move the original editable fields into the undo journal.
    pub(super) fn replace_content(
        &mut self,
        index: usize,
        text: String,
        attachments: Vec<Value>,
        config: Option<Value>,
    ) {
        let prior = self.snapshot.messages[index].replace_content(text, attachments, config);
        self.undo.push(Undo::Content(index, Box::new(prior)));
    }

    pub(super) fn insert(&mut self, index: usize, message: InputMessage) {
        self.snapshot.messages.insert(index, message);
        self.undo.push(Undo::Remove(index));
    }

    pub(super) fn replace(&mut self, index: usize, message: InputMessage) -> &mut InputMessage {
        let previous = std::mem::replace(&mut self.snapshot.messages[index], message);
        self.undo.push(Undo::Replace(index, Box::new(previous)));
        &mut self.snapshot.messages[index]
    }

    pub(super) fn remove(&mut self, index: usize) -> &InputMessage {
        self.remove_with_submission(index, None)
    }

    pub(super) fn remove_with_submission(
        &mut self,
        index: usize,
        submission: Option<String>,
    ) -> &InputMessage {
        self.undo.push(Undo::Insert(
            index,
            Box::new(self.snapshot.messages.remove(index)),
            submission,
        ));
        match self.undo.last().expect("staged removal") {
            Undo::Insert(_, message, _) => message,
            _ => unreachable!("staged removal"),
        }
    }

    pub(super) fn set_suspended(&mut self, suspended: bool) {
        self.snapshot.suspended = suspended;
    }

    pub(super) fn set_control(&mut self, operation_id: Option<String>) {
        debug_assert!(self.control_operation_id.is_none());
        self.control_operation_id = Some(std::mem::replace(
            &mut self.snapshot.control_operation_id,
            operation_id,
        ));
        self.advance_control();
    }

    pub(super) fn advance_control(&mut self) {
        self.snapshot.control_revision += 1;
    }

    pub(super) fn advance(&mut self, update: &mut InputUpdate) {
        self.snapshot.revision += 1;
        update.revision = self.snapshot.revision;
        update.suspended = self.snapshot.suspended;
        update.control_revision = self.snapshot.control_revision;
    }

    /// Apply a permutation represented by the original position at every destination.
    pub(super) fn reorder(&mut self, order: Vec<usize>) {
        let mut positions = (0..order.len()).collect::<Vec<_>>();
        let mut originals = positions.clone();
        for (index, original) in order.into_iter().enumerate() {
            let previous = positions[original];
            if previous != index {
                positions[originals[index]] = previous;
                positions[original] = index;
                originals.swap(index, previous);
                self.snapshot.messages.swap(index, previous);
                self.undo.push(Undo::Swap(index, previous));
            }
        }
    }

    pub(super) fn commit(mut self) {
        self.committed = true;
    }
}

impl Drop for QueueMutation<'_> {
    fn drop(&mut self) {
        if self.committed {
            return;
        }
        for edit in self.undo.drain(..).rev() {
            match edit {
                Undo::Replace(index, message) => self.snapshot.messages[index] = *message,
                Undo::Delivery(index, prior) => {
                    self.snapshot.messages[index].restore_delivery(*prior)
                }
                Undo::Content(index, prior) => {
                    self.snapshot.messages[index].restore_content(*prior)
                }
                Undo::Insert(index, message, _) => self.snapshot.messages.insert(index, *message),
                Undo::Remove(index) => {
                    self.snapshot.messages.remove(index);
                }
                Undo::Swap(first, second) => self.snapshot.messages.swap(first, second),
            }
        }
        self.snapshot.revision = self.revision;
        self.snapshot.suspended = self.suspended;
        self.snapshot.control_revision = self.control_revision;
        if let Some(previous) = self.control_operation_id.take() {
            self.snapshot.control_operation_id = previous;
        }
    }
}
