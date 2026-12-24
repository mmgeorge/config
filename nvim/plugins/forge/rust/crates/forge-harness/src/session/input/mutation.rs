use forge_exchange::input::{AttachmentSelection, ContentUndo, InputConfig, InputId, InputStatusUndo};

use super::{InputMessage, InputSnapshot, InputUpdate};

/// Stage addressed input changes under the queue lock until the history write succeeds.
pub(super) struct QueueMutation<'queue> {
    snapshot: &'queue mut InputSnapshot,
    undo: Vec<Undo>,
    revision: u64,
    suspended: bool,
    control_revision: u64,
    control_operation_id: Option<Option<String>>,
    saved: bool,
}

enum Undo {
    Status(usize, Box<InputStatusUndo>),
    Content(usize, Box<ContentUndo>),
    Insert(usize, Box<InputMessage>),
    Remove(usize),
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
            saved: false,
        }
    }

    pub(super) fn snapshot(&self) -> &InputSnapshot {
        self.snapshot
    }

    /// Iterate over the input IDs removed by this mutation.
    pub(super) fn removed_ids(&self) -> impl Iterator<Item = &InputId> {
        self.undo
            .iter()
            .filter_map(|edit| match edit {
                Undo::Insert(_, message) => Some(&message.id),
                _ => None,
            })
    }

    pub(super) fn messages(&self) -> &[InputMessage] {
        &self.snapshot.messages
    }

    /// Associate saved prompt IDs with the queued inputs.
    pub(super) fn bind_prompts(&mut self, prompts: Vec<(InputId, crate::history::PromptId)>) {
        for (id, prompt_id) in prompts {
            if let Some(message) = self
                .snapshot
                .messages
                .iter_mut()
                .find(|message| message.id == id)
            {
                message.bind_prompt(prompt_id);
            }
        }
    }

    /// Save the input status before changing it.
    pub(super) fn status_mut(&mut self, index: usize) -> &mut InputMessage {
        let message = &mut self.snapshot.messages[index];
        self.undo
            .push(Undo::Status(index, Box::new(message.status_undo())));
        message
    }

    /// Move the original editable fields aside for undo.
    pub(super) fn replace_content(
        &mut self,
        index: usize,
        text: String,
        attachments: Vec<AttachmentSelection>,
        config: Option<InputConfig>,
    ) {
        let prior = self.snapshot.messages[index].replace_content(text, attachments, config);
        self.undo.push(Undo::Content(index, Box::new(prior)));
    }

    pub(super) fn insert(&mut self, index: usize, message: InputMessage) {
        self.snapshot.messages.insert(index, message);
        self.undo.push(Undo::Remove(index));
    }

    pub(super) fn remove(&mut self, index: usize) -> &InputMessage {
        self.undo.push(Undo::Insert(
            index,
            Box::new(self.snapshot.messages.remove(index)),
        ));
        match self.undo.last().expect("staged removal") {
            Undo::Insert(_, message) => message,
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

    pub(super) fn keep_changes(mut self) {
        self.saved = true;
    }
}

impl Drop for QueueMutation<'_> {
    fn drop(&mut self) {
        if self.saved {
            return;
        }
        for edit in self.undo.drain(..).rev() {
            match edit {
                Undo::Status(index, prior) => {
                    self.snapshot.messages[index].restore_status(*prior)
                }
                Undo::Content(index, prior) => {
                    self.snapshot.messages[index].restore_content(*prior)
                }
                Undo::Insert(index, message) => self.snapshot.messages.insert(index, *message),
                Undo::Remove(index) => {
                    self.snapshot.messages.remove(index);
                }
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
