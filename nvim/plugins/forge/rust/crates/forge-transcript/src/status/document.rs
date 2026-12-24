use forge_buffer::block::BufferBlock;
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{BlockId, DocumentId, DocumentRevision};
use forge_buffer::patch::BufferSnapshot;
use forge_buffer::text::BufferText;

use crate::error::Result;

use super::rows::status_spinner;

/// Complete status replacement, source removal, or an unrelated transcript update.
#[derive(Default)]
pub enum StatusChange {
    /// No change to status.
    #[default]
    Unchanged,
    /// Replace status from this source.
    Replace {
        /// ID of the active task or exchange.
        source: String,
        /// Replacement block, absent for an empty phase.
        rendered: Option<Box<BufferBlock>>,
    },
    /// Clear status from this source.
    Remove {
        /// ID of the task or exchange whose phase should clear.
        source: String,
    },
}

enum StatusSection {
    Inputs,
    Todos,
    Phase,
}

/// Hold independently revisioned status rows for an open transcript.
pub struct StatusDocument {
    id: DocumentId,
    document: BufferDocument,
    section_ids: [Option<BlockId>; 3],
    source: Option<String>,
}

impl StatusDocument {
    /// Create the status document for a transcript.
    pub fn new(parent: &DocumentId) -> Result<Self> {
        let id = DocumentId(format!("{}:status", parent.0));
        Ok(Self {
            document: BufferDocument::new(id.clone(), Vec::new())?,
            id,
            section_ids: [None, None, None],
            source: None,
        })
    }

    /// Read the current status frame.
    pub fn snapshot(&self) -> BufferSnapshot {
        self.document.snapshot()
    }

    /// Get the current status document revision.
    pub fn revision(&self) -> DocumentRevision {
        self.document.revision()
    }

    /// Get the status document identity.
    pub fn id(&self) -> &DocumentId {
        &self.id
    }

    /// Apply one phase change while preserving independent rows.
    pub fn apply(&mut self, change: StatusChange) -> Result<()> {
        let (source, rendered) = match change {
            StatusChange::Unchanged => return Ok(()),
            StatusChange::Remove { source } => return self.remove(&source),
            StatusChange::Replace { source, rendered } => (source, rendered),
        };
        self.replace_section(StatusSection::Phase, rendered.map(|block| *block))?;
        self.source = Some(source);
        Ok(())
    }

    /// Remove the current workflow phase.
    pub fn clear(&mut self) -> Result<()> {
        self.replace_section(StatusSection::Phase, None)?;
        self.source = None;
        Ok(())
    }

    /// Clear the phase when the matching source retires.
    pub fn remove(&mut self, source: &str) -> Result<()> {
        if self.source.as_deref() == Some(source) {
            self.clear()?;
        }
        Ok(())
    }

    /// Keep one physical row per todo so the spinner overlay keeps its byte offsets
    /// when the editor wraps long rows at a narrow window width.
    pub fn set_todos(&mut self, todos: &[forge_provider_api::Todo]) -> Result<()> {
        let block = (!todos.is_empty()).then(|| todo_rows(todos)).transpose()?;
        self.replace_section(StatusSection::Todos, block)
    }

    /// Update only the input rows and their adjacent separator.
    pub(crate) fn set_inputs(&mut self, inputs: Option<BufferBlock>) -> Result<()> {
        self.replace_section(StatusSection::Inputs, inputs)
    }

    /// Commit occupied sections in order with one gap between neighboring blocks.
    fn replace_section(
        &mut self,
        section: StatusSection,
        mut replacement: Option<BufferBlock>,
    ) -> Result<()> {
        let section = section as usize;
        if self.section_block(section) == replacement.as_ref() {
            return Ok(());
        }
        let replacement_id = replacement.as_ref().map(|block| block.id.clone());
        let mut blocks = Vec::new();
        let mut previous = None;
        for (occupied, name) in [
            (StatusSection::Inputs, "staging"),
            (StatusSection::Todos, "todos"),
            (StatusSection::Phase, "phase"),
        ] {
            let index = occupied as usize;
            let block = if index == section {
                replacement.take()
            } else {
                self.section_block(index).cloned()
            };
            let Some(block) = block else { continue };
            if let Some(previous) = previous {
                blocks.push(BufferBlock {
                    id: BlockId(format!("{}:{previous}-gap", self.id.0)),
                    text: BufferText::from_rows([""])?,
                    metadata: Default::default(),
                });
            }
            blocks.push(block);
            previous = Some(name);
        }
        self.document.edit(0..self.document.block_count(), blocks)?;
        self.section_ids[section] = replacement_id;
        Ok(())
    }

    fn section_block(&self, index: usize) -> Option<&BufferBlock> {
        self.section_ids[index]
            .as_ref()
            .map(|id| self.document.block(id).expect("committed status section"))
    }
}

fn todo_rows(todos: &[forge_provider_api::Todo]) -> Result<BufferBlock> {
    use forge_provider_api::TodoStatus;

    let mut rows = vec!["Todos".to_owned()];
    let mut decoration = Vec::new();
    for todo in todos {
        let marker = match todo.status {
            TodoStatus::Pending => "○",
            TodoStatus::InProgress => {
                decoration.push(status_spinner(rows.len(), 0, "◐"));
                "◐"
            }
            TodoStatus::Completed => "✓",
        };
        rows.push(format!("{marker} {}", todo.text.replace(['\r', '\n'], " ")));
    }
    let mut block = BufferBlock {
        id: BlockId("harness:todos".into()),
        text: BufferText::from_rows(rows)?,
        metadata: Default::default(),
    };
    block.metadata.decoration = decoration;
    Ok(block)
}
