//! Reference an expandable node within its current generation.
use forge_buffer::identity::FoldId;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NodeRef {
    pub id: FoldId,
    pub generation: u64,
}
