use crate::error::{Context, Result};
use crate::{document::TranscriptChange, presentation::OpenPresentation};
use forge_buffer::identity::{BlockId, FoldId};
use forge_exchange::timeline::order::DisplayOrder;
use std::{
    collections::{HashMap, HashSet},
    path::PathBuf,
};
pub struct IndexedHistory<TextBody> {
    pub root: PathBuf,
    /// Saved owners present in the canonical document, whose entry order lives in the document.
    pub entries: HashSet<String>,
    /// Explicit fold choices needed to load a saved entry's current detail scopes.
    pub expanded: HashMap<String, HashSet<FoldId>>,
    pub body: HashMap<String, IndexedBodyPrefix>,
    pub text_body: HashMap<BlockId, TextBody>,
}

pub struct IndexedBodyPrefix {
    pub bytes: Vec<u8>,
    pub next_offset: Option<usize>,
}
/// Committed timeline position used to place a live entry among loaded history rows.
pub struct LivePosition {
    pub rank: usize,
    pub order: Option<DisplayOrder>,
    pub exchange: bool,
}

impl<TextBody> IndexedHistory<TextBody> {
    /// Merge incoming live rows into the same chronology as indexed history.
    pub fn merge<Activity>(
        &mut self,
        view: &OpenPresentation<Activity>,
        changes: Vec<TranscriptChange>,
        position: impl Fn(&str) -> Option<LivePosition>,
    ) -> Result<Vec<TranscriptChange>> {
        let read_order = || {
            view.transcript
                .entry_ids()
                .map(str::to_owned)
                .collect::<Vec<_>>()
        };
        let index_of = |order: Option<&[String]>, id: &str| {
            order.map_or_else(
                || view.transcript.entry_position(id),
                |entries| entries.iter().position(|entry| entry == id),
            )
        };
        let mut order = None;
        let mut removed_history = HashSet::new();
        let mut projected = Vec::with_capacity(changes.len());
        let mut changes = changes.into_iter();
        while let Some(change) = changes.next() {
            let change = match change {
                TranscriptChange::Insert { entry, .. } => {
                    if let Some(index) = index_of(order.as_deref(), &entry.id) {
                        if self.entries.contains(&entry.id)
                            && position(&entry.id).is_some_and(|live| live.exchange)
                        {
                            removed_history.insert(entry.id.clone());
                        }
                        projected.push(TranscriptChange::Replace { index, entry });
                        continue;
                    }
                    let live = position(&entry.id).context("new live entry is missing")?;
                    let precedes = |existing: &str| {
                        let previous = view
                            .entry
                            .get(existing)
                            .and_then(|entry| entry.order)
                            .or_else(|| position(existing).and_then(|other| other.order));
                        match (previous, live.order) {
                            (Some(previous), Some(key)) => previous <= key,
                            _ => position(existing).is_none_or(|other| other.rank <= live.rank),
                        }
                    };
                    // A single insertion can search the document directly. Only subsequent
                    // changes in the same patch need a working copy of the shifted positions.
                    let position = if order.is_none() && changes.len() == 0 {
                        view.transcript.insertion_index(precedes)
                    } else {
                        let entries = order.get_or_insert_with(read_order);
                        let position = entries.partition_point(|id| precedes(id));
                        entries.insert(position, entry.id.clone());
                        position
                    };
                    TranscriptChange::Insert {
                        index: position,
                        entry,
                    }
                }
                TranscriptChange::Replace { entry, .. } => {
                    let Some(index) = index_of(order.as_deref(), &entry.id) else {
                        continue;
                    };
                    TranscriptChange::Replace { index, entry }
                }
                TranscriptChange::Remove { id, .. } => {
                    let Some(index) = index_of(order.as_deref(), &id) else {
                        continue;
                    };
                    if self.entries.contains(&id) {
                        // A reordered live notice keeps its saved display position.
                        if position(&id).is_some() {
                            continue;
                        }
                        removed_history.insert(id.clone());
                    }
                    if changes.len() > 0 {
                        order.get_or_insert_with(read_order).remove(index);
                    }
                    TranscriptChange::Remove { index, id }
                }
                change => change,
            };
            projected.push(change);
        }
        for id in &removed_history {
            self.entries.remove(id);
            self.expanded.remove(id);
            for block in view.transcript.source_entry(id)?.block {
                self.text_body.remove(&block.id);
                self.body.remove(&block.id.0);
            }
        }
        Ok(projected)
    }
}
