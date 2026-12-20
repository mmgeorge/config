//! Store accepted matches in query order. Only the owning tree can resolve their nodes.

use once_cell::sync::OnceCell;
use std::ops::ControlFlow;
use tree_sitter::{Node, QueryCapture, QueryCursor, QueryCursorOptions, StreamingIterator};

use super::query::CompiledQuery;
use super::service::stop_error;
use super::{ParsedSource, SyntaxError};
use crate::workers::WorkBudget;

#[derive(Default)]
pub(super) struct Evidence(OnceCell<Vec<Match>>);

impl Evidence {
    pub(super) fn ready(&self) -> bool {
        self.0.get().is_some()
    }

    /// Bind stored captures to this traversal without retaining borrowed nodes or cursors.
    pub(super) fn matches<'tree>(
        &'tree self,
        tree: &'tree ParsedSource,
        query: &CompiledQuery,
        budget: &WorkBudget,
    ) -> Result<impl Iterator<Item = BoundMatch<'tree>>, SyntaxError> {
        budget.check().map_err(stop_error)?;
        let matches = self.0.get_or_try_init(|| collect(tree, query, budget))?;
        let root = tree.root_node();
        Ok(matches.iter().map(move |record| BoundMatch {
            pattern_index: record.pattern,
            captures: record
                .captures
                .iter()
                .map(|capture| QueryCapture {
                    node: capture.resolve(root),
                    index: capture.index,
                })
                .collect(),
        }))
    }
}

pub(super) struct BoundMatch<'tree> {
    pub(super) pattern_index: usize,
    captures: Vec<QueryCapture<'tree>>,
}

impl<'tree> BoundMatch<'tree> {
    pub(super) fn captures(&self) -> &[QueryCapture<'tree>] {
        &self.captures
    }
}

struct Match {
    pattern: usize,
    captures: Vec<Capture>,
}

struct Capture {
    index: u32,
    id: usize,
    start: usize,
    end: usize,
}

impl Capture {
    fn resolve<'tree>(&self, root: Node<'tree>) -> Node<'tree> {
        let mut candidate = root.descendant_for_byte_range(self.start, self.end);
        while let Some(node) = candidate {
            if node.id() == self.id {
                return node;
            }
            candidate = node.parent();
        }
        // Missing tokens can occupy the same empty range as a neighboring node.
        let mut pending = vec![root];
        while let Some(node) = pending.pop() {
            if node.id() == self.id {
                return node;
            }
            pending.extend(
                node.children(&mut node.walk()).filter(|child| {
                    child.start_byte() <= self.start && child.end_byte() >= self.end
                }),
            );
        }
        unreachable!("capture belongs to this immutable tree")
    }
}

fn collect(
    tree: &ParsedSource,
    query: &CompiledQuery,
    budget: &WorkBudget,
) -> Result<Vec<Match>, SyntaxError> {
    let bytes = tree.source().bytes();
    let mut cursor = QueryCursor::new();
    cursor.set_match_limit(u32::MAX);
    let mut progress = |_: &tree_sitter::QueryCursorState| {
        if budget.check().is_ok() {
            ControlFlow::Continue(())
        } else {
            ControlFlow::Break(())
        }
    };
    let mut matches = cursor.matches_with_options(
        &query.query,
        tree.root_node(),
        bytes,
        QueryCursorOptions::new().progress_callback(&mut progress),
    );
    let mut records = Vec::new();
    while let Some(matched) = matches.next() {
        budget.check().map_err(stop_error)?;
        if query.accepts(matched, bytes) {
            records.push(Match {
                pattern: matched.pattern_index,
                captures: matched
                    .captures()
                    .iter()
                    .map(|capture| Capture {
                        index: capture.index,
                        id: capture.node.id(),
                        start: capture.node.start_byte(),
                        end: capture.node.end_byte(),
                    })
                    .collect(),
            });
        }
    }
    budget.check().map_err(stop_error)?;
    Ok(records)
}
