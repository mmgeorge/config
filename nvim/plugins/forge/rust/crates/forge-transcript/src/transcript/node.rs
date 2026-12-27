//! Expand local content directly and request only the missing part of a saved entry.
use std::collections::HashSet;

use forge_buffer::identity::{BlockId, FoldId};
use forge_exchange::checks::LiveCheckRuns;
use forge_history::{objects::ObjectStore, reader::HistoryReader};

use crate::error::{Context, Result};
use crate::history::entry::{HistoryView, exchange_with_folds};
use crate::nodes::NodeRequest;
use crate::render::RenderedEntry;
use crate::saved::{DocumentBodyPage, DocumentTextBody};
use crate::sections::PAGE_BYTES;

/// The saved source needed by one fold change or request for more bytes.
#[derive(PartialEq)]
pub enum SavedNode {
    Fold {
        exchange: String,
        choices: HashSet<FoldId>,
    },
    Text(DocumentTextBody),
    Summary(usize),
}

/// A saved fold may also expose a deferred notice summary.
#[derive(Default)]
pub struct NodePage {
    pub(super) fold: Option<(Box<RenderedEntry>, HashSet<FoldId>)>,
    pub(super) text: Option<DocumentTextBody>,
    pub(super) summary: Option<DocumentBodyPage>,
}

impl SavedNode {
    /// Read a fold and its visible body together in the caller's history snapshot.
    pub fn load(
        &self,
        reader: &HistoryReader<'_>,
        objects: &ObjectStore,
        view: HistoryView<'_>,
        request: &NodeRequest,
        checks: &LiveCheckRuns,
    ) -> Result<NodePage> {
        let mut page = NodePage::default();
        let offset = match self {
            Self::Fold { exchange, choices } => {
                let id = exchange.parse().context("invalid saved exchange ID")?;
                let Some(selected) = reader.exchange(view.session_id, id)? else {
                    return Ok(page);
                };
                let row =
                    exchange_with_folds(reader, objects, view, &selected, choices, Some(checks))?;
                let summary = request.intent().0
                    && summary_heading(&request.node)
                    && row.entry.block.iter().any(|block| {
                        block.id.0.strip_suffix(":summary") == Some(request.node.as_str())
                    });
                page.fold = Some((Box::new(row), choices.clone()));
                summary.then_some(0)
            }
            Self::Text(text) => {
                page.text = Some(text.load_more(reader)?);
                None
            }
            Self::Summary(offset) => Some(*offset),
        };
        if let Some(offset) = offset {
            page.summary = Some(
                DocumentBodyPage::load(
                    reader,
                    objects,
                    view.session_id,
                    &BlockId(request.node.clone()),
                    offset,
                    PAGE_BYTES,
                )?
                .context("retained summary is outside the visible transcript")?,
            );
        }
        Ok(page)
    }
}

pub(super) fn summary_heading(node: &str) -> bool {
    node.starts_with("notice:")
        || node.starts_with("compaction:")
        || node.ends_with(":start")
        || node.ends_with(":origin")
        || node.ends_with(":prompt")
}

pub(super) fn saved_group(node: &str, exchange_id: &str) -> bool {
    node.strip_suffix(":agents") == Some(exchange_id)
        || node.strip_suffix(":questions") == Some(exchange_id)
        || node.ends_with(":results:checks")
        || node
            .strip_prefix(exchange_id)
            .is_some_and(|suffix| suffix.starts_with(":question-set:"))
        || (exchange_id.parse::<i64>().is_ok()
            && node
                .strip_prefix("notice:")
                .is_some_and(|id| !id.contains(':')))
        || node.ends_with(":request")
}
