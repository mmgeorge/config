use crate::error::Result;

use super::HistoryStore;
use std::collections::BTreeMap;

impl HistoryStore {
    /// Read the Git revisions pinned by the response writer for this display block.
    pub(crate) fn diff_revisions(
        &self,
        exchange: &str,
        block: &str,
    ) -> Result<BTreeMap<String, String>> {
        forge_history::message::diff_revisions(&self.connection, exchange, block)
            .map_err(Into::into)
    }
}
