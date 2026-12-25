//! Capture, read and install saved history without duplicating live entries.
use super::*;
use crate::session::agents::Agent;
use std::sync::{Mutex, MutexGuard};
use crate::clock::{Clock as _, SystemClock};
use forge_transcript::history::entry::{HistoryView, fork_divider};

/// Committed rows captured before provider I/O, with independent child metadata.
pub(crate) struct ForkPrefix {
    width: WidthProfile,
    heading_display: HeadingDisplay,
    page: DocumentPage,
}

/// Parameters that affect a saved page. Live entries are merged only at installation.
#[derive(PartialEq)]
pub(crate) struct SavedWindow {
    session_id: String,
    width: WidthProfile,
    heading_display: HeadingDisplay,
    known_root: bool,
    provisional_fork_lineage: Option<forge_history::fork_lineage::ForkLineage>,
    viewport_rows: Option<usize>,
    revision: u64,
    before: Option<forge_exchange::timeline::order::DisplayOrder>,
}

pub(crate) struct LoadedWindow {
    window: SavedWindow,
    page: DocumentPage,
}

impl SavedWindow {
    fn view(&self) -> HistoryView<'_> {
        HistoryView {
            session_id: &self.session_id,
            width: &self.width,
            heading_display: self.heading_display,
        }
    }

    pub(crate) fn read(self, store: &HistoryStore) -> Result<LoadedWindow> {
        let view = self.view();
        let source = self.source();
        let page = match self.before {
            Some(before) => store.history_window(view, source, Some(before), self.viewport_rows)?,
            None => store.history_viewport(view, source, self.viewport_rows)?,
        };
        Ok(LoadedWindow { window: self, page })
    }

    fn source(&self) -> HistorySource<'_> {
        HistorySource::for_attachment(self.known_root, self.provisional_fork_lineage.as_ref())
    }
}

impl SessionTimeline {
    pub(crate) fn lock(timeline_lock: &Mutex<Self>) -> Result<MutexGuard<'_, Self>> {
        timeline_lock.lock().map_err(|_| crate::HarnessError::Poisoned("session timeline lock poisoned"))
    }

    /// Skip lineage lookup after startup validates that this conversation has no parent.
    pub(crate) fn mark_root_history(&mut self) {
        self.known_root_history = true;
    }

    /// A newly created session has no indexed predecessors.
    pub(crate) fn stage_empty_history(&mut self, root: std::path::PathBuf) {
        self.empty_history = Some(root);
    }

    /// Capture a complete collapsed prefix through an already validated exchange.
    ///
    /// Set `keep_inherited_prefix` only when the selected turn is this session's exact
    /// durable pin. A different inherited pin requires the lineage reader.
    pub(crate) fn capture_fork_prefix(
        &self,
        boundary_exchange_id: &str,
        keep_inherited_prefix: bool,
    ) -> Option<ForkPrefix> {
        let open = self.open.as_ref().filter(|open| open.failure().is_none())?;
        let page = open.fork_page(boundary_exchange_id, keep_inherited_prefix)?;
        Some(ForkPrefix {
            width: open.width().clone(),
            heading_display: self.heading_display,
            page,
        })
    }

    /// Stage a captured prefix and the child marker before its first document opens.
    pub(crate) fn stage_fork_prefix(
        &mut self,
        mut prefix: ForkPrefix,
        notice: Option<&ForkNotice>,
    ) -> Result<()> {
        if self.open.is_some() {
            return Ok(());
        }
        if let Some(notice) = notice {
            for entry in &mut prefix.page.entries {
                if let Some(order) = &mut entry.order {
                    order.1 = forge_exchange::timeline::order::DisplayKind::InheritedExchange;
                }
            }
            let marker = fork_divider(
                &self.records.session_id,
                notice,
                &prefix.width,
                !prefix.page.entries.is_empty(),
                SystemClock.now_ms(),
            )?;
            prefix.page.entries.push(marker);
        }
        self.fork_prefix = Some(prefix);
        Ok(())
    }

    pub(crate) fn stage_fork_lineage(&mut self, lineage: forge_history::fork_lineage::ForkLineage) {
        self.provisional_fork_lineage = Some(lineage);
    }

    pub(crate) fn commit_fork_lineage(&mut self) {
        self.provisional_fork_lineage = None;
    }

    /// Load saved rows outside the lock. Retain it through input reconciliation and installation.
    pub(crate) fn lock_for_open<'a>(
        timeline_lock: &'a Mutex<Self>,
        root: &std::path::Path,
        width: &WidthProfile,
        display: Option<HeadingDisplay>,
    ) -> Result<(MutexGuard<'a, Self>, Option<LoadedWindow>)> {
        let mut timeline = match display {
            Some(display) => Self::lock_for_display(timeline_lock, display, None)?,
            None => Self::lock(timeline_lock)?,
        };
        // A separate open can follow committed work since the initial attachment.
        timeline.empty_history = None;
        let mut loaded = None;
        while let Some(window) = timeline.history_to_load(width, None, loaded.as_ref()) {
            drop(timeline);
            loaded = Some({
                let reader = crate::history::ReadStore::current(root)?;
                window.read(&reader)?
            });
            timeline = Self::lock(timeline_lock)?;
        }
        Ok((timeline, loaded))
    }

    /// Prepend the next page if this view still needs the same cursor.
    pub(crate) fn lock_for_older<'a>(
        timeline_lock: &'a Mutex<Self>,
        document: &DocumentId,
    ) -> Result<MutexGuard<'a, Self>> {
        let mut timeline = Self::lock(timeline_lock)?;
        let lifetime = Arc::clone(&timeline.document_lifetime);
        timeline.flush_document()?;
        while let Some(window) = timeline.older_window(document)? {
            let history = timeline.document(document)?.scoped_saved_history()
                .context("saved history is not open")?;
            let root = history.root.clone();
            drop(timeline);
            let loaded = {
                let reader = crate::history::ReadStore::current(&root)?;
                window.read(&reader)?
            };
            timeline = Self::lock_document(timeline_lock, &lifetime)?;
            let Some(current) = timeline.older_window(document)? else { break };
            if current.before != loaded.window.before {
                break;
            }
            if current == loaded.window {
                timeline.install_older(document, loaded.page)?;
                break;
            }
        }
        Ok(timeline)
    }

    pub(super) fn lock_document<'a>(
        timeline_lock: &'a Mutex<Self>,
        lifetime: &Arc<tokio::sync::Mutex<()>>,
    ) -> Result<MutexGuard<'a, Self>> {
        let timeline = Self::lock(timeline_lock)?;
        ensure!(
            Arc::ptr_eq(lifetime, &timeline.document_lifetime) && timeline.open.is_some(),
            "transcript document lifetime changed"
        );
        Ok(timeline)
    }

    fn older_window(&self, document: &DocumentId) -> Result<Option<SavedWindow>> {
        let open = self.document(document)?;
        Ok(open.scoped_saved_history().and_then(|history| {
            Some(self.saved_window(open.width(), Some(history.page_rows), Some(history.before?)))
        }))
    }

    fn saved_window(
        &self,
        width: &WidthProfile,
        viewport_rows: Option<usize>,
        before: Option<forge_exchange::timeline::order::DisplayOrder>,
    ) -> SavedWindow {
        SavedWindow {
            session_id: self.records.session_id.clone(),
            width: width.clone(),
            heading_display: self.heading_display,
            known_root: self.known_root_history,
            provisional_fork_lineage: self.provisional_fork_lineage.clone(),
            viewport_rows: viewport_rows.map(|rows| rows.max(3)),
            revision: self.history_revision,
            before,
        }
    }

    /// Open the local collapsed transcript when the supplied store owns indexed history.
    #[cfg(test)]
    pub(crate) fn open_with_history(
        &mut self,
        store: &HistoryStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<OpenedTranscript> {
        // A separate document request can follow arbitrary committed work.
        self.empty_history = None;
        self.open_attachment_window(store, document, view, width, None)
    }

    /// Attach the newest bounded saved window, preserving its older-page cursor.
    #[cfg(test)]
    pub(crate) fn open_attachment_window(
        &mut self,
        store: &HistoryStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        viewport_rows: Option<usize>,
    ) -> Result<OpenedTranscript> {
        let prepared = self
            .history_to_load(&width, viewport_rows, None)
            .map(|capture| capture.read(store))
            .transpose()?;
        self.open_prepared_attachment(document, view, width, viewport_rows, prepared)
    }

    /// Capture a cold history read only when no cached or empty presentation can satisfy the attachment.
    pub(crate) fn history_to_load(
        &self,
        width: &WidthProfile,
        viewport_rows: Option<usize>,
        prepared: Option<&LoadedWindow>,
    ) -> Option<SavedWindow> {
        if self.open.is_some()
            || self.empty_history.is_some()
            || self.fork_prefix.as_ref().is_some_and(|prefix| {
                prefix.width == *width && prefix.heading_display == self.heading_display
            })
        {
            return None;
        }
        let window = self.saved_window(width, viewport_rows, None);
        prepared.is_none_or(|loaded| window != loaded.window).then_some(window)
    }

    pub(crate) fn open_prepared_attachment(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        viewport_rows: Option<usize>,
        prepared: Option<LoadedWindow>,
    ) -> Result<OpenedTranscript> {
        ensure!(
            self.history_to_load(&width, viewport_rows, prepared.as_ref())
                .is_none(),
            "saved history changed during attachment"
        );
        let page_rows = viewport_rows.map(|rows| rows.max(3));
        let indexed = if self.open.is_some() {
            None
        } else if let Some(prefix) = self.fork_prefix.take().filter(|prefix| {
            prefix.width == width && prefix.heading_display == self.heading_display
        }) {
            Some(prefix.page)
        } else if let Some(root) = self.empty_history.take() {
            Some(DocumentPage {
                entries: Vec::new(),
                history_root: root,
                before: None,
            })
        } else if let Some(prepared) = prepared {
            Some(prepared.page)
        } else {
            crate::error::bail!("saved history was not prepared")
        };
        self.open_transcript(document, view, width, indexed, page_rows.unwrap_or(0))
    }

    /// Apply display settings and refresh a read-only document in one saved read.
    pub(crate) fn lock_for_display<'a>(
        timeline_lock: &'a Mutex<Self>,
        enabled: HeadingDisplay,
        refresh: Option<&DocumentId>,
    ) -> Result<MutexGuard<'a, Self>> {
        let mut timeline = Self::lock(timeline_lock)?;
        if let Some(document) = refresh {
            timeline.document(document)?;
        }
        if timeline.heading_display == enabled && refresh.is_none() {
            return Ok(timeline);
        }
        if timeline.open.as_ref().and_then(Transcript::scoped_saved_history).is_some() {
            let (current, mut page) = Self::reload_history(timeline_lock, timeline, Some(enabled))?;
            timeline = current;
            if let Self { records, open: Some(open), .. } = &mut *timeline
                && open.selected_child.is_none()
            {
                exclude_live_exchanges(records, &mut page);
                open.refresh_history(page, records.recent_response_exchanges())?;
            }
        }
        if timeline.heading_display != enabled {
            let now_ms = timeline.clock.now_ms();
            let Self { records, todos, open, .. } = &mut *timeline;
            if let Some(open) = open {
                reflow(open, records, todos, now_ms, enabled)?;
            }
            timeline.heading_display = enabled;
        }
        Ok(timeline)
    }

    /// Read the loaded part of Main, including its open folds, without holding up live updates.
    fn reload_history<'a>(
        timeline_lock: &'a Mutex<Self>,
        mut timeline: MutexGuard<'a, Self>,
        display: Option<HeadingDisplay>,
    ) -> Result<(MutexGuard<'a, Self>, DocumentPage)> {
        let lifetime = timeline.document_lifetime.clone();
        loop {
            let open = timeline.open.as_ref().context("transcript is not open")?;
            let history = open.history.as_ref().context("saved history is not open")?;
            let window = timeline.saved_window(
                open.width(), history.refresh_rows(), history.before,
            );
            let root = history.root.clone();
            let expanded = history.expanded.clone();
            let checks = timeline.check_runs.clone();
            drop(timeline);
            let page = {
                let store = crate::history::ReadStore::current(&root)?;
                let mut view = window.view();
                if let Some(display) = display {
                    view.heading_display = display;
                }
                store.refresh_history(
                    view, window.source(), window.before, window.viewport_rows, &expanded, &checks,
                )?
            };
            timeline = Self::lock_document(timeline_lock, &lifetime)?;
            let open = timeline.open.as_ref().context("transcript is not open")?;
            let history = open.history.as_ref().context("saved history is not open")?;
            if timeline.history_revision == window.revision
                && open.width() == &window.width
                && history.before == window.before
                && (display.is_some() || window.heading_display == timeline.heading_display)
                && history.expanded == expanded
            {
                return Ok((timeline, page));
            }
        }
    }

    pub(super) fn update_node<'a>(
        timeline_lock: &'a Mutex<Self>,
        mut timeline: MutexGuard<'a, Self>,
        request: forge_transcript::nodes::NodeRequest,
    ) -> Result<()> {
        let page = loop {
            let open = timeline.document(&request.document)?;
            if !open.admit_node(&request)? {
                return Ok(());
            }
            let Some(source) = open.saved_node(&request) else { break Default::default() };
            let lifetime = timeline.document_lifetime.clone();
            let root = open.history.as_ref().expect("saved node has a history").root.clone();
            let checks = timeline.check_runs.clone();
            let window = timeline.saved_window(open.width(), None, None);
            drop(timeline);
            let result = crate::history::ReadStore::current(&root)?
                .saved_node(window.view(), &source, &request, &checks);
            timeline = Self::lock_document(timeline_lock, &lifetime)?;
            timeline.flush_document()?;
            let open = timeline.document(&request.document)?;
            if !open.admit_node(&request)? {
                return Ok(());
            }
            if window.revision == timeline.history_revision
                && window.heading_display == timeline.heading_display
                && &window.width == open.width()
                && open.saved_node(&request).as_ref() == Some(&source)
            {
                break result?;
            }
        };
        let now_ms = timeline.clock.now_ms();
        let open = Transcript::document_mut(&mut timeline.open, &request.document)?;
        Ok(open.apply_node(request, page, now_ms)?)
    }

    pub(super) fn select_agent<'a>(
        timeline_lock: &'a Mutex<Self>,
        mut timeline: MutexGuard<'a, Self>,
        document: DocumentId,
        sequence: u64,
        run_id: Option<String>,
        exchange_id: Option<String>,
    ) -> Result<()> {
        if !timeline.document(&document)?.selection_is_newer(sequence) {
            return Ok(());
        }
        let child = match (run_id, exchange_id) {
            (Some(key), Some(parent)) => Some(SelectedChild {
                parent_id: forge_provider_api::ExchangeId::from(parent),
                key: ChildHistoryKey(key),
            }),
            (Some(run), None) => {
                ensure!(!run.is_empty(), "invalid agent identity");
                crate::error::bail!("agent history is unavailable");
            }
            (None, Some(_)) => {
                crate::error::bail!("a saved child exchange requires an agent identity")
            }
            (None, None) => None,
        };
        let mut saved = None;
        if let Some(child) = &child {
            while timeline.records.live_child(&child.parent_id, &child.key).is_none() {
                let lifetime = timeline.document_lifetime.clone();
                let revision = timeline.history_revision;
                let session_id = timeline.records.session_id.clone();
                let root = timeline.document(&document)?.history.as_ref()
                    .context("saved history is not open")?.root.clone();
                drop(timeline);
                let agent = crate::history::ReadStore::current(&root)?
                    .load_child(&session_id, &child.key, &child.parent_id)
                    .and_then(|rows| Agent::from_saved(rows, &child.key, &child.parent_id));
                timeline = Self::lock_document(timeline_lock, &lifetime)?;
                if !timeline.document(&document)?.selection_is_newer(sequence) {
                    return Ok(());
                }
                if timeline.records.live_child(&child.parent_id, &child.key).is_some() {
                    break;
                }
                if revision == timeline.history_revision {
                    saved = Some(Box::new(agent?));
                    break;
                }
            }
        } else {
            let open = timeline.document(&document)?;
            if open.selected_child.is_some() && open.history.is_some() {
                let (current, mut page) = Self::reload_history(timeline_lock, timeline, None)?;
                timeline = current;
                if !timeline.document(&document)?.selection_is_newer(sequence) {
                    return Ok(());
                }
                exclude_live_exchanges(&timeline.records, &mut page);
                let recent = timeline.records.recent_response_exchanges();
                Transcript::document_mut(&mut timeline.open, &document)?.refresh_history(page, recent)?;
            }
        }
        timeline.show_agent(&document, sequence, child, saved)
    }

    fn show_agent(
        &mut self,
        document: &DocumentId,
        sequence: u64,
        child: Option<SelectedChild>,
        saved: Option<Box<crate::session::agents::Agent>>,
    ) -> Result<()> {
        let open = Transcript::document_mut(&mut self.open, document)?;
        let previous_saved = std::mem::replace(&mut self.records.saved_child, saved);
        let previous = std::mem::replace(&mut open.selected_child, child);
        if let Err(failure) = reflow(
            open, &self.records, &self.todos, self.clock.now_ms(), self.heading_display,
        ) {
            open.selected_child = previous;
            self.records.saved_child = previous_saved;
            return Err(failure);
        }
        open.record_selection(sequence);
        Ok(())
    }

    fn install_older(&mut self, document: &DocumentId, mut page: DocumentPage) -> Result<()> {
        let open = Transcript::document_mut(&mut self.open, document)?;
        exclude_live_exchanges(&self.records, &mut page);
        // Recent answers may lie behind many notices or detached exchanges. As the older
        // window becomes visible, extend the expansion window using its actual saved answers.
        let recent = recent_response_window(open, &self.records);
        Ok(open.install_page(page, recent)?)
    }
}

pub(super) fn refresh_indexed_exchange(
    open: &mut Transcript,
    store: &HistoryStore,
    checks: &crate::session::checks::LiveCheckRuns,
    session_id: &str,
    id: &str,
    heading_display: HeadingDisplay,
) -> Result<bool> {
    let Some(history) = open.history.as_ref() else {
        return Ok(false);
    };
    let width = open.width();
    let expanded = history
        .expanded
        .get(id)
        .cloned()
        .unwrap_or_else(|| open.sections.expanded_folds(id));
    let indexed = if expanded.is_empty() {
        store.indexed_transcript_summary_with_usage(session_id, id, width, heading_display)?
    } else {
        store.indexed_transcript_expansion_with_checks(
            session_id,
            id,
            width,
            &expanded,
            heading_display,
            Some(checks),
        )?
    };
    let Some(indexed) = indexed else {
        return Ok(open.remove_indexed_entry(id)?);
    };
    open.install_saved_entry(indexed, expanded)?;
    Ok(true)
}

pub(super) fn adopt_indexed_exchange(
    open: &mut Transcript,
    store: &HistoryStore,
    checks: &crate::session::checks::LiveCheckRuns,
    exchange: &Exchange,
    heading_display: HeadingDisplay,
) -> Result<bool> {
    let Some(history) = open.history.as_mut() else {
        return Ok(false);
    };
    let folds = open.sections.expanded_folds(&exchange.id);
    if !folds.is_empty() {
        let mut indexed = folds.clone();
        let initial = format!("{}:initial", exchange.id);
        if folds.iter().any(|fold| {
            fold.0 == initial
                || exchange.turn.iter().any(|turn| {
                    fold.0
                        .strip_prefix(turn.id())
                        .is_some_and(|suffix| suffix.starts_with(":content:"))
                })
        }) {
            indexed.insert(FoldId(format!("{}:exchange", exchange.id)));
        }
        for (source, call) in open.display.tools(&exchange.id) {
            if folds.contains(&FoldId(format!("{call}:tool")))
                && let Some(opening) =
                    store.indexed_tool_opening(&exchange.session_id, source)?
            {
                let call = forge_transcript::identity::DisplayId::indexed(opening);
                indexed.insert(FoldId(format!("{call}:tool")));
            }
        }
        open.sections.keep_expansions(&indexed);
        history.expanded.insert(exchange.id.clone(), indexed);
    }
    refresh_indexed_exchange(open, store, checks, &exchange.session_id, &exchange.id, heading_display)
}

pub(super) fn recent_response_window(open: &Transcript, timeline: &Records) -> Vec<String> {
    if let Some(child) = &open.selected_child {
        let Some(agent) = timeline.selected_child(child) else {
            return Vec::new();
        };
        let Some(latest) = agent.exchanges().last() else {
            return Vec::new();
        };
        return std::iter::once(latest.id.clone())
            .chain(
                agent
                    .exchanges()
                    .iter()
                    .rev()
                    .skip(1)
                    .filter(|exchange| exchange.has_final_assistant())
                    .take(2)
                    .map(|exchange| exchange.id.clone()),
            )
            .collect();
    }
    open.recent_response_window(timeline.recent_response_exchanges())
}

pub(super) fn exclude_live_exchanges(timeline: &Records, page: &mut DocumentPage) {
    page.entries.retain(|entry| {
        !entry.entry.block.iter().any(|block| {
            block
                .metadata
                .transcript_exchange
                .as_deref()
                .is_some_and(|exchange| timeline.exchange(exchange).is_some())
        })
    });
}
