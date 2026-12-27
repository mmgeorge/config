//! Capture, read and install saved history without duplicating live entries.
use crate::history::saved_timeline;
use super::*;
use crate::session::agents::Agent;
use forge_transcript::history::entry::HistoryView;
use std::sync::{Mutex, MutexGuard};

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
    pub(super) window: SavedWindow,
    pub(super) page: DocumentPage,
}

impl SavedWindow {
    /// Capture the history dimensions and revision before releasing the timeline lock.
    pub(super) fn capture(
        timeline: &SessionTimeline,
        width: &WidthProfile,
        viewport_rows: Option<usize>,
        before: Option<forge_exchange::timeline::order::DisplayOrder>,
    ) -> SavedWindow {
        SavedWindow {
            session_id: timeline.records.session_id.clone(),
            width: width.clone(),
            heading_display: timeline.heading_display,
            known_root: timeline.known_root_history,
            provisional_fork_lineage: timeline.provisional_fork_lineage.clone(),
            viewport_rows: viewport_rows.map(|rows| rows.max(3)),
            revision: timeline.history_revision,
            before,
        }
    }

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
            Some(before) => saved_timeline::window(&store, view, source, Some(before), self.viewport_rows)?,
            None => saved_timeline::viewport(&store, view, source, self.viewport_rows)?,
        };
        Ok(LoadedWindow { window: self, page })
    }

    fn source(&self) -> HistorySource<'_> {
        HistorySource::for_attachment(self.known_root, self.provisional_fork_lineage.as_ref())
    }
}

/// Read older history outside the lock and install it only at the same cursor.
pub(super) fn load_older<'a>(
    timeline_lock: &'a Mutex<SessionTimeline>,
    mut timeline: MutexGuard<'a, SessionTimeline>,
    document: &DocumentId,
) -> Result<MutexGuard<'a, SessionTimeline>> {
    let lifetime = Arc::clone(&timeline.document_lifetime);
    while let Some(window) = older_window(&timeline, document)? {
        let history = timeline
            .document(document)?
            .scoped_saved_history()
            .context("saved history is not open")?;
        let root = history.root.clone();
        drop(timeline);
        let loaded = {
            let reader = crate::history::ReadStore::current(&root)?;
            window.read(&reader)?
        };
        timeline = SessionTimeline::lock_document(timeline_lock, &lifetime)?;
        let Some(current) = older_window(&timeline, document)? else {
            break;
        };
        if current.before != loaded.window.before {
            break;
        }
        if current == loaded.window {
            install_older(&mut timeline, document, loaded.page)?;
            break;
        }
    }
    Ok(timeline)
}

fn older_window(timeline: &SessionTimeline, document: &DocumentId) -> Result<Option<SavedWindow>> {
    let open = timeline.document(document)?;
    Ok(open.scoped_saved_history().and_then(|history| {
        Some(SavedWindow::capture(timeline, open.width(), Some(history.page_rows), Some(history.before?)))
    }))
}

/// Read the loaded part of Main, including its open folds, without holding up live updates.
pub(super) fn reload_history<'a>(
    timeline_lock: &'a Mutex<SessionTimeline>,
    mut timeline: MutexGuard<'a, SessionTimeline>,
    display: Option<HeadingDisplay>,
) -> Result<(MutexGuard<'a, SessionTimeline>, DocumentPage)> {
    let lifetime = timeline.document_lifetime.clone();
    loop {
        let open = timeline.open.as_ref().context("transcript is not open")?;
        let history = open.history.as_ref().context("saved history is not open")?;
        let window =
            SavedWindow::capture(&timeline, open.width(), history.refresh_rows(), history.before);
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
            saved_timeline::refresh(
                &store,
                view,
                window.source(),
                window.before,
                window.viewport_rows,
                &expanded,
                &checks,
            )?
        };
        timeline = SessionTimeline::lock_document(timeline_lock, &lifetime)?;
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

/// Read a saved node outside the timeline lock and recheck the requested revision.
pub(super) fn update_node<'a>(
    timeline_lock: &'a Mutex<SessionTimeline>,
    mut timeline: MutexGuard<'a, SessionTimeline>,
    request: forge_transcript::nodes::NodeRequest,
) -> Result<()> {
    let page = loop {
        let open = timeline.document(&request.document)?;
        if !open.admit_node(&request)? {
            return Ok(());
        }
        let Some(source) = open.saved_node(&request) else {
            break Default::default();
        };
        let lifetime = timeline.document_lifetime.clone();
        let root = open
            .history
            .as_ref()
            .expect("saved node has a history")
            .root
            .clone();
        let checks = timeline.check_runs.clone();
        let window = SavedWindow::capture(&timeline, open.width(), None, None);
        drop(timeline);
        let result = saved_timeline::node(
            &*crate::history::ReadStore::current(&root)?,
            window.view(),
            &source,
            &request,
            &checks,
        );
        timeline = SessionTimeline::lock_document(timeline_lock, &lifetime)?;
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

/// Switch between the root and a child unless a newer selection overtakes the read.
pub(super) fn select_agent<'a>(
    timeline_lock: &'a Mutex<SessionTimeline>,
    mut timeline: MutexGuard<'a, SessionTimeline>,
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
        while timeline
            .records
            .live_child(&child.parent_id, &child.key)
            .is_none()
        {
            let lifetime = timeline.document_lifetime.clone();
            let revision = timeline.history_revision;
            let session_id = timeline.records.session_id.clone();
            let root = timeline
                .document(&document)?
                .history
                .as_ref()
                .context("saved history is not open")?
                .root
                .clone();
            drop(timeline);
            let agent = crate::history::ReadStore::current(&root)?
                .load_child(&session_id, &child.key, &child.parent_id)
                .and_then(|rows| Agent::from_saved(rows, &child.key, &child.parent_id));
            timeline = SessionTimeline::lock_document(timeline_lock, &lifetime)?;
            if !timeline.document(&document)?.selection_is_newer(sequence) {
                return Ok(());
            }
            if timeline
                .records
                .live_child(&child.parent_id, &child.key)
                .is_some()
            {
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
            let (current, mut page) = reload_history(timeline_lock, timeline, None)?;
            timeline = current;
            if !timeline.document(&document)?.selection_is_newer(sequence) {
                return Ok(());
            }
            exclude_live_exchanges(&timeline.records, &mut page);
            let recent = timeline.records.recent_response_exchanges();
            Transcript::document_mut(&mut timeline.open, &document)?
                .refresh_history(page, recent)?;
        }
    }
    show_agent(&mut timeline, &document, sequence, child, saved)
}

fn show_agent(
    timeline: &mut SessionTimeline,
    document: &DocumentId,
    sequence: u64,
    child: Option<SelectedChild>,
    saved: Option<Box<crate::session::agents::Agent>>,
) -> Result<()> {
    let open = Transcript::document_mut(&mut timeline.open, document)?;
    let previous_saved = std::mem::replace(&mut timeline.records.saved_child, saved);
    let previous = std::mem::replace(&mut open.selected_child, child);
    if let Err(failure) = reflow(
        open,
        &timeline.records,
        &timeline.todos,
        timeline.clock.now_ms(),
        timeline.heading_display,
    ) {
        open.selected_child = previous;
        timeline.records.saved_child = previous_saved;
        return Err(failure);
    }
    open.record_selection(sequence);
    Ok(())
}

fn install_older(timeline: &mut SessionTimeline, document: &DocumentId, mut page: DocumentPage) -> Result<()> {
    let open = Transcript::document_mut(&mut timeline.open, document)?;
    exclude_live_exchanges(&timeline.records, &mut page);
    // Recent answers may lie behind many notices or detached exchanges. As the older
    // window becomes visible, extend the expansion window using its actual saved answers.
    let recent = recent_response_window(open, &timeline.records);
    Ok(open.install_page(page, recent)?)
}

pub(super) fn refresh_saved_exchange(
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
    let saved = saved_timeline::exchange(
        &store,
        HistoryView {
            session_id,
            width,
            heading_display,
        },
        id,
        &expanded,
        Some(checks),
    )?;
    let Some(saved) = saved else {
        return Ok(open.remove_saved_entry(id)?);
    };
    open.install_saved_entry(saved, expanded)?;
    Ok(true)
}

pub(super) fn adopt_saved_exchange(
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
        let mut saved = folds.clone();
        let initial = format!("{}:initial", exchange.id);
        if folds.iter().any(|fold| {
            fold.0 == initial
                || exchange.turn.iter().any(|turn| {
                    fold.0
                        .strip_prefix(turn.id())
                        .is_some_and(|suffix| suffix.starts_with(":content:"))
                })
        }) {
            saved.insert(FoldId(format!("{}:exchange", exchange.id)));
        }
        for (source, call) in open.display.tools(&exchange.id) {
            if folds.contains(&FoldId(format!("{call}:tool")))
                && let Some(opening) = saved_timeline::tool_opening(&store, &exchange.session_id, source)?
            {
                let call = forge_transcript::identity::DisplayId::saved(opening);
                saved.insert(FoldId(format!("{call}:tool")));
            }
        }
        open.sections.keep_expansions(&saved);
        history.expanded.insert(exchange.id.clone(), saved);
    }
    refresh_saved_exchange(
        open,
        store,
        checks,
        &exchange.session_id,
        &exchange.id,
        heading_display,
    )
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
