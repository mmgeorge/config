//! Index committed questions and update the cache after history transactions commit.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::{Arc, Mutex};

use forge_exchange::question::{
    QuestionCounts, QuestionId, QuestionRecord, QuestionResolution, QuestionSnapshot,
    TASK_QUESTION_RETIRED_REASON,
};
use forge_history::question::{self, interaction};
use forge_plan::PlanElicitation;
use rusqlite::Connection;

use crate::error::{Context, Result, ensure};

use super::{HistoryStore, session_cache::SessionCacheRegistry};

/// Cached plan decisions keyed by interaction exchange id.
pub(crate) type InteractionQuestions = BTreeMap<i64, PlanElicitation>;

impl HistoryStore {
    /// Load committed questions and stopped sources under the caller's writer lease.
    pub(crate) fn open_questions(
        &self,
        session_id: &str,
        fresh: bool,
        revision: Option<u64>,
    ) -> Result<(Arc<QuestionCache>, BTreeSet<String>)> {
        let connection = &self.connection;
        let snapshot = match revision {
            Some(0) => QuestionSnapshot::default(),
            Some(revision) => QuestionSnapshot {
                revision,
                questions: question::records(connection, session_id, None)?,
            },
            None => question::snapshot(connection, session_id)?,
        };
        let mut cancelled_exchanges = BTreeSet::new();
        if !snapshot.questions.is_empty() {
            cancelled_exchanges = question::stopped_sources(connection, session_id)?;
        }
        if let Some(cache) = self.session_caches.question_cache(session_id)? {
            cache.refresh_on_open(connection, session_id, snapshot)?;
            return Ok((cache, cancelled_exchanges));
        }
        let cache =
            QuestionCache::open(connection, &self.session_caches, session_id, fresh, snapshot)?;
        Ok((cache, cancelled_exchanges))
    }
}

/// Index question positions by id and source exchange.
pub(crate) struct QuestionIndex {
    /// Committed revision and questions in creation order.
    pub(crate) snapshot: Arc<QuestionSnapshot>,
    /// Question positions by source exchange.
    pub(crate) by_exchange: HashMap<String, Vec<usize>>,
    /// Question positions by id.
    pub(crate) by_id: HashMap<QuestionId, usize>,
}

impl QuestionIndex {
    /// Index the given committed question snapshot.
    fn new(snapshot: QuestionSnapshot) -> Self {
        let mut index = Self {
            snapshot: Arc::new(snapshot),
            by_exchange: HashMap::new(),
            by_id: HashMap::new(),
        };
        index.index_from(0);
        index
    }

    /// Append committed questions without copying or re-indexing earlier exchanges.
    pub(crate) fn append(&mut self, revision: u64, questions: Vec<QuestionRecord>) {
        let snapshot = Arc::make_mut(&mut self.snapshot);
        let start = snapshot.questions.len();
        snapshot.revision = revision;
        snapshot.questions.extend(questions);
        self.index_from(start);
    }

    /// Apply a committed cancellation without rebuilding the indexes or unrelated question rows.
    pub(crate) fn retire_questions(&mut self, revision: u64, retired: &[QuestionRecord]) {
        let snapshot = Arc::make_mut(&mut self.snapshot);
        snapshot.revision = revision;
        for question in retired {
            let position = self.by_id[&question.id];
            snapshot.questions[position].resolution = question.resolution.clone();
        }
    }

    fn index_from(&mut self, start: usize) {
        for (index, question) in self.snapshot.questions.iter().enumerate().skip(start) {
            self.by_exchange
                .entry(question.exchange_id.clone())
                .or_default()
                .push(index);
            self.by_id.insert(question.id.clone(), index);
        }
    }

    /// Read one exchange's questions in creation order.
    pub(crate) fn exchange(&self, id: &str) -> impl Iterator<Item = &QuestionRecord> + Clone {
        self.by_exchange
            .get(id)
            .into_iter()
            .flatten()
            .map(move |&index| &self.snapshot.questions[index])
    }
}

/// Index of committed questions and interaction decisions shared with the history writer.
pub(crate) struct QuestionCache {
    /// Committed question snapshot and position indexes.
    pub(crate) committed: Mutex<QuestionIndex>,
    /// Committed plan decisions by interaction exchange.
    pub(crate) interactions: Mutex<InteractionQuestions>,
    /// Published question revision.
    pub(crate) changed: tokio::sync::watch::Sender<u64>,
    detached_sources: BTreeSet<String>,
}

impl QuestionCache {
    fn open(
        connection: &Connection,
        registry: &SessionCacheRegistry,
        session_id: &str,
        fresh: bool,
        mut snapshot: QuestionSnapshot,
    ) -> Result<Arc<Self>> {
        let mut detached_sources = BTreeSet::new();
        if snapshot.questions.iter().any(QuestionRecord::pending) {
            detached_sources = question::detached_sources(connection, session_id)?;
        }
        exclude_detached_questions(&mut snapshot, &detached_sources);
        let mut interactions = BTreeMap::new();
        if !fresh {
            interactions = interaction::load(connection, session_id, &interactions)?;
        }
        let cache = Arc::new(Self {
            changed: tokio::sync::watch::channel(snapshot.revision).0,
            committed: Mutex::new(QuestionIndex::new(snapshot)),
            interactions: Mutex::new(interactions),
            detached_sources,
        });
        registry.register_questions(session_id, &cache)?;
        Ok(cache)
    }

    fn refresh_on_open(
        &self,
        connection: &Connection,
        session_id: &str,
        mut snapshot: QuestionSnapshot,
    ) -> Result<()> {
        exclude_detached_questions(&mut snapshot, &self.detached_sources);
        let mut current = self
            .interactions
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *current = interaction::load(connection, session_id, &current)?;
        drop(current);
        *self
            .committed
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = QuestionIndex::new(snapshot);
        Ok(())
    }
}

/// Read workflow counts while the caller holds the history writer's close transaction.
pub(crate) fn workflow_summary_counts(
    session_caches: &SessionCacheRegistry,
    session: &str,
    exchange: &str,
) -> Result<Option<QuestionCounts>> {
    let Some(cache) = session_caches.question_cache(session)? else {
        return Ok(None);
    };
    let committed = cache
        .committed
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let mut counts = QuestionCounts::default();
    for question in committed.exchange(exchange) {
        match question.resolution {
            QuestionResolution::Pending => counts.pending += 1,
            QuestionResolution::Answered { .. } => counts.answered += 1,
            QuestionResolution::Dismissed
            | QuestionResolution::Withdrawn { .. }
            | QuestionResolution::Retired { .. } => counts.withdrawn += 1,
        };
    }
    Ok(Some(counts))
}

/// Resolve a prepared answer against this session's committed questions.
pub(crate) fn answer_opening_source(
    session_caches: &SessionCacheRegistry,
    session: &str,
    question_id: &QuestionId,
    message_id: &str,
) -> Result<String> {
    let cache = session_caches
        .question_cache(session)?
        .context("answer opening requires a live session")?;
    let questions = cache
        .committed
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let question = questions
        .by_id
        .get(question_id)
        .map(|&index| &questions.snapshot.questions[index])
        .context("answer opening does not belong to this session")?;
    ensure!(
        matches!(&question.resolution, QuestionResolution::Answered { message_id: current, .. } if current == message_id),
        "answer opening no longer contains the current answer"
    );
    Ok(question.exchange_id.clone())
}

/// Carry the question changes read inside an explicit mutation until it commits.
pub(crate) struct PreparedQuestionSnapshot {
    cache: Arc<QuestionCache>,
    committed: QuestionIndex,
    interactions: Option<InteractionQuestions>,
}

impl PreparedQuestionSnapshot {
    /// Install the prepared questions after the surrounding transaction commits.
    pub(crate) fn publish(self) {
        let revision = self.committed.snapshot.revision;
        *self
            .cache
            .committed
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = self.committed;
        if let Some(interactions) = self.interactions {
            *self
                .cache
                .interactions
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = interactions;
        }
        self.cache.changed.send_replace(revision);
    }
}

/// Load updated questions inside the transaction that changes them.
pub(crate) fn prepare_snapshot_refresh(
    session_caches: &SessionCacheRegistry,
    session: &str,
    connection: &Connection,
) -> Result<Option<PreparedQuestionSnapshot>> {
    session_caches
        .question_cache(session)?
        .map(|cache| {
            let mut snapshot = question::snapshot(connection, session)?;
            exclude_detached_questions(&mut snapshot, &cache.detached_sources);
            let current = cache
                .interactions
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let interactions = interaction::load(connection, session, &current)?;
            drop(current);
            Ok(PreparedQuestionSnapshot {
                cache,
                committed: QuestionIndex::new(snapshot),
                interactions: Some(interactions),
            })
        })
        .transpose()
}

/// Stage changes to the question snapshot that match the committed task retirement rows.
pub(crate) fn prepare_task_retirement_snapshot(
    session_caches: &SessionCacheRegistry,
    session: &str,
    task_id: &str,
    exchanges: &BTreeSet<String>,
) -> Result<Option<PreparedQuestionSnapshot>> {
    let Some(cache) = session_caches.question_cache(session)? else {
        return Ok(None);
    };
    let committed = cache
        .committed
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let retired: Vec<_> = exchanges
        .iter()
        .filter_map(|id| committed.by_exchange.get(id))
        .flatten()
        .copied()
        .filter(|&index| {
            let question = &committed.snapshot.questions[index];
            question.pending() && question.task_id.as_deref() == Some(task_id)
        })
        .collect();
    if retired.is_empty() {
        return Ok(None);
    }
    let mut snapshot = (*committed.snapshot).clone();
    drop(committed);
    snapshot.revision = snapshot
        .revision
        .checked_add(1)
        .context("question snapshot revision exhausted")?;
    for index in retired {
        snapshot.questions[index].resolution = QuestionResolution::Retired {
            reason: TASK_QUESTION_RETIRED_REASON.to_owned(),
        };
    }
    Ok(Some(PreparedQuestionSnapshot {
        cache,
        committed: QuestionIndex::new(snapshot),
        interactions: None,
    }))
}

/// Carry interaction decision changes to the writer's commit boundary.
pub(crate) struct PreparedInteractionQuestions {
    cache: Arc<QuestionCache>,
    updates: Vec<(i64, Option<PlanElicitation>)>,
}

impl PreparedInteractionQuestions {
    /// Install the committed interaction decisions.
    pub(crate) fn publish(self) {
        let mut interactions = self
            .cache
            .interactions
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        for (id, elicitation) in self.updates {
            if let Some(elicitation) = elicitation {
                interactions.insert(id, elicitation);
            } else {
                interactions.remove(&id);
            }
        }
    }
}

/// Prepare the exact interaction decision sets changed by a transaction.
pub(crate) fn prepare_interaction_questions<'id>(
    session_caches: &SessionCacheRegistry,
    session: &str,
    updates: impl IntoIterator<Item = (&'id str, Option<PlanElicitation>)>,
) -> Result<Option<PreparedInteractionQuestions>> {
    session_caches.question_cache(session)?
        .map(|cache| {
            let updates = updates
                .into_iter()
                .map(|(id, elicitation)| Ok((id.parse()?, elicitation)))
                .collect::<Result<_>>()?;
            Ok(PreparedInteractionQuestions { cache, updates })
        })
        .transpose()
}

/// Drop pending questions whose source exchanges are detached.
fn exclude_detached_questions(snapshot: &mut QuestionSnapshot, detached: &BTreeSet<String>) {
    snapshot
        .questions
        .retain(|question| !question.pending() || !detached.contains(&question.exchange_id));
}
