//! Immutable display versions captured at a provider turn boundary.

use std::collections::HashMap;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Transaction, params};
use serde::{Deserialize, Serialize};

use crate::storage::objects::ObjectStore;

use super::{
    activity, admission,
    artifact::record::{ArtifactId, artifact_get, artifact_put, artifact_replace},
    notice::{self, RelativePosition},
    projection::display::{self, OpenExchangeSummary, SavedExchange, SavedResponse},
    transcript::SourcePosition,
};

/// Ordered display versions visible at the end of a settled source turn.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct TimelineManifest {
    pub(super) entries: Vec<TimelineVersion>,
}

/// Locate the immutable facts for a single root entry by its durable identity.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum TimelineVersion {
    Exchange {
        exchange_id: i64,
        artifact_id: ArtifactId,
    },
    Notice {
        notice_id: i64,
        artifact_id: ArtifactId,
    },
    Compaction {
        compaction_id: i64,
        artifact_id: ArtifactId,
    },
}

#[derive(Clone, Copy, Eq, Hash, PartialEq)]
enum EntryKey {
    Exchange(i64),
    Notice(i64),
    Compaction(i64),
}

impl TimelineVersion {
    fn address(&self) -> (EntryKey, ArtifactId) {
        match *self {
            Self::Exchange {
                exchange_id,
                artifact_id,
            } => (EntryKey::Exchange(exchange_id), artifact_id),
            Self::Notice {
                notice_id,
                artifact_id,
            } => (EntryKey::Notice(notice_id), artifact_id),
            Self::Compaction {
                compaction_id,
                artifact_id,
            } => (EntryKey::Compaction(compaction_id), artifact_id),
        }
    }
}

impl TimelineManifest {
    /// Visit the artifacts that retain each display version in timeline order.
    pub(super) fn version_artifacts(&self) -> impl Iterator<Item = ArtifactId> + '_ {
        self.entries.iter().map(|version| version.address().1)
    }
}

/// Seal the exact display boundary after the turn's terminal observations have committed.
pub(in crate::storage) fn capture_terminal_timeline(
    transaction: &Transaction<'_>,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: &str,
    turn_id: &str,
    finished_at_ms: i64,
) -> Result<()> {
    use crate::buffer::projection::{SettledHeadingMeasurements, ToolTally};

    let exchange_key = admission::row_id(exchange_id)?;
    let turn_id = admission::row_id(turn_id)?;
    let (existing, closed_at, opening_end): (Option<ArtifactId>, Option<i64>, Option<u64>) =
        transaction.query_row(
            "SELECT turn.timeline_snapshot_artifact_id, exchange.closed_at_ms,
                    CASE WHEN exchange.opening_stream_id IS NOT NULL THEN (
                        SELECT coalesce(max(byte_offset + length(bytes)), 0)
                        FROM content_chunk WHERE stream_id = exchange.opening_stream_id
                    ) END
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3",
            params![turn_id, exchange_key, session_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
    if existing.is_some() {
        return Ok(());
    }
    let partial = if closed_at.is_none() {
        let exchange = super::exchange::hydrate::load(transaction, exchange_id, None, true)?
            .context("settled turn has no owning exchange")?;
        super::tool::retain_host_diagnostics(transaction, &exchange)?;
        let response = super::message::retain_display(transaction, &exchange)?
            .map(|response| -> Result<SavedResponse> {
                Ok(SavedResponse {
                    stream_id: response.body.stream_id,
                    text_end_byte: response.body.end_byte.try_into()?,
                    at_ms: response.display_at_ms,
                    source_event_id: response.source_event_id,
                })
            })
            .transpose()?;
        notice::place_turn_results(
            transaction,
            exchange_key,
            response.as_ref().map(|response| response.source_event_id),
        )?;
        let mut usage = exchange.usage();
        usage.output = exchange.metrics.reported_output_tokens;
        let summary = OpenExchangeSummary {
            exchange_id: exchange_key,
            state: exchange.state(),
            opening_text_end_byte: opening_end,
            opening_access_label: super::exchange_summary::opening_access_label(
                transaction,
                session_id,
                exchange_key,
            )?,
            response,
            thinking_has_detail: super::exchange_summary::has_thought_detail(
                transaction,
                exchange_key,
            )?,
            measurements: SettledHeadingMeasurements {
                elapsed_ms: Some(exchange.elapsed(finished_at_ms)),
                tools: ToolTally::from(exchange.tool_counter),
                tool_duration_ms: exchange.tool_duration(finished_at_ms),
                usage,
                response_duration_ms: exchange.metrics.reported_response_ms,
                response_timing_complete: exchange.metrics.timing_complete,
            },
            checklist_id: super::checklist::record::latest_id(transaction, exchange_key)?,
        };
        display::capture_open_exchange(transaction, session_id, exchange_key, summary)?
            .map(|saved| (exchange_key, saved))
    } else {
        None
    };
    capture(transaction, objects, session_id, turn_id, partial)?;
    Ok(())
}

/// Capture the source session's inherited and local display roots and seal this turn.
fn capture(
    transaction: &Transaction<'_>,
    objects: &ObjectStore,
    session_id: &str,
    turn_id: i64,
    partial: Option<(i64, SavedExchange)>,
) -> Result<ArtifactId> {
    let previous = transaction
        .query_row(
            "SELECT turn.timeline_snapshot_artifact_id FROM turn
             JOIN exchange ON exchange.id = turn.exchange_id
             WHERE exchange.session_id = ?1 AND turn.id < ?2
               AND turn.timeline_snapshot_artifact_id IS NOT NULL
             ORDER BY turn.id DESC LIMIT 1",
            params![session_id, turn_id],
            |row| row.get(0),
        )
        .optional()?;
    let previous = previous
        .map(|id| read(transaction, objects, id))
        .transpose()?
        .map(|manifest| {
            manifest
                .entries
                .iter()
                .map(TimelineVersion::address)
                .collect::<HashMap<_, _>>()
        })
        .unwrap_or_default();
    let mut entries = inherited(transaction, objects, session_id)?
        .map(|manifest| manifest.entries)
        .unwrap_or_default();
    let mut local = Vec::new();
    let mut statement = transaction.prepare_cached(
        "SELECT exchange.id, opening_source_event_id FROM exchange
         JOIN exchange_summary ON exchange_summary.exchange_id = exchange.id
         WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL",
    )?;
    let mut rows = statement.query([session_id])?;
    while let Some(row) = rows.next()? {
        let exchange_id = row.get(0)?;
        let at = SourcePosition::at(row.get(1)?);
        let exchange = display::saved_exchange(transaction, session_id, exchange_id)?
            .context("closed exchange has no display version")?;
        let preceding = previous.get(&EntryKey::Exchange(exchange_id)).copied();
        let version = save_exchange(
            transaction,
            objects,
            session_id,
            exchange_id,
            preceding,
            exchange,
        )?;
        local.push((at, version));
    }
    if let Some((exchange_id, exchange)) = partial {
        let at = SourcePosition::at(exchange.opening_event_id());
        let preceding = previous.get(&EntryKey::Exchange(exchange_id)).copied();
        let version = save_exchange(
            transaction,
            objects,
            session_id,
            exchange_id,
            preceding,
            exchange,
        )?;
        local.push((at, version));
    }
    for notice in notice::current_for_session(transaction, session_id)? {
        let position = notice.position;
        let relative = match position.relative {
            RelativePosition::BeforeAnchor => 0,
            RelativePosition::AtAnchor => 1,
        };
        let at = SourcePosition::from_display_parts(
            position.source_event_id,
            relative,
            position.introduction_event_id,
        )?;
        let notice_id = notice.id;
        let artifact_id = save_version(
            transaction,
            objects,
            previous.get(&EntryKey::Notice(notice_id)).copied(),
            &notice,
        )?;
        local.push((
            at,
            TimelineVersion::Notice {
                notice_id,
                artifact_id,
            },
        ));
    }
    for compaction in activity::standalone_compactions(transaction, session_id)? {
        let compaction_id = compaction.id;
        let artifact_id = save_version(
            transaction,
            objects,
            previous.get(&EntryKey::Compaction(compaction_id)).copied(),
            &compaction,
        )?;
        local.push((
            compaction.position,
            TimelineVersion::Compaction {
                compaction_id,
                artifact_id,
            },
        ));
    }
    local.sort_by_key(|(at, _)| *at);
    entries.extend(local.into_iter().map(|(_, version)| version));
    seal(transaction, objects, turn_id, &TimelineManifest { entries })
}

fn save_exchange(
    transaction: &Transaction<'_>,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: i64,
    previous: Option<ArtifactId>,
    mut exchange: SavedExchange,
) -> Result<TimelineVersion> {
    let details = display::capture_details(transaction, session_id, exchange_id)?;
    let previous_details = if let Some(id) = previous {
        let artifact =
            artifact_get(transaction, id)?.context("prior exchange display version is missing")?;
        serde_json::from_slice::<SavedExchange>(&artifact.read(objects, None)?)?
            .details_artifact_id()
    } else {
        None
    };
    exchange.pin_details(save_version(
        transaction,
        objects,
        previous_details,
        &details,
    )?);
    let artifact_id = save_version(transaction, objects, previous, &exchange)?;
    Ok(TimelineVersion::Exchange {
        exchange_id,
        artifact_id,
    })
}

/// Save an immutable display version, sharing an earlier artifact when its facts match.
fn save_version(
    transaction: &Transaction<'_>,
    objects: &ObjectStore,
    previous: Option<ArtifactId>,
    facts: &impl Serialize,
) -> Result<ArtifactId> {
    let bytes = serde_json::to_vec(facts)?;
    Ok(artifact_replace(transaction, objects, previous, &bytes)?.id)
}

/// Publish the display versions with the transaction that settles the source turn.
///
/// A retry may republish the same manifest. A later display update cannot replace it.
pub(super) fn seal(
    transaction: &Transaction<'_>,
    objects: &ObjectStore,
    turn_id: i64,
    manifest: &TimelineManifest,
) -> Result<ArtifactId> {
    let existing: Option<ArtifactId> = transaction
        .query_row(
            "SELECT timeline_snapshot_artifact_id FROM turn
             WHERE id = ?1 AND state IN (2, 3, 4) AND finished_at_ms IS NOT NULL",
            [turn_id],
            |row| row.get(0),
        )
        .optional()?
        .with_context(|| format!("timeline snapshot requires a settled turn {turn_id}"))?;
    if let Some(id) = existing {
        ensure!(
            &read(transaction, objects, id)? == manifest,
            "turn {turn_id} already has a different timeline snapshot"
        );
        return Ok(id);
    }
    for id in manifest.version_artifacts() {
        ensure!(
            artifact_get(transaction, id)?.is_some(),
            "timeline version artifact {id} is missing"
        );
    }
    let artifact = artifact_put(transaction, objects, &serde_json::to_vec(manifest)?)?;
    transaction.execute(
        "UPDATE turn SET timeline_snapshot_artifact_id = ?1 WHERE id = ?2",
        params![artifact.id, turn_id],
    )?;
    Ok(artifact.id)
}

/// Load the timeline published for the exact turn selected by a fork.
pub(super) fn at_turn(
    connection: &Connection,
    objects: &ObjectStore,
    turn_id: i64,
) -> Result<Option<TimelineManifest>> {
    let id: Option<ArtifactId> = connection
        .query_row(
            "SELECT timeline_snapshot_artifact_id FROM turn WHERE id = ?1",
            [turn_id],
            |row| row.get(0),
        )
        .with_context(|| format!("timeline source turn {turn_id} is missing"))?;
    id.map(|id| read(connection, objects, id)).transpose()
}

/// Load a child's inherited display versions from its pinned source turn.
pub(super) fn inherited(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
) -> Result<Option<TimelineManifest>> {
    let source_turn: Option<i64> = connection
        .query_row(
            "SELECT source_turn_id FROM fork WHERE session_id = ?1",
            [session_id],
            |row| row.get(0),
        )
        .optional()?
        .flatten();
    let Some(turn_id) = source_turn else {
        return Ok(None);
    };
    at_turn(connection, objects, turn_id)
}

/// Read and verify a manifest reached by a turn or the retention walker.
pub(super) fn read(
    connection: &Connection,
    objects: &ObjectStore,
    id: ArtifactId,
) -> Result<TimelineManifest> {
    let artifact = artifact_get(connection, id)?
        .with_context(|| format!("timeline manifest artifact {id} is missing"))?;
    let bytes = artifact.read(objects, None)?;
    serde_json::from_slice(&bytes).with_context(|| format!("decode timeline manifest {id}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn capture_reuses_display_versions_and_forks_keep_the_pinned_row() -> Result<()> {
        use crate::exchange::ExchangeOutcome;
        use crate::storage::event_store::exchange_summary::record::CompletedExchangeSummary;

        let root = tempfile::tempdir()?;
        let objects = ObjectStore::open(root.path())?;
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise snapshot capture against a disposable schema"
        )]
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("schema_v108.sql"))?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                   deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_source_event_id, closed_at_ms)
             VALUES (1, 'source', 3, 1, 0, 1, 2);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 1, 'mock', 2, 1, 2), (2, 1, 'mock', 2, 3, 4),
                    (3, 1, 'mock', 2, 5, 6);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                   settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('child', '.', 'Fork', 5, 'source', 'mock', '{}', 0, 2, 2);
             INSERT INTO fork (session_id, state, source_turn_id) VALUES ('child', 0, 1);",
        )?;
        let mut summary = CompletedExchangeSummary::new(1, ExchangeOutcome::Complete);
        summary.write(&transaction)?;
        let first_id = capture(&transaction, &objects, "source", 1, None)?;
        let first = read(&transaction, &objects, first_id)?;
        assert_eq!(first.entries.len(), 1);
        let second_id = capture(&transaction, &objects, "source", 2, None)?;
        assert_eq!(read(&transaction, &objects, second_id)?, first);

        summary.tool_count = 1;
        summary.write(&transaction)?;
        let third_id = capture(&transaction, &objects, "source", 3, None)?;
        assert_ne!(read(&transaction, &objects, third_id)?, first);
        transaction.execute(
            "UPDATE exchange SET history_disposition = 1 WHERE id = 1",
            [],
        )?;
        transaction.commit()?;

        let reads = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let count = reads.clone();
        connection.authorizer(Some(move |ctx: rusqlite::hooks::AuthContext<'_>| {
            use rusqlite::hooks::{AuthAction, Authorization};
            if matches!(
                ctx.action,
                AuthAction::Read {
                    table_name: "session_event",
                    ..
                }
            ) {
                count.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
        assert_eq!(inherited(&connection, &objects, "child")?, Some(first));
        assert_eq!(reads.load(std::sync::atomic::Ordering::Relaxed), 0);
        Ok(())
    }

    #[test]
    fn sealed_turn_keeps_its_original_display_version() -> Result<()> {
        let root = tempfile::tempdir()?;
        let objects = ObjectStore::open(root.path())?;
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise snapshot writes against a disposable schema"
        )]
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("schema_v108.sql"))?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                   deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_source_event_id)
             VALUES (1, 'source', 1, 1, 0, 1);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 1, 'mock', 2, 1, 2), (2, 1, 'mock', 2, 3, 4);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                   settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('child', '.', 'Fork', 5, 'source', 'mock', '{}', 0, 2, 2);
             INSERT INTO fork (session_id, state, source_turn_id) VALUES ('child', 0, 1);",
        )?;
        let first = TimelineManifest {
            entries: vec![TimelineVersion::Exchange {
                exchange_id: 1,
                artifact_id: save_version(&transaction, &objects, None, &"first version")?,
            }],
        };
        let first_version = first.version_artifacts().next().unwrap();
        assert_eq!(
            save_version(
                &transaction,
                &objects,
                Some(first_version),
                &"first version"
            )?,
            first_version
        );
        let first_id = seal(&transaction, &objects, 1, &first)?;
        assert_eq!(seal(&transaction, &objects, 1, &first)?, first_id);
        let second = TimelineManifest {
            entries: vec![TimelineVersion::Exchange {
                exchange_id: 1,
                artifact_id: save_version(
                    &transaction,
                    &objects,
                    Some(first_version),
                    &"second version",
                )?,
            }],
        };
        assert!(seal(&transaction, &objects, 1, &second).is_err());
        seal(&transaction, &objects, 2, &second)?;
        transaction.commit()?;

        assert_eq!(
            inherited(&connection, &objects, "child")?.as_ref(),
            Some(&first)
        );
        assert_eq!(at_turn(&connection, &objects, 1)?, Some(first));
        assert_eq!(at_turn(&connection, &objects, 2)?, Some(second));
        Ok(())
    }
}
