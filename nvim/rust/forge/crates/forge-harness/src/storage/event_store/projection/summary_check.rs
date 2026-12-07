use std::{collections::HashMap, path::Path};

use anyhow::{Context, Result};
use forge_buffer::{identity::BlockId, node::NodeKind, width::WidthProfile};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};

use super::{
    super::{
        HISTORY_SCHEMA,
        check::{self, CheckOwner},
        exchange::ExchangeOwner,
    },
    summary::deferred_block,
};
use crate::{
    buffer::{
        identity::DisplayRegistry,
        projection::{self, CheckRunFacts, ProjectedEntry, ProjectionSource},
        transcript::TranscriptRenderer,
    },
    checks::CheckState,
    storage::objects::ObjectStore,
};

/// Retain a Checks heading and the exact runs it can open.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct SettledChecks {
    heading: String,
    admission_event_id: i64,
    run_ids: Vec<String>,
    has_details: bool,
}

impl SettledChecks {
    /// Capture visible checks admitted in this section without reading any result body.
    pub(super) fn capture(
        connection: &Connection,
        owner: ExchangeOwner<'_>,
        after_event_id: i64,
        before_event_id: Option<i64>,
    ) -> Result<Option<Self>> {
        let mut statement = connection.prepare_cached(
            "SELECT admitted.item_id, finished.occurred_at_ms,
                    json_extract(finished.details, '$.outcome'), result.details,
                    COALESCE(progress.details, invocation.details), admitted.event_id
             FROM session_event AS admitted
             JOIN session_event AS finished ON finished.item_id = admitted.item_id
                AND finished.session_id = admitted.session_id AND finished.exchange_id = admitted.exchange_id
                AND finished.kind = 'check_finished'
                AND finished.kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')
             LEFT JOIN artifact_reference AS result ON result.owner_kind = 'check'
                AND result.owner_id = admitted.item_id AND result.role = 'result' AND result.ordinal = 0
             LEFT JOIN artifact_reference AS invocation ON invocation.owner_kind = 'check'
                AND invocation.owner_id = admitted.item_id AND invocation.role = 'invocation' AND invocation.ordinal = 0
             LEFT JOIN artifact_reference AS progress ON progress.owner_kind = 'check'
                AND progress.owner_id = admitted.item_id AND progress.role = 'progress' AND progress.ordinal = 0
             WHERE admitted.session_id = ?1 AND admitted.exchange_id = ?2 AND admitted.kind = 'check_admitted'
               AND admitted.event_id > ?3 AND admitted.event_id < ?4",
        )?;
        let mut rows = statement.query(params![
            owner.session_id,
            owner.exchange_id,
            after_event_id,
            before_event_id.unwrap_or(i64::MAX),
        ])?;
        let mut runs = Vec::new();
        while let Some(row) = rows.next()? {
            let id: String = row.get(0)?;
            let result: Option<String> = row.get(3)?;
            let recovered = result.is_none() && row.get::<_, String>(2)? == "interrupted";
            let Some(json) = (if recovered { row.get(4)? } else { result }) else {
                continue;
            };
            let mut facts: CheckRunFacts = crate::codec::from_str(&json)
                .with_context(|| format!("decode collapsed check facts for {id}"))?;
            if recovered {
                facts.interrupt(row.get(1)?);
            }
            runs.push((id, row.get::<_, i64>(5)?, facts));
        }
        runs.sort_by(|(left_id, _, left), (right_id, _, right)| {
            left.started_at_ms
                .cmp(&right.started_at_ms)
                .then_with(|| left_id.cmp(right_id))
        });
        let Some(admission_event_id) = runs.iter().map(|(_, event_id, _)| *event_id).min() else {
            return Ok(None);
        };
        let (run_ids, facts): (Vec<_>, Vec<_>) =
            runs.into_iter().map(|(id, _, facts)| (id, facts)).unzip();
        Ok(
            CheckRunFacts::group(&facts).map(|(heading, has_details)| Self {
                heading,
                admission_event_id,
                run_ids,
                has_details,
            }),
        )
    }

    /// Check whether a run already has a result under this Checks heading.
    pub(super) fn contains_run(&self, run_id: &str) -> bool {
        self.run_ids.iter().any(|id| id == run_id)
    }

    /// Render the Checks heading or expand its exact result records with the live renderer.
    pub(super) fn render(
        &self,
        expansion: Option<(&Connection, &Path)>,
        owner: ExchangeOwner<'_>,
        width: &WidthProfile,
        section_id: &str,
    ) -> Result<ProjectedEntry> {
        let identity = format!("{section_id}:results");
        if self.has_details
            && let Some((connection, history_root)) = expansion
        {
            let objects = ObjectStore::open_version(history_root, HISTORY_SCHEMA.version)?;
            let runs = self
                .run_ids
                .iter()
                .map(|id| {
                    let run = check::retained_run(
                        connection,
                        &objects,
                        CheckOwner {
                            exchange: owner,
                            check_id: id,
                        },
                    )?;
                    anyhow::ensure!(
                        run.state != CheckState::Running,
                        "saved check group owns a running attempt"
                    );
                    Ok(run)
                })
                .collect::<Result<Vec<_>>>()?;
            return projection::project(
                ProjectionSource::RetainedCheckGroup {
                    exchange_id: section_id,
                    identity: &identity,
                    runs: &runs,
                },
                width,
                0,
                false,
                &HashMap::new(),
                &HashMap::new(),
                &mut DisplayRegistry::for_history(self.admission_event_id),
            );
        }

        let id = BlockId(format!("{identity}:checks"));
        let mut heading = TranscriptRenderer::new(width)?.literal(id.clone(), &self.heading, 0)?;
        heading.metadata.transcript_exchange = Some(section_id.to_owned());
        let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
        if self.has_details {
            entry.entry.block.push(deferred_block(&id, section_id));
            ProjectedEntry::retained_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
        }
        Ok(entry)
    }
}
