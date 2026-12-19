//! Store provider observations as expandable diagnostics on the original exchange.
use crate::agent::{ObservedAgent, ObservedAgentAvailability, ObservedAgentState};
use crate::error::{Result, ensure};
use crate::provider::ScopeOwner;
use crate::turn::{MessageKind, TurnItem};
use forge_harness_storage::notice::{
    self, NoticeBody, NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice,
};
use forge_provider_api::agent::AgentOutcome;
use rusqlite::{TransactionBehavior, params};

impl super::SqliteStore {
    /// Load only picker metadata. Revalidate access when opening the transcript.
    pub(crate) fn observed_destinations(
        &self,
        session: &str,
    ) -> Result<Vec<crate::broker::ObservedTimeline>> {
        // Use the same prefix as the saved timeline. A source exchange can be
        // rolled back after the fork and still belong to the inherited history.
        let inherited = forge_harness_storage::fork_lineage::inherited_exchange_ids(
            &self.connection, session,
        )?;
        let mut statement = self.connection.prepare(
            "WITH visible AS (
                 SELECT n.id FROM notice n JOIN exchange e ON e.id = n.exchange_id
                 WHERE n.session_id = ?1 AND e.session_id = ?1
                   AND n.item_id GLOB 'native-agent:*'
                   AND e.history_disposition = 0 AND e.retracted_at_ms IS NULL
                 UNION ALL
                 SELECT n.id FROM json_each(?2) prefix
                 JOIN exchange e ON e.id = prefix.value
                 JOIN notice n ON n.exchange_id = e.id AND n.session_id = e.session_id
                 WHERE n.retired_at_ms IS NULL AND n.item_id GLOB 'native-agent:*'
             )
             SELECT n.item_id, n.exchange_id, n.display_at_ms,
                    coalesce(json_extract(n.detail_json, '$.description.nickname'),
                             json_extract(n.detail_json, '$.description.definition'),
                             json_extract(n.detail_json, '$.key.agent_id'), 'Agent'),
                    json_extract(n.detail_json, '$.state')
             FROM visible JOIN notice n ON visible.id = n.id
             WHERE n.retired_at_ms IS NULL AND n.item_id = n.body_stream_id
             ORDER BY n.display_at_ms, n.id",
        )?;
        let mut rows = statement.query(params![session, serde_json::to_string(&inherited)?])?;
        let mut destinations = Vec::new();
        while let Some(row) = rows.next()? {
            let state = serde_json::from_str::<ObservedAgentState>(&row.get::<_, String>(4)?);
            destinations.push(crate::broker::ObservedTimeline {
                id: row.get(0)?,
                parent_exchange: forge_harness_storage::identity::read_id(row, 1)?,
                created_at_ms: row.get(2)?,
                nickname: row.get(3)?,
                state: match state {
                    Ok(end @ ObservedAgentState::Finished(_)) =>
                        crate::buffer::projection::observed_state_label(end),
                    _ => "incomplete",
                },
            });
        }
        Ok(destinations)
    }

    /// Replace one scoped display snapshot without opening a child session or replaying events.
    pub(crate) fn save_observed_child(&mut self, agent: &ObservedAgent) -> Result<()> {
        let scope = agent.parent_scope();
        let owner = scope.owner();
        let session = owner.session_id().as_str();
        let exchange = forge_harness_storage::identity::row_id(scope.exchange_id.as_str())?;
        let key = agent.notice_key();
        let heading = forge_transcript::agent::observed_heading_text(
            agent.label(), agent.model_label().as_deref(), saved_state(agent),
        );
        let text = saved_detail(agent);
        #[derive(serde::Serialize)]
        struct Snapshot<'a> {
            #[serde(flatten)]
            agent: &'a ObservedAgent,
            summary: crate::agent::summary::ChildSummary,
        }
        let details = serde_json::to_string(&Snapshot {
            agent,
            summary: crate::agent::summary::ChildSummary::observed(agent),
        })?;
        let body = NoticeBody {
            stream_id: key.clone(),
            end_byte: u64::try_from(text.len())?,
        };
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| {
            let transaction = self.connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
            let changed = transaction.execute(
                "UPDATE notice SET heading = ?4, body_text = ?5, body_end_byte = ?6, detail_json = ?7
                 WHERE session_id = ?1 AND exchange_id = ?2 AND item_id = ?3
                   AND body_stream_id = ?3 AND retired_at_ms IS NULL",
                params![session, exchange, key, heading, text, body.end_byte, details],
            )?;
            if changed == 0 {
                notice::insert_row(&transaction, NoticeRowWrite {
                    owner: NoticeOwner::Exchange {
                        session_id: session,
                        exchange_id: exchange,
                        turn_id: None,
                    },
                    item_id: Some(&key),
                    detail_json: Some(&details),
                    display_at_ms: agent.created_at_ms(),
                    heading: &heading,
                    body: Some((&body, &text)),
                    kind: NoticeKind::Status(StatusNotice::TurnDiagnostic),
                })?;
            }
            ensure!(changed <= 1, "native observation matched multiple notices");
            transaction.commit()?;
            writer.publish_commit();
            Ok(())
        })?
    }
    /// Read one explicitly selected native transcript under the viewer's history boundary.
    pub(crate) fn observed_child(
        &self, viewer: &str, key: &str, exchange: &str,
    ) -> Result<ObservedAgent> {
        let exchange_id = forge_harness_storage::identity::row_id(exchange)?;
        let (id, owner, detail): (i64, String, String) = self.connection.query_row(
            "SELECT id, session_id, detail_json FROM notice
             WHERE exchange_id = ?1 AND item_id = ?2 AND body_stream_id = ?2
               AND retired_at_ms IS NULL",
            params![exchange_id, key],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        use forge_harness_storage::projection::{InheritedRow, inherited_row_exchange};
        ensure!(notice::current_for_session_by_id(&self.connection, viewer, id)?.is_some()
            || inherited_row_exchange(&self.connection, viewer, InheritedRow::Notice, id)? == Some(exchange_id),
            "native child is outside the selected history");
        let mut agent: ObservedAgent = serde_json::from_str(&detail)?;
        ensure!(agent.parent_scope().owner().session_id().as_str() == owner
            && agent.parent_scope().exchange_id.as_str() == exchange && agent.notice_key() == key,
            "saved native child crossed its original invocation");
        agent.retire();
        Ok(agent)
    }
}

/// Describe only observed outcomes. An offline snapshot never promises a running process.
fn saved_state(agent: &ObservedAgent) -> &'static str {
    match agent.state() {
        ObservedAgentState::Finished(AgentOutcome::Completed) => "completed",
        ObservedAgentState::Finished(AgentOutcome::Failed(_)) => "failed",
        ObservedAgentState::Finished(AgentOutcome::Interrupted) => "interrupted",
        ObservedAgentState::Finished(AgentOutcome::Closed) => "closed",
        ObservedAgentState::Active(_) | ObservedAgentState::NotObserved => {
            if agent.availability() == ObservedAgentAvailability::Unavailable {
                "observation unavailable"
            } else {
                "outcome unconfirmed"
            }
        }
    }
}

/// Keep the historical body readable through the existing lazy notice page reader.
fn saved_detail(agent: &ObservedAgent) -> String {
    let mut lines = Vec::new();
    if let Some(task) = &agent.description().task {
        lines.push(task.clone());
    }
    if let Some(parent) = agent.parent_agent_id() {
        lines.push(format!("Delegated by {parent}"));
    }
    if let ObservedAgentState::Finished(AgentOutcome::Failed(failure)) = agent.state() {
        lines.push(failure.to_string());
    }
    if agent.exchanges().is_empty() {
        lines.push("The provider supplied no child turn detail.".into());
    }
    for effect in agent.pending_file_changes().iter()
        .chain(agent.exchanges().iter().flat_map(|exchange| &exchange.host_file_changes))
    {
        lines.extend(effect.changes.files().iter().map(|file| format!("Edited {}", file.path)));
    }
    for exchange in agent.exchanges() {
        for turn in &exchange.turn {
            let mut heading = format!("Turn {}", exchange.ordinal);
            if let Some(model) = turn.resolved_model() {
                heading.push_str(" · ");
                heading.push_str(model.model_id.as_str());
            }
            lines.push(heading);
            for item in turn.items() {
                match item {
                    TurnItem::Message { id } => {
                        if let Some(message) = turn.messages().iter().find(|message| message.id() == id)
                            && matches!(message.kind(), MessageKind::Assistant | MessageKind::ReasoningSummary)
                            && !message.text().trim().is_empty()
                        {
                            lines.push(message.text().to_owned());
                        }
                    }
                    TurnItem::Tool { id } => {
                        if let Some(tool) = exchange.tools_for_turn(turn.id()).find(|tool| tool.id == *id) {
                            lines.push(format!("{} · {}", tool.title, tool.status));
                            lines.extend(tool.change.files().iter().map(|file| file.path.clone()));
                            if !tool.output.is_empty() {
                                lines.push(tool.output.to_string());
                            }
                        }
                    }
                }
            }
        }
    }
    lines.join("\n\n")
}
