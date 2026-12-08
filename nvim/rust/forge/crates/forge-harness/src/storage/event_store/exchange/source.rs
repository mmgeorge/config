use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{exchange::ExchangeNode, turn::TurnItem};

use super::super::admission::read_optional_id;
use super::ExchangeOwner;

struct Tail {
    kind: String,
    item_id: String,
    turn_id: Option<String>,
    details: Option<String>,
}

/// Verify the source predecessor against the last committed introduction of the exchange.
pub(in crate::storage::event_store) fn verify_tail(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    live: Option<&ExchangeNode>,
) -> Result<()> {
    let durable = tail(connection, owner)?;
    let Some(live) = live else {
        ensure!(
            durable.is_none(),
            "expected no durable source tail, found {:?}",
            durable.as_ref().map(|tail| tail.item_id.as_str()),
        );
        return Ok(());
    };
    let (kinds, expected): (&[&str], &str) = match live {
        ExchangeNode::TurnContent {
            item: TurnItem::Message { id },
            ..
        } => (&["message_opened", "commentary_opened"], id),
        ExchangeNode::TurnContent {
            item: TurnItem::Tool { id },
            ..
        } => (&["tool_opened"], id),
        ExchangeNode::AgentReference { agent } => (&["delegation"], &agent.child_exchange_id),
        ExchangeNode::ExchangeInput { prompt } => (
            &[
                "prompt_accepted",
                "steering_confirmed",
                "steering_unconfirmed",
                "steering_adopted",
            ],
            &prompt.id,
        ),
        ExchangeNode::ArtifactChange { change } => {
            (&["plan_lifecycle", "plan_amendment_submitted"], &change.id)
        }
        ExchangeNode::Compaction { id, .. } => (&["compaction_started", "compaction_finished"], id),
        ExchangeNode::InstructionRead { id, .. } => (&["instruction_read"], id),
        ExchangeNode::SkillRead { id, .. } => (&["skill_read"], id),
        ExchangeNode::ImplementationReport { id, .. } => (&["implementation_report_recorded"], id),
        other => {
            let kind = match other {
                ExchangeNode::TimelineEvent { .. } => "timeline event",
                ExchangeNode::VerificationResult { .. } => "verification result",
                ExchangeNode::QuestionPresented { .. } => "question presentation",
                ExchangeNode::QuestionWithdrawn { .. } => "question withdrawal",
                ExchangeNode::PlanEvent { .. } => "plan event",
                ExchangeNode::PlanCommentResolution { .. } => "plan comment resolution",
                _ => unreachable!("supported source kind"),
            };
            anyhow::bail!("cannot resolve the {kind} source tail {}", other.id());
        }
    };
    let durable =
        durable.with_context(|| format!("has no durable source tail for {}", live.id()))?;
    ensure!(
        kinds.contains(&durable.kind.as_str()) && durable.item_id == expected,
        "durable source tail is {} {}, expected {}",
        durable.kind,
        durable.item_id,
        live.id()
    );
    if let ExchangeNode::TurnContent { turn_id, .. } = live {
        ensure!(
            turn_presentation_id(connection, owner, &durable)? == *turn_id,
            "durable source tail belongs to a different turn than {}",
            live.id()
        );
    }
    Ok(())
}

/// Resolve the durable predecessor to the identity used by the live source list.
pub(in crate::storage::event_store) fn tail_node_id(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Option<String>> {
    let Some(tail) = tail(connection, owner)? else {
        return Ok(None);
    };
    let id = match tail.kind.as_str() {
        "message_opened" | "commentary_opened" | "tool_opened" => {
            let turn_id = turn_presentation_id(connection, owner, &tail)?;
            format!("{turn_id}:content:{}", tail.item_id)
        }
        "delegation" => {
            let opening: super::super::delegation::Opening<'_> = serde_json::from_str(
                tail.details
                    .as_deref()
                    .context("delegation tail has no details")?,
            )?;
            crate::agent::Delegation::reference_id(
                owner.exchange_id,
                opening.child_session_id,
                opening.operation_id,
            )
        }
        _ => tail.item_id,
    };
    Ok(Some(id))
}

fn turn_presentation_id(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    tail: &Tail,
) -> Result<String> {
    let turn = super::super::turn::TurnOwner {
        session_id: owner.session_id,
        exchange_id: owner.exchange_id,
        turn_id: tail
            .turn_id
            .as_deref()
            .context("native source tail has no turn")?,
    };
    super::super::turn::presentation_id(connection, turn)
}

fn tail(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<Option<Tail>> {
    Ok(connection.prepare_cached(&format!(
        "SELECT kind, CASE kind
             WHEN 'steering_confirmed' THEN json_extract(details, '$.prompt_id')
             WHEN 'steering_unconfirmed' THEN json_extract(details, '$.prompt_id')
             WHEN 'steering_adopted' THEN json_extract(details, '$.prompt_id')
             WHEN 'prompt_accepted' THEN json_extract(details, '$.prompt_id')
             WHEN 'plan_lifecycle' THEN exchange_id || ':artifact:' || json_extract(details, '$.model_revision')
             WHEN 'plan_amendment_submitted' THEN substr(stream_id, length('plan-amendment:') + 1)
             WHEN 'compaction_started' THEN exchange_id || ':compaction:' || json_extract(details, '$.thread_id') || ':' || json_extract(details, '$.id')
             WHEN 'compaction_finished' THEN exchange_id || ':compaction:' || json_extract(details, '$.thread_id') || ':' || json_extract(details, '$.id')
             WHEN 'tool_opened' THEN json_extract(details, '$.native_item_id')
             ELSE item_id END, turn_id, CASE WHEN kind = 'delegation' THEN details END
         FROM session_event AS source
         WHERE session_id = ?1 AND exchange_id = ?2
           AND (kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'delegation',
                         'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
                         'compaction_started', 'compaction_finished', 'instruction_read', 'skill_read',
                         'implementation_report_recorded')
                OR (kind IN ('prompt_accepted', 'plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
           AND (kind NOT IN ('prompt_accepted', 'steering_unconfirmed') OR NOT EXISTS (
               SELECT 1 FROM session_event AS confirmed WHERE confirmed.item_id = source.item_id
                 AND confirmed.kind = 'steering_confirmed'))
           AND (kind != 'prompt_accepted' OR NOT EXISTS (
               SELECT 1 FROM session_event AS finished WHERE finished.turn_id = source.turn_id
                 AND finished.kind = 'turn_finished'))
         ORDER BY {position} DESC, {relative} DESC, event_id DESC LIMIT 1",
        position = super::super::transcript::DISPLAY_POSITION,
        relative = super::super::transcript::DISPLAY_RELATIVE_POSITION,
    ))?.query_row(
        params![owner.session_id, owner.exchange_id],
        |row| Ok(Tail { kind: row.get(0)?, item_id: row.get(1)?, turn_id: read_optional_id(row, 2)?, details: row.get(3)? }),
    ).optional()?)
}
