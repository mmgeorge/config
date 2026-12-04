use anyhow::{Result, ensure};
use forge_provider_api::{ItemCompletion, ItemEvent, ProviderEvent, ToolItemEvent};
use rusqlite::{Connection, OptionalExtension, params};

use crate::exchange::CommittedObservedTool;
use crate::provider::TurnAddress;
use crate::turn::{ToolAddress, ToolCall, ToolExecution, ToolState, ToolTransitionPredecessor};

use super::super::{decode, encode};
use super::activity::Activity;
use super::exchange::{self, TurnOwner};
use super::{ObservedAgentContent, read_count};

/// Apply one owned native tool transition without reading an existing output stream.
pub(super) fn apply(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Item { item_id, event, .. } = event else {
        return Ok(None);
    };
    match event {
        ItemEvent::Tool {
            event:
                ToolItemEvent::ExecutionStarted
                | ToolItemEvent::Backgrounded
                | ToolItemEvent::DescriptorUpdated(_)
                | ToolItemEvent::TitleChanged(_)
                | ToolItemEvent::Input(_)
                | ToolItemEvent::Changes(_),
        }
        | ItemEvent::Completed(
            ItemCompletion::CommandExecution(_)
            | ItemCompletion::FileChange(_)
            | ItemCompletion::ToolCall(_),
        ) => {}
        _ => return Ok(None),
    }
    let prior: Option<(String, String, String, usize, String, bool)> = connection.query_row(
        "SELECT local_id,projection,execution,bytes,digest,timing_active FROM observed_item_record
          WHERE exchange_id=?1 AND item_id=?2 AND kind='tool'",
        params![owner.id, item_id.as_str()],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, read_count(row,3)?, row.get(4)?, row.get(5)?)),
    ).optional()?;
    let boundary = || {
        Some(ObservedAgentContent::Boundary {
            exchange_id: owner.id.clone(),
        })
    };
    let Some((local, projection, execution, prior_bytes, prior_digest, was_active)) = prior else {
        return Ok(if owner.running { None } else { boundary() });
    };
    let call = ToolAddress {
        turn: address.clone(),
        item_id: item_id.clone(),
    };
    let mut tool: ToolCall = decode(&projection)?;
    let mut evidence: ToolExecution = decode(&execution)?;
    ensure!(
        tool.id == local && local == item_id.as_str(),
        "observed tool changed its original item owner"
    );
    let predecessor = ToolTransitionPredecessor::capture(&tool, &evidence, event);
    if !evidence.record_existing(
        &mut tool,
        &call,
        event,
        owner.clock.instant(now_ms),
        owner.running,
    )? {
        return Ok(boundary());
    }
    let elapsed = owner.clock.elapsed(now_ms);
    let elapsed_ms = owner.elapsed_ms.max(elapsed);
    let active = tool.state() == ToolState::Running && tool.started_at_ms.is_some();
    let missing_start = tool.state() != ToolState::Running && tool.started_at_ms.is_none();
    let timing: String = connection.query_row(
        "SELECT activity FROM observed_exchange_record WHERE id=?1",
        [&owner.id],
        |row| row.get(0),
    )?;
    let mut activity: Activity = decode(&timing)?;
    activity.observe_tool(was_active, active, missing_start, elapsed)?;

    let changed = connection.execute(
        "UPDATE observed_item_record SET projection=?7,execution=?8,timing_active=?9
          WHERE exchange_id=?1 AND item_id=?2 AND kind='tool' AND local_id=?2
            AND projection=?3 AND execution=?4 AND digest=?5 AND timing_active=?6",
        params![
            owner.id,
            item_id.as_str(),
            projection,
            execution,
            prior_digest,
            was_active,
            encode(&tool.history_metadata())?,
            encode(&evidence)?,
            active
        ],
    )?;
    ensure!(
        changed == 1,
        "observed tool changed its durable predecessor"
    );
    let replace_output = matches!(event, ItemEvent::Completed(_))
        && evidence.has_output_snapshot()
        && (prior_bytes != tool.output.len() || prior_digest != tool.output.digest());
    if replace_output {
        exchange::replace_chunks(
            connection,
            &owner.id,
            item_id.as_str(),
            tool.output.as_ref(),
        )?;
        let changed = connection.execute(
            "UPDATE observed_item_record SET bytes=?4,characters=?5,digest=?6,hash_state=?7
              WHERE exchange_id=?1 AND item_id=?2 AND bytes=?3",
            params![
                owner.id,
                item_id.as_str(),
                i64::try_from(prior_bytes)?,
                i64::try_from(tool.output.len())?,
                i64::try_from(tool.output.characters())?,
                tool.output.digest(),
                tool.output.hash_state()
            ],
        )?;
        ensure!(
            changed == 1,
            "observed tool completion changed its durable stream predecessor"
        );
    }
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET activity=?4,elapsed_ms=?5
          WHERE id=?1 AND activity=?2 AND elapsed_ms=?3",
        params![
            owner.id,
            timing,
            i64::try_from(owner.elapsed_ms)?,
            encode(&activity)?,
            i64::try_from(elapsed_ms)?
        ],
    )?;
    ensure!(
        changed == 1,
        "observed tool changed the durable occupancy predecessor"
    );
    let visible = !matches!(
        event,
        ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded | ToolItemEvent::Input(_)
        }
    );
    let unrelated_diff = tool.kind != "file_change"
        && matches!(
            event,
            ItemEvent::Tool {
                event: ToolItemEvent::Changes(_)
            }
        );
    Ok(Some(ObservedAgentContent::ToolChange {
        exchange_id: owner.id.clone(),
        visible,
        unrelated_diff,
        record: Box::new(CommittedObservedTool {
            call,
            tool,
            execution: evidence,
            predecessor,
            prior_bytes,
            prior_digest,
            was_settled: !owner.running,
            replace_output,
            elapsed_ms,
            activity_elapsed_ms: elapsed,
        }),
    }))
}
