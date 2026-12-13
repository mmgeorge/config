//! Store the original prompt and its accepted invocation without a preflight read.
use crate::{identity::row_id, turn::TurnOwner};
use crate::{Result};
use crate::ensure;
use forge_exchange::input::PromptId;
use rusqlite::{Connection, params};
pub fn retain_row(
    connection: &Connection,
    owner: TurnOwner<'_>,
    prompt: PromptId,
    input_id: &str,
    submission_id: Option<&str>,
    consumption_observed: bool,
    display_at_ms: i64,
) -> Result<()> {
    let changed = connection.execute(
        "INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, submission_id, display_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
         ON CONFLICT (exchange_id, input_id) DO UPDATE
             SET display_at_ms = CASE WHEN ?8 THEN excluded.display_at_ms ELSE steer.display_at_ms END,
                 submission_id = COALESCE(steer.submission_id, excluded.submission_id)
         WHERE steer.session_id = excluded.session_id AND steer.turn_id = excluded.turn_id
           AND steer.prompt_id = excluded.prompt_id
           AND (steer.submission_id IS NULL OR excluded.submission_id IS NULL
                OR steer.submission_id = excluded.submission_id)",
        params![
            owner.session_id,
            row_id(owner.exchange_id)?,
            row_id(owner.turn_id)?,
            prompt.get(),
            input_id,
            submission_id,
            display_at_ms,
            consumption_observed,
        ],
    )?;
    ensure!(
        changed == 1,
        "steering acceptance conflicts with its original occurrence"
    );
    Ok(())
}
