//! Retain effective input under the turn that Forge admitted.

use anyhow::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    attachment::{InputAttachment, PromptDraft},
    provider::{ExchangeId, InvocationScope, ProviderInput, ScopeOwner},
    storage::{PromptId, SqliteStore},
};

use super::{authored_prompt, content};

#[derive(Serialize, Deserialize)]
struct AdmittedSteer {
    prompt_id: Option<i64>,
}

/// Save the typed input and child reports selected for one provider turn.
#[derive(Serialize, Deserialize)]
pub(super) struct AdmittedTurnInput {
    input: ProviderInput,
    child_exchange_id_list: Vec<ExchangeId>,
    child_report_delivery_ids: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    authored_prompt_id: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    input_id: Option<String>,
}

impl AdmittedTurnInput {
    /// Capture the input after the owner has selected its context and attachments.
    pub(super) fn new(
        input: ProviderInput,
        child_exchange_id_list: Vec<ExchangeId>,
        child_report_delivery_ids: Vec<String>,
    ) -> Self {
        Self {
            input,
            child_exchange_id_list,
            child_report_delivery_ids,
            authored_prompt_id: None,
            input_id: None,
        }
    }

    /// Get the recipient deliveries selected for this turn.
    pub(super) fn child_report_delivery_ids(&self) -> &[String] {
        &self.child_report_delivery_ids
    }

    /// Identify an explicit provider user input in this turn.
    pub(super) fn has_user_input(&self) -> bool {
        self.input.turn().user_input().is_some()
    }

    /// Record the original authored prompt for this send.
    pub(super) fn bind_prompt(&mut self, prompt_id: PromptId) {
        self.authored_prompt_id = Some(prompt_id.get());
    }

    /// Get the authored prompt reference for retention and addressed history reads.
    pub(super) fn authored_prompt_id(&self) -> Option<i64> {
        self.authored_prompt_id
    }

    /// Retain the logical input identity independently of its live provider attempt.
    pub(super) fn bind_input(&mut self, input_id: String) {
        self.input_id = Some(input_id);
    }

    /// Get the immutable input identity known at admission.
    pub(super) fn input_id(&self) -> Option<&str> {
        self.input_id.as_deref()
    }

    /// Get the exact logical inputs included as carried steering in this attempt.
    pub(super) fn carried_steering(&self) -> impl Iterator<Item = &str> {
        self.input.turn().restarted_steering_ids()
    }
}

/// Write the admitted input stream in the transaction that records `turn_requested`.
pub(super) fn write(
    connection: &Connection,
    turn_id: &str,
    request: &AdmittedTurnInput,
) -> Result<String> {
    let stream_id = format!("turn-input:{turn_id}");
    content::append(connection, &stream_id, 0, &serde_json::to_string(request)?)?;
    Ok(stream_id)
}

/// Record an additional input before its owning turn can dispatch it.
pub(in crate::storage) fn admit_steering(
    connection: &Connection,
    scope: &InvocationScope,
    input_id: &str,
    occurred_at_ms: i64,
    input: &ProviderInput,
) -> Result<i64> {
    let owner = scope.owner();
    let prompt_id = display_prompt(connection, &owner, input, input.authored_prompt_id())?;
    let event_id: i64 = connection.query_row(
        "INSERT INTO session_event
             (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, 'steering_requested', ?5, ?6)
         RETURNING event_id",
        params![
            owner.session_id().as_str(),
            scope.exchange_id.as_str(),
            scope.turn_id.as_str(),
            input_id,
            occurred_at_ms,
            serde_json::to_string(&AdmittedSteer { prompt_id })?,
        ],
        |row| row.get(0),
    )?;
    let stream_id = format!("steer-input:{event_id}");
    content::append(connection, &stream_id, 0, &serde_json::to_string(input)?)?;
    connection.execute(
        "UPDATE session_event SET stream_id = ?1 WHERE event_id = ?2",
        params![stream_id, event_id],
    )?;
    Ok(event_id)
}

/// Get the exact admitted display prompt for a steering observation, if it has visible user text.
pub(super) fn steer_prompt(
    connection: &Connection,
    turn: super::turn::TurnOwner<'_>,
    input_id: &str,
    admission_event_id: i64,
) -> Result<Option<i64>> {
    let details: String = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
           AND turn_id = ?3 AND item_id = ?4 AND kind = 'steering_requested'
           AND event_id = ?5",
            params![
                turn.session_id,
                turn.exchange_id,
                turn.turn_id,
                input_id,
                admission_event_id
            ],
            |row| row.get(0),
        )
        .context("steering observation has no matching admission")?;
    Ok(serde_json::from_str::<AdmittedSteer>(&details)?.prompt_id)
}

/// Save the display prompt when a deferred steer is sent as the next turn's input.
pub(super) fn successor_steer_prompt(
    connection: &Connection,
    turn: super::turn::TurnOwner<'_>,
    input_id: &str,
) -> Result<Option<i64>> {
    let request = read(connection, turn.session_id, turn.exchange_id, turn.turn_id)?
        .context("deferred steer has no admitted turn input")?;
    anyhow::ensure!(
        request.input_id() == Some(input_id),
        "deferred steer belongs to another logical input"
    );
    display_prompt(
        connection,
        &crate::provider::ThreadOwner::root(turn.session_id),
        &request.input,
        request
            .authored_prompt_id()
            .map(PromptId::new)
            .transpose()?,
    )
}

fn display_prompt(
    connection: &Connection,
    owner: &crate::provider::ThreadOwner,
    input: &ProviderInput,
    authored_prompt_id: Option<PromptId>,
) -> Result<Option<i64>> {
    use forge_provider_api::forge::TurnKind;
    if !matches!(
        input.turn().kind(),
        TurnKind::UserMessage { .. } | TurnKind::PlanDiscussion { .. }
    ) {
        return Ok(None);
    }
    let draft = PromptDraft {
        text: input.text(),
        attachments: input
            .attachments()
            .iter()
            .cloned()
            .map(Into::into)
            .collect(),
    };
    let session = owner.session_id();
    if let Some(prompt_id) = authored_prompt_id {
        let authored = authored_prompt::load(connection, session, prompt_id)?
            .context("admitted steer is missing its authored prompt")?;
        if authored == draft {
            return Ok(Some(prompt_id.get()));
        }
    }
    let workspace: String = connection.query_row(
        "SELECT workspace_path FROM session WHERE id = ?1",
        [session.as_str()],
        |row| row.get(0),
    )?;
    let prompt_id = authored_prompt::insert(
        connection,
        session,
        std::path::Path::new(&workspace),
        &draft,
        authored_prompt::RecallEligibility::DisplayCopy,
    )?;
    Ok(Some(prompt_id.get()))
}

impl SqliteStore {
    /// Read stopped-child authorization IDs carried by an accepted explicit input.
    pub(crate) fn accepted_child_authorizations(
        &self,
        scope: &InvocationScope,
    ) -> Result<Vec<ExchangeId>> {
        self.read_snapshot(|| {
            let owner = scope.owner();
            let session_id = owner.session_id().as_str();
            let exchange_id = scope.exchange_id.as_str();
            let turn_id = scope.turn_id.as_str();
            let accepted: bool = self.connection.query_row(
                "SELECT EXISTS (
                     SELECT 1 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                     WHERE turn.id = ?3 AND turn.exchange_id = ?2 AND exchange.session_id = ?1
                       AND exchange.state IN (1, 2, 3) AND exchange.retracted_at_ms IS NULL
                       AND (turn.started_at_ms IS NOT NULL OR turn.state = 2)
                 )",
                params![session_id, exchange_id, turn_id],
                |row| row.get(0),
            )?;
            if !accepted {
                return Ok(Vec::new());
            }
            let request = read(&self.connection, session_id, exchange_id, turn_id)?;
            Ok(request
                .filter(|request| request.input.turn().user_input().is_some())
                .map_or_else(Vec::new, |request| request.child_exchange_id_list))
        })
    }

    /// Get the effective input of the exact turn selected for continuation.
    pub(crate) fn admitted_turn_input(
        &self,
        session_id: &str,
        exchange_id: &str,
        turn_id: &str,
    ) -> Result<Option<ProviderInput>> {
        read(&self.connection, session_id, exchange_id, turn_id)?
            .map(|request| {
                let prompt_id = request
                    .authored_prompt_id()
                    .map(PromptId::new)
                    .transpose()?;
                Ok(request.input.with_authored_prompt_id(prompt_id))
            })
            .transpose()
    }

    /// Get attachment paths captured on a steer admitted to an exchange.
    pub(crate) fn admitted_steer_attachments(
        &self,
        session_id: &str,
        exchange_id: &str,
        input_id: &str,
        admission_event_id: Option<i64>,
        observation_event_id: Option<i64>,
    ) -> Result<Vec<InputAttachment>> {
        let stream_id = self
            .connection
            .query_row(
                "SELECT admission.stream_id FROM session_event AS admission
                 WHERE admission.session_id = ?1 AND admission.exchange_id = ?2
                   AND admission.item_id = ?3 AND admission.kind = 'steering_requested'
                   AND (admission.event_id = ?4 OR EXISTS (
                       SELECT 1 FROM session_event AS observation
                       WHERE observation.event_id = ?5
                         AND observation.session_id = admission.session_id
                         AND observation.exchange_id = admission.exchange_id
                         AND observation.turn_id = admission.turn_id
                         AND observation.item_id = 'steer-admission:' || admission.event_id
                         AND observation.kind IN ('prompt_accepted', 'steering_confirmed', 'steering_unconfirmed')
                   ))",
                params![session_id, exchange_id, input_id, admission_event_id, observation_event_id],
                |row| row.get::<_, String>(0),
            )
            .with_context(|| format!("load admitted steer {input_id}"))?;
        let contents =
            content::read_characters(&self.connection, &stream_id, 0, usize::MAX)?.content;
        let input: ProviderInput = serde_json::from_str(&contents)
            .with_context(|| format!("decode admitted steer {input_id}"))?;
        Ok(input.attachments().to_vec())
    }
}

/// Read the effective input and attachments for the selected turn.
pub(super) fn read(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    turn_id: &str,
) -> Result<Option<AdmittedTurnInput>> {
    let stream_id = connection
        .query_row(
            "SELECT stream_id FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                 AND kind = 'turn_requested'",
            params![session_id, exchange_id, turn_id],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    stream_id
        .map(|stream_id| {
            let contents = content::read_characters(connection, &stream_id, 0, usize::MAX)?.content;
            serde_json::from_str(&contents)
                .with_context(|| format!("decode admitted input for turn {turn_id}"))
        })
        .transpose()
}
