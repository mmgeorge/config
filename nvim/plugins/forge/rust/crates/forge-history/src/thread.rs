use super::session::SessionParent;
use super::state_code::StateCode;
use crate::{Result, ensure};
use forge_exchange::ExchangeState;
use forge_provider_api::forge::StatusDiffSnapshot;
use rusqlite::{Connection, Transaction, params};
use serde::{Deserialize, Serialize};

/// Select the saved exchange rows that belong to a thread or entry.
pub enum ExchangeSelection<'a> {
    /// Read all visible exchanges in a discussion.
    Discussion,
    /// Read an ordinary queued input or the exact exchange it already linked.
    Review {
        input_id: &'a str,
        exchange_id: Option<&'a str>,
    },
}

/// Durable source and opening input supplied when starting a discussion.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Reservation {
    pub scope: SourceScope,
    pub anchor: SourceAnchor,
    pub opening_input_id: String,
}

/// Identifies a comparison independently of the originating session.
#[derive(Clone, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum SourceScope {
    Status {
        workspace: String,
        base: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        checkout: Option<String>,
    },
    PlanReview {
        plan: String,
        revision: String,
    },
    PullRequest {
        host: String,
        repository: String,
        number: u64,
        base: String,
        head: String,
    },
}

impl SourceScope {
    fn kind(&self) -> &'static str {
        match self {
            Self::Status { .. } => "status",
            Self::PlanReview { .. } => "plan_review",
            Self::PullRequest { .. } => "pull_request",
        }
    }

    fn storage_key(&self) -> Result<String> {
        fn present(values: &[&str]) -> Result<()> {
            ensure!(
                values.iter().all(|value| !value.is_empty()),
                "incomplete discussion scope"
            );
            Ok(())
        }
        Ok(match self {
            Self::Status {
                workspace,
                base,
                checkout,
            } => {
                present(&[workspace, base])?;
                if let Some(checkout) = checkout {
                    present(&[checkout])?;
                    serde_json::to_string(&(workspace, base, checkout))?
                } else {
                    serde_json::to_string(&(workspace, base))?
                }
            }
            Self::PlanReview { plan, revision } => {
                present(&[plan, revision])?;
                serde_json::to_string(&(plan, revision))?
            }
            Self::PullRequest {
                host,
                repository,
                number,
                base,
                head,
            } => {
                present(&[host, repository, base, head])?;
                ensure!(*number > 0, "missing pull request number");
                serde_json::to_string(&(host, repository, number, base, head))?
            }
        })
    }
}

/// Identifies a row within the saved comparison.
#[derive(Clone, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum SourceAnchor {
    Status {
        path: String,
        fingerprint: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        line_range: Option<[u64; 2]>,
        /// Original selection retained independently of the display range.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        snapshot: Option<StatusDiffSnapshot>,
    },
    PlanReview {
        source_line: u32,
        walkthrough: Option<WalkthroughAnchor>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        line_range: Option<[u64; 2]>,
    },
    PullRequest {
        path: String,
        side: DiffSide,
        line: u64,
        walkthrough: Option<WalkthroughAnchor>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        line_range: Option<[u64; 2]>,
    },
}

/// Identifies a generated card within one walkthrough version.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct WalkthroughAnchor {
    version: String,
    step: u64,
}

/// Names the side of a pull request diff coordinate.
#[derive(Clone, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffSide {
    Base,
    Head,
}

impl SourceAnchor {
    fn range(&self) -> Option<[u64; 2]> {
        *match self {
            Self::Status { line_range, .. }
            | Self::PlanReview { line_range, .. }
            | Self::PullRequest { line_range, .. } => line_range,
        }
    }

    fn set_range(&mut self, range: Option<[u64; 2]>) {
        match self {
            Self::Status { line_range, .. }
            | Self::PlanReview { line_range, .. }
            | Self::PullRequest { line_range, .. } => *line_range = range,
        }
    }

    fn storage_json(&self) -> Result<String> {
        let mut anchor = self.clone();
        anchor.set_range(None);
        Ok(serde_json::to_string(&anchor)?)
    }

    fn validate(&self, scope: &SourceScope) -> Result<()> {
        if let Some([first, last]) = self.range() {
            ensure!(first > 0 && first <= last, "invalid discussion line range");
        }
        match (self, scope) {
            (
                Self::Status {
                    path, fingerprint, ..
                },
                SourceScope::Status { .. },
            ) => {
                ensure!(
                    !path.is_empty() && !fingerprint.is_empty(),
                    "incomplete Status anchor"
                );
            }
            (
                Self::PlanReview {
                    source_line,
                    walkthrough,
                    ..
                },
                SourceScope::PlanReview { .. },
            ) => {
                ensure!(*source_line > 0, "missing canonical plan source line");
                validate_walkthrough(walkthrough.as_ref())?;
            }
            (
                Self::PullRequest {
                    path,
                    line,
                    walkthrough,
                    ..
                },
                SourceScope::PullRequest { .. },
            ) => {
                ensure!(
                    !path.is_empty() && *line > 0,
                    "incomplete pull request anchor"
                );
                validate_walkthrough(walkthrough.as_ref())?;
            }
            _ => crate::bail!("discussion anchor has a different source kind"),
        }
        Ok(())
    }
}

fn validate_walkthrough(anchor: Option<&WalkthroughAnchor>) -> Result<()> {
    if let Some(anchor) = anchor {
        ensure!(
            !anchor.version.is_empty() && anchor.step > 0,
            "incomplete walkthrough anchor"
        );
    }
    Ok(())
}

/// Save the source and opening input in the discussion session's admission transaction.
pub fn reserve(
    transaction: &Transaction<'_>,
    fork_session_id: &str,
    scope: &SourceScope,
    anchor: &SourceAnchor,
    opening_input_id: &str,
) -> Result<()> {
    anchor.validate(scope)?;
    ensure!(
        !opening_input_id.is_empty(),
        "missing discussion opening input"
    );
    let scope_key = scope.storage_key()?;
    let anchor_json = anchor.storage_json()?;
    let (discussion_type, _) = SessionParent::InlineDiscussion(None).columns();
    let inserted = transaction.execute(
        "INSERT INTO thread (fork_session_id, source_kind, source_scope, source_anchor, opening_input_id)
         SELECT id, ?2, ?3, ?4, ?5 FROM session
         WHERE id = ?1 AND session_type = ?6 AND deleted = 0",
        params![fork_session_id, scope.kind(), scope_key, anchor_json, opening_input_id, discussion_type],
    )?;
    ensure!(inserted == 1, "discussion session does not exist");
    Ok(())
}

/// Carries the display messages of one saved exchange and their timeline identities.
#[derive(Deserialize, Serialize)]
pub struct ThreadExchange {
    pub exchange_id: String,
    input_id: Option<String>,
    prompt_stream_id: Option<String>,
    pub prompt: Option<String>,
    response_stream_id: Option<String>,
    response: Option<String>,
    diagnostic: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub active_state: Option<ExchangeState>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    interrupted: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub opening_context: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    steers: Vec<HandoffSteer>,
}

#[derive(Deserialize, Serialize)]
struct HandoffSteer {
    text: String,
    after_response: bool,
}

/// Check whether the fork has a confirmed opening queued or in visible history.
pub fn thread_has_opening(
    connection: &Connection,
    fork_session_id: &str,
    live: &[(String, String)],
) -> Result<bool> {
    let queued = serde_json::to_string(
        &live
            .iter()
            .filter(|(input_session, _)| input_session == fork_session_id)
            .map(|(_, input_id)| input_id)
            .collect::<Vec<_>>(),
    )?;
    Ok(connection.query_row(
        "SELECT EXISTS (
                SELECT 1 FROM thread
                WHERE thread.fork_session_id = ?1
                  AND (EXISTS (
                      SELECT 1 FROM exchange
                      WHERE exchange.session_id = thread.fork_session_id
                        AND exchange.opening_input_id = thread.opening_input_id
                        AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
                  ) OR thread.opening_input_id IN (SELECT value FROM json_each(?2)))
             )",
        params![fork_session_id, queued],
        |row| row.get(0),
    )?)
}

/// Check that a retried opening addresses the original fork reservation.
pub fn thread_matches_reservation(
    connection: &Connection,
    fork_session_id: &str,
    origin_session_id: Option<&str>,
    reservation: &Reservation,
) -> Result<bool> {
    reservation.anchor.validate(&reservation.scope)?;
    let scope_key = reservation.scope.storage_key()?;
    let anchor_json = reservation.anchor.storage_json()?;
    Ok(connection.query_row(
            "SELECT EXISTS (
                SELECT 1 FROM thread JOIN session ON session.id = thread.fork_session_id
                WHERE thread.fork_session_id = ?1 AND session.parent_id IS ?2 AND session.deleted = 0
                  AND thread.source_kind = ?3 AND thread.source_scope = ?4
                  AND thread.source_anchor = ?5 AND thread.opening_input_id = ?6
            )",
            params![
                fork_session_id,
                origin_session_id,
                reservation.scope.kind(),
                scope_key,
                anchor_json,
                reservation.opening_input_id
            ],
            |row| row.get(0),
        )?)
}

/// Read opening prompts and selected responses in one statement snapshot.
pub fn thread_exchange_select(
    connection: &Connection,
    session_id: &str,
    active: Option<(&str, ExchangeState)>,
    include_handoff: bool,
    detached: bool,
    selection: ExchangeSelection<'_>,
) -> Result<Vec<ThreadExchange>> {
    // Read steering entries only when building a handoff.
    let steers = if include_handoff {
        "(SELECT json_group_array(json_object('text', steer_text.authored_text,
                        'after_response', json(CASE WHEN steer.display_at_ms > summary.response_at_ms
                            THEN 'true' ELSE 'false' END))
                        ORDER BY steer.display_at_ms, steer.id)
              FROM steer JOIN prompt AS steer_text ON steer_text.id = steer.prompt_id
                  AND steer_text.session_id = steer.session_id
              WHERE steer.exchange_id = entry.id AND steer_text.authored_text IS NOT NULL)"
    } else {
        "'[]'"
    };
    // A discussion owns the fork from its opening onward. A review entry owns one exchange.
    let (opening, membership, input_id, exchange_id) = match selection {
        ExchangeSelection::Review {
            input_id,
            exchange_id,
        } => (
            "opening.opening_input_id = ?5",
            "entry.id = boundary.id",
            Some(input_id),
            exchange_id,
        ),
        ExchangeSelection::Discussion => (
            "?5 IS NULL AND opening.opening_input_id =
            (SELECT opening_input_id FROM thread WHERE fork_session_id = ?1)",
            "(entry.opened_at_ms, entry.id) >= (boundary.opened_at_ms, boundary.id)",
            None,
            None,
        ),
    };
    let query = format!(
        "WITH boundary AS (
                SELECT opening.opened_at_ms, opening.id
                FROM session JOIN exchange AS opening ON opening.session_id = session.id
                WHERE session.id = ?1 AND session.deleted = 0 AND {opening}
                  AND opening.history_disposition = 0 AND opening.retracted_at_ms IS NULL
                  AND (?6 IS NULL OR opening.id = ?6)
                ORDER BY opening.opened_at_ms DESC, opening.id DESC LIMIT 1
             )
             SELECT entry.id, entry.opening_input_id, entry.opening_stream_id,
                    coalesce(authored.authored_text, entry.opening_text),
                    summary.response_stream_id, summary.response_text, entry.close_diagnostic,
                    entry.closed_at_ms IS NULL,
                    CASE WHEN ?3 AND entry.id = boundary.id THEN entry.opening_text END,
                    {steers}, entry.state,
                    coalesce(entry.close_cause = 'stopped', 0)
             FROM boundary JOIN exchange AS entry ON entry.session_id = ?1
                AND {membership}
             LEFT JOIN exchange_summary AS summary ON summary.exchange_id = entry.id
             LEFT JOIN prompt AS authored ON authored.id = entry.opening_prompt_id
                AND authored.session_id = entry.session_id
             WHERE entry.history_disposition = 0 AND entry.retracted_at_ms IS NULL
               AND (entry.closed_at_ms IS NOT NULL OR entry.id = ?2 OR ?4)
             ORDER BY entry.opened_at_ms, entry.id",
    );

    let mut statement = connection.prepare_cached(&query)?;
    let exchanges = statement
        .query_map(
            params![
                session_id,
                active.map(|(id, _)| id),
                include_handoff,
                detached,
                input_id,
                exchange_id,
            ],
            |row| {
                let exchange_id = row.get::<_, i64>(0)?.to_string();
                let unfinished: bool = row.get(7)?;
                let active_state = active
                    .filter(|(id, _)| unfinished && *id == exchange_id)
                    .map(|(_, state)| state);
                let StateCode(mut state) = row.get::<_, StateCode<ExchangeState>>(10)?;
                if unfinished && detached {
                    state = if row.get(11)? {
                        ExchangeState::Cancelled
                    } else {
                        ExchangeState::Interrupted
                    };
                }
                let prompt: Option<String> = row.get(3)?;
                let opening_text: Option<String> = row.get(8)?;
                let opening_context = opening_text.as_deref().zip(prompt.as_deref()).and_then(
                    |(complete, authored)| {
                        complete
                            .strip_prefix(authored)?
                            .strip_prefix("\n\nSource context\n")
                            .map(str::to_owned)
                    },
                );
                Ok(ThreadExchange {
                    exchange_id,
                    input_id: row.get(1)?,
                    prompt_stream_id: row.get(2)?,
                    prompt,
                    response_stream_id: row.get(4)?,
                    response: row.get(5)?,
                    diagnostic: row.get(6)?,
                    active_state,
                    interrupted: matches!(
                        state,
                        ExchangeState::Interrupted | ExchangeState::Cancelled
                    ),
                    opening_context,
                    steers: serde_json::from_str(&row.get::<_, String>(9)?).map_err(|error| {
                        rusqlite::Error::FromSqlConversionFailure(
                            9,
                            rusqlite::types::Type::Text,
                            Box::new(error),
                        )
                    })?,
                })
            },
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(exchanges)
}
#[cfg(test)]
mod tests {
    use super::*;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    #[test]
    fn thread_handoff_orders_steers_around_the_selected_response() -> Result<()> {
        let (connection, _) = reserved_threads()?;
        let handoff = thread_exchange_select(
            &connection,
            "first",
            None,
            true,
            true,
            ExchangeSelection::Discussion,
        )?;
        assert_eq!(handoff[0].steers.len(), 2);
        assert_eq!(handoff[0].steers[0].text, "Clarification");
        assert!(!handoff[0].steers[0].after_response);
        assert_eq!(handoff[0].steers[1].text, "Later clarification");
        assert!(handoff[0].steers[1].after_response);

        Ok(())
    }

    #[test]
    fn status_snapshot_survives_display_range_changes_and_identifies_the_original_opening()
    -> Result<()> {
        let (connection, scope) = reserved_threads()?;
        let saved: String = connection.query_row(
            "SELECT source_anchor FROM thread WHERE fork_session_id = 'first'",
            [],
            |row| row.get(0),
        )?;
        let mut reservation = Reservation {
            scope,
            anchor: serde_json::from_str(&saved)?,
            opening_input_id: "opening".into(),
        };
        let matches = |request: &Reservation| {
            thread_matches_reservation(&connection, "first", Some("origin"), request)
        };
        reservation.anchor.set_range(Some([15, 17]));
        assert!(matches(&reservation)?);
        let SourceAnchor::Status {
            snapshot: Some(snapshot),
            ..
        } = &mut reservation.anchor
        else {
            panic!("missing original Status snapshot");
        };
        assert_eq!(snapshot.line_range, Some([10, 12]));
        snapshot.blob = "c".repeat(40);
        assert!(!matches(&reservation)?);
        Ok(())
    }

    #[test]
    fn discussion_reads_only_selected_exchange_bodies() -> Result<()> {
        let (connection, _) = reserved_threads()?;
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "turn" | "session_event" | "steer",
                ..
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let exchanges = thread_exchange_select(
            &connection,
            "first",
            None,
            false,
            true,
            ExchangeSelection::Discussion,
        )?;
        assert_eq!(exchanges.len(), 3);
        assert_eq!(exchanges[0].prompt.as_deref(), Some("Question"));
        assert_eq!(exchanges[0].response_stream_id.as_deref(), Some("selected"));
        assert_eq!(exchanges[0].response.as_deref(), Some("Answer"));
        assert_eq!(exchanges[1].prompt.as_deref(), Some("Follow-up"));
        assert_eq!(exchanges[2].prompt.as_deref(), Some("In progress"));
        assert!(exchanges[2].interrupted);
        assert!(exchanges[2].active_state.is_none());
        let active = thread_exchange_select(
            &connection,
            "first",
            Some(("4", forge_exchange::ExchangeState::Running)),
            false,
            false,
            ExchangeSelection::Discussion,
        )?;
        assert_eq!(active.len(), 3);
        assert_eq!(active[2].prompt.as_deref(), Some("In progress"));
        assert!(!active[2].interrupted);
        assert_eq!(
            active[2].active_state,
            Some(forge_exchange::ExchangeState::Running)
        );
        assert!(
            thread_exchange_select(
                &connection,
                "pending",
                None,
                false,
                true,
                ExchangeSelection::Discussion
            )?
            .is_empty()
        );
        Ok(())
    }

    #[test]
    fn a_pending_prompt_counts_as_an_opening_before_the_exchange_starts() -> Result<()> {
        let (connection, _) = reserved_threads()?;
        assert!(!thread_has_opening(&connection, "pending", &[])?);
        let registry = crate::pending_messages::PendingInputRegistry::default();
        let inputs = std::sync::Arc::default();
        registry.attach("pending", &inputs);
        inputs.publish_view("pending-opening".into());
        assert!(thread_has_opening(
            &connection,
            "pending",
            &registry.view_inputs()
        )?);
        inputs.retire();
        assert!(!thread_has_opening(
            &connection,
            "pending",
            &registry.view_inputs()
        )?);
        Ok(())
    }

    fn reserved_threads() -> Result<(Connection, SourceScope)> {
        let connection = crate::tests::history_database()?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                 settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('origin', 'repo', 'Origin', 0, NULL, 'mock', '{}', 0, 1, 1),
                    ('first', 'repo', 'First', 6, 'origin', 'mock',
                     json_object('applied', json_object('access', json_object('write_access', 'off'))), 0, 2, 2),
                    ('pending', 'repo', 'Pending', 6, 'origin', 'mock',
                     json_object('applied', json_object('access', json_object('write_access', 'off'))), 0, 3, 3);
             SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                 opening_input_id, opening_stream_id, opening_text, workspace_path)
             VALUES (1, 'first', 3, 1, 2, 0, 'prelude', 'prelude-body', 'Before opening', '/workspace'),
                    (2, 'first', 3, 3, 4, 0, 'opening', 'opening-body', 'Question', '/workspace'),
                    (3, 'first', 3, 5, 6, 0, 'follow-up', 'follow-up-body', 'Follow-up', '/workspace'),
                    (4, 'first', 1, 7, NULL, 0, 'running', 'running-body', 'In progress', '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1), (2), (3), (4);
             RELEASE fixture_exchange;

             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 2, 'mock', 2, 3, 4);
             INSERT INTO prompt (id, recall_eligible, session_id, authored_text)
             VALUES (1, 0, 'first', 'Clarification'), (2, 0, 'first', 'Later clarification');
             INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, display_at_ms)
             VALUES ('first', 2, 1, 2, 'later', 5), ('first', 2, 1, 1, 'clarify', 3);
             INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id, display_at_ms, kind,
                 stream_id, content_json, pending_check_ids_json, state, finished_at_ms, text_end_byte, body)
             VALUES (2, 1, 'draft', 'draft', 3, 1, 'draft', 'null', '[]', 1, 3, 5, 'Draft'),
                    (2, 1, 'answer', 'answer', 4, 1, 'selected', 'null', '[]', 1, 4, 6, NULL);
             UPDATE exchange_summary SET response_stream_id = 'selected', response_text_end_byte = 6,
                 response_text = 'Answer', response_at_ms = 4 WHERE exchange_id = 2;",
        )?;
        let scope = SourceScope::Status {
            checkout: None,
            workspace: "repo".into(),
            base: "base".into(),
        };
        let anchor = SourceAnchor::Status {
            line_range: Some([10, 12]),
            path: "changed.rs".into(),
            fingerprint: "raw:new:0".into(),
            snapshot: Some(StatusDiffSnapshot {
                blob: "a".repeat(40),
                side: forge_provider_api::forge::StatusDiffSide::New,
                line_range: Some([10, 12]),
            }),
        };
        let transaction = connection.unchecked_transaction()?;
        reserve(&transaction, "first", &scope, &anchor, "opening")?;
        reserve(&transaction, "pending", &scope, &anchor, "pending-opening")?;
        transaction.commit()?;

        Ok((connection, scope))
    }
}
