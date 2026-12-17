use super::session::SessionParent;
use super::state_code::StateCode;
use crate::preferences::SessionListPreference;
use crate::{Context, Result, ensure};
use forge_exchange::ExchangeState;
use forge_provider_api::forge::{StatusDiffSnapshot, StatusDiffSource};
use rusqlite::{Connection, OptionalExtension, Transaction, params};
use serde::{Deserialize, Serialize};

/// Select the saved exchange rows that belong to a thread or entry.
pub enum ExchangeSelection<'a> {
    /// Read all visible exchanges in a legacy discussion.
    Discussion,
    /// Read the single exchange of a legacy Status change request.
    ChangeRequest(&'a str),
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
    pub fn range(&self) -> Option<[u64; 2]> {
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

/// Locates a discussion without fetching its messages.
#[derive(Deserialize, Serialize)]
pub struct ThreadLink {
    pub fork_session_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    origin_session_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    origin_name: Option<String>,
    opening_input_id: String,
    source_anchor: SourceAnchor,
    provider: String,
    workspace: String,
    read_only: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    service_tier: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_window: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_label: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    resolved_model: Option<String>,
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

/// A Status request owned by a conversation exchange.
#[derive(Deserialize, Serialize)]
pub struct StatusChangeLink {
    session_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub exchange_id: Option<String>,
    pub input_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stream_id: Option<String>,
    prompt: String,
    pub source: StatusDiffSource,
    location: String,
}

/// Save view-only range information without changing v114's stored anchor encoding.
pub fn save_header_range(root: &std::path::Path, fork: &str, range: [u64; 2]) -> Result<()> {
    let path = header_path(root, fork);
    if std::fs::read(&path).is_ok_and(|body| {
        serde_json::from_slice::<[u64; 2]>(&body).is_ok_and(|saved| saved == range)
    }) {
        return Ok(());
    }
    let directory = path.parent().expect("header path has a directory");
    std::fs::create_dir_all(directory)?;
    let mut file = tempfile::NamedTempFile::new_in(directory)?;
    serde_json::to_writer(&mut file, &range)?;
    file.as_file().sync_all()?;
    file.persist(path)?;
    Ok(())
}

fn header_path(root: &std::path::Path, fork: &str) -> std::path::PathBuf {
    super::state::directory(root)
        .join("thread-headers")
        .join(format!(
            "{}.json",
            forge_checkpoint::digest(fork.as_bytes())
        ))
}

/// Verify the card's durable link before archiving the receiving session.
pub fn validate_thread_archive(
    connection: &Connection,
    session_id: &str,
    change_input_id: Option<&str>,
) -> Result<()> {
    if let Some(input_id) = change_input_id {
        let linked: bool = connection.query_row(
            "SELECT EXISTS (
                SELECT 1 FROM session WHERE id = ?1 AND deleted = 0 AND (
                    EXISTS (
                        SELECT 1 FROM pending_messages
                        WHERE recipient_session_id = ?1 AND id = ?2
                          AND CASE WHEN json_valid(CAST(payload AS TEXT))
                              THEN json_extract(CAST(payload AS TEXT), '$.status_change.message.turn.kind.kind')
                              END = 'status_diff'
                          AND json_type(CAST(payload AS TEXT), '$.status_change.message.turn.kind.context.source') = 'object'
                    ) OR EXISTS (
                        SELECT 1 FROM exchange
                        WHERE session_id = ?1 AND opening_input_id = ?2
                          AND history_disposition = 0 AND retracted_at_ms IS NULL
                          AND opening_stream_id IS NOT NULL
                          AND CASE WHEN json_valid(opening_generated_input_json)
                              THEN json_extract(opening_generated_input_json, '$.kind') END = 'status_change'
                          AND json_type(opening_generated_input_json, '$.context.source') = 'object'
                    )
                )
            )",
            params![session_id, input_id],
            |row| row.get(0),
        )?;
        ensure!(linked, "Status change does not belong to this session");
        return Ok(());
    }

    let anchor: String = connection
        .query_row(
            "SELECT thread.source_anchor FROM thread JOIN session ON session.id = thread.fork_session_id
             WHERE thread.fork_session_id = ?1 AND session.deleted = 0",
            [session_id],
            |row| row.get(0),
        )
        .optional()?
        .context("inline discussion does not exist")?;
    let walkthrough = match serde_json::from_str::<SourceAnchor>(&anchor)? {
        SourceAnchor::Status { .. } => None,
        SourceAnchor::PlanReview { walkthrough, .. }
        | SourceAnchor::PullRequest { walkthrough, .. } => walkthrough,
    };
    ensure!(
        walkthrough.is_none(),
        "walkthrough discussions cannot be archived from a card"
    );
    ensure!(
        thread_has_opening(connection, session_id)?,
        "inline discussion has no confirmed opening"
    );
    Ok(())
}

/// Find visible queued and admitted requests from this Status comparison.
pub fn status_change_list(
    connection: &Connection,
    root: &std::path::Path,
    scope: SourceScope,
) -> Result<Vec<StatusChangeLink>> {
    let SourceScope::Status {
        workspace,
        base,
        checkout,
    } = scope
    else {
        crate::bail!("change requests require a Status comparison");
    };
    let mut statement = connection.prepare_cached(
            "SELECT entry.session_id, entry.id, entry.opening_input_id, entry.opening_stream_id, entry.opening_text,
                    json_extract(entry.opening_generated_input_json, '$.context.source'),
                    json_extract(entry.opening_generated_input_json, '$.context.location')
             FROM exchange AS entry JOIN session ON session.id = entry.session_id
             WHERE CASE WHEN json_valid(entry.opening_generated_input_json)
                 THEN json_extract(entry.opening_generated_input_json, '$.kind') END = 'status_change'
               AND json_extract(entry.opening_generated_input_json, '$.context.source.workspace') = ?1
               AND json_extract(entry.opening_generated_input_json, '$.context.source.base') = ?2
               AND json_extract(entry.opening_generated_input_json, '$.context.source.checkout') IS ?3
               AND session.deleted = 0 AND entry.history_disposition = 0
               AND entry.retracted_at_ms IS NULL AND entry.opening_input_id IS NOT NULL
               AND entry.opening_stream_id IS NOT NULL
             ORDER BY entry.opened_at_ms, entry.id",
        )?;
    let mut rows = statement.query(params![workspace, base, checkout])?;
    let mut links = Vec::new();
    while let Some(row) = rows.next()? {
        links.push(StatusChangeLink {
            session_id: row.get(0)?,
            exchange_id: Some(row.get::<_, i64>(1)?.to_string()),
            input_id: row.get(2)?,
            stream_id: row.get(3)?,
            prompt: row.get(4)?,
            source: serde_json::from_str(&row.get::<_, String>(5)?)?,
            location: row.get(6)?,
        });
    }
    let mut statement = connection.prepare_cached(
            "SELECT queued.recipient_session_id, queued.id,
                    json_extract(CAST(queued.payload AS TEXT), '$.status_change.message.text'),
                    json_extract(CAST(queued.payload AS TEXT), '$.status_change.message.turn.kind.context.source'),
                    json_extract(CAST(queued.payload AS TEXT), '$.status_change.message.turn.kind.context.location')
             FROM pending_messages AS queued JOIN session ON session.id = queued.recipient_session_id
             WHERE CASE WHEN json_valid(CAST(queued.payload AS TEXT))
                 THEN json_type(CAST(queued.payload AS TEXT), '$.status_change') END = 'object'
               AND json_extract(CAST(queued.payload AS TEXT), '$.status_change.message.turn.kind.context.source.workspace') = ?1
               AND json_extract(CAST(queued.payload AS TEXT), '$.status_change.message.turn.kind.context.source.base') = ?2
               AND json_extract(CAST(queued.payload AS TEXT), '$.status_change.message.turn.kind.context.source.checkout') IS ?3
               AND session.deleted = 0
             ORDER BY queued.rowid",
        )?;
    let mut rows = statement.query(params![workspace, base, checkout])?;
    while let Some(row) = rows.next()? {
        links.push(StatusChangeLink {
            session_id: row.get(0)?,
            exchange_id: None,
            input_id: row.get(1)?,
            stream_id: None,
            prompt: row.get(2)?,
            source: serde_json::from_str(&row.get::<_, String>(3)?)?,
            location: row.get(4)?,
        });
    }
    let archives = SessionListPreference::Archived.load(root)?;
    // A request linked to a hidden discussion would otherwise become a standalone card.
    links.retain(|link| {
        !archives.contains(&link.session_id)
            && link
                .source
                .discussion_session_id
                .as_ref()
                .is_none_or(|id| !archives.contains(id))
    });
    Ok(links)
}

/// Check whether the fork has a confirmed opening queued or in visible history.
pub fn thread_has_opening(connection: &Connection, fork_session_id: &str) -> Result<bool> {
    Ok(connection.query_row(
            "SELECT EXISTS (
                SELECT 1 FROM thread
                WHERE thread.fork_session_id = ?1
                  AND (EXISTS (
                      SELECT 1 FROM exchange
                      WHERE exchange.session_id = thread.fork_session_id
                        AND exchange.opening_input_id = thread.opening_input_id
                        AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
                  ) OR EXISTS (
                      SELECT 1 FROM pending_messages
                      WHERE id = thread.opening_input_id AND recipient_session_id = thread.fork_session_id
                        AND json_type(CAST(payload AS TEXT), '$.discussion_input') = 'object'
                  ))
             )",
            [fork_session_id],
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

/// List admitted discussion openings in one comparison across originating sessions.
pub fn thread_list(
    connection: &Connection,
    root: &std::path::Path,
    scope: SourceScope,
) -> Result<Vec<ThreadLink>> {
    let archives = SessionListPreference::Archived.load(root)?;
    let mut statement = connection.prepare_cached(
            "SELECT thread.fork_session_id, child.parent_id, thread.opening_input_id, thread.source_anchor,
                    coalesce(parent.name, child.parent_id), child.provider, child.workspace_path,
                    json_extract(child.settings, '$.applied.model'),
                    json_extract(child.settings, '$.applied.effort'),
                    json_extract(child.settings, '$.applied.service_tier'),
                    json_extract(child.settings, '$.applied.access.write_access') = 'off',
                    json_extract(child.settings, '$.applied.context_window'),
                    json_extract(child.settings, '$.applied.model_label'),
                    json_extract(child.settings, '$.applied.resolved_model')
             FROM thread JOIN session AS child ON child.id = thread.fork_session_id
             LEFT JOIN session AS parent ON parent.id = child.parent_id
             WHERE thread.source_kind = ?1 AND thread.source_scope = ?2 AND child.deleted = 0
               AND (EXISTS (SELECT 1 FROM exchange AS opening
                           WHERE opening.session_id = child.id AND opening.opening_input_id = thread.opening_input_id
                             AND opening.history_disposition = 0 AND opening.retracted_at_ms IS NULL)
                    OR EXISTS (SELECT 1 FROM pending_messages AS queued
                               WHERE queued.id = thread.opening_input_id AND queued.recipient_session_id = child.id
                                 AND json_type(CAST(queued.payload AS TEXT), '$.discussion_input') = 'object'))
             ORDER BY child.created_at_ms, child.id",
        )?;
    let key = scope.storage_key()?;
    let mut rows = statement.query(params![scope.kind(), key])?;
    let mut links = Vec::new();
    while let Some(row) = rows.next()? {
        let fork_session_id: String = row.get(0)?;
        if archives.contains(&fork_session_id) {
            continue;
        }
        let mut anchor: SourceAnchor = serde_json::from_str(&row.get::<_, String>(3)?)?;
        let path = header_path(root, &fork_session_id);
        let range = std::fs::read(path)
            .ok()
            .and_then(|body| serde_json::from_slice::<[u64; 2]>(&body).ok())
            .filter(|[first, last]| *first > 0 && first <= last);
        anchor.set_range(range);
        anchor.validate(&scope)?;
        links.push(ThreadLink {
            fork_session_id,
            origin_session_id: row.get(1)?,
            origin_name: row.get(4)?,
            opening_input_id: row.get(2)?,
            source_anchor: anchor,
            provider: row.get(5)?,
            workspace: row.get(6)?,
            model: row.get(7)?,
            effort: row.get(8)?,
            service_tier: row.get(9)?,
            read_only: row.get(10)?,
            context_window: row.get(11)?,
            model_label: row.get(12)?,
            resolved_model: row.get(13)?,
        });
    }
    Ok(links)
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
    // Keep the ordinary projection independent of the steer table.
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
    // A discussion owns the fork from its opening onward. A change request
    // owns exactly one exchange, even if the receiving session is itself a fork.
    let (opening, membership, input_id, exchange_id, change_context) = match selection {
        ExchangeSelection::Review { input_id, exchange_id } => (
            "opening.opening_input_id = ?5",
            "entry.id = boundary.id",
            Some(input_id),
            exchange_id,
            "0",
        ),
        ExchangeSelection::ChangeRequest(input_id) => (
            "opening.opening_input_id = ?5
          AND CASE WHEN json_valid(opening.opening_generated_input_json)
              THEN json_extract(opening.opening_generated_input_json, '$.kind') END = 'status_change'",
            "entry.id = boundary.id",
            Some(input_id),
            None,
            "1",
        ),
        ExchangeSelection::Discussion => (
            "?5 IS NULL AND opening.opening_input_id =
            (SELECT opening_input_id FROM thread WHERE fork_session_id = ?1)",
            "(entry.opened_at_ms, entry.id) >= (boundary.opened_at_ms, boundary.id)",
            None,
            None,
            "0",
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
                    summary.response_stream_id, response.body, entry.close_diagnostic,
                    summary.exchange_id IS NULL,
                    CASE WHEN ?3 AND entry.id = boundary.id THEN
                        CASE WHEN {change_context} THEN json_extract(entry.opening_generated_input_json, '$.context.excerpt')
                             ELSE entry.opening_text END
                    END,
                    {steers}, entry.state, entry.close_intent_json,
                    coalesce(entry.close_cause = 'stopped', 0)
             FROM boundary JOIN exchange AS entry ON entry.session_id = ?1
                AND {membership}
             LEFT JOIN exchange_summary AS summary ON summary.exchange_id = entry.id
             LEFT JOIN prompt AS authored ON authored.id = entry.opening_prompt_id
                AND authored.session_id = entry.session_id
             LEFT JOIN exchange_text AS response ON response.exchange_id = entry.id
                AND response.stream_id = summary.response_stream_id AND response.body IS NOT NULL
             WHERE entry.history_disposition = 0 AND entry.retracted_at_ms IS NULL
               AND (summary.exchange_id IS NOT NULL OR entry.id = ?2
                    OR (?4 AND entry.closed_at_ms IS NULL))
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
                    let intent: Option<String> = row.get(11)?;
                    let intent = intent
                        .as_deref()
                        .map(serde_json::from_str)
                        .transpose()
                        .map_err(|error| {
                            rusqlite::Error::FromSqlConversionFailure(
                                11,
                                rusqlite::types::Type::Text,
                                Box::new(error),
                            )
                        })?;
                    state = crate::exchange::lifecycle::ExchangeCloseIntent::detached_outcome(
                        intent,
                        row.get(12)?,
                    )
                    .state();
                }
                let prompt: Option<String> = row.get(3)?;
                let opening_text: Option<String> = row.get(8)?;
                let opening_context = if change_context == "1" {
                    opening_text
                        .as_deref()
                        .map(|excerpt| {
                            serde_json::from_str::<Vec<String>>(excerpt)
                                .map(|lines| lines.join("\n"))
                                .map_err(|error| {
                                    rusqlite::Error::FromSqlConversionFailure(
                                        8,
                                        rusqlite::types::Type::Text,
                                        Box::new(error),
                                    )
                                })
                        })
                        .transpose()?
                } else {
                    opening_text.as_deref().zip(prompt.as_deref()).and_then(
                        |(complete, authored)| {
                            complete
                                .strip_prefix(authored)?
                                .strip_prefix("\n\nSource context\n")
                                .map(str::to_owned)
                        },
                    )
                };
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
        let handoff = thread_exchange_select(&connection, "first", None, true, true, ExchangeSelection::Discussion)?;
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
        let directory = tempfile::tempdir()?;
        let _lease = crate::state::StateLease::open(directory.path())?;
        let (connection, scope) = reserved_threads()?;
        save_header_range(directory.path(), "first", [15, 17])?;
        let links = thread_list(&connection, directory.path(), scope.clone())?;
        let mut reservation = Reservation {
            scope,
            anchor: links[0].source_anchor.clone(),
            opening_input_id: "opening".into(),
        };
        let matches = |request: &Reservation| {
            thread_matches_reservation(&connection, "first", Some("origin"), request)
        };
        assert_eq!(reservation.anchor.range(), Some([15, 17]));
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
    fn discovers_opened_threads_and_reads_only_selected_exchange_bodies() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let (connection, scope) = reserved_threads()?;
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "turn" | "session_event" | "steer",
                ..
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let links = thread_list(&connection, directory.path(), scope)?;
        assert_eq!(links.len(), 1);
        assert_eq!(links[0].fork_session_id, "first");
        assert_eq!(links[0].origin_session_id.as_deref(), Some("origin"));
        let exchanges = thread_exchange_select(&connection, "first", None, false, true, ExchangeSelection::Discussion)?;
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
        assert!(thread_exchange_select(&connection, "pending", None, false, true, ExchangeSelection::Discussion)?.is_empty());
        Ok(())
    }

    #[test]
    fn a_pending_prompt_counts_as_an_opening_before_the_exchange_starts() -> Result<()> {
        let (connection, _) = reserved_threads()?;
        assert!(!thread_has_opening(&connection, "pending")?);
        let input =
            forge_exchange::input::InputMessage::queued(forge_exchange::input::InputDraft {
                id: "pending-opening".into(),
                text: "Pending question".into(),
                purpose: forge_exchange::input::InputPurpose::User,
                attachments: Vec::new(),
                config: None,
                intent: forge_exchange::input::InputIntent::Auto,
            });
        super::super::pending_messages::save_view_input(
            &connection,
            "pending",
            &input,
            None,
            true,
        )?;
        assert!(thread_has_opening(&connection, "pending")?);
        assert_eq!(
            crate::pending_messages::load_view_inputs(&connection, "pending")?[0].text,
            "Pending question"
        );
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
             INSERT INTO fork (session_id, state) VALUES ('first', 0), ('pending', 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                 opening_input_id, opening_stream_id, opening_text)
             VALUES (1, 'first', 3, 1, 2, 0, 'prelude', 'prelude-body', 'Before opening'),
                    (2, 'first', 3, 3, 4, 0, 'opening', 'opening-body', 'Question'),
                    (3, 'first', 3, 5, 6, 0, 'follow-up', 'follow-up-body', 'Follow-up'),
                    (4, 'first', 1, 7, NULL, 0, 'running', 'running-body', 'In progress');
             INSERT INTO exchange_summary (exchange_id, thinking_has_detail, tool_count, tool_success_count,
                 tool_failure_count, tool_denial_count, check_has_detail, check_run_count, check_definition_count,
                 check_definition_passed_count, check_case_count, check_case_passed_count, timeline_has_notices)
             SELECT id, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 FROM exchange WHERE id < 4;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 2, 'mock', 2, 3, 4);
             INSERT INTO prompt (id, recall_eligible, session_id, authored_text)
             VALUES (1, 0, 'first', 'Clarification'), (2, 0, 'first', 'Later clarification');
             INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, display_at_ms)
             VALUES ('first', 2, 1, 2, 'later', 5), ('first', 2, 1, 1, 'clarify', 3);
             INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id, display_at_ms, kind,
                 stream_id, content_json, pending_check_ids_json, state, finished_at_ms, text_end_byte, body)
             VALUES (2, 1, 'draft', 'draft', 3, 1, 'draft', 'null', '[]', 1, 3, 5, 'Draft'),
                    (2, 1, 'answer', 'answer', 4, 1, 'selected', 'null', '[]', 1, 4, 6, 'Answer');
             UPDATE exchange_summary SET response_stream_id = 'selected', response_text_end_byte = 6,
                 response_at_ms = 4 WHERE exchange_id = 2;",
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
