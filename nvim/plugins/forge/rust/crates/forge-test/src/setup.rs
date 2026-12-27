//! Own the host, its editor connection and disposable state across a workflow.
use crate::{
    storage::{RejectedWrite, WriteFailure, archive},
    checks::{Checks, check_service},
    client::Client,
    initialize,
    provider::MockProvider,
};
use forge_harness::error::{Context, Result};
use forge_harness::history::HistoryStore;
use forge_harness::protocol::{input::InputId, session::NewSessionRequest};
use forge_harness::session::Exchange;
use forge_harness::{ensure, plan::PlanState};
use forge_history::{
    check::{CheckKey, record},
    exchange::ExchangeKey,
    state_code::StateCode,
};
use rusqlite::params;
use std::{sync::Arc, time::Duration};

#[derive(Clone)]
pub struct TestState(Arc<tempfile::TempDir>);

impl std::ops::Deref for TestState {
    type Target = tempfile::TempDir;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl From<tempfile::TempDir> for TestState {
    fn from(root: tempfile::TempDir) -> Self {
        Self(Arc::new(root))
    }
}

impl TestState {
    pub fn new() -> Result<Self> {
        Ok(tempfile::tempdir()?.into())
    }
}

/// Configure a disposable service workflow before opening it.
#[derive(Default)]
pub struct SessionSetup {
    state: Option<TestState>,
    provider: MockProvider,
    resume: Option<String>,
    checks: Vec<String>,
    goal_max_turns: Option<u32>,
}

impl SessionSetup {
    pub fn state(mut self, state: TestState) -> Self {
        self.state = Some(state);
        self
    }
    pub fn provider(mut self, provider: MockProvider) -> Self {
        self.provider = provider;
        self
    }
    pub fn resume(mut self, session: String) -> Self {
        self.resume = Some(session);
        self
    }
    pub fn checks<const N: usize>(mut self, names: [&str; N]) -> Self {
        self.checks = names.into_iter().map(str::to_owned).collect();
        self
    }
    pub fn goal_max_turns(mut self, count: u32) -> Self {
        self.goal_max_turns = Some(count);
        self
    }

    /// Open the configured fixture and connect to its session.
    pub async fn open(self) -> Result<SessionFixture> {
        let state = match self.state {
            Some(state) => state,
            None => TestState::new()?,
        };
        let (host, checks) = check_service(&self.provider, &state, self.checks)?;
        let mut client = Client::new(&host);
        let mut options = initialize(&state)?;
        options.session_id = self.resume;
        if let Some(count) = self.goal_max_turns {
            options.goal_max_turns = count;
        }
        let (session, store) = client.open_with(options).await?;
        Ok(SessionFixture {
            client,
            session,
            store,
            checks,
            providers: self.provider,
            state,
        })
    }
}

/// Own a service connection, its session and disposable workspace.
pub struct SessionFixture {
    pub client: Client,
    pub session: String,
    pub store: HistoryStore,
    pub checks: Checks,
    pub providers: MockProvider,
    pub state: TestState,
}

impl SessionFixture {
    /// Configure an isolated service and session.
    pub fn builder() -> SessionSetup {
        SessionSetup::default()
    }

    /// Refuse matching writes until the fixture restores the writer or falls out of scope.
    pub fn reject_write(&self, failure: WriteFailure) -> Result<RejectedWrite> {
        failure.install(self.state.path().join("data"))
    }

    /// An unreadable neighboring body detects accidental eager hydration.
    pub fn seed_paged_notice(&self, source: &str) -> Result<()> {
        let connection = archive(&self.state.path().join("data"))?;
        connection.execute(
            "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
                 body_stream_id, body_end_byte, body_text)
             VALUES (2, ?1, 11, 9, 'Deferred notice', '/other',
                 'deferred-notice', 1, CAST(X'FF' AS TEXT));",
            [&self.session],
        )?;
        connection.execute(
            "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
                 body_stream_id, body_end_byte, body_text)
             VALUES (1, ?3, 10, 9, 'Paged notice', '/paged', 'paged-notice', ?1, ?2)",
            params![i64::try_from(source.len())?, source, self.session],
        )?;
        Ok(())
    }

    /// Give listing a fork, a recall-only session, a background session, and mixed plan states.
    pub fn seed_session_catalog(&self) -> Result<()> {
        let mut database = archive(&self.state.path().join("data"))?;
        let transaction = database.transaction()?;
        for (id, kind, created, updated, parent) in [
            ("older", 0, 10, 90, None),
            ("newer", 0, 20, 30, None),
            ("background", 2, 40, 50, None),
            ("inherited", 5, 25, 25, Some("older")),
        ] {
            transaction.execute("INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
                 SELECT ?1, workspace_path, ?1, ?2, ?3, provider, settings, 0, ?4, ?5 FROM session WHERE id=?6",
                 params![id,kind,parent,created,updated,self.session])?;
        }
        transaction.execute_batch(
            "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
             VALUES (1, 'older', 3, 10, 50, 0, '/workspace'), (2, 'older', 1, 60, NULL, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);
             RELEASE fixture_exchange;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, provider_boundary_id)
             VALUES (1, 2, 'mock', 4, 60, 70, NULL), (2, 1, 'mock', 2, 10, 50, 'fork-checkpoint');
             UPDATE session SET source_turn_id = 2, provider_thread_id = 'inherited-native' WHERE id = 'inherited';
             INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'newer', 1);",
        )?;
        for (id, state) in [
            ("accepted", PlanState::Accepted),
            ("review", PlanState::AwaitingReview),
            ("cancelled", PlanState::Cancelled),
            ("draft", PlanState::Generating),
        ] {
            transaction.execute("INSERT INTO plan (id, session_id, title, state, draft_revision) VALUES (?1,'older',?1,?2,1)",params![id,StateCode(state)])?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Keep a saved fork boundary whose provider-side checkpoint has disappeared.
    pub fn seed_missing_native_checkpoint(&self) -> Result<()> {
        let database = archive(&self.state.path().join("data"))?;
        let changed = database.execute(
            "UPDATE turn SET provider_boundary_id = 'missing-native-checkpoint'
             WHERE provider_boundary_id IS NOT NULL AND exchange_id IN
                 (SELECT id FROM exchange WHERE session_id = ?1)",
            [&self.session],
        )?;
        ensure!(changed == 1, "expected exactly one saved checkpoint");
        Ok(())
    }

    /// Model an unfinished check row with no cached execution.
    pub fn seed_running_check(&self, exchange: &Exchange, name: &str) -> Result<()> {
        ensure!(exchange.session_id == self.session, "foreign check owner");
        let mut database = archive(&self.state.path().join("data"))?;
        let id = uuid::Uuid::new_v4().to_string();
        let owner = CheckKey {
            exchange: ExchangeKey {
                session_id: &self.session,
                exchange_id: &exchange.id,
            },
            check_id: &id,
        };
        let transaction = database.transaction()?;
        record::admit(&transaction, owner, exchange.created_at_ms, name)?;
        owner.start(&transaction, exchange.created_at_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Queue a reply or tool sequence for this session's next provider turn.
    pub fn provider(&mut self) -> crate::provider::ProviderTurn<'_> {
        self.client.provider(&self.session)
    }

    pub async fn submit(&mut self, text: &str) -> Result<Submission> {
        let input = uuid::Uuid::new_v4().to_string();
        self.client.submit(&self.session, &input, text).await?;
        Ok(Submission {
            session: self.session.clone(),
            input,
        })
    }

    /// Submit one prompt and return the exchange that settled for that input.
    pub async fn chat(&mut self, text: &str) -> Result<Exchange> {
        let prompt = self.submit(text).await?;
        self.settled(&prompt).await
    }

    /// Wait for the source session to finish saving and closing its exchange.
    pub async fn wait_idle(&mut self) -> Result<()> {
        while self.client.state(&self.session).await?.status
            != forge_harness::protocol::input::SessionStatus::Idle
        {
            tokio::task::yield_now().await;
        }
        Ok(())
    }

    /// Fork the source conversation while keeping the test client attached to it.
    pub async fn fork_to(&mut self, provider: &str) -> Result<String> {
        let request = NewSessionRequest {
            source_session_id: Some(self.session.clone()),
            provider: Some(provider.to_owned()),
            fork: true,
            ..NewSessionRequest::default()
        };
        let session = self.client.rpc(Some(&self.session), request).await?.session;
        forge_harness::ensure!(
            session.provider == provider,
            "unexpected fork provider: {}",
            session.provider
        );
        Ok(session.id)
    }

    pub async fn queue(&mut self, text: &str) -> Result<QueuedInput> {
        let id = uuid::Uuid::new_v4().to_string();
        let snapshot = self.client.queue(&self.session, &id, text).await?;
        let message = snapshot
            .messages
            .into_iter()
            .find(|message| message.id.as_str() == id)
            .context("missing queued input")?;
        Ok(QueuedInput {
            session: self.session.clone(),
            id: message.id,
            revision: message.revision,
        })
    }

    /// Withdraw only if the input is still editable at its original revision.
    pub async fn withdraw(&mut self, input: QueuedInput) -> Result<()> {
        forge_harness::ensure!(
            input.session == self.session,
            "queued input belongs to another session"
        );
        use forge_harness::protocol::input::{ApplyInput, InputAction};
        let result = self
            .client
            .rpc(
                Some(&self.session),
                ApplyInput::new(
                    uuid::Uuid::new_v4().to_string(),
                    InputAction::Remove {
                        id: input.id,
                        revision: input.revision,
                    },
                ),
            )
            .await?;
        if let Some(error) = result.error {
            forge_harness::bail!("{error}")
        }
        Ok(())
    }

    pub async fn settled(&self, submission: &Submission) -> Result<Exchange> {
        forge_harness::ensure!(
            self.session == submission.session,
            "submission belongs to another session"
        );
        loop {
            if let Some(exchange) = self
                .store
                .list_exchange(&self.session)?
                .into_iter()
                .find(|e| e.input_message_id.as_ref() == Some(&submission.input) && e.is_finished())
            {
                return Ok(exchange);
            }
            tokio::task::yield_now().await;
        }
    }

    pub async fn shutdown(self) -> Result<()> {
        self.client.service.shutdown(Duration::from_secs(5)).await
    }
}

#[derive(Debug)]
pub struct Submission {
    session: String,
    input: String,
}

/// Identifies the exact queue revision acknowledged by the editor protocol.
#[derive(Debug)]
pub struct QueuedInput {
    session: String,
    id: InputId,
    revision: u64,
}
