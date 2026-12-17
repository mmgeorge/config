//! Own the host, its editor connection and disposable state across a workflow.
use crate::{
    checks::{Checks, check_service},
    client::Client,
    initialize,
    provider::MockProvider,
};
use forge_harness::error::{Context, Result};
use forge_harness::{
    exchange::Exchange, protocol::session::NewSessionRequest, storage::SqliteStore,
};
use std::{
    future::{Future, IntoFuture},
    pin::Pin,
    sync::Arc,
    time::Duration,
};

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

#[derive(Default)]
pub struct Setup {
    state: Option<TestState>,
    provider: MockProvider,
    resume: Option<String>,
    checks: Vec<String>,
    goal_max_turns: Option<u32>,
}

impl Setup {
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
}

impl IntoFuture for Setup {
    type Output = Result<Test>;
    type IntoFuture = Pin<Box<dyn Future<Output = Self::Output>>>;
    fn into_future(self) -> Self::IntoFuture {
        Box::pin(async move {
            let state = match self.state {
                Some(state) => state,
                None => TestState::new()?,
            };
            let (host, checks) = check_service(&self.provider, &state, self.checks)?;
            let client = Client::new(&host);
            let mut options = initialize(&state)?;
            options.session_id = self.resume;
            if let Some(count) = self.goal_max_turns {
                options.goal_max_turns = count;
            }
            let (session, store) = client.open_with(options).await?;
            Ok(Test {
                client,
                session,
                store,
                checks,
                providers: self.provider,
                state,
            })
        })
    }
}

pub struct Test {
    pub client: Client,
    pub session: String,
    pub store: SqliteStore,
    pub checks: Checks,
    pub providers: MockProvider,
    pub state: TestState,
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
    id: String,
    revision: u64,
}

impl Test {
    #[expect(
        clippy::new_ret_no_self,
        reason = "await the configured setup to open the session"
    )]
    pub fn new() -> Setup {
        Setup::default()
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

    /// Wait for the source owner to leave the foreground after durable settlement.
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
            wait_for_provider: true,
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
        let revision = snapshot
            .messages
            .iter()
            .find(|message| message.id == id)
            .context("missing queued input")?
            .revision;
        Ok(QueuedInput {
            session: self.session.clone(),
            id,
            revision,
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
        self.client
            .service
            .sessions
            .shutdown(Duration::from_secs(5))
            .await
    }
}
