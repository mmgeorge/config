//! Own the host, its editor connection and disposable state across a workflow.
use crate::{
    checks::{Checks, check_service},
    client::Client,
    initialize,
    provider::MockProvider,
};
use anyhow::Result;
use forge_harness::{exchange::Exchange, storage::SqliteStore};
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

    pub async fn settled(&self, submission: &Submission) -> Result<Exchange> {
        anyhow::ensure!(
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
