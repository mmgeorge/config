//! Queue behavior for the next provider invocation in a specific session.
use super::step;
use crate::client::Client;
use forge_harness::error::Result;
use forge_harness::session::provider::mock_response::{MockReply, MockResponseCommand};
use forge_provider_api::testing::{
    TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
};

pub struct ProviderTurn<'a> {
    pub(crate) client: &'a mut Client,
    pub(crate) session: &'a str,
}

impl ProviderTurn<'_> {
    async fn control(&mut self, command: MockResponseCommand) -> Result<MockReply> {
        self.client.mock(self.session, command).await
    }

    pub async fn hold_interrupt(&mut self) -> Result<()> {
        self.control(MockResponseCommand::HoldInterrupt).await?;
        Ok(())
    }

    pub async fn hold_steer(&mut self) -> Result<()> {
        self.control(MockResponseCommand::HoldSteer).await?;
        Ok(())
    }

    pub async fn hold_rewind(&mut self) -> Result<String> {
        let MockReply::Held { id } = self.control(MockResponseCommand::HoldRewind).await? else {
            forge_harness::bail!("missing rewind hold")
        };
        Ok(id)
    }

    pub async fn cancel_hold(&mut self, id: &str) -> Result<()> {
        self.control(MockResponseCommand::Cancel { id: id.into() })
            .await?;
        Ok(())
    }

    pub async fn history(&mut self) -> Result<Vec<String>> {
        let MockReply::History { checkpoints } = self.control(MockResponseCommand::History).await?
        else {
            forge_harness::bail!("missing provider checkpoints")
        };
        Ok(checkpoints)
    }

    pub async fn decline_compaction(&mut self, explanation: &str) -> Result<()> {
        self.control(MockResponseCommand::DeclineCompaction {
            explanation: explanation.into(),
        })
        .await?;
        Ok(())
    }

    /// Reply to the next prompt with one final assistant message.
    pub async fn respond(&mut self, text: impl Into<String>) -> Result<()> {
        self.turn([step::response(text)]).await
    }

    /// Run these actions in order on the next prompt, then complete normally.
    pub async fn turn(&mut self, steps: impl IntoIterator<Item = TestPromptStep>) -> Result<()> {
        self.outcome(steps, TestPromptTerminal::Completed).await
    }

    /// Model a specific terminal outcome independently of actions already observed.
    pub async fn outcome(
        &mut self,
        steps: impl IntoIterator<Item = TestPromptStep>,
        terminal: TestPromptTerminal,
    ) -> Result<()> {
        self.enqueue(TestPromptScript {
            acceptance: Default::default(),
            steps: steps.into_iter().collect(),
            terminal,
        })
        .await
    }

    /// Acknowledge input only after emitting the terminal response, even when Stop intervenes.
    pub async fn acknowledge_after_response(
        &mut self,
        steps: impl IntoIterator<Item = TestPromptStep>,
    ) -> Result<()> {
        self.enqueue(TestPromptScript {
            acceptance: TestInputAcceptance::AfterResponse,
            steps: steps.into_iter().collect(),
            terminal: TestPromptTerminal::Completed,
        })
        .await
    }

    async fn enqueue(&mut self, script: TestPromptScript) -> Result<()> {
        self.control(MockResponseCommand::Script { script }).await?;
        Ok(())
    }
}
