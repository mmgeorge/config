//! Queue behavior for the next provider invocation in a specific session.
use super::step;
use crate::client::Client;
use anyhow::{Context, Result};
use forge_provider_api::testing::TestHoldId;
use forge_provider_api::testing::{
    TestControlCommand, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
};

pub struct ProviderTurn<'a> {
    pub(crate) client: &'a mut Client,
    pub(crate) session: &'a str,
}

impl ProviderTurn<'_> {
    async fn control(&mut self, command: TestControlCommand) -> Result<serde_json::Value> {
        self.client
            .mock(self.session, serde_json::to_value(command)?)
            .await
    }

    pub async fn hold_interrupt(&mut self) -> Result<()> {
        self.control(TestControlCommand::HoldInterrupt).await?;
        Ok(())
    }

    pub async fn hold_steer(&mut self) -> Result<()> {
        self.control(TestControlCommand::HoldSteer).await?;
        Ok(())
    }

    pub async fn hold_rewind(&mut self) -> Result<String> {
        let result = self.control(TestControlCommand::HoldRewind).await?;
        Ok(result["id"]
            .as_str()
            .context("missing rewind hold")?
            .to_owned())
    }

    pub async fn cancel_hold(&mut self, id: &str) -> Result<()> {
        self.control(TestControlCommand::Cancel {
            id: TestHoldId::new(id)?,
        })
        .await?;
        Ok(())
    }

    pub async fn history(&mut self) -> Result<serde_json::Value> {
        self.control(TestControlCommand::History).await
    }

    pub async fn decline_compaction(&mut self, explanation: &str) -> Result<()> {
        self.control(TestControlCommand::DeclineCompaction {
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
        self.control(TestControlCommand::Script { script }).await?;
        Ok(())
    }
}
