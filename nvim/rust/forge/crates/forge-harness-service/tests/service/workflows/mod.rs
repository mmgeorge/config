use super::{Client, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::{exchange::ExchangeState, session::SessionStore, storage::SqliteStore};
use serde_json::{Value, json};
use std::time::Duration;

mod branches;
mod configuration;
mod delivery;
mod planning;
mod questions;
mod recovery;
mod review;
mod streaming;
mod tasks;

impl Client<'_> {
    pub(super) async fn state(&mut self, session: &str) -> Result<Value> {
        self.call(Some(session), "session.active.state.get", json!({}))
            .await
    }

    pub(super) async fn script(
        &mut self,
        session: &str,
        steps: Value,
        terminal: Value,
    ) -> Result<()> {
        self.mock(
            session,
            json!({"operation":"script", "script":{"steps": steps, "terminal": terminal}}),
        )
        .await?;
        Ok(())
    }

    pub(super) async fn hold(&mut self, session: &str) -> Result<String> {
        let result = self.mock(session, json!({"operation":"hold"})).await?;
        Ok(result["id"].as_str().context("missing hold")?.to_owned())
    }

    pub(super) async fn wait(&mut self, session: &str, id: &str) -> Result<Value> {
        self.mock(session, json!({"operation":"wait","id":id}))
            .await
    }

    pub(super) async fn release(&mut self, session: &str, id: &str) -> Result<()> {
        self.mock(session, json!({"operation":"release","id":id}))
            .await?;
        Ok(())
    }

    pub(super) async fn cancel_turn(&mut self, session: &str) -> Result<Value> {
        self.call(Some(session), "session.active.turn.cancel", json!({}))
            .await
    }
}
