//! Owner transitions observed through the service, native adapter and saved history.
use super::{Client, descriptor, install, service, settled};
use anyhow::{Context, Result};
use forge_harness::buffer::session::PresentationRequest;
use forge_provider_fixtures::EventFixtureProvider;
use serde_json::{Value, json};
use std::time::Duration;

impl Client<'_> {
    async fn stop(&mut self, session: &str, id: &str) -> Result<Value> {
        self.call(
            Some(session),
            "session.active.turn.cancel",
            json!({
                "operation_id": id, "restore_prompt_if_no_output": true
            }),
        )
        .await
    }

    async fn queue(&mut self, session: &str, id: &str, text: &str) -> Result<Value> {
        let result = self
            .call(
                Some(session),
                "session.active.input.apply",
                json!({
                    "id":id, "action":{"kind":"submit","message":{
                        "id":id,"text":text,"intent":"queue","attachments":[]
                    }}
                }),
            )
            .await?;
        anyhow::ensure!(result["error"].is_null(), "{result}");
        Ok(result["snapshot"].clone())
    }

    /// Expand the same folds the editor opens, using each current snapshot's generation.
    pub(super) async fn transcript(&self, session: &str) -> Result<String> {
        use forge_buffer::{
            identity::{DocumentId, ViewId},
            node::{NodeDisplay, NodeKind},
            patch::BufferSnapshot,
            width::WidthProfile,
        };
        let document = DocumentId("owner-transcript".into());
        let view = ViewId("owner-view".into());
        let width = WidthProfile::default();
        let call = |request| {
            self.service
                .document(Some(session.to_owned()), request, &self.sink)
        };
        call(PresentationRequest::Open {
            document: document.clone(),
            view: view.clone(),
            width: width.clone(),
        })
        .await?;
        let mut opened = std::collections::HashSet::new();
        let mut sequence = 0;
        let text = loop {
            let snapshot: BufferSnapshot = serde_json::from_value(
                call(PresentationRequest::Snapshot {
                    document: document.clone(),
                })
                .await?,
            )?;
            let folded = snapshot
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| {
                    matches!(
                        node.kind,
                        NodeKind::Exchange
                            | NodeKind::Thought
                            | NodeKind::ToolGroup
                            | NodeKind::Tool
                    ) && node.display != NodeDisplay::Full
                        && opened.insert(node.id.0.clone())
                });
            let Some(node) = folded else {
                break snapshot
                    .block
                    .iter()
                    .flat_map(|block| block.text.rows())
                    .collect::<Vec<_>>()
                    .join("\n");
            };
            sequence += 1;
            call(serde_json::from_value(json!({
                "operation":"node", "document":document, "view":view, "sequence":sequence,
                "node":node.id.0, "generation":node.generation, "action":"set_expansion",
                "expanded":true, "rows":64, "width":width,
            }))?)
            .await?;
        };
        call(PresentationRequest::Close { document }).await?;
        Ok(text)
    }
}

mod approval;
mod dispatch;
mod permission;
mod steering;
mod stop;
