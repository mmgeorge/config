//! Drive one transcript through the same open, sync and input requests as the editor.
use anyhow::{Context, Result};
use forge_buffer::{
    identity::{DocumentId, DocumentRevision, InputSequence, ViewId},
    input::DocumentInput,
    node::NodeState,
    patch::{BufferPatch, BufferSnapshot},
    width::WidthProfile,
};
use forge_harness::buffer::{NodeAction, NodeRequest, session::PresentationRequest};
use forge_harness_service::HarnessService;
use forge_protocol::outbound::MessageSender;
use forge_test::Test;
use serde::Deserialize;
use serde::de::{DeserializeOwned, IgnoredAny};
use std::sync::Arc;

/// The status pane accompanies both initial attachment and incremental sync.
#[derive(Deserialize)]
pub(crate) struct TranscriptUpdate {
    pub status: BufferSnapshot,
    #[serde(default)]
    pub patch: Vec<BufferPatch>,
    pub snapshot: Option<BufferSnapshot>,
}

pub(crate) struct Transcript {
    host: Arc<HarnessService>,
    sink: MessageSender,
    session: String,
    document: DocumentId,
    view: ViewId,
    width: WidthProfile,
}

impl Transcript {
    pub async fn open(test: &Test, width: WidthProfile) -> Result<Self> {
        let transcript = Self {
            host: test.client.service.clone(),
            sink: test.client.sink.clone(),
            session: test.session.clone(),
            document: DocumentId("transcript".into()),
            view: ViewId("transcript-view".into()),
            width,
        };
        transcript.attach().await?;
        Ok(transcript)
    }

    async fn call<T: DeserializeOwned>(&self, request: PresentationRequest) -> Result<T> {
        let reply = self
            .host
            .document(Some(self.session.clone()), request, &self.sink)
            .await?;
        Ok(serde_json::from_value(reply)?)
    }

    async fn attach(&self) -> Result<TranscriptUpdate> {
        self.call(PresentationRequest::Open {
            document: self.document.clone(),
            view: self.view.clone(),
            width: self.width.clone(),
        })
        .await
    }

    pub async fn reopen(&self) -> Result<TranscriptUpdate> {
        self.call::<IgnoredAny>(PresentationRequest::Close {
            document: self.document.clone(),
        })
        .await?;
        self.attach().await
    }

    pub async fn snapshot(&self) -> Result<BufferSnapshot> {
        self.call(PresentationRequest::Snapshot {
            document: self.document.clone(),
        })
        .await
    }

    pub async fn sync(&self, revision: DocumentRevision) -> Result<TranscriptUpdate> {
        self.call(PresentationRequest::Sync {
            document: self.document.clone(),
            revision,
        })
        .await
    }

    pub async fn expand(
        &self,
        frame: &BufferSnapshot,
        matches: impl Fn(&NodeState) -> bool,
    ) -> Result<()> {
        let node = frame
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| matches(node))
            .context("missing transcript heading")?;
        self.node(
            &node.id.0,
            node.generation,
            1,
            NodeAction::SetExpansion { expanded: true },
            80,
        )
        .await
    }

    pub async fn load_more(&self, section: &str, generation: u64, sequence: u64) -> Result<()> {
        self.node(section, generation, sequence, NodeAction::LoadMore, 40)
            .await
    }

    async fn node(
        &self,
        id: &str,
        generation: u64,
        sequence: u64,
        action: NodeAction,
        rows: usize,
    ) -> Result<()> {
        self.call::<IgnoredAny>(PresentationRequest::Node {
            request: NodeRequest {
                document: self.document.clone(),
                view: self.view.clone(),
                sequence,
                node: id.into(),
                generation,
                action,
                rows,
                width: self.width.clone(),
            },
        })
        .await?;
        Ok(())
    }

    pub async fn activate<T: DeserializeOwned>(
        &self,
        frame: &BufferSnapshot,
        block: &str,
    ) -> Result<T> {
        let leaf = frame
            .block
            .iter()
            .find(|item| item.id.0 == block)
            .with_context(|| format!("missing transcript block {block}"))?;
        let target = leaf
            .metadata
            .target
            .first()
            .context("missing transcript link")?;
        self.call(PresentationRequest::Input {
            input: DocumentInput {
                document: self.document.clone(),
                view: self.view.clone(),
                revision: frame.revision,
                sequence: InputSequence(1),
                action: "activate".into(),
                block: leaf.id.clone(),
                position: target.range.start,
                target: Some(target.id.clone()),
            },
        })
        .await
    }

    pub async fn select_agent(
        &self,
        sequence: u64,
        child: Option<&forge_harness::agent::AgentTask>,
    ) -> Result<BufferSnapshot> {
        self.call::<IgnoredAny>(PresentationRequest::SelectAgent {
            document: self.document.clone(),
            sequence,
            run_id: child.map(|task| task.agent_id.clone()),
            exchange_id: child.map(|task| task.id.clone()),
        })
        .await?;
        self.snapshot().await
    }
}

pub(crate) fn text(snapshot: &BufferSnapshot) -> String {
    snapshot
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n")
}
