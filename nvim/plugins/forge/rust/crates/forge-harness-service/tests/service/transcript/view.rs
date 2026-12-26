//! Drive one transcript through the same open, sync and input requests as the editor.
use forge_buffer::{
    block::{BufferBlock, TextPosition},
    identity::{DocumentId, DocumentRevision, InputSequence, ViewId},
    input::DocumentInput,
    node::NodeState,
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::error::{Context, Result};
use forge_harness::session::timeline::{OpenedTranscript, TranscriptSync, ViewReply, ViewRequest};
use forge_harness_service::{HarnessService, SessionViewReply};
use forge_test::SessionFixture;
use forge_transcript::action::TranscriptAction;
use forge_transcript::nodes::{NodeAction, NodeRequest};
use std::sync::Arc;

pub(crate) struct Transcript {
    host: Arc<HarnessService>,
    session: String,
    document: DocumentId,
    view: ViewId,
    width: WidthProfile,
    last_status_text: std::sync::Mutex<String>,
}

impl Transcript {
    pub(crate) async fn open(test: &SessionFixture, width: WidthProfile) -> Result<Self> {
        let transcript = Self {
            host: test.client.service.clone(),
            session: test.session.clone(),
            document: DocumentId("transcript".into()),
            view: ViewId("transcript-view".into()),
            width,
            last_status_text: std::sync::Mutex::new(String::new()),
        };
        transcript.attach().await?;
        Ok(transcript)
    }

    /// Send a typed request to the session's document service.
    pub(super) async fn call(&self, request: ViewRequest) -> Result<SessionViewReply> {
        self.host
            .document(Some(self.session.clone()), request)
            .await
    }

    async fn attach(&self) -> Result<OpenedTranscript> {
        let reply = self
            .call(ViewRequest::Open {
                document: self.document.clone(),
                view: self.view.clone(),
                width: self.width.clone(),
            })
            .await?;
        let SessionViewReply::Transcript(ViewReply::Open(opened)) = reply else {
            forge_harness::error::bail!("expected an open transcript")
        };
        *self.last_status_text.lock().unwrap() = text(&opened.status);
        Ok(*opened)
    }

    pub(crate) async fn reopen(&self) -> Result<OpenedTranscript> {
        self.call(ViewRequest::Close {
            document: self.document.clone(),
        })
        .await?;
        self.attach().await
    }

    /// Change the viewport before applying pending highlights.
    pub(crate) async fn resize(&self, width: WidthProfile) -> Result<()> {
        self.call(ViewRequest::Resize {
            document: self.document.clone(),
            view: self.view.clone(),
            width,
        })
        .await?;
        Ok(())
    }

    pub(crate) async fn snapshot(&self) -> Result<BufferSnapshot> {
        self.snapshot_reply().await?.into_snapshot()
    }

    /// Read the frame with any options the host returns for recovery.
    pub(super) async fn snapshot_reply(&self) -> Result<SessionViewReply> {
        self.call(ViewRequest::Snapshot {
            document: self.document.clone(),
        })
        .await
    }

    /// Address a row and its target at the revision the editor saw.
    pub(super) fn input_at(
        &self,
        frame: &BufferSnapshot,
        sequence: u64,
        block: &BufferBlock,
        position: TextPosition,
        action: impl Into<String>,
    ) -> DocumentInput {
        DocumentInput {
            document: self.document.clone(),
            view: self.view.clone(),
            revision: frame.revision,
            sequence: InputSequence(sequence),
            action: action.into(),
            block: block.id.clone(),
            position,
            target: block.target_at(position).cloned(),
        }
    }

    pub(crate) async fn suggest_source(&self, path: &str, source: &str) -> Result<BufferSnapshot> {
        self.call(ViewRequest::SuggestionRefresh {
            document: self.document.clone(),
            path: path.into(),
            source: Some(source.into()),
            applied: None,
        })
        .await?;
        self.highlight().await
    }

    pub(crate) async fn highlight(&self) -> Result<BufferSnapshot> {
        self.call(ViewRequest::Highlight {
            document: self.document.clone(),
        })
        .await?;
        self.snapshot().await
    }

    pub(crate) async fn sync(&self, revision: DocumentRevision) -> Result<TranscriptSync> {
        let synced = self
            .call(ViewRequest::Sync {
                document: self.document.clone(),
                revision,
            })
            .await?
            .into_sync()?;
        if let Some(status) = &synced.status {
            *self.last_status_text.lock().unwrap() = text(status);
        }
        Ok(synced)
    }

    pub(crate) async fn status_text(&self, revision: DocumentRevision) -> Result<String> {
        self.sync(revision).await?;
        Ok(self.current_status_text())
    }

    pub(crate) fn current_status_text(&self) -> String {
        self.last_status_text.lock().unwrap().clone()
    }

    pub(crate) async fn expand(
        &self,
        frame: &BufferSnapshot,
        sequence: u64,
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
            sequence,
            NodeAction::SetExpansion { expanded: true },
            80,
        )
        .await
    }

    /// Open every closed heading, including those that only appear once their parent opens.
    pub(crate) async fn expand_all(&self) -> Result<BufferSnapshot> {
        let mut opened = std::collections::HashSet::new();
        for sequence in 1.. {
            let frame = self.snapshot().await?;
            let closed = frame
                .block
                .iter()
                .filter(|block| block.metadata.section.iter().any(|section| !section.open))
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| opened.insert(node.id.clone()));
            let Some(node) = closed else {
                return Ok(frame);
            };
            self.expand(&frame, sequence, |candidate| candidate.id == node.id)
                .await?;
        }
        unreachable!("the transcript has finitely many headings")
    }

    pub(crate) async fn load_more(
        &self,
        section: &str,
        generation: u64,
        sequence: u64,
    ) -> Result<()> {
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
        self.call(ViewRequest::Node {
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

    pub(crate) async fn activate(
        &self,
        frame: &BufferSnapshot,
        block: &str,
        sequence: u64,
    ) -> Result<TranscriptAction> {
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
        let reply = self
            .call(ViewRequest::Input {
                input: self.input_at(frame, sequence, leaf, target.range.start, "activate"),
            })
            .await?;
        let SessionViewReply::Transcript(ViewReply::Action(action)) = reply else {
            forge_harness::bail!("expected a transcript action")
        };
        Ok(*action)
    }

    /// Follow the exact child action exposed by a historical or live timeline row.
    pub(crate) async fn follow_child(
        &self,
        action: TranscriptAction,
        sequence: u64,
    ) -> Result<BufferSnapshot> {
        let TranscriptAction::AgentExchange {
            session_id,
            exchange_id,
        } = action
        else {
            forge_harness::bail!("expected a child transcript action")
        };
        self.call(ViewRequest::SelectAgent {
            document: self.document.clone(),
            sequence,
            run_id: Some(session_id),
            exchange_id: Some(exchange_id),
        })
        .await?;
        self.snapshot().await
    }

    pub(crate) async fn select_main(&self, sequence: u64) -> Result<BufferSnapshot> {
        self.call(ViewRequest::SelectAgent {
            document: self.document.clone(),
            sequence,
            run_id: None,
            exchange_id: None,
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
