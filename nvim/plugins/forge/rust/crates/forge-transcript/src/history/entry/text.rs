//! Load pinned message previews and render them with the shared message blocks.

use std::sync::Arc;

use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_history::reader::HistoryReader;
use forge_history::timeline::{
    Body,
    exchange::{Opening, TimelineExchange},
};

use crate::{
    blocks,
    error::{Context, Result},
    render::RenderedEntry,
    saved::{DocumentTextBody, DocumentTextRole},
    sections::PAGE_BYTES,
};

/// Pinned opening and response selected for display.
pub(super) struct ExchangeText {
    pub(super) opening: Option<DocumentTextBody>,
    pub(super) response: Option<(DocumentTextBody, i64)>,
}

impl ExchangeText {
    /// Prepare the exchange's authored opening and settled response.
    pub(super) fn load(record: &TimelineExchange, mut source: TextSource<'_, '_>) -> Result<Self> {
        let opening = if matches!(record.opening.opening, Opening::Prompt { .. }) {
            record
                .opening_body()?
                .map(|body| {
                    let mut text = source.load(body, DocumentTextRole::Prompt)?;
                    text.access_label = record.access_label().map(str::to_owned);
                    Ok::<_, crate::TranscriptError>(text)
                })
                .transpose()?
        } else {
            None
        };
        let response = record
            .response_body()?
            .map(|(body, at_ms)| {
                let text = source.load(body, DocumentTextRole::Response)?;
                Ok::<_, crate::TranscriptError>((text, at_ms))
            })
            .transpose()?;
        Ok(Self { opening, response })
    }
}

/// Decide where to load the prefix of an addressed message.
pub(super) enum TextSource<'a, 'snapshot> {
    /// Prefixes captured in the window's summary query.
    Window {
        opening: Option<Vec<u8>>,
        response: Option<Vec<u8>>,
    },
    /// Load a visible preview under the caller's snapshot.
    Preview(&'a HistoryReader<'snapshot>),
}

impl TextSource<'_, '_> {
    pub(super) fn load(
        &mut self,
        body: Body<'_>,
        role: DocumentTextRole,
    ) -> Result<DocumentTextBody> {
        let byte_end = body.byte_end.context("saved text has no pinned extent")?;
        let stream_id = body.stream_id;
        let bytes = match self {
            Self::Window { opening, response } => {
                let bytes = match role {
                    DocumentTextRole::Prompt => opening.take(),
                    DocumentTextRole::Response => response.take(),
                    DocumentTextRole::Commentary => {
                        unreachable!("the window selects only opening and response previews");
                    }
                };
                Arc::from(bytes.context("saved text omitted from its batch")?)
            }
            Self::Preview(reader) => reader.text_page(body, 0, PAGE_BYTES)?.content.into(),
        };
        Ok(DocumentTextBody::new(stream_id, byte_end, bytes, role))
    }
}

pub(super) fn render(
    body: DocumentTextBody,
    id: BlockId,
    exchange_id: &str,
    width: &WidthProfile,
    suggestion_prompt: Option<&str>,
) -> Result<RenderedEntry> {
    use crate::message::MarkdownRole;
    use forge_buffer::identity::FoldId;
    use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};

    let text = body.text()?;
    let mut entry = match body.role {
        DocumentTextRole::Response | DocumentTextRole::Commentary => {
            let response = matches!(body.role, DocumentTextRole::Response);
            let node = (response || body.has_more()).then(|| {
                let mut node =
                    NodeState::new(FoldId(id.0.clone()), NodeKind::Message, NodeDisplay::Full);
                node.more = body.has_more();
                if response {
                    node.lifecycle = NodeLifecycle::Live;
                }
                node
            });
            let role = if response {
                MarkdownRole::Response
            } else {
                MarkdownRole::Commentary
            };
            RenderedEntry::saved_markdown(
                id.clone(),
                text,
                role,
                node,
                exchange_id,
                width,
                suggestion_prompt,
            )?
        }
        DocumentTextRole::Prompt => {
            let mut block =
                blocks::prompt_with_access(id.clone(), text, body.access_label.as_deref())?;
            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
            let node = block
                .metadata
                .node
                .as_mut()
                .context("retained prompt has no message node")?;
            node.more = body.has_more();
            RenderedEntry::saved_block(block, width, true)?
        }
    };
    entry.text_body.insert(id, body);
    Ok(entry)
}
