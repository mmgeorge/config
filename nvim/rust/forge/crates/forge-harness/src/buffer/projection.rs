use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use forge_buffer::block::{
    BlockAnchor, BufferBlock, ContentLayout, Decoration, FoldRange, TargetRange, TextChunk,
    TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::markdown::MarkdownLinkKind;
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::{LayoutWidth, WidthProfile};
use serde::Serialize;

use crate::exchange::{
    ConversationSection, Exchange, ExchangeActivity, ExchangeNode, ExchangeState, ToolClock,
};
use crate::session::state_machine::{ExecutionStatus, SessionPhase, WorkflowActivity};
use crate::timeline::{SessionEventKind, TimelineEntry};

use super::changes::ChangeTree;
use super::document::TranscriptEntry;
use super::tool::ToolOutputView;
use super::transcript::TranscriptRenderer;

mod checks;
pub(crate) use checks::CheckRunFacts;

#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TranscriptAction {
    Question {
        question_set_id: String,
    },
    Tool {
        call_id: super::identity::DisplayId,
    },
    Diff {
        text: String,
        #[serde(skip)]
        syntax: bool,
        #[serde(skip)]
        checkpoint: Option<SavedCheckpoint>,
    },
    CheckpointDiff {
        #[serde(skip)]
        source: crate::storage::IndexedCheckpointDiff,
    },
    ProviderChanges {
        #[serde(skip)]
        source: crate::storage::IndexedFileChanges,
    },
    IndexedPlanPatch {
        #[serde(skip)]
        source: crate::storage::IndexedPlanPatch,
    },
    File {
        path: String,
        line: usize,
        #[serde(skip_serializing_if = "Option::is_none")]
        column: Option<usize>,
    },
    Quickfix {
        title: String,
        items: Vec<QuickfixItem>,
    },
    Declaration {
        plan_id: String,
        revision: u32,
        path: String,
        baseline: bool,
        document: bool,
        line: usize,
    },
    Plan {
        plan_id: String,
        revision: Option<u32>,
    },
    Agent {
        run_id: String,
    },
    Session {
        session_id: String,
    },
    Url {
        url: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        column: Option<usize>,
    },
    /// Resolve the captured transcript column when the editor activates a verified row.
    #[serde(skip)]
    SourceLine {
        url: String,
        prefix: usize,
    },
}

/// Preserve diagnostic locations and severity for the editor's quickfix list.
#[derive(Clone, Debug, Serialize)]
pub struct QuickfixItem {
    pub path: String,
    pub line: Option<usize>,
    pub column: Option<usize>,
    pub message: String,
    pub severity: crate::checks::adapter::events::Severity,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SavedCheckpoint {
    pub session_id: String,
    pub before: String,
    pub after: String,
}

pub(crate) struct RetainedFileChange {
    pub entry: ProjectedEntry,
    pub state: crate::turn::ToolState,
    pub failed: bool,
}

pub struct ProjectedEntry {
    pub(super) status: super::status::StatusProjection,
    pub(crate) workspace_error: Option<String>,
    pub entry: TranscriptEntry,
    pub prompt: Vec<BlockId>,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub tool: HashMap<super::identity::DisplayId, ToolOutputView>,
    pub(crate) text_body: HashMap<BlockId, crate::storage::DocumentTextBody>,
    pub(super) tool_groups: HashMap<String, ToolGroupSummary>,
    pub(super) exchange_headings: HashMap<String, ExchangeHeading>,
    pub(super) message_tail: HashMap<BlockId, super::message::MessageTail>,
    pub(super) response_tail: Option<ResponseTail>,
    pub(super) checklist_tail: Option<ChecklistTail>,
    pub(super) activity_tail: Option<ActivityTail>,
    pub(crate) syntax: HashMap<TargetId, super::syntax::MarkdownSyntax>,
}

/// Record the vacant response slot at the end of a transcript entry.
pub(super) struct ResponseTail {
    pub(super) section_id: String,
    /// A split section can use this slot only for the turn that owned its recorded activity.
    pub(super) turn_id: Option<String>,
    pub(super) order: usize,
}

/// A provider checklist slot that can change presence without moving later root nodes.
pub(super) struct ChecklistTail {
    pub section_id: String,
    pub after: BlockId,
    pub order: usize,
}

/// A terminal activity section that accepts source-tail prose without displacing siblings.
pub(super) struct ActivityTail {
    pub section_id: String,
    pub next_order: usize,
}

impl ProjectedEntry {
    /// Preserve the answered-question heading and one owned branch for every recorded reply.
    pub(crate) fn retained_answered_questions(
        width: &WidthProfile,
        exchange_id: &str,
        id: BlockId,
        answers: &[RetainedQuestionAnswer],
    ) -> Result<Self> {
        let first = answers
            .first()
            .context("answered question group is empty")?;
        let renderer = TranscriptRenderer::new(width)?;
        let noun = if answers.len() == 1 {
            "question"
        } else {
            "questions"
        };
        let mut heading = renderer.literal(
            id.clone(),
            &format!("▸ Answered {} {noun}", answers.len()),
            0,
        )?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        TranscriptRenderer::heading_marker(&mut heading, "ForgeHarnessPrompt");
        heading.metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: heading.text.row_count(),
                    column: 0,
                },
            },
            capture: "ForgeHarnessPrompt".into(),
            priority: 100,
        });
        let mut projected = Self::retained_block(heading, width, true)?;
        retained_question_action(&mut projected, TargetId(id.0.clone()), &first.question_set);
        for answer in answers {
            let branch = format!("{}:question:{}", id.0, answer.question.id);
            let mut question =
                renderer.literal(BlockId(branch.clone()), &answer.question.question, 2)?;
            question.metadata.transcript_exchange = Some(exchange_id.to_owned());
            let mut question = Self::retained_block(question, width, false)?;
            retained_question_action(
                &mut question,
                TargetId(branch.clone()),
                &answer.question_set,
            );
            projected.retain_rows([question]);
            for (index, option) in answer.question.options.iter().enumerate() {
                let mut block = renderer.literal(
                    BlockId(format!("{branch}:option:{index}")),
                    &format!("○ {}: {}", option.label, option.description),
                    4,
                )?;
                block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                projected.retain_rows([Self::retained_block(block, width, false)?]);
            }
            let mut reply = renderer.literal(
                BlockId(format!("{branch}:answer")),
                &format!("● You answered: {}", answer.answer),
                4,
            )?;
            reply.metadata.transcript_exchange = Some(exchange_id.to_owned());
            TranscriptRenderer::heading_marker(&mut reply, "ForgeHarnessPrompt");
            projected.retain_rows([Self::retained_block(reply, width, true)?]);
        }
        Self::retained_fold(&mut projected.entry.block, 0, NodeKind::Group)?;
        Ok(projected)
    }

    /// Project durable prose through the same Markdown links and source-decoration pipeline as live prose.
    pub(crate) fn retained_prose(
        id: BlockId,
        text: &str,
        role: MarkdownRole,
        node: Option<NodeState>,
        exchange_id: &str,
        width: &WidthProfile,
    ) -> Result<Self> {
        let mut rendered = render_message(&id, text, Some(role), 2, width, &Default::default())?;
        rendered.block.metadata.node = node;
        rendered.block.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut entry = Self::retained_block(rendered.block, width, false)?;
        entry.action = rendered.action;
        entry.syntax = rendered.syntax;
        Ok(entry)
    }

    /// Render a Plan artifact's persisted heading and retain its exact submitted patch address.
    pub(crate) fn retained_plan_patch(
        width: &WidthProfile,
        exchange_id: &str,
        id: String,
        label: &str,
        stats: forge_diff::patch::PatchStats,
        source: crate::storage::IndexedPlanPatch,
    ) -> Result<Self> {
        Self::retained_patch(
            width,
            exchange_id,
            id,
            label,
            source.subject(),
            stats,
            TranscriptAction::IndexedPlanPatch { source },
        )
    }

    /// Render the current parent name and keep navigation tied to its durable session ID.
    pub(crate) fn retained_fork_origin(
        width: &WidthProfile,
        session_id: &str,
        parent_id: String,
        parent_name: &str,
    ) -> Result<Self> {
        let id = format!("{session_id}:fork-origin");
        let name = if parent_name.trim().is_empty() {
            parent_id.as_str()
        } else {
            parent_name
        };
        let mut block = TranscriptRenderer::new(width)?.literal(
            BlockId(id.clone()),
            &format!("◇ Forked from {name}"),
            2,
        )?;
        let heading_rows = block.text.row_count();
        TranscriptRenderer::prepare_event(&mut block, heading_rows);
        let target = TargetId(id);
        let range = super::changes::whole_block(&block);
        block.metadata.target.push(TargetRange {
            id: target.clone(),
            range,
        });
        let mut projected = Self::retained_block(block, width, false)?;
        projected.action.insert(
            target,
            TranscriptAction::Session {
                session_id: parent_id,
            },
        );
        Ok(projected)
    }

    /// Retain the Edits heading and defer its saved checkpoint sources until expansion.
    pub(crate) fn retained_edits(
        width: &WidthProfile,
        exchange_id: &str,
        stats: forge_diff::patch::PatchStats,
        source: crate::storage::IndexedCheckpointDiff,
    ) -> Result<Self> {
        Self::retained_patch(
            width,
            exchange_id,
            format!("{exchange_id}:results:changes"),
            "Edits",
            "file",
            stats,
            TranscriptAction::CheckpointDiff { source },
        )
    }

    /// Retain the native file-change summary and defer its reported operations.
    pub(crate) fn retained_file_changes(
        width: &WidthProfile,
        exchange_id: &str,
        call_id: super::identity::DisplayId,
        summary: crate::storage::EditsSummary,
        source: crate::storage::IndexedFileChanges,
    ) -> Result<Self> {
        Self::retained_reported_changes(
            width,
            exchange_id,
            format!("{call_id}:changes"),
            "Changed",
            summary,
            source,
        )
    }

    /// Keep the host callback heading stable across settlement and defer its patch.
    pub(crate) fn retained_host_file_changes(
        width: &WidthProfile,
        exchange_id: &str,
        id: String,
        summary: crate::storage::EditsSummary,
        source: crate::storage::IndexedFileChanges,
    ) -> Result<Self> {
        Self::retained_reported_changes(
            width,
            exchange_id,
            id,
            "Host file changes",
            summary,
            source,
        )
    }

    fn retained_reported_changes(
        width: &WidthProfile,
        exchange_id: &str,
        id: String,
        label: &str,
        summary: crate::storage::EditsSummary,
        source: crate::storage::IndexedFileChanges,
    ) -> Result<Self> {
        let action = TranscriptAction::ProviderChanges { source };
        match summary {
            crate::storage::EditsSummary::Compared {
                files,
                additions,
                deletions,
            } => {
                let stats = forge_diff::patch::PatchStats {
                    file_count: files,
                    additions,
                    deletions,
                };
                Self::retained_patch(width, exchange_id, id, label, "file", stats, action)
            }
            crate::storage::EditsSummary::Unavailable { reason } => {
                let target = TargetId(id.clone());
                let mut block = TranscriptRenderer::new(width)?.literal(
                    BlockId(id),
                    &format!("◇ {label}: preview unavailable ({reason})"),
                    2,
                )?;
                block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                TranscriptRenderer::heading_marker(&mut block, "Normal");
                let range = super::changes::whole_block(&block);
                block.metadata.target.push(TargetRange {
                    id: target.clone(),
                    range,
                });
                let mut projected = Self::retained_block(block, width, false)?;
                projected.action.insert(target, action);
                Ok(projected)
            }
        }
    }

    fn retained_patch(
        width: &WidthProfile,
        exchange_id: &str,
        id: String,
        label: &str,
        unit: &str,
        stats: forge_diff::patch::PatchStats,
        action: TranscriptAction,
    ) -> Result<Self> {
        let target = TargetId(id.clone());
        let renderer = TranscriptRenderer::new(width)?;
        let mut heading = super::changes::summary_heading(
            &renderer,
            BlockId(id.clone()),
            label,
            unit,
            "",
            stats,
        )?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let range = super::changes::whole_block(&heading);
        heading.metadata.target.push(TargetRange {
            id: target.clone(),
            range,
        });
        let mut projected = Self::retained_block(heading, width, false)?;
        projected.entry.block.push(BufferBlock {
            id: BlockId(format!("{id}:unloaded")),
            text: Default::default(),
            metadata: Default::default(),
        });
        Self::retained_fold(&mut projected.entry.block, 0, NodeKind::Changes)?;
        TranscriptRenderer::fold_marker(&mut projected.entry.block[0]);
        TranscriptRenderer::resolve_marker(&mut projected.entry.block[0])?;
        projected.action.insert(target, action);
        Ok(projected)
    }

    /// Identify a retained tool row before it is inserted into its group.
    pub(crate) fn retains_tool(&self) -> bool {
        !self.tool.is_empty()
    }

    /// Render the loaded calls under the stable fold for their original activity boundary.
    pub(crate) fn retained_tool_group(
        width: &WidthProfile,
        exchange_id: &str,
        boundary: i64,
        rows: impl IntoIterator<Item = Self>,
    ) -> Result<Self> {
        let id = format!("history-tools:{boundary}");
        let renderer = TranscriptRenderer::new(width)?;
        let mut heading = renderer.literal(BlockId(id.clone()), "Tools", 0)?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut group = Self::retained_block(heading, width, false)?;
        group.retain_rows(rows);
        for output in group.tool.values_mut() {
            output.group.clone_from(&id);
        }
        Self::retained_fold(&mut group.entry.block, 0, NodeKind::ToolGroup)?;
        refresh_retained_tool_labels(&mut group.entry.block, width, |id| group.tool.get(&id))?;
        Ok(group)
    }

    pub(crate) fn retained_file_change_group(
        width: &WidthProfile,
        exchange_id: &str,
        boundary: i64,
        changes: Vec<RetainedFileChange>,
    ) -> Result<Self> {
        use crate::turn::ToolState;

        let running = changes
            .iter()
            .filter(|change| change.state == ToolState::Running)
            .count();
        let denied = changes
            .iter()
            .filter(|change| change.state == ToolState::Denied)
            .count();
        let unsuccessful = changes
            .iter()
            .filter(|change| {
                !matches!(change.state, ToolState::Running | ToolState::Denied)
                    && (change.failed || change.state != ToolState::Completed)
            })
            .count();
        let label = file_change_group_status(changes.len(), running, denied, unsuccessful);
        let id = BlockId(format!("history-edits:{boundary}"));
        let mut heading = TranscriptRenderer::new(width)?.literal(id, &label, 0)?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut group = Self::retained_block(heading, width, false)?;
        group.retain_rows(changes.into_iter().map(|change| change.entry));
        super::layout::nest_retained(&mut group.entry.block[1..], 2)?;
        Self::retained_fold(&mut group.entry.block, 0, NodeKind::Changes)?;
        TranscriptRenderer::heading_marker(&mut group.entry.block[0], "Normal");
        Ok(group)
    }

    pub(crate) fn nest_retained(&mut self, from: usize) -> Result<()> {
        super::layout::nest_retained(&mut self.entry.block[from..], 2)
    }

    /// Join indexed rows into the document owner for their exchange.
    pub(crate) fn retain_rows(&mut self, rows: impl IntoIterator<Item = Self>) {
        for mut row in rows {
            self.entry.block.append(&mut row.entry.block);
            self.prompt.append(&mut row.prompt);
            self.action.extend(row.action);
            self.tool.extend(row.tool);
            self.text_body.extend(row.text_body);
            self.syntax.extend(row.syntax);
        }
    }

    /// Attach a retained fold to its stable heading and last loaded block.
    pub(crate) fn retained_fold(
        blocks: &mut [BufferBlock],
        heading: usize,
        kind: NodeKind,
    ) -> Result<()> {
        let end = blocks.last().context("retained section has no blocks")?;
        let end = BlockAnchor {
            block: end.id.clone(),
            position: TextPosition {
                row: end.text.row_count(),
                column: 0,
            },
        };
        let heading = &mut blocks[heading];
        let id = FoldId(heading.id.0.clone());
        let open = kind == NodeKind::Exchange;
        heading.metadata.fold.retain(|fold| fold.id != id);
        heading.metadata.fold.push(FoldRange {
            id: id.clone(),
            start: TextPosition {
                row: heading.text.row_count(),
                column: 0,
            },
            end,
            closed: !open,
            heading_start: Some(BlockAnchor {
                block: heading.id.clone(),
                position: TextPosition { row: 0, column: 0 },
            }),
            collapsed_suffix: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        heading.metadata.node.get_or_insert_with(|| {
            NodeState::new(
                id,
                kind,
                if open {
                    NodeDisplay::Full
                } else {
                    NodeDisplay::Heading
                },
            )
        });
        super::nodes::link(blocks);
        Ok(())
    }

    /// Register an indexed tool with the ordinary fold and output action.
    pub(crate) fn retained_tool(
        width: &WidthProfile,
        exchange_id: &str,
        call_id: super::identity::DisplayId,
        call: &crate::turn::ToolCall,
        mut output: ToolOutputView,
        outcome: Option<String>,
    ) -> Result<Self> {
        let id = format!("{call_id}:tool");
        let target = TargetId(id.clone());
        let instant = crate::turn::ToolInstant::wall(0);
        let renderer = TranscriptRenderer::new(width)?;
        let mut heading = renderer.tool_header(
            BlockId(id.clone()),
            target.clone(),
            super::transcript::ToolHeading::of(call, instant, false),
        )?;
        let preview = BlockId(format!("{call_id}:preview"));
        let hidden = BlockId(format!("{call_id}:hidden"));
        heading.metadata.fold.push(FoldRange {
            id: FoldId(id.clone()),
            start: TextPosition { row: 0, column: 0 },
            end: BlockAnchor {
                block: hidden.clone(),
                position: TextPosition { row: 0, column: 0 },
            },
            closed: true,
            heading_start: None,
            collapsed_suffix: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        let mut node = NodeState::new(FoldId(id), NodeKind::Tool, NodeDisplay::Heading);
        node.lifecycle = if call.state() == crate::turn::ToolState::Running {
            NodeLifecycle::Live
        } else {
            NodeLifecycle::Settled
        };
        heading.metadata.node = Some(node);
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        TranscriptRenderer::fold_marker(&mut heading);
        let mut entry = Self::retained_block(heading, width, false)?;
        for id in [preview, hidden] {
            entry.entry.block.push(BufferBlock {
                id,
                text: Default::default(),
                metadata: Default::default(),
            });
        }
        super::nodes::link(&mut entry.entry.block);
        output.heading(call, instant);
        output.conclude(
            outcome.filter(|_| call.state() != crate::turn::ToolState::Denied),
            None,
        );
        entry
            .action
            .insert(target, TranscriptAction::Tool { call_id });
        entry.tool.insert(call_id, output);
        Ok(entry)
    }

    /// Finish a history block with the same layout preparation used by the live timeline.
    pub(crate) fn retained_block(
        mut block: BufferBlock,
        width: &WidthProfile,
        prompt: bool,
    ) -> Result<Self> {
        TranscriptRenderer::resolve_marker(&mut block)?;
        super::layout::materialize(&mut block)?;
        super::message::prepare(&mut block, width)?;
        let prompt = prompt.then(|| block.id.clone()).into_iter().collect();
        Ok(Self {
            status: super::status::StatusProjection::Unchanged,
            workspace_error: None,
            entry: TranscriptEntry {
                id: block.id.0.clone(),
                block: vec![block],
            },
            prompt,
            action: HashMap::new(),
            tool: HashMap::new(),
            text_body: HashMap::new(),
            tool_groups: HashMap::new(),
            exchange_headings: HashMap::new(),
            message_tail: HashMap::new(),
            response_tail: None,
            checklist_tail: None,
            activity_tail: None,
            syntax: HashMap::new(),
        })
    }

    pub(super) fn require_workspace_preview(&self) -> Result<()> {
        if let Some(error) = &self.workspace_error {
            anyhow::bail!("Edits preview failed, retaining the previous document: {error}");
        }
        Ok(())
    }
}

/// Retain an answered question's original action and authored response.
pub(crate) struct RetainedQuestionAnswer {
    pub(crate) question_set: String,
    pub(crate) question: crate::plan::PlanQuestion,
    pub(crate) answer: String,
}

/// Attach the original question action to an answered opening's stable heading.
pub(crate) fn retained_question_action(
    entry: &mut ProjectedEntry,
    target: TargetId,
    question_set_id: &str,
) {
    let block = &mut entry.entry.block[0];
    let range = super::changes::whole_block(block);
    block.metadata.target.push(TargetRange {
        id: target.clone(),
        range,
    });
    entry.action.insert(
        target,
        TranscriptAction::Question {
            question_set_id: question_set_id.to_owned(),
        },
    );
}

/// Refresh Tools headings from the materialized calls under their original fold.
fn refresh_retained_tool_labels<'tool>(
    blocks: &mut [BufferBlock],
    width: &WidthProfile,
    output: impl Fn(super::identity::DisplayId) -> Option<&'tool ToolOutputView>,
) -> Result<()> {
    let mut calls = HashMap::<FoldId, Vec<&crate::turn::ToolCall>>::new();
    for block in blocks.iter() {
        let Some(node) = block
            .metadata
            .node
            .as_ref()
            .filter(|node| node.kind == NodeKind::Tool)
        else {
            continue;
        };
        if let Some(group) = &node.parent
            && let Some((call, _)) = super::identity::DisplayId::from_node(&node.id.0)
                .and_then(&output)
                .and_then(ToolOutputView::header)
        {
            calls.entry(group.clone()).or_default().push(call);
        }
    }
    for block in blocks {
        let Some(node) = block
            .metadata
            .node
            .as_ref()
            .filter(|node| node.kind == NodeKind::ToolGroup)
        else {
            continue;
        };
        let Some(group) = calls.remove(&node.id) else {
            continue;
        };
        let summary = ToolGroupSummary::of_calls(group, false, false);
        let mut replacement = summary.refresh(block, width, crate::turn::ToolInstant::wall(0))?;
        if let Some(fold) = replacement.metadata.fold.first_mut() {
            fold.start.row = replacement.text.row_count();
        }
        *block = replacement;
    }
    Ok(())
}

pub(super) struct ProjectedMessage {
    pub block: BufferBlock,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub syntax: HashMap<TargetId, super::syntax::MarkdownSyntax>,
    pub message_tail: Option<super::message::MessageTail>,
}

pub(super) struct ProjectedToolAppend {
    pub block: Vec<BufferBlock>,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub call: super::identity::DisplayId,
    pub output: ToolOutputView,
}

/// A bounded activity subtree that fills an exchange section's empty tail.
pub(super) struct ProjectedToolGroup {
    pub branch: ProjectedToolAppend,
    pub group_id: String,
    pub group: ToolGroupSummary,
    pub heading: Option<ExchangeHeading>,
}

pub(super) enum FirstToolGroup<'section, 'tool> {
    EmptyActivity(&'section ExchangeNode),
    Commentary(crate::exchange::ThoughtCall<'tool>),
}

struct TimelineRenderer<'profile> {
    excerpts: &'profile super::source_excerpt::ExcerptCache,
    workspace_error: Option<String>,
    display: super::identity::DisplayProjection<'profile>,
    width: LayoutWidth<'profile>,
    margin: RenderMargin,
    now_ms: i64,
    block: Vec<RenderBlock>,
    prompt: Vec<BlockId>,
    action: HashMap<TargetId, TranscriptAction>,
    tool: HashMap<super::identity::DisplayId, ToolOutputView>,
    tool_groups: HashMap<String, ToolGroupSummary>,
    exchange_headings: HashMap<String, ExchangeHeading>,
    message_tail: HashMap<BlockId, super::message::MessageTail>,
    response_tail: Option<String>,
    checklist_tail: Option<(String, BlockId, usize)>,
    activity_tail: Option<String>,
    syntax: HashMap<TargetId, super::syntax::MarkdownSyntax>,
    leading_separator: bool,
    show_token_usage: bool,
    expansion: &'profile HashMap<String, bool>,
    tool_limit: &'profile HashMap<String, usize>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum MarkdownRole {
    Response,
    Commentary,
    Message,
    Detail,
    Comment,
}

#[must_use]
struct Section {
    start: usize,
    margin: RenderMarginScope,
    child_indent: usize,
}

#[derive(Default)]
struct RenderMargin(std::rc::Rc<std::cell::Cell<usize>>);

struct RenderMarginScope {
    margin: std::rc::Rc<std::cell::Cell<usize>>,
    previous: usize,
}

impl RenderMargin {
    fn enter(&self, indent: usize) -> RenderMarginScope {
        let previous = self.0.get();
        self.0.set(previous + indent);
        RenderMarginScope {
            margin: self.0.clone(),
            previous,
        }
    }
}

impl Drop for RenderMarginScope {
    fn drop(&mut self) {
        self.margin.set(self.previous);
    }
}

struct RenderBlock {
    content: BufferBlock,
    layout: ContentLayout,
    /// Rows of the heading a closed event fold must leave visible; the rest is its body.
    heading_rows: usize,
}

impl RenderBlock {
    fn new(mut content: BufferBlock) -> Self {
        let layout = content.metadata.layout.take().unwrap_or(ContentLayout {
            indent: 2,
            marker: None,
            source_indent: 0,
        });
        Self {
            content,
            layout,
            heading_rows: 1,
        }
    }

    fn into_block(mut self) -> BufferBlock {
        self.content.metadata.layout = Some(self.layout);
        self.content
    }
}

impl std::ops::Deref for RenderBlock {
    type Target = BufferBlock;

    fn deref(&self) -> &Self::Target {
        &self.content
    }
}

impl std::ops::DerefMut for RenderBlock {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.content
    }
}

#[derive(Clone, Copy)]
pub enum ProjectionSource<'source> {
    Entry(&'source TimelineEntry),
    Exchange(&'source Exchange),
    /// A question selected by the indexed history reader.
    RetainedQuestion {
        identity: &'source str,
        exchange_id: &'source str,
        question: &'source crate::plan::PlanQuestionSet,
        answer: Option<&'source str>,
    },
    RetainedPlanSubmission {
        exchange_id: &'source str,
        resolution: Option<&'source crate::exchange::PlanCommentResolution>,
        artifact: Option<&'source crate::exchange::ArtifactChange>,
        event: &'source crate::plan::ExchangePlanEvent,
    },
    RetainedRead {
        exchange_id: &'source str,
        id: &'source str,
        read: ReadRow<'source>,
    },
    RetainedAgentSpawn {
        delegation: &'source crate::agent::Delegation,
        run: Option<&'source crate::agent::Agent>,
    },
    RetainedAgentSummary {
        exchange_id: &'source str,
        identity: &'source str,
        runs: &'source [RetainedAgentRun<'source>],
        closed: bool,
        stop_started_ms: Option<i64>,
    },
    /// One settled Checks fold with its authenticated result records.
    RetainedCheckGroup {
        exchange_id: &'source str,
        identity: &'source str,
        runs: &'source [crate::checks::CheckRun],
    },
}

/// The facts the indexed Agents summary needs for a selected assignment.
pub struct RetainedAgentRun<'source> {
    pub(crate) delegation: &'source crate::agent::Delegation,
    pub(crate) run: &'source crate::agent::Agent,
    pub(crate) exchange: Exchange,
    pub(crate) files: Option<usize>,
}

/// Store the labels and stable actions of a settled Agents summary independently of width.
#[derive(Debug, serde::Deserialize, serde::Serialize)]
pub(crate) struct RetainedAgentDisplay {
    heading: String,
    run: Vec<RetainedAgentLabel>,
}

#[derive(Debug, serde::Deserialize, serde::Serialize)]
struct RetainedAgentLabel {
    delegation_id: String,
    run_id: String,
    label: String,
}

impl RetainedAgentDisplay {
    /// Capture the completed child results already selected for a parent exchange.
    pub(crate) fn capture(runs: &[RetainedAgentRun<'_>]) -> Option<Self> {
        let finished: Vec<_> = runs
            .iter()
            .filter(|run| run.exchange.is_finished())
            .map(|run| DelegatedAgent {
                delegation: run.delegation,
                run: run.run,
                exchange: &run.exchange,
                children: &[],
                retained_files: run.files,
            })
            .collect();
        if finished.is_empty() {
            return None;
        }
        let heading = agent_group_heading(0, runs.len(), &finished.iter().collect::<Vec<_>>());
        let run = finished
            .iter()
            .map(|run| RetainedAgentLabel {
                delegation_id: run.delegation.id.clone(),
                run_id: run.run.id.clone(),
                label: agent_result_label(0, run),
            })
            .collect();
        Some(Self { heading, run })
    }

    /// Render the settled heading and optionally its compact child-result rows.
    pub(crate) fn render(
        &self,
        width: &WidthProfile,
        exchange_id: &str,
        expanded: bool,
    ) -> Result<ProjectedEntry> {
        let renderer = TranscriptRenderer::new(width)?;
        let id = format!("{exchange_id}:agents");
        let mut heading = renderer.literal(BlockId(id.clone()), &self.heading, 0)?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut projected = ProjectedEntry::retained_block(heading, width, false)?;
        if expanded {
            for run in &self.run {
                let id = format!("{id}:{}", run.delegation_id);
                let mut block = renderer.literal(BlockId(id.clone()), &run.label, 2)?;
                block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                let target = TargetId(id);
                let range = super::changes::whole_block(&block);
                block.metadata.target.push(TargetRange {
                    id: target.clone(),
                    range,
                });
                projected.retain_rows([ProjectedEntry::retained_block(block, width, false)?]);
                projected.action.insert(
                    target,
                    TranscriptAction::Agent {
                        run_id: run.run_id.clone(),
                    },
                );
            }
        } else {
            projected.entry.block.push(BufferBlock {
                id: BlockId(format!("{id}:unloaded")),
                text: Default::default(),
                metadata: Default::default(),
            });
        }
        ProjectedEntry::retained_fold(&mut projected.entry.block, 0, NodeKind::Group)?;
        Ok(projected)
    }
}

#[derive(Clone, Copy)]
pub enum ReadRow<'source> {
    Instruction(&'source forge_provider_api::InstructionRead),
    Skill(&'source crate::skill::SkillRead),
}

impl<'source> From<&'source TimelineEntry> for ProjectionSource<'source> {
    fn from(entry: &'source TimelineEntry) -> Self {
        Self::Entry(entry)
    }
}

impl<'source> ProjectionSource<'source> {
    fn id(self) -> String {
        match self {
            Self::Entry(entry) => entry.id(),
            Self::Exchange(exchange) => exchange.id.clone(),
            Self::RetainedQuestion { identity, .. } => identity.to_owned(),
            Self::RetainedPlanSubmission { event, .. } => event.id.clone(),
            Self::RetainedRead { id, .. } => id.to_owned(),
            Self::RetainedAgentSpawn { delegation, .. } => delegation.id.clone(),
            Self::RetainedAgentSummary { identity, .. }
            | Self::RetainedCheckGroup { identity, .. } => identity.to_owned(),
        }
    }

    /// Identify the exchange that owns the whole projected entry, including its activity.
    fn exchange(self) -> Option<&'source Exchange> {
        let mut entry = match self {
            Self::Entry(entry) => entry,
            Self::Exchange(exchange) => return Some(exchange),
            Self::RetainedQuestion { .. }
            | Self::RetainedPlanSubmission { .. }
            | Self::RetainedRead { .. }
            | Self::RetainedAgentSpawn { .. }
            | Self::RetainedAgentSummary { .. }
            | Self::RetainedCheckGroup { .. } => return None,
        };
        loop {
            match entry {
                TimelineEntry::Inherited {
                    entry: inherited, ..
                } => entry = inherited,
                TimelineEntry::Exchange { exchange, .. } => return Some(exchange),
                TimelineEntry::AgentLifecycle { .. }
                | TimelineEntry::ObservedAgent { .. }
                | TimelineEntry::SessionEvent { .. }
                | TimelineEntry::Checks { .. }
                | TimelineEntry::Status { .. } => return None,
            }
        }
    }
}

/// Places projection-test time after every fixture timestamp, as the system clock does.
#[cfg(test)]
pub(crate) const FIXTURE_NOW_MS: i64 = 1_800_000_000_000;

/// Project one entry, rendering elapsed labels against the caller's presentation time.
pub fn project<'source>(
    entry: impl Into<ProjectionSource<'source>>,
    width: &WidthProfile,
    now_ms: i64,
    leading_separator: bool,
    expansion: &HashMap<String, bool>,
    tool_limit: &HashMap<String, usize>,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<ProjectedEntry> {
    project_with_options(
        entry.into(),
        width,
        now_ms,
        ProjectionOptions {
            excerpts: &Default::default(),
            leading_separator,
            show_token_usage: true,
        },
        expansion,
        tool_limit,
        display,
    )
}

/// Render a group's tool count and occupied execution time without counting overlaps twice.
#[cfg(test)]
fn tool_group_label<'tool>(
    calls: impl IntoIterator<Item = &'tool crate::turn::ToolCall>,
    now: crate::turn::ToolInstant,
) -> String {
    ToolGroupSummary::of_calls(calls, false, false).label(now)
}

/// Retain the tally and occupied time for one visible Tools group.
pub(super) struct ToolGroupSummary {
    counter: crate::exchange::ToolCounter,
    intervals: crate::exchange::tool_duration::ToolDurationIndex,
    current: bool,
    live: bool,
}

impl ToolGroupSummary {
    fn new(group: &crate::exchange::ThoughtGroup<'_>) -> Self {
        Self::of_calls(
            group.call.iter().map(|call| call.tool),
            group.current,
            group.live,
        )
    }

    fn of_calls<'tool>(
        calls: impl IntoIterator<Item = &'tool crate::turn::ToolCall>,
        current: bool,
        live: bool,
    ) -> Self {
        use crate::exchange::tool_duration::ToolInterval;
        let mut intervals = crate::exchange::tool_duration::ToolDurationIndex::default();
        let mut counter = crate::exchange::ToolCounter::default();
        for call in calls {
            counter.add(crate::exchange::ToolCounter::contribution(call));
            intervals.replace(None, ToolInterval::of(call));
        }
        Self {
            counter,
            intervals,
            current,
            live,
        }
    }

    /// Keep the group in its existing place while its own or its parent fold stays live.
    pub(super) fn replace(
        &mut self,
        before: &crate::turn::ToolCall,
        after: &crate::turn::ToolCall,
        executing: bool,
    ) -> bool {
        use crate::exchange::{ToolCounter, tool_duration::ToolInterval};
        let mut counter = self.counter;
        counter.replace(
            ToolCounter::contribution(before),
            ToolCounter::contribution(after),
        );
        if self.live != (self.current || (executing && counter.running > 0)) {
            return false;
        }
        self.counter = counter;
        self.intervals
            .replace(ToolInterval::of(before), ToolInterval::of(after));
        true
    }

    /// Check whether an admission preserves the visible group's lifecycle.
    pub(super) fn accepts_append(&self) -> bool {
        self.live
    }

    pub(super) fn can_settle_current(&self) -> bool {
        self.current && self.live && self.counter.running == 0
    }

    pub(super) fn settle_current(&mut self) {
        debug_assert!(self.can_settle_current());
        self.current = false;
        self.live = false;
    }

    /// Admit one call into the current live group.
    pub(super) fn append(&mut self, tool: &crate::turn::ToolCall) {
        use crate::exchange::{ToolCounter, tool_duration::ToolInterval};
        debug_assert!(self.accepts_append());
        self.counter.add(ToolCounter::contribution(tool));
        self.intervals.replace(None, ToolInterval::of(tool));
    }

    fn label(&self, now: crate::turn::ToolInstant) -> String {
        format!(
            "▸ Tools · {}",
            tool_tally_label(self.counter.into(), self.intervals.elapsed(now), "")
        )
    }

    pub(super) fn refresh(
        &self,
        previous: &BufferBlock,
        width: &WidthProfile,
        now: crate::turn::ToolInstant,
    ) -> Result<BufferBlock> {
        refresh_tool_group_heading(previous, width, &self.label(now))
    }
}

/// Borrow the viewport rules at the width of a retained heading.
pub(super) fn heading_width<'profile>(
    width: &'profile WidthProfile,
    previous: &BufferBlock,
) -> LayoutWidth<'profile> {
    LayoutWidth::from(width).inset(
        previous
            .metadata
            .layout
            .as_ref()
            .map_or(0, |layout| layout.indent.saturating_sub(2)),
    )
}

/// Project the same file-change leaf or diff subtree as the complete activity renderer.
pub(super) fn file_change_blocks(
    tool: &crate::turn::ToolCall,
    session_id: &str,
    previous: &BufferBlock,
    group: &BufferBlock,
    order: usize,
    width: &WidthProfile,
) -> Result<Option<super::changes::ChangeTree>> {
    use crate::turn::ToolState;

    let profile = heading_width(width, previous);
    let renderer = TranscriptRenderer::new(profile)?;
    let mut tree = match tool.state() {
        ToolState::Running => {
            let mut block = renderer.literal(
                previous.id.clone(),
                &format!("◇ {}", changing_files_label(tool)),
                2,
            )?;
            if block.text.row_count() != 1 {
                return Ok(None);
            }
            TranscriptRenderer::heading_marker(&mut block, "Normal");
            block.metadata.content_node = previous.metadata.content_node.clone();
            super::changes::ChangeTree {
                block: vec![block],
                action: HashMap::new(),
                preview_error: None,
            }
        }
        ToolState::Completed if !tool.failed => {
            let Some(diff) =
                crate::exchange::ProviderDiffBuilder::build(std::slice::from_ref(tool))
            else {
                return Ok(None);
            };
            ChangeTree::render_edit(&renderer, &previous.id.0, &diff, session_id)?
        }
        _ => return Ok(None),
    };
    let offset = previous
        .metadata
        .layout
        .as_ref()
        .map_or(0, |layout| layout.indent.saturating_sub(2));
    for block in &mut tree.block {
        block
            .metadata
            .layout
            .get_or_insert(ContentLayout {
                indent: 2,
                marker: None,
                source_indent: 0,
            })
            .indent += offset;
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        TranscriptRenderer::prepare_event(block, 1);
    }
    if tool.state() == ToolState::Completed {
        if tree.block.len() < 2 || tree.block[0].metadata.node.is_none() {
            return Ok(None);
        }
        super::nodes::link(&mut tree.block);
        let root = tree.block[0]
            .metadata
            .node
            .as_mut()
            .expect("diff root checked");
        root.parent = group.metadata.node.as_ref().map(|node| node.id.clone());
        root.order = order;
    }
    for block in &mut tree.block {
        TranscriptRenderer::resolve_marker(block)?;
        super::layout::materialize(block)?;
    }
    Ok(Some(tree))
}

pub(super) fn settle_file_change_group(
    previous: &BufferBlock,
    width: &WidthProfile,
    operations: usize,
) -> Result<BufferBlock> {
    refresh_tool_group_heading(previous, width, &file_change_group_label(operations))
}

fn refresh_tool_group_heading(
    previous: &BufferBlock,
    width: &WidthProfile,
    label: &str,
) -> Result<BufferBlock> {
    let profile = heading_width(width, previous);
    let mut block = TranscriptRenderer::new(profile)?.literal(previous.id.clone(), label, 2)?;
    block.metadata = previous.metadata.clone();
    for span in &mut block.metadata.decoration {
        if span.range.end.row == previous.text.row_count() {
            span.range.end.row = block.text.row_count();
        }
    }
    TranscriptRenderer::resolve_marker(&mut block)?;
    Ok(block)
}

/// Heading facts retained by the currently displayed entry.
pub(super) struct ActivityHeadings {
    pub(super) exchange: HashMap<String, ExchangeHeading>,
    pub(super) tool_group: HashMap<String, ToolGroupSummary>,
}

struct TimedExchange<'source, 'projection> {
    exchange: &'source Exchange,
    section: Option<ConversationSection<'source>>,
    id: Cow<'source, str>,
    owner: &'projection str,
    headings: &'projection ActivityHeadings,
}

impl<'source> TimedExchange<'source, '_> {
    fn frame(&self) -> ExchangeHeadingFrame<'_> {
        ExchangeHeadingFrame::for_section(
            self.section
                .unwrap_or_else(|| ConversationSection::whole(self.exchange)),
            &self.id,
        )
    }

    fn running_tools<'a>(
        &'a self,
        display: &'a super::identity::DisplayRegistry,
    ) -> impl Iterator<
        Item = (
            &'source crate::turn::Turn,
            &'source crate::turn::ToolCall,
            super::identity::DisplayId,
        ),
    > + 'a {
        self.exchange
            .running_tools()
            .filter_map(move |(turn, item, tool)| {
                if self
                    .section
                    .as_ref()
                    .is_some_and(|section| !section.contains_tool(turn.id(), item.as_str()))
                {
                    return None;
                }
                let id = display.tool(
                    self.owner,
                    &crate::turn::ToolAddress {
                        turn: turn.provider().clone(),
                        item_id: item.clone(),
                    },
                )?;
                Some((turn, tool, id))
            })
    }
}

fn timed_exchanges<'source, 'projection>(
    entry: &'source TimelineEntry,
    headings: impl Fn(&str) -> Option<(&'projection str, &'projection ActivityHeadings)>,
) -> Vec<TimedExchange<'source, 'projection>> {
    let mut exchanges = Vec::new();
    timing_exchanges(entry, &mut exchanges);
    exchanges
        .into_iter()
        .filter_map(|exchange| {
            if exchange.state() != ExchangeState::Running {
                return None;
            }
            let (owner, headings) = headings(&exchange.id)?;
            let section = exchange
                .conversation_sections()
                .and_then(|mut sections| sections.next_back());
            let id = section
                .as_ref()
                .map_or(Cow::Borrowed(exchange.id.as_str()), ConversationSection::id);
            Some(TimedExchange {
                exchange,
                section,
                id,
                owner,
                headings,
            })
        })
        .collect()
}

/// Collect every exchange whose running labels an entry displays, including child agents.
fn timing_exchanges<'source>(entry: &'source TimelineEntry, result: &mut Vec<&'source Exchange>) {
    match entry {
        TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } => {
            result.push(exchange);
            for agent in agent_by_id.values() {
                timing_exchanges(agent, result);
            }
        }
        TimelineEntry::AgentLifecycle {
            exchange, agent, ..
        } => {
            result.extend(exchange);
            for agent in agent {
                timing_exchanges(agent, result);
            }
        }
        TimelineEntry::ObservedAgent {
            agent, children, ..
        } => {
            if agent.availability() == crate::agent::ObservedAgentAvailability::Available {
                result.extend(agent.exchanges());
            }
            for child in children {
                timing_exchanges(child, result);
            }
        }
        _ => {}
    }
}

/// Refresh only running tool rows and the headings whose clocks can advance.
pub(super) fn timing_blocks<'projection>(
    entry: &TimelineEntry,
    width: &WidthProfile,
    now_ms: i64,
    show_token_usage: bool,
    document: &forge_buffer::document::BufferDocument,
    nodes: &super::nodes::NodeMap,
    display: &super::identity::DisplayRegistry,
    headings: impl Fn(&str) -> Option<(&'projection str, &'projection ActivityHeadings)>,
) -> Result<Vec<BufferBlock>> {
    let mut blocks = Vec::new();
    for timed in timed_exchanges(entry, headings) {
        let frame = timed.frame();
        let instant = frame.clock.instant(now_ms);
        if let Some(heading) = timed.headings.exchange.get(frame.id)
            && heading.clock_elapsed(&frame.clock, now_ms).is_some()
            && let Some(previous) = document.block(&BlockId(format!("{}:summary", frame.id)))
        {
            blocks.push(heading.refresh_frame(frame, previous, width, now_ms, show_token_usage)?);
        }

        let mut groups = BTreeSet::new();
        for (turn, tool, id) in timed.running_tools(display) {
            let Some(output) = nodes.tool.get(&id) else {
                continue;
            };
            if !output.group.is_empty() {
                groups.insert(output.group.as_str());
            }
            let Some(previous) = document.block(&BlockId(format!("{id}:tool"))) else {
                continue;
            };
            let mut heading = crate::buffer::transcript::ToolHeading::of(
                tool,
                instant,
                !output.group.is_empty() && nodes.choice.get(&previous.id.0) == Some(&true),
            );
            heading.state = super::tool_outcome::heading_state(timed.exchange, turn, tool);
            blocks.push(
                TranscriptRenderer::new(heading_width(width, previous))?
                    .refresh_tool_heading(previous, heading)?,
            );
        }
        for group in groups {
            if let Some(summary) = timed.headings.tool_group.get(group)
                && let Some(previous) = document.block(&BlockId(group.into()))
            {
                blocks.push(summary.refresh(previous, width, instant)?);
            }
        }
    }
    Ok(blocks)
}

/// Schedule the next change using the same section clock and retained groups as refresh.
pub(super) fn timing_label_due<'projection>(
    entry: &TimelineEntry,
    now_ms: i64,
    tools: &HashMap<super::identity::DisplayId, ToolOutputView>,
    display: &super::identity::DisplayRegistry,
    headings: impl Fn(&str) -> Option<(&'projection str, &'projection ActivityHeadings)>,
    due: &mut super::duration::LabelDue,
) {
    for timed in timed_exchanges(entry, headings) {
        let frame = timed.frame();
        let instant = frame.clock.instant(now_ms);
        let mut groups = BTreeSet::new();
        for (_, tool, id) in timed.running_tools(display) {
            if let Some(elapsed) = tool.elapsed_ms(instant) {
                due.elapsed(now_ms, elapsed);
            }
            if let Some(output) = tools.get(&id)
                && !output.group.is_empty()
            {
                groups.insert(output.group.as_str());
            }
        }
        for group in groups {
            if let Some(summary) = timed.headings.tool_group.get(group)
                && let Some(elapsed) = summary.intervals.elapsed(instant)
            {
                due.elapsed(now_ms, elapsed);
            }
        }
        if let Some(heading) = timed.headings.exchange.get(frame.id)
            && let Some(elapsed) = heading.clock_elapsed(&frame.clock, now_ms)
        {
            due.elapsed(now_ms, elapsed);
            if heading.tool_counter(frame.exchange).running != 0
                && let Some(elapsed) = heading.tool_duration(&frame, instant)
            {
                due.elapsed(now_ms, elapsed);
            }
        }
    }
}

/// Report whether the exchange heading's figure advances with the clock.
///
/// The heading counts the execution clock while a turn runs and the compaction's own interval
/// while a compaction runs; a compaction stops the turn it interrupts, so either clock alone
/// can drive it. The timeline uses these clocks to retain entries that need periodic refresh.
pub(crate) fn heading_clock_runs(exchange: &Exchange) -> bool {
    exchange.execution_started_at_ms().is_some() || exchange.compaction_started_at_ms().is_some()
}

pub(super) fn message_block(
    previous: &BufferBlock,
    text: &str,
    user: bool,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let role = (!user).then(|| {
        match previous
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
        {
            Some(marker) if marker.capture == "ForgeHarnessResponse" => MarkdownRole::Response,
            Some(_) => MarkdownRole::Commentary,
            None => MarkdownRole::Message,
        }
    });
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    reproject_message(previous, text, role, indent, width, excerpts)
}

pub(super) fn reproject_message(
    previous: &BufferBlock,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let mut projected = render_message(&previous.id, text, role, indent, width, excerpts)?;
    let block = &mut projected.block;
    block.metadata.layout = previous.metadata.layout.clone();
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    super::layout::materialize(block)?;
    block.metadata.node = previous.metadata.node.clone();
    block
        .metadata
        .transcript_exchange
        .clone_from(&previous.metadata.transcript_exchange);
    block.metadata.content_node = previous.metadata.content_node.clone();
    if previous
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.kind == NodeKind::Thought)
    {
        block.metadata.fold = previous.metadata.fold.clone();
        for fold in &mut block.metadata.fold {
            if fold.end.block == previous.id {
                fold.end.position = TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                };
            }
        }
    }
    super::message::prepare(block, width)?;
    Ok(projected)
}

/// Reuse the response prefix before the first paragraph affected by a source dependency.
pub(super) fn message_suffix_block(
    previous: &BufferBlock,
    replacement: forge_buffer::markdown::MarkdownSuffixReplacement,
    width: &WidthProfile,
) -> Result<Option<ProjectedMessage>> {
    let cut = TextPosition {
        row: replacement.start_row,
        column: 0,
    };
    let metadata = &previous.metadata;
    if cut.row >= previous.text.row_count()
        || !metadata.visible_decoration.is_empty()
        || !metadata.source_highlight.is_empty()
        || !metadata.source_overlay.is_empty()
        || !metadata.conceal.is_empty()
        || metadata
            .target
            .iter()
            .any(|target| target.range.start < cut && target.range.end > cut)
        || metadata
            .decoration
            .iter()
            .any(|span| span.range.start < cut && span.range.end > cut)
    {
        return Ok(None);
    }
    let suffix = replacement.suffix;
    let mut block = suffix.block;
    block.metadata.markdown = metadata.markdown;
    block.metadata.layout = metadata.layout.clone();
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    block
        .metadata
        .decoration
        .extend(block.metadata.target.iter().map(|target| Decoration {
            range: target.range.clone(),
            capture: "ForgeHarnessLink".into(),
            priority: 200,
        }));
    super::layout::materialize(&mut block)?;
    let mut next = previous.clone();
    next.text = previous.text.replace_tail(cut.row, block.text)?;
    let shift = |range: &mut TextRange| {
        range.start.row += cut.row;
        range.end.row += cut.row;
    };
    next.metadata
        .target
        .retain(|target| target.range.end <= cut);
    next.metadata
        .target
        .extend(block.metadata.target.into_iter().map(|mut target| {
            shift(&mut target.range);
            target
        }));
    next.metadata
        .decoration
        .retain(|span| span.range.end <= cut);
    next.metadata
        .decoration
        .extend(block.metadata.decoration.into_iter().map(|mut span| {
            shift(&mut span.range);
            span
        }));
    next.metadata
        .decoration
        .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
    next.metadata
        .markdown_segment
        .retain(|item| item.display.end <= cut);
    next.metadata
        .markdown_segment
        .extend(block.metadata.markdown_segment.into_iter().map(|mut item| {
            shift(&mut item.display);
            item
        }));
    super::message::prepare(&mut next, width)?;
    let action = suffix
        .link
        .into_iter()
        .map(|link| {
            (
                link.target,
                TranscriptAction::Url {
                    url: link.destination,
                    column: None,
                },
            )
        })
        .collect();
    Ok(Some(ProjectedMessage {
        block: next,
        action,
        syntax: HashMap::new(),
        message_tail: None,
    }))
}

/// Render the first response directly in the exchange's tail slot.
pub(super) fn response_tail_block(
    id: &BlockId,
    section_id: &str,
    text: &str,
    order: usize,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let mut projected = render_message(id, text, Some(MarkdownRole::Response), 2, width, excerpts)?;
    let block = &mut projected.block;
    if let Some(node) = &mut block.metadata.node {
        node.order = order;
        block.metadata.content_node = Some(node.id.clone());
    }
    block.metadata.transcript_exchange = Some(section_id.to_owned());
    TranscriptRenderer::resolve_marker(block)?;
    super::layout::materialize(block)?;
    super::message::prepare(block, width)?;
    Ok(projected)
}

/// Render streaming prose at the current exchange activity's child indent.
pub(super) fn unclassified_activity_block(
    id: &BlockId,
    heading: &BufferBlock,
    text: &str,
    order: usize,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    activity_message_block(
        id,
        heading,
        text,
        order,
        MarkdownRole::Message,
        width,
        excerpts,
    )
}

/// Reclassify the same activity leaf using the Commentary rendering rules.
pub(super) fn commentary_activity_block(
    id: &BlockId,
    heading: &BufferBlock,
    text: &str,
    order: usize,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    activity_message_block(
        id,
        heading,
        text,
        order,
        MarkdownRole::Commentary,
        width,
        excerpts,
    )
}

fn activity_message_block(
    id: &BlockId,
    heading: &BufferBlock,
    text: &str,
    order: usize,
    role: MarkdownRole,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let parent = heading
        .metadata
        .node
        .as_ref()
        .context("activity heading has no node")?;
    let indent = heading
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent)
        + 2;
    let mut projected = render_message(id, text, Some(role), indent, width, excerpts)?;
    let block = &mut projected.block;
    let layout = block.metadata.layout.get_or_insert(ContentLayout {
        indent,
        marker: None,
        source_indent: 0,
    });
    layout.indent = indent;
    if let Some(node) = &mut block.metadata.node {
        node.parent = Some(parent.id.clone());
        node.order = order;
        block.metadata.content_node = Some(node.id.clone());
    }
    block
        .metadata
        .transcript_exchange
        .clone_from(&heading.metadata.transcript_exchange);
    TranscriptRenderer::resolve_marker(block)?;
    super::layout::materialize(block)?;
    super::message::prepare(block, width)?;
    Ok(projected)
}

/// Give a previously empty activity heading its first materialized child.
pub(super) fn activity_heading_with_child(
    previous: &BufferBlock,
    child: &BufferBlock,
) -> Result<BufferBlock> {
    let mut heading = previous.clone();
    let node = heading
        .metadata
        .node
        .as_ref()
        .context("activity heading has no node")?;
    heading.metadata.fold.push(FoldRange {
        id: node.id.clone(),
        start: TextPosition { row: 0, column: 0 },
        end: BlockAnchor {
            block: child.id.clone(),
            position: TextPosition {
                row: child.text.row_count(),
                column: 0,
            },
        },
        closed: false,
        heading_start: None,
        collapsed_suffix: None,
        collapse_children: false,
        expand_children: false,
        heading_marker: false,
    });
    TranscriptRenderer::fold_marker(&mut heading);
    TranscriptRenderer::resolve_marker(&mut heading)?;
    Ok(heading)
}

/// Render one admitted call in a retained Tools group.
#[allow(clippy::too_many_arguments)]
pub(super) fn tool_append_blocks(
    section: ConversationSection<'_>,
    call: &crate::exchange::ThoughtCall<'_>,
    owner: &str,
    group: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<ProjectedToolAppend> {
    let exchange = section.exchange;
    let excerpts = super::source_excerpt::ExcerptCache::default();
    let profile = heading_width(width, previous);
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        display: display.project(owner.to_owned()),
        width: profile,
        margin: RenderMargin::default(),
        now_ms,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        checklist_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        show_token_usage: true,
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
    };
    let instant = section.tool_clock().instant(now_ms);
    let (id, _) = renderer.tool(call, None, group, exchange, instant)?;
    let node_id = format!("{id}:tool");
    let node = renderer.fold(0, &node_id, true, NodeKind::Tool);
    node.lifecycle = NodeLifecycle::Live;
    node.resolve(None);
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    let mut block = renderer
        .block
        .into_iter()
        .map(|mut block| {
            block.layout.indent += indent.saturating_sub(2);
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect::<Vec<_>>();
    super::nodes::link(&mut block);
    let previous_node = previous
        .metadata
        .node
        .as_ref()
        .context("tool predecessor has no node")?;
    let node = block[0]
        .metadata
        .node
        .as_mut()
        .context("admitted tool has no node")?;
    node.parent = previous_node.parent.clone();
    node.order = previous_node.order + 1;
    for block in &mut block {
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        TranscriptRenderer::resolve_marker(block)?;
    }
    let output = renderer
        .tool
        .remove(&id)
        .context("admitted tool output was not retained")?;
    Ok(ProjectedToolAppend {
        block,
        action: renderer.action,
        call: id,
        output,
    })
}

/// Render the first ordinary call under a retained activity or commentary heading.
#[allow(clippy::too_many_arguments)]
pub(super) fn first_tool_group(
    section: ConversationSection<'_>,
    placement: FirstToolGroup<'_, '_>,
    owner: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    show_token_usage: bool,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<Option<ProjectedToolGroup>> {
    let mut profile = heading_width(width, previous);
    let commentary = matches!(&placement, FirstToolGroup::Commentary(_));
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    if commentary {
        profile = profile.inset(2);
    }
    let excerpts = super::source_excerpt::ExcerptCache::default();
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        display: display.project(owner.to_owned()),
        width: profile,
        margin: RenderMargin::default(),
        now_ms,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        checklist_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        show_token_usage,
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
    };
    match placement {
        FirstToolGroup::EmptyActivity(node) => {
            let mut content = section.content(&[node], true)?;
            if !content.take_checks(section.turns().into_iter()).is_empty() {
                return Ok(None);
            }
            let fold = renderer.begin_exchange_activity(section)?;
            renderer.content(section, &HashMap::new(), 0, content, None)?;
            renderer.finish_exchange_activity(section, fold);
            renderer.offset_layout(0, indent.saturating_sub(2) / 2);
        }
        FirstToolGroup::Commentary(call) => {
            renderer.tool_group(
                &crate::exchange::ThoughtGroup {
                    call: vec![call],
                    live: true,
                    current: true,
                },
                section,
            )?;
            renderer.offset_layout(0, indent / 2);
        }
    }
    let (Some((group_id, group)), Some((call, output))) = (
        renderer.tool_groups.into_iter().next(),
        renderer.tool.into_iter().next(),
    ) else {
        return Ok(None);
    };
    let section_id = section.id();
    let heading = renderer.exchange_headings.remove(section_id.as_ref());
    let mut block = renderer
        .block
        .into_iter()
        .map(|block| {
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect::<Vec<_>>();
    super::nodes::link(&mut block);
    let previous_node = previous
        .metadata
        .node
        .as_ref()
        .context("activity heading has no node")?;
    let root = block[0]
        .metadata
        .node
        .as_mut()
        .context("first tool group has no activity node")?;
    if commentary {
        root.parent = Some(previous_node.id.clone());
    } else {
        root.parent.clone_from(&previous_node.parent);
        root.order = previous_node.order;
    }
    for block in &mut block {
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        TranscriptRenderer::resolve_marker(block)?;
        super::layout::materialize(block)?;
        super::message::prepare(block, width)?;
    }
    if commentary {
        let last = block
            .last()
            .context("first commentary tool group is empty")?;
        let mut heading = activity_heading_with_child(previous, last)?;
        heading
            .metadata
            .node
            .as_mut()
            .expect("checked thought node")
            .lifecycle = NodeLifecycle::Live;
        block.insert(0, heading);
    }
    Ok(Some(ProjectedToolGroup {
        branch: ProjectedToolAppend {
            block,
            action: renderer.action,
            call,
            output,
        },
        group_id,
        group,
        heading,
    }))
}

/// Render the last section's checklist without visiting its exchange siblings.
pub(super) fn checklist_blocks(
    section: ConversationSection<'_>,
    order: usize,
    width: &WidthProfile,
) -> Result<Vec<BufferBlock>> {
    if !section.is_last() {
        return Ok(Vec::new());
    }
    let Some(checklist) = section.exchange.checklist.as_ref() else {
        return Ok(Vec::new());
    };
    retained_checklist_blocks(
        checklist,
        &section.id(),
        section.is_finished(),
        order,
        width,
    )
}

/// Render one retained checklist with the same identity and fold as a live section.
pub(crate) fn retained_checklist_blocks(
    checklist: &crate::exchange::ChecklistSnapshot,
    section: &str,
    finished: bool,
    order: usize,
    width: &WidthProfile,
) -> Result<Vec<BufferBlock>> {
    let excerpts = super::source_excerpt::ExcerptCache::default();
    let mut display = super::identity::DisplayRegistry::default();
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        display: display.project(section.to_owned()),
        width: width.into(),
        margin: RenderMargin::default(),
        now_ms: 0,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        checklist_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        show_token_usage: true,
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
    };
    renderer.checklist(checklist, section, finished)?;
    let mut block = renderer
        .block
        .into_iter()
        .map(|block| {
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect::<Vec<_>>();
    super::nodes::link(&mut block);
    if let Some(node) = block
        .first_mut()
        .and_then(|root| root.metadata.node.as_mut())
    {
        node.order = order;
    }
    for block in &mut block {
        block.metadata.transcript_exchange = Some(section.to_owned());
        TranscriptRenderer::resolve_marker(block)?;
    }
    Ok(block)
}

/// Summarize the provider's current checklist using the same heading in live and settled rows.
pub(crate) fn retained_checklist_heading(
    checklist: &crate::exchange::ChecklistSnapshot,
) -> Option<String> {
    use crate::provider::ChecklistStatus;

    if checklist.current.is_empty() {
        return None;
    }
    let completed = checklist
        .current
        .iter()
        .filter(|item| item.status == ChecklistStatus::Completed)
        .count();
    let mut heading = format!(
        "Provider-reported checklist · {completed}/{} completed",
        checklist.current.len(),
    );
    if let Some(name) = checklist.heading_name() {
        heading.push_str(&format!(" · {name}"));
    }
    if !checklist.superseded.is_empty() {
        heading.push_str(&format!(" · {} superseded", checklist.superseded.len()));
    }
    Some(heading)
}

fn render_message(
    id: &BlockId,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let content_width = LayoutWidth::from(width).inset(indent.saturating_sub(2));
    let mut display = crate::buffer::identity::DisplayRegistry::default();
    let mut renderer = TimelineRenderer {
        excerpts,
        workspace_error: None,
        display: display.project(id.0.clone()),
        width: content_width,
        margin: RenderMargin::default(),
        now_ms: 0,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        checklist_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        show_token_usage: true,
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
    };
    let block = if let Some(role) = role {
        renderer.markdown_block(&id.0, text, role)?
    } else {
        TranscriptRenderer::new(renderer.content_width())?.prompt(id.clone(), text)?
    };
    Ok(ProjectedMessage {
        message_tail: renderer.message_tail.remove(&block.id),
        block,
        action: renderer.action,
        syntax: renderer.syntax,
    })
}

#[cfg(test)]
fn project_at(entry: &TimelineEntry, width: &WidthProfile, now_ms: i64) -> Result<ProjectedEntry> {
    project(
        entry,
        width,
        now_ms,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut crate::buffer::identity::DisplayRegistry::default(),
    )
}

pub(super) struct ProjectionOptions<'a> {
    pub excerpts: &'a super::source_excerpt::ExcerptCache,
    pub leading_separator: bool,
    pub show_token_usage: bool,
}

pub(super) fn project_with_options(
    entry: ProjectionSource<'_>,
    width: &WidthProfile,
    now_ms: i64,
    options: ProjectionOptions<'_>,
    expansion: &HashMap<String, bool>,
    tool_limit: &HashMap<String, usize>,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<ProjectedEntry> {
    let mut projection = TimelineRenderer {
        excerpts: options.excerpts,
        workspace_error: None,
        display: display.project(entry.id()),
        width: width.into(),
        margin: RenderMargin::default(),
        now_ms,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        checklist_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: options.leading_separator,
        show_token_usage: options.show_token_usage,
        expansion,
        tool_limit,
    };
    match entry {
        ProjectionSource::Entry(entry) => projection.entry(entry, 0)?,
        ProjectionSource::Exchange(exchange) => {
            projection.interaction(exchange, &HashMap::new(), 0)?
        }
        ProjectionSource::RetainedQuestion {
            identity,
            question,
            answer,
            ..
        } => projection.question(identity, question, answer)?,
        ProjectionSource::RetainedPlanSubmission {
            resolution,
            artifact,
            event,
            ..
        } => {
            if let Some(resolution) = resolution {
                projection.plan_comment_resolution(resolution)?;
            }
            if let Some(artifact) = artifact {
                let label = if artifact.declaration.is_some() {
                    None
                } else {
                    submitted_artifact_label(event)
                };
                projection.artifact_change(artifact, label.as_deref())?;
            }
            projection.plan_event(event)?;
        }
        ProjectionSource::RetainedRead { id, read, .. } => projection.read_row(id, read)?,
        ProjectionSource::RetainedAgentSpawn { delegation, run } => {
            projection.agent_spawn(delegation, run)?;
        }
        ProjectionSource::RetainedAgentSummary {
            identity,
            runs,
            closed,
            stop_started_ms,
            ..
        } => {
            let delegates: Vec<_> = runs
                .iter()
                .map(|run| DelegatedAgent {
                    delegation: run.delegation,
                    run: run.run,
                    exchange: &run.exchange,
                    children: &[],
                    retained_files: run.files,
                })
                .collect();
            projection.agent_group(identity, &delegates, closed, stop_started_ms)?;
        }
        ProjectionSource::RetainedCheckGroup { identity, runs, .. } => {
            projection.check_group(identity, runs.iter())?;
        }
    }
    if projection.block.is_empty() {
        if matches!(entry, ProjectionSource::Entry(TimelineEntry::Status { .. })) {
            projection.push(BufferBlock {
                id: BlockId(format!("{}:empty", entry.id())),
                text: Default::default(),
                metadata: Default::default(),
            })?;
        } else {
            projection.literal(&format!("{}:empty", entry.id()), "", None)?;
        }
    }
    let mut blocks: Vec<_> = projection
        .block
        .into_iter()
        .map(|block| {
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect();
    super::nodes::link(&mut blocks);
    let exchange = entry.exchange();
    let response_tail = projection.response_tail.and_then(|section_id| {
        let exchange = exchange?;
        let turn_id = if exchange.has_follow_up() {
            Some(exchange.turn.last()?.id().to_owned())
        } else {
            None
        };
        let order = blocks
            .iter()
            .filter(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.parent.is_none())
            })
            .count();
        Some(ResponseTail {
            section_id,
            turn_id,
            order,
        })
    });
    let checklist_tail = projection
        .checklist_tail
        .map(|(section_id, after, position)| ChecklistTail {
            section_id,
            after,
            order: blocks[..position]
                .iter()
                .filter(|block| {
                    block
                        .metadata
                        .node
                        .as_ref()
                        .is_some_and(|node| node.parent.is_none())
                })
                .count(),
        });
    let activity_tail = projection.activity_tail.map(|section_id| {
        let parent = FoldId(format!("{section_id}:exchange"));
        let next_order = blocks
            .iter()
            .filter(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.parent.as_ref() == Some(&parent))
            })
            .count();
        ActivityTail {
            section_id,
            next_order,
        }
    });
    let exchange_id = match entry {
        ProjectionSource::RetainedQuestion { exchange_id, .. }
        | ProjectionSource::RetainedPlanSubmission { exchange_id, .. }
        | ProjectionSource::RetainedRead { exchange_id, .. }
        | ProjectionSource::RetainedAgentSummary { exchange_id, .. }
        | ProjectionSource::RetainedCheckGroup { exchange_id, .. } => Some(exchange_id),
        ProjectionSource::RetainedAgentSpawn { delegation, .. } => {
            Some(delegation.parent_exchange_id.as_str())
        }
        ProjectionSource::Entry(_) | ProjectionSource::Exchange(_) => {
            exchange.map(|exchange| exchange.id.as_str())
        }
    };
    for block in &mut blocks {
        if block.metadata.transcript_exchange.is_none() {
            block.metadata.transcript_exchange = exchange_id.map(str::to_owned);
        }
        TranscriptRenderer::resolve_marker(block)?;
        super::layout::materialize(block)?;
        super::message::prepare(block, width)?;
    }
    Ok(ProjectedEntry {
        status: match entry {
            ProjectionSource::Entry(entry) => {
                super::status::StatusProjection::render(entry, width, now_ms)?
            }
            ProjectionSource::Exchange(_)
            | ProjectionSource::RetainedQuestion { .. }
            | ProjectionSource::RetainedPlanSubmission { .. }
            | ProjectionSource::RetainedRead { .. }
            | ProjectionSource::RetainedAgentSpawn { .. }
            | ProjectionSource::RetainedAgentSummary { .. }
            | ProjectionSource::RetainedCheckGroup { .. } => {
                super::status::StatusProjection::Unchanged
            }
        },
        workspace_error: projection.workspace_error,
        entry: TranscriptEntry {
            id: entry.id(),
            block: blocks,
        },
        action: projection.action,
        prompt: projection.prompt,
        tool: projection.tool,
        text_body: HashMap::new(),
        tool_groups: projection.tool_groups,
        exchange_headings: projection.exchange_headings,
        message_tail: projection.message_tail,
        response_tail,
        checklist_tail,
        activity_tail,
        syntax: projection.syntax,
    })
}

fn submitted_artifact_label(event: &crate::plan::ExchangePlanEvent) -> Option<String> {
    use crate::plan::{PlanEventContent, PlanLifecycleKind};

    match &event.content {
        PlanEventContent::Lifecycle { title, lifecycle }
            if matches!(
                lifecycle.kind,
                PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated
            ) =>
        {
            Some(format!(
                "Artifact: {title} (revision {})",
                lifecycle.model_revision
            ))
        }
        _ => None,
    }
}

impl<'profile> TimelineRenderer<'profile> {
    fn agent_spawn(
        &mut self,
        delegation: &crate::agent::Delegation,
        run: Option<&crate::agent::Agent>,
    ) -> Result<()> {
        let text = match run {
            Some(run) => format!("◇ Spawned {}{}", run.label(), agent_selection_label(run)),
            None => "◇ Spawned agent".into(),
        };
        self.literal(
            &delegation.id,
            &text,
            Some(TranscriptAction::Agent {
                run_id: run.map_or_else(|| delegation.child_agent_id.clone(), |run| run.id.clone()),
            }),
        )
    }

    fn entry(&mut self, entry: &TimelineEntry, depth: usize) -> Result<()> {
        stacker::maybe_grow(64 * 1024, 1024 * 1024, || self.entry_content(entry, depth))
    }

    fn entry_content(&mut self, entry: &TimelineEntry, depth: usize) -> Result<()> {
        match entry {
            TimelineEntry::Inherited {
                captured_at_ms,
                entry,
            } => {
                let previous_time = self.now_ms;
                let first_block = self.block.len();
                let previous_action = self
                    .action
                    .keys()
                    .cloned()
                    .collect::<std::collections::HashSet<_>>();
                self.now_ms = *captured_at_ms;
                let result = self.entry(entry, depth);
                self.now_ms = previous_time;
                result?;
                self.action.retain(|target, action| {
                    previous_action.contains(target)
                        || matches!(
                            action,
                            TranscriptAction::Tool { .. }
                                | TranscriptAction::Diff { .. }
                                | TranscriptAction::File { .. }
                                | TranscriptAction::Quickfix { .. }
                                | TranscriptAction::Url { .. }
                                | TranscriptAction::SourceLine { .. }
                                | TranscriptAction::Session { .. }
                        )
                });
                for block in &mut self.block[first_block..] {
                    block
                        .metadata
                        .target
                        .retain(|target| self.action.contains_key(&target.id));
                    if let Some(node) = &mut block.metadata.node {
                        node.lifecycle = NodeLifecycle::Settled;
                    }
                }
            }
            TimelineEntry::Exchange {
                exchange: interaction,
                agent_by_id,
                ..
            } => {
                let agents = agent_by_id
                    .iter()
                    .map(|(id, entry)| (id.as_str(), entry))
                    .collect();
                self.interaction(interaction, &agents, depth)?;
            }
            TimelineEntry::Checks { run, .. } => self.checks(run, true, None)?,
            TimelineEntry::SessionEvent { event, .. } => self.session_event(event)?,
            TimelineEntry::Status { id, status, .. } => {
                if let SessionPhase::Working {
                    execution: Some(execution),
                    activity,
                    ..
                } = status
                    && WorkflowActivity::Implementing == *activity
                    && execution.has_comparison()
                {
                    self.declaration_comparison(id, execution)?;
                }
            }
            TimelineEntry::ObservedAgent {
                id,
                agent,
                children,
                ..
            } => {
                self.observed_agent(id, agent, children, depth)?;
            }
            TimelineEntry::AgentLifecycle {
                id,
                run,
                exchange: interaction,
                agent,
                ..
            } => {
                if interaction.is_empty() {
                    self.literal(
                        id,
                        &agent_summary(run, None, self.now_ms),
                        Some(TranscriptAction::Agent {
                            run_id: run.id.clone(),
                        }),
                    )?;
                } else {
                    let children = agent
                        .iter()
                        .filter_map(|entry| match entry {
                            TimelineEntry::AgentLifecycle { id, .. } => Some((id.as_str(), entry)),
                            _ => None,
                        })
                        .collect();
                    for exchange in interaction {
                        self.interaction(exchange, &children, depth)?;
                    }
                }
            }
        }
        Ok(())
    }

    /// Render a persisted plan settlement at its causal position in the execution.
    fn plan_resolution(
        &mut self,
        resolution: &crate::plan::PlanResolutionRecord,
        deviation: &[crate::plan::PlanDeviation],
        audit: Option<&crate::plan::PlanAudit>,
    ) -> Result<()> {
        let id = &resolution.id;
        let tasks = &resolution.task_summary;
        let tests = &resolution.test_summary;
        self.literal(
            id,
            &format!(
                "Plan {:?} · {}/{} tasks completed · {} blocked",
                resolution.kind, tasks.completed, tasks.total, tasks.blocked
            ),
            Some(TranscriptAction::Plan {
                plan_id: resolution.plan_id.clone(),
                revision: None,
            }),
        )?;
        let section = self.begin_section(2);
        self.literal(
            &format!("{id}:tests"),
            &format!(
                "Tests: {} passed, {} failed, {} skipped, {} not run",
                tests.passed, tests.failed, tests.skipped, tests.not_run
            ),
            None,
        )?;
        for deviation in deviation {
            self.markdown(
                &format!("{id}:deviation:{}", deviation.id),
                &format!("{}\n{}", deviation.summary, deviation.reason),
                MarkdownRole::Detail,
            )?;
        }
        if let Some(audit) = audit {
            self.literal(
                &format!("{id}:audit"),
                &format!(
                    "Audit: {} unplanned paths, {} unchanged planned paths",
                    audit.unplanned_paths.len(),
                    audit.unchanged_planned_paths.len()
                ),
                None,
            )?;
        }
        self.finish_section(section, id, true);
        Ok(())
    }

    /// Render planning evidence at its owning exchange position.
    fn plan_event(&mut self, event: &crate::plan::ExchangePlanEvent) -> Result<()> {
        use crate::plan::{PlanEventContent, PlanExecutionLifecycleEvent, PlanLifecycleKind};
        match &event.content {
            PlanEventContent::Lifecycle { title, lifecycle } => {
                if lifecycle.kind == PlanLifecycleKind::QuestionAsked
                    && let Some(question) = &lifecycle.question
                {
                    return self.question(&event.id, question, lifecycle.answer.as_deref());
                }
                let label = match lifecycle.kind {
                    PlanLifecycleKind::QuestionAsked => "Clarification requested",
                    PlanLifecycleKind::QuestionAnswered => "Clarification answered",
                    PlanLifecycleKind::QuestionWithdrawn => "Clarification withdrawn",
                    PlanLifecycleKind::Created => "Plan submitted",
                    PlanLifecycleKind::RevisionCreated => "Plan submitted",
                    PlanLifecycleKind::ChangesRequested => "Plan revision requested",
                    PlanLifecycleKind::Accepted => "Plan accepted",
                    PlanLifecycleKind::Cancelled => "Plan rejected",
                    PlanLifecycleKind::RevisionStopped => "Plan revision stopped",
                };
                let question = matches!(
                    lifecycle.kind,
                    PlanLifecycleKind::QuestionAsked
                        | PlanLifecycleKind::QuestionAnswered
                        | PlanLifecycleKind::QuestionWithdrawn
                );
                let summary = if lifecycle.kind == PlanLifecycleKind::QuestionAnswered {
                    let answer = lifecycle
                        .answer
                        .as_deref()
                        .unwrap_or("")
                        .trim()
                        .strip_prefix("Planning feedback:")
                        .unwrap_or(lifecycle.answer.as_deref().unwrap_or(""))
                        .trim()
                        .trim_start_matches("- ")
                        .replace("\n- ", ", ");
                    if answer.contains("[automatic timeout]") {
                        format!("● Automatic timeout: {answer}")
                    } else {
                        format!("● You answered: {answer}")
                    }
                } else if question {
                    format!("▸ {label}")
                } else {
                    format!("▸ {label}: {title} · revision {}", lifecycle.model_revision)
                };
                self.literal(
                    &event.id,
                    &summary,
                    (!question).then(|| TranscriptAction::Plan {
                        plan_id: lifecycle.plan_id.clone(),
                        revision: Some(lifecycle.model_revision),
                    }),
                )?;
                let section = self.begin_section(2);
                if lifecycle.kind == PlanLifecycleKind::QuestionAnswered {
                    self.prompt.push(BlockId(event.id.clone()));
                }
                if let Some(question) = lifecycle.question.as_ref().filter(|_| {
                    !matches!(
                        lifecycle.kind,
                        PlanLifecycleKind::QuestionAnswered | PlanLifecycleKind::QuestionWithdrawn
                    )
                }) {
                    for (index, question) in question.questions.iter().enumerate() {
                        self.markdown(
                            &format!("{}:question:{index}", event.id),
                            &question.question,
                            MarkdownRole::Detail,
                        )?;
                        for (option, value) in question.options.iter().enumerate() {
                            self.literal(
                                &format!("{}:question:{index}:option:{option}", event.id),
                                &format!("{}: {}", value.label, value.description),
                                None,
                            )?;
                        }
                    }
                }
                if let Some(comment) = lifecycle.overall_comment.as_ref().filter(|_| {
                    lifecycle.kind != PlanLifecycleKind::ChangesRequested || event.node_count == 0
                }) {
                    self.markdown(
                        &format!("{}:comment", event.id),
                        comment,
                        MarkdownRole::Detail,
                    )?;
                }
                if let Some(answer) = &lifecycle.answer {
                    self.markdown(
                        &format!("{}:answer", event.id),
                        answer,
                        MarkdownRole::Detail,
                    )?;
                }
                for (index, annotation) in lifecycle.annotation.iter().enumerate() {
                    self.markdown(
                        &format!("{}:annotation:{index}", event.id),
                        &format!("{}\n{}", annotation.label, annotation.body),
                        MarkdownRole::Comment,
                    )?;
                }
                self.finish_section(section, &event.id, true);
            }
            PlanEventContent::Execution { event: lifecycle } => {
                let label = match lifecycle {
                    PlanExecutionLifecycleEvent::Review {
                        title, revision, ..
                    } => format!("{title} · revision {revision}"),
                    PlanExecutionLifecycleEvent::Completed { title } => {
                        format!("Plan complete: {title}")
                    }
                    PlanExecutionLifecycleEvent::Failed { title, reason } => format!(
                        "Plan failed: {title} — {}",
                        reason.replace(['\n', '\r'], " ")
                    ),
                };
                self.event_row(&event.id, &label, "", None)?;
            }
            PlanEventContent::Resolution {
                resolution,
                deviation,
                audit,
            } => {
                self.plan_resolution(resolution, deviation, audit.as_ref())?;
            }
        }
        Ok(())
    }

    /// Freeze unavailable native-child display clocks without inventing a native completion.
    fn observed_agent(
        &mut self,
        id: &str,
        agent: &crate::agent::ObservedAgent,
        children: &[TimelineEntry],
        depth: usize,
    ) -> Result<()> {
        let original_now = self.now_ms;
        if agent.availability() == crate::agent::ObservedAgentAvailability::Unavailable {
            self.now_ms = agent.observation_boundary_ms();
        }
        let rendered = stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            self.observed_agent_content(id, agent, children, depth)
        });
        self.now_ms = original_now;
        rendered
    }

    /// Present native child history without managed-agent action or task controls.
    fn observed_agent_content(
        &mut self,
        id: &str,
        agent: &crate::agent::ObservedAgent,
        children: &[TimelineEntry],
        depth: usize,
    ) -> Result<()> {
        use crate::agent::ObservedAgentState;
        use forge_provider_api::agent::AgentOutcome;
        let description = agent.description();
        let state = observed_state_label(agent.state());
        let unavailable =
            agent.availability() == crate::agent::ObservedAgentAvailability::Unavailable;
        self.literal(
            id,
            &observed_heading_text(
                description,
                if unavailable {
                    "observation unavailable"
                } else {
                    state
                },
            ),
            None,
        )?;
        let section = self.begin_section(2);
        if unavailable {
            self.literal(
                &format!("{id}:last-state"),
                &format!("Last native state: {state}"),
                None,
            )?;
        }
        if let Some(task) = description
            .task
            .as_deref()
            .filter(|task| !task.trim().is_empty())
        {
            self.markdown(&format!("{id}:task"), task, MarkdownRole::Detail)?;
        }
        if let ObservedAgentState::Finished(AgentOutcome::Failed(failure)) = agent.state() {
            self.literal(&format!("{id}:failure"), &failure.to_string(), None)?;
        }
        let no_managed_agents = HashMap::new();
        self.host_file_change_records(agent.pending_file_changes())?;
        for exchange in agent.exchanges() {
            self.interaction(exchange, &no_managed_agents, depth + 1)?;
        }
        for child in children {
            self.entry(child, depth + 1)?;
        }
        let finished = unavailable || matches!(agent.state(), ObservedAgentState::Finished(_));
        let node = self.finish_section(section, id, finished);
        node.lifecycle = if finished {
            NodeLifecycle::Settled
        } else {
            NodeLifecycle::Live
        };
        Ok(())
    }

    /// Summarize the children this exchange delegated once each reaches a terminal state.
    ///
    /// Running children belong to the status area, so the root lists only finished children and
    /// its heading counts them against every delegation. Leaves keep the agent action, which
    /// opens the child's own transcript, but never expand inline.
    fn agent_results(
        &mut self,
        section: ConversationSection<'_>,
        agents: &HashMap<&str, &TimelineEntry>,
    ) -> Result<()> {
        let exchange = section.exchange;
        let delegations = section
            .nodes()
            .filter_map(|node| match node {
                ExchangeNode::AgentReference { agent } => Some(agent),
                _ => None,
            })
            .filter_map(|delegation| {
                agents
                    .get(delegation.id.as_str())
                    .or_else(|| agents.get(delegation.child_agent_id.as_str()))
                    .and_then(|entry| DelegatedAgent::resolve(delegation, entry))
            })
            .collect::<Vec<_>>();
        // A stop cancels every running child while the status area still lists them, and the
        // status closes only once the exchange settles. Until then the summary leaves out the
        // children the stop cancelled, so they join it in the frame in which the status closes,
        // and the transcript above moves once instead of once per step. Only the user's stop
        // settles the exchange: a restart for a configuration change also collects the turn and
        // its children, but the exchange runs on, so the children it cancelled are drawn at once.
        // A child cancelled before the stopped turn started, by a restart or by the user, is
        // already drawn, so the summary keeps it; withholding it emptied the summary mid-stop.
        let stop_started_ms = (!section.is_finished()
            && (exchange.cancellation_requested
                || exchange.finalization_outcome()
                    == Some(crate::exchange::ExchangeOutcome::Cancelled)))
        .then(|| {
            section
                .turns()
                .last()
                .map_or(i64::MIN, |turn| turn.started_at_ms())
        });
        let identity = format!("{}:agents", section.id());
        self.agent_group(
            &identity,
            &delegations,
            section.is_finished(),
            stop_started_ms,
        )
    }

    /// Summarize the latest run of each delegated child that has finished.
    ///
    /// `stop_started_ms` withholds the children that ended cancelled at or after that time,
    /// which a stop of their parent cancelled, until that parent settles.
    fn agent_group(
        &mut self,
        identity: &str,
        delegations: &[DelegatedAgent<'_>],
        closed: bool,
        stop_started_ms: Option<i64>,
    ) -> Result<()> {
        // A parent can run one child several times in an exchange, through a model follow-up or a
        // user's, and each run is its own delegation. The summary names each child once, by its
        // latest run, so it never lists the same child twice with different results.
        let mut latest_runs: Vec<&DelegatedAgent<'_>> = Vec::new();
        for delegated in delegations {
            match latest_runs
                .iter_mut()
                .find(|latest| latest.run.id == delegated.run.id)
            {
                Some(latest)
                    if delegated.exchange.created_at_ms >= latest.exchange.created_at_ms =>
                {
                    *latest = delegated;
                }
                Some(_) => {}
                None => latest_runs.push(delegated),
            }
        }
        let finished = latest_runs
            .iter()
            .copied()
            .filter(|delegated| {
                let cancelled_by_stop = stop_started_ms.is_some_and(|stop_started_ms| {
                    delegated.exchange.state() == ExchangeState::Cancelled
                        && delegated
                            .exchange
                            .completed_at_ms()
                            .is_none_or(|completed_at_ms| completed_at_ms >= stop_started_ms)
                });
                delegated.exchange.is_finished() && !cancelled_by_stop
            })
            .collect::<Vec<_>>();
        if finished.is_empty() {
            return Ok(());
        }
        let heading = agent_group_heading(self.now_ms, latest_runs.len(), &finished);
        self.literal(identity, &heading, None)?;
        let section = self.begin_section(2);
        for delegated in finished {
            self.agent_result(identity, delegated)?;
        }
        self.finish_section(section, identity, closed);
        Ok(())
    }

    fn agent_result(&mut self, identity: &str, delegated: &DelegatedAgent<'_>) -> Result<()> {
        stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            let exchange = delegated.exchange;
            let leaf = format!("{identity}:{}", delegated.delegation.id);
            self.literal(
                &leaf,
                &agent_result_label(self.now_ms, delegated),
                Some(TranscriptAction::Agent {
                    run_id: delegated.run.id.clone(),
                }),
            )?;
            let nested = exchange
                .node_list
                .iter()
                .filter_map(|node| match node {
                    ExchangeNode::AgentReference { agent } => Some(agent),
                    _ => None,
                })
                .filter_map(|delegation| {
                    delegated
                        .children
                        .iter()
                        .find(|entry| {
                            entry.id() == delegation.id || entry.id() == delegation.child_agent_id
                        })
                        .and_then(|entry| DelegatedAgent::resolve(delegation, entry))
                })
                .collect::<Vec<_>>();
            if nested.iter().any(|child| child.exchange.is_finished()) {
                let section = self.begin_section(2);
                self.agent_group(&format!("{leaf}:agents"), &nested, true, None)?;
                self.finish_section(section, &leaf, false);
            }
            Ok(())
        })
    }

    fn question(
        &mut self,
        id: &str,
        question: &crate::plan::PlanQuestionSet,
        answer: Option<&str>,
    ) -> Result<()> {
        let header = question
            .questions
            .iter()
            .map(|question| question.header.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        self.literal(
            id,
            &format!("▸ Question presented: {header}"),
            Some(TranscriptAction::Question {
                question_set_id: question.id.clone(),
            }),
        )?;
        let section = self.begin_section(2);
        for (index, question) in question.questions.iter().enumerate() {
            self.markdown(
                &format!("{id}:question:{index}"),
                &question.question,
                MarkdownRole::Detail,
            )?;
            for (option, value) in question.options.iter().enumerate() {
                self.literal(
                    &format!("{id}:question:{index}:option:{option}"),
                    &format!("{}: {}", value.label, value.description),
                    None,
                )?;
            }
        }
        if let Some(answer) = answer {
            self.markdown(&format!("{id}:answer"), answer, MarkdownRole::Detail)?;
        }
        self.finish_section(section, id, true);
        Ok(())
    }

    fn declaration_comparison(
        &mut self,
        status_id: &str,
        execution: &ExecutionStatus,
    ) -> Result<()> {
        let identity = format!("{status_id}:implementation:{}", execution.id);
        self.literal(&identity, "▸ Declaration comparison", None)?;
        let section = self.begin_section(2);
        let progress = &execution.progress;
        let mut file = BTreeMap::<&str, Vec<(&str, &str)>>::new();
        for (state, findings) in [
            ("missing", &progress.missing),
            ("different", &progress.different),
            ("unverified", &progress.unverified),
        ] {
            for finding in findings {
                let (path, detail) = finding.split_once(": ").unwrap_or((finding, ""));
                file.entry(path).or_default().push((state, detail));
            }
        }
        for (path, findings) in &file {
            let file_id = format!("{identity}:{}", crate::plan::digest(path.as_bytes()));
            let state = findings
                .iter()
                .map(|(state, _)| *state)
                .collect::<std::collections::BTreeSet<_>>()
                .into_iter()
                .collect::<Vec<_>>()
                .join(" · ");
            self.literal(&file_id, &format!("▸ {path} · {state}"), None)?;
            let detail_section = self.begin_section(2);
            for (index, (state, detail)) in findings.iter().enumerate() {
                self.literal(
                    &format!("{file_id}:finding:{index}"),
                    if detail.is_empty() { state } else { detail },
                    None,
                )?;
            }
            self.finish_section(detail_section, &file_id, true);
        }
        if !progress.matched.is_empty() {
            let matched_id = format!("{identity}:matched");
            self.literal(
                &matched_id,
                &format!("▸ Matched files · {}", progress.matched.len()),
                None,
            )?;
            let matched_section = self.begin_section(2);
            for path in &progress.matched {
                self.literal(
                    &format!("{identity}:{}", crate::plan::digest(path.as_bytes())),
                    path,
                    None,
                )?;
            }
            self.finish_section(matched_section, &matched_id, true);
        }
        self.finish_section(section, &identity, true);
        Ok(())
    }

    fn interaction(
        &mut self,
        interaction: &Exchange,
        agents: &HashMap<&str, &TimelineEntry>,
        depth: usize,
    ) -> Result<()> {
        let Some(sections) = interaction.conversation_sections() else {
            return self.interaction_section(
                ConversationSection::whole(interaction),
                agents,
                depth,
            );
        };
        for section in sections {
            let id = section.id();
            let first = self.block.len();
            self.interaction_section(section, agents, depth)?;
            for block in &mut self.block[first..] {
                if block.metadata.transcript_exchange.is_none() {
                    block.metadata.transcript_exchange = Some(id.to_string());
                }
            }
        }
        Ok(())
    }

    fn interaction_section(
        &mut self,
        section: ConversationSection<'_>,
        agents: &HashMap<&str, &TimelineEntry>,
        depth: usize,
    ) -> Result<()> {
        let interaction = section.exchange;
        let id = section.id();
        let turns = section.turns();
        if section
            .nodes()
            .any(|node| matches!(node, ExchangeNode::AgentReference { .. }))
            && turns.is_empty()
        {
            self.content(
                section,
                agents,
                depth,
                section.content(&section.nodes().collect::<Vec<_>>(), true)?,
                None,
            )?;
            return self.agent_results(section, agents);
        }
        if depth == 0 && self.leading_separator {
            self.literal(&format!("{id}:separator"), "", None)?;
        }
        let layout = super::layout::ExchangeLayout::scoped(section)?;
        self.content_nodes(
            section,
            agents,
            depth,
            &layout.opening,
            Some(&layout.questions),
        )?;
        if let Some(content) = section.user_opening() {
            let prompt_id = format!("{id}:prompt");
            if let Some(group) = super::question::QuestionGroup::from_content(&prompt_id, content) {
                self.question_group(&group, section, agents, depth)?;
            } else {
                let text = content.label();
                if !text.is_empty() {
                    let access_label =
                        turns
                            .first()
                            .and_then(|turn| turn.access_label())
                            .or_else(|| {
                                section
                                    .is_first()
                                    .then_some(interaction.opening_access_label.as_deref())
                                    .flatten()
                            });
                    let mut prompt = TranscriptRenderer::new(self.content_width())?
                        .prompt_with_access(BlockId(prompt_id), &text, access_label)?;
                    prompt.metadata.prompt_input_id = section.input_id().map(str::to_owned);
                    self.prompt.push(prompt.id.clone());
                    self.push(prompt)?;
                }
            }
        } else if let crate::exchange::ExchangeOpening::TaskStarted { start } = &interaction.opening
        {
            self.task_notice(
                &format!("{id}:start"),
                &start.heading(),
                &interaction.prompt,
            )?;
        } else if let crate::exchange::ExchangeOpening::TaskContinuation { reason } =
            &interaction.opening
        {
            if let Some(request) = layout.opening.iter().find(|node| {
                matches!(
                    node, ExchangeNode::PlanEvent { event } if matches!(
                        &event.content, crate::plan::PlanEventContent::Lifecycle { lifecycle, .. }
                        if lifecycle.kind == crate::plan::PlanLifecycleKind::ChangesRequested
                    )
                )
            }) {
                // The decision is the opening prompt, not a second notice above the same input.
                self.prompt.push(BlockId(request.id().to_owned()));
            } else {
                self.task_notice(&format!("{id}:origin"), reason, &interaction.prompt)?;
            }
        }
        // A task notice whose exchange settled with nothing beneath it stands alone: a heading
        // there would summarize no work, as a goal paused before its first answer shows.
        if !(agents.is_empty()
            && !section.is_split()
            && interaction.is_settled_output_free_task_notice())
        {
            let fold = self.begin_exchange_activity(section)?;
            self.content(
                section,
                agents,
                depth,
                layout.thinking,
                Some(&layout.questions),
            )?;
            // A native child the provider ran inside this turn stays inside its Thought, where it
            // ran, before the answer that followed it, whether the turn is running or settled.
            let mut observed = agents
                .values()
                .filter_map(|entry| match entry {
                    TimelineEntry::ObservedAgent {
                        id, created_at_ms, ..
                    } if section.is_first() => Some(((*created_at_ms, id.as_str()), *entry)),
                    _ => None,
                })
                .collect::<Vec<_>>();
            observed.sort_by_key(|(order, _)| *order);
            if depth == 0
                && section.is_last()
                && observed.is_empty()
                && layout.questions.group.is_empty()
                && layout.questions.nested.is_empty()
            {
                self.activity_tail = Some(id.to_string());
            }
            for (_, entry) in observed {
                self.entry(entry, depth + 1)?;
            }
            self.finish_exchange_activity(section, fold);
        }
        self.content_nodes(
            section,
            agents,
            depth,
            &layout.steering,
            Some(&layout.questions),
        )?;
        let checklist_position = self.block.len();
        let checklist_after = self.block.last().map(|block| block.id.clone());
        self.provider_checklist(section)?;
        let checklist_end = self.block.len();
        self.host_file_change_records(section.host_file_changes())?;
        self.agent_results(section, agents)?;
        self.interaction_results(section, layout.checks)?;
        self.content_nodes(
            section,
            agents,
            depth,
            &layout.results,
            Some(&layout.questions),
        )?;
        let response_position = self.block.len();
        let vacant_response_tail = depth == 0
            && section.is_last()
            && layout.response.is_none()
            && layout.questions.group.is_empty()
            && layout.questions.nested.is_empty()
            && (!section.is_split()
                || interaction.turn.last().is_some_and(|turn| {
                    turn.state() == crate::turn::TurnState::Running
                        && turns.iter().all(|scoped| scoped.id() == turn.id())
                }));
        if let Some((node, response)) = layout.response {
            self.markdown(node.id(), response.text(), MarkdownRole::Response)?;
        }
        // An execution's completion or failure concludes the exchange, so it follows the response.
        self.content_nodes(
            section,
            agents,
            depth,
            &layout.conclusion,
            Some(&layout.questions),
        )?;
        for (index, record) in section.tool_timeouts().enumerate() {
            self.literal(
                &format!("{id}:tool-timeout:{index}"),
                &super::tool_outcome::timeout_notice(interaction, record),
                None,
            )?;
        }
        for turn in turns {
            for (index, error) in turn.errors().iter().enumerate() {
                self.literal(
                    &format!("{id}:turn:{}:error:{index}", turn.id()),
                    &format!("Provider turn error: {error}"),
                    None,
                )?;
            }
            if let crate::turn::TurnState::Finished {
                outcome:
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: reason,
                    },
            } = turn.state()
            {
                if let Some(notice) = turn_stop_notice(reason) {
                    self.literal(
                        &format!("{id}:turn:{}:stop-reason", turn.id()),
                        notice,
                        None,
                    )?;
                }
            }
        }
        if depth == 0
            && section.is_last()
            && checklist_end == self.block.len()
            && let Some(after) = checklist_after
        {
            self.checklist_tail = Some((id.to_string(), after, checklist_position));
        }
        if vacant_response_tail && response_position == self.block.len() {
            self.response_tail = Some(id.into_owned());
        }
        Ok(())
    }

    fn begin_exchange_activity(&mut self, section: ConversationSection<'_>) -> Result<Section> {
        let id = section.id();
        let facts = ExchangeHeading::for_section(section);
        let heading = facts.render(
            ExchangeHeadingFrame::for_section(section, &id),
            self.now_ms,
            self.content_width(),
            self.show_token_usage,
        )?;
        self.exchange_headings.insert(id.to_string(), facts);
        self.push(heading)?;
        Ok(self.begin_section(2))
    }

    fn finish_exchange_activity(&mut self, section: ConversationSection<'_>, fold: Section) {
        let node = self.finish_section(
            fold,
            &format!("{}:exchange", section.id()),
            section.is_finished(),
        );
        node.kind = NodeKind::Exchange;
        node.lifecycle = if section.is_finished() {
            NodeLifecycle::Settled
        } else {
            NodeLifecycle::Live
        };
    }

    /// Project the exchange's file changes and the check runs of its first turn.
    fn interaction_results(
        &mut self,
        section: ConversationSection<'_>,
        checks: Vec<&crate::checks::CheckRun>,
    ) -> Result<()> {
        let identity = format!("{}:results", section.id());
        self.workspace_changes(&format!("{identity}:changes"), section)?;
        self.check_group(&identity, checks.into_iter())
    }

    /// Combines attempts under a stable owner while preserving each command's output source.
    fn check_group<'run>(
        &mut self,
        identity: &str,
        runs: impl Iterator<Item = &'run crate::checks::CheckRun>,
    ) -> Result<()> {
        let mut runs: Vec<_> = runs
            .filter(|run| run.state != crate::checks::CheckState::Running)
            .collect();
        runs.sort_by(|left, right| {
            left.started_at_ms
                .cmp(&right.started_at_ms)
                .then_with(|| left.id.cmp(&right.id))
        });
        let Some(latest) = runs.last() else {
            return Ok(());
        };
        // The latest run carries the completion title and its selected skips, which explain a
        // run that started no check; earlier runs contribute only commands that executed.
        let mut combined = (**latest).clone();
        combined.id = identity.to_owned();
        combined.commands = runs
            .iter()
            .flat_map(|run| {
                let latest = std::ptr::eq(*run, *latest);
                run.commands
                    .iter()
                    .filter(move |command| match command.state {
                        crate::checks::CheckState::Pending => false,
                        crate::checks::CheckState::Skipped => latest && command.selected,
                        _ => true,
                    })
            })
            .map(|command| {
                let mut command = command.clone();
                command.id = format!("{}:command:{}", combined.id, command.id);
                command
            })
            .collect();
        let facts: Vec<_> = runs.iter().map(|run| CheckRunFacts::capture(run)).collect();
        let (heading, _) = CheckRunFacts::group(&facts).context("check group lost its runs")?;
        self.checks(&combined, false, Some(&heading))
    }

    fn verification_result(
        &mut self,
        _exchange_id: &str,
        id: &str,
        result: &crate::exchange::VerificationResult,
    ) -> Result<()> {
        use crate::plan::execution::VerificationStatus;
        let status = result.status;
        let identity = id.to_owned();
        if status == VerificationStatus::Passed
            && result
                .report
                .as_ref()
                .is_none_or(|report| report.manual_checks.is_empty())
        {
            let summary = result
                .phase_summary
                .as_deref()
                .unwrap_or("")
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ");
            return self.literal(
                &identity,
                &format!(
                    "◇ Verification passed{}",
                    if summary.is_empty() {
                        String::new()
                    } else {
                        format!(" · {summary}")
                    }
                ),
                None,
            );
        }
        let label = match status {
            VerificationStatus::Failed => "Verification failed",
            VerificationStatus::Blocked => "Verification blocked",
            VerificationStatus::Passed => "Verification passed",
        };
        let manual_checks = result
            .report
            .as_ref()
            .map_or(&[][..], |report| report.manual_checks.as_slice());
        let failed = manual_checks
            .iter()
            .filter(|check| check.status == VerificationStatus::Failed)
            .count();
        let blocked = manual_checks
            .iter()
            .filter(|check| check.status == VerificationStatus::Blocked)
            .count();
        let mut totals = Vec::new();
        if failed > 0 {
            totals.push(format!(
                "{failed} failed check{}",
                if failed == 1 { "" } else { "s" }
            ));
        }
        if blocked > 0 {
            totals.push(format!(
                "{blocked} blocked check{}",
                if blocked == 1 { "" } else { "s" }
            ));
        }
        if !result.declaration_findings.is_empty() {
            totals.push(format!(
                "{} declaration mismatch{}",
                result.declaration_findings.len(),
                if result.declaration_findings.len() == 1 {
                    ""
                } else {
                    "es"
                }
            ));
        }
        let suffix = if totals.is_empty() {
            String::new()
        } else {
            format!(" · {}", totals.join(", "))
        };
        self.literal(&identity, &format!("▸ {label}{suffix}"), None)?;
        let section = self.begin_section(2);
        if !manual_checks.is_empty() {
            let group_id = format!("{identity}:Manual");
            let counts = [
                (VerificationStatus::Passed, "passed"),
                (VerificationStatus::Failed, "failed"),
                (VerificationStatus::Blocked, "blocked"),
            ]
            .into_iter()
            .filter_map(|(status, label)| {
                let count = manual_checks
                    .iter()
                    .filter(|check| check.status == status)
                    .count();
                (count > 0).then(|| format!("{count} {label}"))
            })
            .collect::<Vec<_>>()
            .join(", ");
            self.literal(&group_id, &format!("▸ Manual checks · {counts}"), None)?;
            let group = self.begin_section(2);
            for (index, check) in manual_checks.iter().enumerate() {
                let check_id = format!("{group_id}:{index}");
                let status = match check.status {
                    VerificationStatus::Passed => "passed",
                    VerificationStatus::Failed => "failed",
                    VerificationStatus::Blocked => "blocked",
                };
                self.literal(
                    &check_id,
                    &format!("▸ {} · {status}", check.label.replace(['\r', '\n'], " ")),
                    None,
                )?;
                let check_section = self.begin_section(2);
                self.markdown(
                    &format!("{check_id}:note"),
                    check.note.trim_end(),
                    MarkdownRole::Detail,
                )?;
                for (source_index, evidence_id) in check.observed_in.iter().enumerate() {
                    let action = result
                        .evidence_sources
                        .get(evidence_id)
                        .and_then(|source| self.display.source_tool(source))
                        .map(|call_id| TranscriptAction::Tool { call_id });
                    self.literal(
                        &format!("{check_id}:observed_in:{source_index}"),
                        "Command output",
                        action,
                    )?;
                }
                self.finish_section(check_section, &check_id, true);
            }
            self.finish_section(group, &group_id, true);
        }
        if !result.declaration_findings.is_empty() || !result.declaration_changes.is_empty() {
            let declaration_id = format!("{identity}:declarations");
            let count = result
                .declaration_findings
                .len()
                .max(result.declaration_changes.len());
            self.literal(
                &declaration_id,
                &format!(
                    "▸ Declarations · {count} mismatch{}",
                    if count == 1 { "" } else { "es" }
                ),
                None,
            )?;
            let declarations = self.begin_section(2);
            let mut files = std::collections::BTreeMap::<
                &str,
                Vec<&crate::plan::execution::DeclarationMismatch>,
            >::new();
            for change in &result.declaration_changes {
                files.entry(&change.path).or_default().push(change);
            }
            for (file_index, (path, changes)) in files.into_iter().enumerate() {
                let file_id = format!("{declaration_id}:{file_index}");
                self.literal(
                    &file_id,
                    &format!(
                        "▸ {path} · {} mismatch{}",
                        changes.len(),
                        if changes.len() == 1 { "" } else { "es" }
                    ),
                    None,
                )?;
                let file = self.begin_section(2);
                for (index, change) in changes.iter().enumerate() {
                    let tree = super::changes::ChangeTree::declaration(
                        &TranscriptRenderer::new(self.content_width())?,
                        &format!("{file_id}:{index}"),
                        &change.name,
                        &change.diff,
                    )?;
                    self.action.extend(tree.action);
                    for block in tree.block {
                        self.push(block)?;
                    }
                }
                self.finish_section(file, &file_id, true);
            }
            for (index, finding) in result.declaration_findings.iter().enumerate() {
                if result
                    .declaration_changes
                    .iter()
                    .any(|change| finding == &change.finding)
                {
                    continue;
                }
                self.markdown(
                    &format!("{declaration_id}:finding:{index}"),
                    finding,
                    MarkdownRole::Detail,
                )?;
            }
            self.finish_section(declarations, &declaration_id, true);
        }
        let findings = result
            .report
            .as_ref()
            .map_or(result.findings.as_slice(), |report| {
                report.findings.as_slice()
            });
        if !findings.is_empty() {
            let finding_id = format!("{identity}:findings");
            self.literal(
                &finding_id,
                &format!("▸ Findings · {}", findings.len()),
                None,
            )?;
            let finding_section = self.begin_section(2);
            for (index, finding) in findings.iter().enumerate() {
                self.markdown(
                    &format!("{finding_id}:{index}"),
                    finding,
                    MarkdownRole::Detail,
                )?;
            }
            self.finish_section(finding_section, &finding_id, true);
        }
        if manual_checks.is_empty()
            && findings.is_empty()
            && result.declaration_findings.is_empty()
            && let Some(reason) = result
                .report
                .as_ref()
                .and_then(|report| report.reason.as_deref())
                .or(result.phase_summary.as_deref())
        {
            self.markdown(&format!("{identity}:reason"), reason, MarkdownRole::Detail)?;
        }
        self.finish_section(section, &identity, true);
        Ok(())
    }

    fn content<'exchange>(
        &mut self,
        section: ConversationSection<'exchange>,
        agents: &HashMap<&str, &TimelineEntry>,
        depth: usize,
        content: crate::exchange::ExchangeContentView<'exchange>,
        questions: Option<&super::question::QuestionHistory<'exchange>>,
    ) -> Result<()> {
        for part in &content.part {
            match part {
                crate::exchange::EntryPart::Event(nodes) => {
                    self.content_nodes(section, agents, depth, nodes, questions)?;
                }
                crate::exchange::EntryPart::Commentary(index) => {
                    self.commentary(section, &content.commentary[*index])?;
                }
            }
        }
        Ok(())
    }

    /// Keep active commentary open so the latest tool heading remains visible.
    fn commentary<'exchange>(
        &mut self,
        interaction: ConversationSection<'exchange>,
        thought: &crate::exchange::CommentaryView<'exchange>,
    ) -> Result<()> {
        let section = if let Some(message) = thought.message {
            self.markdown(&thought.id, message.text(), MarkdownRole::Commentary)?;
            thought.has_activity().then(|| self.begin_section(2))
        } else if thought.initial_heading {
            self.markdown(
                &thought.id,
                "Considering initial steps",
                MarkdownRole::Commentary,
            )?;
            Some(self.begin_section(2))
        } else {
            None
        };
        self.tool_group(&thought.tools, interaction)?;
        self.approval_timeouts(&thought.tools, interaction.exchange)?;
        if let Some(first) = thought.writes.call.first() {
            let calls = thought.writes.call.iter().collect::<Vec<_>>();
            let tail = self.file_change_group(first.id, &calls, interaction)?;
            if thought.writes.current
                && let Some(heading) = self.exchange_headings.get_mut(interaction.id().as_ref())
            {
                heading.current_file_change = tail;
            }
        }
        self.check_group(
            &format!("{}:results", thought.id),
            thought.checks.iter().copied(),
        )?;
        if let Some(section) = section {
            let live = thought.tools.live || thought.writes.live;
            if live && let Some(heading) = self.exchange_headings.get_mut(interaction.id().as_ref())
            {
                heading.clock_sensitive_fold = true;
            }
            let node = self.finish_section(section, &thought.id, !live);
            node.kind = NodeKind::Thought;
            node.lifecycle = if live {
                NodeLifecycle::Live
            } else {
                NodeLifecycle::Settled
            };
        }
        Ok(())
    }

    /// Record each approval that expired for a call in this group directly beneath the group.
    ///
    /// The expiry belongs with the request that asked for it. A continuation turn, when one
    /// follows, opens later with the same notice; when the turn completed normally there is no
    /// continuation, and this row is the transcript's only record of the expiry.
    fn approval_timeouts(
        &mut self,
        group: &crate::exchange::ThoughtGroup<'_>,
        exchange: &Exchange,
    ) -> Result<()> {
        for call in &group.call {
            for event in &exchange.approval_resolution {
                let crate::provider::PermissionApprovalEvent::Resolved(resolution) = event else {
                    continue;
                };
                let crate::provider::ApprovalScope::Item {
                    thread_id,
                    turn_id,
                    item_id,
                } = &resolution.scope
                else {
                    continue;
                };
                if thread_id != &call.turn.provider().thread_id
                    || turn_id != &call.turn.provider().turn_id
                    || item_id.as_str() != call.tool.id
                    || !resolution.targets.iter().any(|target| {
                        matches!(
                            target.decision,
                            crate::provider::PermissionDecision::TimedOut
                        )
                    })
                {
                    continue;
                }
                let identity = format!("{}:approval-timeout", resolution.request_id.as_str());
                let mut detail = format!(
                    "Request
  {}

Action",
                    call.tool.title
                );
                if let Some(execution) = super::tool_outcome::execution(exchange, call) {
                    detail.push_str(&crate::provider::approval_timeout::execution_display(
                        execution,
                    )?);
                }
                detail.push_str(
                    "

",
                );
                detail.push_str(crate::provider::approval_timeout::TIMEOUT_OUTCOME);
                // An event row with a body folds closed on its own, as task notices do.
                self.literal(
                    &identity,
                    &format!(
                        "◇ An approval timed out
{detail}"
                    ),
                    None,
                )?;
            }
        }
        Ok(())
    }

    fn tool_group(
        &mut self,
        group: &crate::exchange::ThoughtGroup<'_>,
        section: ConversationSection<'_>,
    ) -> Result<()> {
        let Some(first) = group.call.first() else {
            return Ok(());
        };
        let start = self.block.len();
        let settled = !group.live;
        if group.live
            && let Some(heading) = self.exchange_headings.get_mut(section.id().as_ref())
        {
            heading.clock_sensitive_fold = true;
        }
        let lifecycle = if settled {
            NodeLifecycle::Settled
        } else {
            NodeLifecycle::Live
        };
        let group_id = format!("{}:tools", first.id);
        let summary = ToolGroupSummary::new(group);
        let instant = section.tool_clock().instant(self.now_ms);
        self.literal(&group_id, &summary.label(instant), None)?;
        for call in &group.call {
            let tool_start = self.block.len();
            let (call_id, more) = self.tool(call, None, &group_id, section.exchange, instant)?;
            let node_id = format!("{call_id}:tool");
            let expansion = self.expansion.get(&node_id).copied();
            let node = self.fold(tool_start, &node_id, true, NodeKind::Tool);
            node.lifecycle = if call.tool.state() == crate::turn::ToolState::Running {
                NodeLifecycle::Live
            } else {
                NodeLifecycle::Settled
            };
            if expansion == Some(true) {
                node.more = more;
            }
            node.resolve(expansion);
        }
        let expansion = self.expansion.get(&group_id).copied();
        let node = self.fold(start, &group_id, true, NodeKind::ToolGroup);
        node.lifecycle = lifecycle;
        node.resolve(expansion);
        self.tool_groups.insert(group_id, summary);
        Ok(())
    }

    fn content_nodes<'exchange>(
        &mut self,
        section: ConversationSection<'exchange>,
        agents: &HashMap<&str, &TimelineEntry>,
        depth: usize,
        visible: &[&'exchange ExchangeNode],
        questions: Option<&super::question::QuestionHistory<'exchange>>,
    ) -> Result<()> {
        let interaction = section.exchange;
        for (position, node) in visible.iter().enumerate() {
            if let Some(group) = questions.and_then(|history| history.group.get(node.id())) {
                self.question_group(group, section, agents, depth)?;
                continue;
            }
            match node {
                ExchangeNode::TimelineEvent { event } => match event.as_ref() {
                    crate::timeline::TimelineEvent::Check { .. } => {
                        anyhow::bail!("exchange checks must belong to commentary")
                    }
                    crate::timeline::TimelineEvent::Session { event } => {
                        self.session_event(event)?
                    }
                },
                ExchangeNode::SkillRead { id, read, .. } => {
                    self.read_row(id, ReadRow::Skill(read))?;
                }
                ExchangeNode::InstructionRead { id, read, .. } => {
                    self.read_row(id, ReadRow::Instruction(read))?;
                }
                ExchangeNode::Compaction { id, compaction } => {
                    self.compaction(id, compaction, compaction_restarted(section, compaction))?
                }
                ExchangeNode::TurnContent {
                    item: crate::turn::TurnItem::Message { .. },
                    ..
                } => {
                    let message = interaction
                        .message_for_node(node)
                        .context("response references a missing provider message")?;
                    if message.kind() == crate::turn::MessageKind::User {
                        self.native_user_message(node.id(), message.text())?;
                    } else {
                        self.markdown(
                            node.id(),
                            message.text(),
                            if message.role().is_none()
                                || (questions.is_none()
                                    && message.delivery() == crate::turn::MessageDelivery::Final)
                            {
                                MarkdownRole::Message
                            } else {
                                MarkdownRole::Commentary
                            },
                        )?;
                    }
                }
                ExchangeNode::TurnContent { .. } => {
                    anyhow::bail!("tool content requires a commentary owner")
                }
                ExchangeNode::PlanEvent { event } => {
                    self.plan_event(event)?;
                }
                ExchangeNode::ExchangeInput { prompt } => {
                    if matches!(prompt.intent, crate::exchange::InputIntent::Clarification | crate::exchange::InputIntent::Answer)
                        && section.nodes().any(|node| matches!(node,
                            ExchangeNode::PlanEvent { event } if matches!(&event.content,
                                crate::plan::PlanEventContent::Lifecycle { lifecycle, .. }
                                if lifecycle.kind == crate::plan::PlanLifecycleKind::QuestionAnswered
                                    && lifecycle.answer.as_deref() == Some(prompt.text.as_str())))) {
                        continue;
                    }
                    // The marker keeps response navigation from treating a delivery attempt as a read.
                    let unconfirmed =
                        prompt.consumption == crate::exchange::InputConsumption::Unconfirmed;
                    let label = match &prompt.intent {
                        crate::exchange::InputIntent::User { content } => match content {
                            crate::input::UserInputContent::UserText { .. } => None,
                            crate::input::UserInputContent::QuestionResponse { .. } => {
                                Some("Question response")
                            }
                            crate::input::UserInputContent::CheckResult { .. } => {
                                Some("Check result")
                            }
                        },
                        crate::exchange::InputIntent::Clarification => Some("You asked"),
                        crate::exchange::InputIntent::Answer => Some("You answered"),
                    };
                    let text = if prompt.intent == crate::exchange::InputIntent::Answer {
                        prompt
                            .text
                            .trim()
                            .strip_prefix("Planning feedback:")
                            .unwrap_or(&prompt.text)
                            .trim()
                            .trim_start_matches("- ")
                            .replace("\n- ", ", ")
                    } else {
                        prompt.text.clone()
                    };
                    let width = self.content_width();
                    let renderer = TranscriptRenderer::new(width)?;
                    let id = BlockId(format!("{}:prompt", prompt.id));
                    let text = match label {
                        Some(label) => format!("{label}: {text}"),
                        None => text,
                    };
                    let block = if unconfirmed {
                        renderer.unconfirmed_prompt(id, &text)?
                    } else {
                        renderer.prompt(id, &text)?
                    };
                    self.prompt.push(block.id.clone());
                    self.push(block)?;
                }
                ExchangeNode::AgentReference { agent } => {
                    let run = agents
                        .get(agent.id.as_str())
                        .or_else(|| agents.get(agent.child_agent_id.as_str()))
                        .and_then(|entry| match entry {
                            TimelineEntry::AgentLifecycle { run, .. } => Some(run.as_ref()),
                            _ => None,
                        });
                    self.agent_spawn(agent, run)?;
                }
                ExchangeNode::QuestionPresented {
                    id,
                    question,
                    answer,
                } => {
                    self.question(id, question, answer.as_deref())?;
                }
                ExchangeNode::QuestionWithdrawn { .. } => {}
                ExchangeNode::PlanCommentResolution { resolution } => {
                    self.plan_comment_resolution(resolution)?;
                }
                ExchangeNode::ImplementationReport {
                    id,
                    reference,
                    report,
                } => {
                    self.literal(id, &format!("▸ {}", reference.summary()), None)?;
                    let section = self.begin_section(2);
                    if let Some(report) = report {
                        self.markdown(
                            &format!("{id}:revisions"),
                            &format!(
                                "Original revision {} · accepted revision {}\n{}",
                                report.original_revision,
                                report.accepted_revision,
                                report
                                    .revisions
                                    .iter()
                                    .map(|revision| format!(
                                        "- Revision {} ({}): {}",
                                        revision.revision, revision.approval, revision.reason
                                    ))
                                    .collect::<Vec<_>>()
                                    .join("\n")
                            ),
                            MarkdownRole::Detail,
                        )?;
                        for (index, file) in report.file.iter().enumerate() {
                            let file_id = format!("{id}:file:{index}");
                            self.literal(&file_id, &format!("▸ {}", file.path), None)?;
                            let file_section = self.begin_section(2);
                            let mut lines = Vec::new();
                            for detail in &file.contract {
                                lines.push(format!("- Contract: {detail}"));
                            }
                            for helper in &file.internal {
                                lines.push(format!("- Internal addition: `{helper}`"));
                            }
                            self.markdown(
                                &format!("{file_id}:details"),
                                &lines.join("\n"),
                                MarkdownRole::Detail,
                            )?;
                            self.finish_section(file_section, &file_id, true);
                        }
                        for (index, unavailable) in report.unavailable.iter().enumerate() {
                            self.markdown(
                                &format!("{id}:unavailable:{index}"),
                                &format!("Unavailable: {unavailable}"),
                                MarkdownRole::Detail,
                            )?;
                        }
                    } else {
                        self.markdown(
                            &format!("{id}:unavailable"),
                            "Report content is unavailable. The saved summary is retained.",
                            MarkdownRole::Detail,
                        )?;
                    }
                    self.finish_section(section, id, true);
                }
                ExchangeNode::VerificationResult { id, result } => {
                    self.verification_result(&section.id(), id, result)?;
                }
                ExchangeNode::ArtifactChange { change } => {
                    let label = if change.declaration.is_some() {
                        None
                    } else {
                        visible
                            .iter()
                            .skip(position + 1)
                            .take_while(|node| !matches!(node, ExchangeNode::ArtifactChange { .. }))
                            .find_map(|node| match node {
                                ExchangeNode::PlanEvent { event } => {
                                    submitted_artifact_label(event)
                                }
                                _ => None,
                            })
                    };
                    self.artifact_change(change, label.as_deref())?;
                }
            }
        }
        Ok(())
    }

    fn plan_comment_resolution(
        &mut self,
        resolution: &crate::exchange::PlanCommentResolution,
    ) -> Result<()> {
        for (index, annotation) in resolution.annotation.iter().enumerate() {
            let identity = format!("{}:comment:{index}", resolution.id);
            self.literal(&identity, &format!("▸ Resolved {}", annotation.label), None)?;
            let section = self.begin_section(2);
            self.markdown(
                &format!("{identity}:body"),
                &annotation.body,
                MarkdownRole::Detail,
            )?;
            self.finish_section(section, &identity, true);
        }
        Ok(())
    }

    fn artifact_change(
        &mut self,
        change: &crate::exchange::ArtifactChange,
        label: Option<&str>,
    ) -> Result<()> {
        let Some(declaration) = &change.declaration else {
            return self.diff(
                &change.id,
                "Changed",
                &change.diff_text,
                "",
                label.map(|label| (change.path.as_str(), label)),
                None,
            );
        };
        let revision_section = if change.revision_request {
            self.literal(
                &format!("{}:request", change.id),
                &format!(
                    "▸ Plan revision requested · revision {}",
                    declaration.revision
                ),
                None,
            )?;
            Some(self.begin_section(2))
        } else {
            None
        };
        if let Some(reason) = &declaration.reason {
            self.literal(&format!("{}:reason", change.id), reason, None)?;
        }
        self.diff(
            &change.id,
            if change.revision_request {
                "Changes"
            } else {
                "Proposed changes"
            },
            &change.diff_text,
            "",
            None,
            Some((declaration, false)),
        )?;
        self.diff(
            &format!("{}:document", change.id),
            "Plan overview",
            &declaration.document_diff,
            "",
            None,
            Some((declaration, true)),
        )?;
        if let Some(section) = revision_section {
            self.finish_section(section, &format!("{}:request", change.id), true);
        }
        Ok(())
    }

    /// Draw one compaction row; `restarted` adds that the turn it stopped ran again afterwards.
    fn compaction(
        &mut self,
        id: &str,
        compaction: &crate::provider::Compaction,
        restarted: bool,
    ) -> Result<()> {
        use crate::provider::CompactionState;
        let explanation = compaction.result.provider_explanation.as_ref();
        let label = match compaction.state {
            CompactionState::Running => return Ok(()),
            CompactionState::Completed => "Context compacted",
            CompactionState::Failed if explanation.is_some() => "Context not compacted",
            CompactionState::Failed => "Context compaction failed",
            CompactionState::Unconfirmed => "Context compaction completion unconfirmed",
        };
        let mut heading = format!("◇ {label}");
        if let Some(explanation) = explanation {
            heading.push_str(&format!(" · {explanation}"));
        }
        // The two figures must be one measure taken around the compaction. The provider's own
        // counts come first: the context meter Harness captured at the start predates the
        // context of a turn the compaction stopped, so beside the provider's post-compaction
        // count it reads as a compaction that grew the context.
        let result = &compaction.result;
        let context_tokens = result
            .pre_compaction_tokens
            .zip(result.post_compaction_tokens)
            .or_else(|| {
                result
                    .before_context
                    .as_ref()
                    .and_then(|context| context.current_tokens)
                    .zip(
                        result
                            .context_window
                            .as_ref()
                            .and_then(|context| context.current_tokens),
                    )
            })
            .or_else(|| {
                result
                    .context_tokens_before
                    .zip(result.context_tokens_after)
            });
        if let Some((before, after)) = context_tokens {
            heading.push_str(&format!(
                " · {} → {} tokens",
                token_display(before),
                token_display(after)
            ));
        }
        if let (Some(started), Some(completed)) =
            (compaction.started_at_ms, compaction.completed_at_ms)
        {
            heading.push_str(&format!(
                " · {}s",
                completed.saturating_sub(started).max(0) / 1_000
            ));
        }
        if restarted {
            heading.push_str(" · turn ran again");
        }
        self.literal(id, &heading, None)?;
        let mut details = Vec::new();
        if let Some(count) = compaction.result.pre_compaction_tokens {
            details.push(format!("Conversation tokens before compaction: {count}"));
        }
        if let Some(count) = compaction.result.post_compaction_tokens {
            details.push(format!("Conversation tokens after compaction: {count}"));
        }
        if let Some(model) = &compaction.result.model {
            details.push(format!("Compaction model: `{model}`"));
        }
        if let Some(instructions) = &compaction.result.custom_instructions {
            details.push(format!("Focus instructions: {instructions}"));
        }
        if let Some(diagnostic) = &compaction.result.error {
            let label = if compaction.state == CompactionState::Failed {
                "Failure"
            } else {
                "Explanation"
            };
            details.push(format!("{label}: {} ({:?})", diagnostic, diagnostic.kind()));
        }
        if let Some(count) = compaction.result.tokens_removed {
            details.push(format!("Tokens removed: {count}"));
        }
        if let Some(count) = compaction.result.messages_removed {
            details.push(format!("Messages removed: {count}"));
        }
        if let Some(count) = compaction.result.pre_compaction_messages_length {
            details.push(format!("Messages before compaction: {count}"));
        }
        if let Some(usage) = &compaction.result.compaction_tokens_used {
            if let Some(cost) = &usage.billing {
                for measure in &cost.measurements {
                    details.push(format!(
                        "{}: {} {}",
                        measure.label, measure.value, measure.unit
                    ));
                }
            }
            if let Some(model) = &usage.model {
                details.push(format!("Compaction request model: `{model}`"));
            }
            if let Some(duration) = usage.duration_ms {
                details.push(format!("Compaction request duration: {duration} ms"));
            }
            for (name, count) in [
                ("Compaction input tokens", usage.input),
                ("Compaction output tokens", usage.output),
                ("Compaction cached input tokens", usage.cached_input),
            ] {
                if let Some(count) = count {
                    details.push(format!("{name}: {count}"));
                }
            }
            if let Some(count) = usage.cache_write_tokens {
                details.push(format!("Compaction cache write tokens: {count}"));
            }
        }
        if let Some(context) = &compaction.result.before_context {
            for (name, count) in [
                (
                    "Conversation tokens before compaction",
                    context.conversation_tokens,
                ),
                ("System tokens before compaction", context.system_tokens),
                (
                    "Tool definition tokens before compaction",
                    context.tool_definitions_tokens,
                ),
            ] {
                if let Some(count) = count {
                    details.push(format!("{name}: {count}"));
                }
            }
        }
        let context = compaction.result.context_window.as_ref();
        for (name, count) in [
            (
                "Conversation tokens",
                compaction
                    .result
                    .conversation_tokens
                    .or_else(|| context.and_then(|context| context.conversation_tokens)),
            ),
            (
                "System tokens",
                compaction
                    .result
                    .system_tokens
                    .or_else(|| context.and_then(|context| context.system_tokens)),
            ),
            (
                "Tool definition tokens",
                compaction
                    .result
                    .tool_definitions_tokens
                    .or_else(|| context.and_then(|context| context.tool_definitions_tokens)),
            ),
            (
                "Context tokens",
                context.and_then(|context| context.current_tokens),
            ),
            (
                "Context capacity",
                context.and_then(|context| context.token_limit),
            ),
            (
                "Retained messages",
                context.and_then(|context| context.messages_length),
            ),
        ] {
            if let Some(count) = count {
                details.push(format!("{name}: {count}"));
            }
        }
        let summary = compaction
            .result
            .summary_content
            .as_deref()
            .filter(|summary| !summary.trim().is_empty());
        if details.is_empty() && summary.is_none() {
            return Ok(());
        }
        let section = self.begin_section(2);
        if !details.is_empty() {
            self.markdown(
                &format!("{id}:metrics"),
                &details.join("\n\n"),
                MarkdownRole::Detail,
            )?;
        }
        if let Some(summary) = summary {
            self.markdown(&format!("{id}:summary"), summary, MarkdownRole::Detail)?;
        }
        self.finish_section(section, id, true);
        Ok(())
    }

    fn question_group(
        &mut self,
        group: &super::question::QuestionGroup<'_>,
        exchange: ConversationSection<'_>,
        agents: &HashMap<&str, &TimelineEntry>,
        depth: usize,
    ) -> Result<()> {
        let cancelled =
            exchange.state() == crate::exchange::ExchangeState::Cancelled && !group.resolved;
        let settled = group.resolved || cancelled;
        let answered = group
            .branch
            .iter()
            .filter(|branch| branch.answer.is_some())
            .count();
        let label = if group.withdrawal.is_some() {
            "▸ Questions · Withdrawn".into()
        } else if cancelled {
            format!(
                "▸ Questions · Cancelled · {answered}/{} answered",
                group.branch.len()
            )
        } else if group.resolved && answered > 0 {
            format!(
                "▸ Answered {answered} {}",
                if answered == 1 {
                    "question"
                } else {
                    "questions"
                }
            )
        } else {
            format!("▸ Questions · {answered}/{} answered", group.branch.len())
        };
        self.literal(
            group.id,
            &label,
            (!cancelled).then(|| TranscriptAction::Question {
                question_set_id: group.set.id.clone(),
            }),
        )?;
        if group.resolved && answered > 0 {
            let heading = self
                .block
                .last_mut()
                .expect("question heading was just rendered");
            if let Some(marker) = &mut heading.layout.marker {
                marker.capture = "ForgeHarnessPrompt".into();
            }
            let row_count = heading.text.row_count();
            heading.metadata.decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: row_count,
                        column: 0,
                    },
                },
                capture: "ForgeHarnessPrompt".into(),
                priority: 100,
            });
            self.prompt.push(heading.id.clone());
        }
        let section = self.begin_section(2);
        for branch in &group.branch {
            let id = format!("{}:question:{}", group.id, branch.question.id);
            let status = branch
                .answer
                .as_deref()
                .unwrap_or(if group.withdrawal.is_some() {
                    "Withdrawn"
                } else if cancelled {
                    "Cancelled"
                } else if group.resolved {
                    "Resolved"
                } else {
                    "Awaiting answer"
                });
            self.literal(
                &id,
                &if group.resolved && branch.answer.is_some() {
                    branch.question.question.clone()
                } else {
                    format!("▸ {} · {status}", branch.question.question)
                },
                (!cancelled).then(|| TranscriptAction::Question {
                    question_set_id: branch.question_set_id.to_owned(),
                }),
            )?;
            let question_section = self.begin_section(2);
            for (index, option) in branch.question.options.iter().enumerate() {
                self.literal(
                    &format!("{id}:option:{index}"),
                    &format!("○ {}: {}", option.label, option.description),
                    None,
                )?;
            }
            for (index, clarification) in branch.clarification.iter().enumerate() {
                self.clarification(
                    clarification,
                    exchange,
                    agents,
                    depth,
                    settled || index + 1 < branch.clarification.len(),
                )?;
            }
            if let Some(answer) = &branch.answer {
                let label = if branch.source == crate::session::ResolutionSource::Timeout {
                    "Automatic timeout"
                } else {
                    "You answered"
                };
                let mut block = TranscriptRenderer::new(self.content_width())?.literal(
                    BlockId(format!("{id}:answer")),
                    &format!("● {label}: {answer}"),
                    2,
                )?;
                TranscriptRenderer::heading_marker(&mut block, "ForgeHarnessPrompt");
                block.metadata.decoration.push(Decoration {
                    range: TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: block.text.row_count(),
                            column: 0,
                        },
                    },
                    capture: "ForgeHarnessPrompt".into(),
                    priority: 100,
                });
                self.prompt.push(block.id.clone());
                self.push(block)?;
            }
            self.finish_section(question_section, &id, settled && !group.resolved);
        }
        for clarification in &group.clarification {
            self.clarification(clarification, exchange, agents, depth, settled)?;
        }
        if let Some(reason) = group.withdrawal {
            self.markdown(
                &format!("{}:withdrawal", group.id),
                &format!("Clarification withdrawn: {reason}"),
                MarkdownRole::Detail,
            )?;
        }
        self.finish_section(section, group.id, settled);
        Ok(())
    }

    fn clarification(
        &mut self,
        clarification: &super::question::Clarification<'_>,
        exchange: ConversationSection<'_>,
        agents: &HashMap<&str, &TimelineEntry>,
        depth: usize,
        closed: bool,
    ) -> Result<()> {
        let id = format!("{}:prompt", clarification.prompt.id);
        let block = TranscriptRenderer::new(self.content_width())?.prompt(
            BlockId(id.clone()),
            &format!("You asked: {}", clarification.prompt.text),
        )?;
        self.prompt.push(block.id.clone());
        self.push(block)?;
        let section = self.begin_section(2);
        self.content(
            exchange,
            agents,
            depth,
            exchange.content(&clarification.content, false)?,
            None,
        )?;
        self.finish_section(section, &id, closed);
        Ok(())
    }

    fn workspace_changes(
        &mut self,
        identity: &str,
        section: ConversationSection<'_>,
    ) -> Result<()> {
        use crate::exchange::ExchangeChangeResult;
        match section.change_result() {
            ExchangeChangeResult::NotStarted | ExchangeChangeResult::Delegated => Ok(()),
            ExchangeChangeResult::Captured(comparison) => {
                self.workspace_comparison(identity, comparison, "")
            }
            ExchangeChangeResult::Pending {
                previous: Some(comparison),
            } => self.workspace_comparison(identity, comparison, " · previous capture · pending"),
            ExchangeChangeResult::Pending { previous: None } => Ok(()),
            ExchangeChangeResult::Unavailable {
                previous: Some(comparison),
                reason,
            } => self.workspace_comparison(
                identity,
                comparison,
                &format!(" · previous capture · unavailable: {reason}"),
            ),
            ExchangeChangeResult::Unavailable {
                previous: None,
                reason,
            } => self.literal(identity, &format!("◇ Edits unavailable: {reason}"), None),
        }
    }

    /// Show the retained provider checklist as reported progress, never as Harness lifecycle.
    ///
    /// The exchange owns the canonical tracker snapshot, so a refresh rebuilds the same block
    /// identities from it. Superseded entries stay in the snapshot and appear only as a count,
    /// and a missing or empty checklist adds no section rather than implying finished work.
    fn provider_checklist(&mut self, exchange: ConversationSection<'_>) -> Result<()> {
        let Some(checklist) = exchange
            .exchange
            .checklist
            .as_ref()
            .filter(|_| exchange.is_last())
        else {
            return Ok(());
        };
        self.checklist(checklist, &exchange.id(), exchange.is_finished())
    }

    fn checklist(
        &mut self,
        checklist: &crate::exchange::ChecklistSnapshot,
        section_id: &str,
        finished: bool,
    ) -> Result<()> {
        use crate::provider::ChecklistStatus;
        let Some(heading) = retained_checklist_heading(checklist) else {
            return Ok(());
        };
        let identity = format!("{section_id}:provider-checklist");
        self.literal(&identity, &heading, None)?;
        let section = self.begin_section(2);
        for item in &checklist.current {
            let marker = match item.status {
                ChecklistStatus::Pending => "[ ]",
                ChecklistStatus::InProgress => "[>]",
                ChecklistStatus::Completed => "[x]",
                ChecklistStatus::Superseded => "[-]",
            };
            let suffix = match item.status {
                ChecklistStatus::InProgress => " · in progress",
                ChecklistStatus::Superseded => " · superseded",
                ChecklistStatus::Pending | ChecklistStatus::Completed => "",
            };
            self.literal(
                &format!("{identity}:{}", item.id),
                &format!("{marker} {}{suffix}", item.title.trim()),
                None,
            )?;
        }
        self.finish_section(section, &identity, finished);
        Ok(())
    }

    /// Keep each committed host callback's diff stable before and after native transcript admission.
    fn host_file_change_records<'exchange>(
        &mut self,
        effects: impl IntoIterator<Item = &'exchange crate::tools::lsp::HostFileChange>,
    ) -> Result<()> {
        for effect in effects {
            let Some(diff) = crate::exchange::ProviderDiffBuilder::build_changes(&effect.changes)
            else {
                continue;
            };
            let identity = effect.heading_id()?;
            self.diff(&identity, "Host file changes", &diff, "", None, None)?;
        }
        Ok(())
    }

    fn workspace_comparison(
        &mut self,
        identity: &str,
        comparison: crate::exchange::CheckpointComparison<'_>,
        suffix: &str,
    ) -> Result<()> {
        if comparison.text().is_empty() {
            return Ok(());
        }
        let mut tree = super::changes::ChangeTree::render(
            &TranscriptRenderer::new(self.content_width())?,
            identity,
            "Edits",
            suffix,
            comparison.text(),
            None,
            None,
        )?;
        if let Some(error) = tree.preview_error {
            self.workspace_error.get_or_insert(error);
        }
        if tree.block.is_empty() {
            let error = "saved comparison has no file sections";
            self.workspace_error.get_or_insert(error.into());
            return self.literal(
                identity,
                &format!("◇ Edits: preview unavailable ({error}){suffix}"),
                Some(TranscriptAction::Diff {
                    text: comparison.text().into(),
                    syntax: false,
                    checkpoint: Some(SavedCheckpoint {
                        session_id: comparison.session_id.into(),
                        before: comparison.before.into(),
                        after: comparison.after.into(),
                    }),
                }),
            );
        }
        for action in tree.action.values_mut() {
            if let TranscriptAction::Diff { checkpoint, .. } = action {
                *checkpoint = Some(SavedCheckpoint {
                    session_id: comparison.session_id.into(),
                    before: comparison.before.into(),
                    after: comparison.after.into(),
                });
            }
        }
        self.action.extend(tree.action);
        for block in tree.block {
            self.push(block)?;
        }
        Ok(())
    }

    fn file_change_group(
        &mut self,
        id: &str,
        calls: &[&crate::exchange::ThoughtCall<'_>],
        section: ConversationSection<'_>,
    ) -> Result<Option<FileChangeTail>> {
        use crate::turn::ToolState;
        let identity = format!("{id}:changes");
        let running = calls
            .iter()
            .filter(|call| call.tool.state() == ToolState::Running)
            .count();
        // A change refused by a permission decision never ran, so it is denied, not unsuccessful.
        let denied = calls
            .iter()
            .filter(|call| call.tool.state() == ToolState::Denied)
            .count();
        let unsuccessful = calls
            .iter()
            .filter(|call| {
                !matches!(call.tool.state(), ToolState::Running | ToolState::Denied)
                    && (call.tool.failed || call.tool.state() != ToolState::Completed)
            })
            .count();
        let label = file_change_group_status(calls.len(), running, denied, unsuccessful);
        self.literal(&identity, &label, None)?;
        let fold = self.begin_section(2);
        let instant = section.tool_clock().instant(self.now_ms);
        let mut stable_prefix = true;
        let mut tail = None;
        for call in calls {
            let start = self.block.len();
            let operation = BlockId(format!("{}:operation:changes", call.id));
            if call.tool.state() == ToolState::Running
                && let Some(heading) = self.exchange_headings.get_mut(section.id().as_ref())
            {
                heading.record_file_change_timing(&operation, call.tool);
            }
            if section.exchange.output_store.is_some()
                && call.tool.state() != ToolState::Running
                && (call.tool.failed
                    || call.tool.state() != ToolState::Completed
                    || call.tool.change.is_empty())
            {
                let tool_start = self.block.len();
                let (call_id, _) =
                    self.tool(call, Some(&identity), &identity, section.exchange, instant)?;
                self.fold(tool_start, &format!("{call_id}:tool"), true, NodeKind::Tool);
            } else {
                self.file_change(
                    &format!("{}:operation", call.id),
                    call.tool,
                    &section.exchange.session_id,
                )?;
            }
            if stable_prefix && call.tool.state() == ToolState::Running {
                tail = Some(FileChangeTail {
                    anchor: operation,
                    order: calls.len() - 1,
                });
            } else {
                tail = None;
            }
            stable_prefix &= call.tool.state() == ToolState::Completed
                && !call.tool.failed
                && self
                    .block
                    .get(start)
                    .and_then(|block| block.metadata.node.as_ref())
                    .is_some_and(|node| node.kind == NodeKind::Changes);
        }
        self.finish_section(fold, &identity, true).kind = NodeKind::Changes;
        Ok(tail)
    }

    fn file_change(
        &mut self,
        id: &str,
        tool: &crate::exchange::ToolCall,
        session_id: &str,
    ) -> Result<()> {
        use crate::turn::ToolState;
        let identity = format!("{id}:changes");
        if let Some(diff) = crate::exchange::ProviderDiffBuilder::build(std::slice::from_ref(tool))
        {
            let tree = ChangeTree::render_edit(
                &TranscriptRenderer::new(self.content_width())?,
                &identity,
                &diff,
                session_id,
            )?;
            return self.push_change_tree(tree);
        }
        let label = match tool.state() {
            ToolState::Running => changing_files_label(tool),
            ToolState::Completed if !tool.failed => "Changed files · details unavailable".into(),
            ToolState::Completed | ToolState::Failed => "File changes failed".into(),
            ToolState::Cancelled => "File changes cancelled".into(),
            ToolState::Denied => "File changes denied".into(),
            ToolState::Interrupted => "File changes interrupted".into(),
        };
        let details = tool.state() != ToolState::Running && !tool.output.trim().is_empty();
        self.literal(
            &identity,
            &format!("{} {label}", if details { "▸" } else { "◇" }),
            None,
        )?;
        if details {
            let section = self.begin_section(2);
            self.markdown(
                &format!("{identity}:details"),
                &tool.output,
                MarkdownRole::Detail,
            )?;
            self.finish_section(section, &identity, true);
        }
        Ok(())
    }

    fn session_event(&mut self, event: &crate::timeline::SessionEventRecord) -> Result<()> {
        if let SessionEventKind::TaskStarted { start, prompt } = &event.detail {
            return self.task_notice(&format!("{}:start", event.id), &start.heading(), prompt);
        }
        if let SessionEventKind::Compaction { compaction } = &event.detail {
            return self.compaction(&event.id, compaction, false);
        }
        let action = match &event.detail {
            SessionEventKind::Forked {
                source_session_id, ..
            } => Some(TranscriptAction::Session {
                session_id: source_session_id.clone(),
            }),
            _ => None,
        };
        let text = session_event_text(&event.detail);
        let (heading, body) = text.split_once('\n').unwrap_or((&text, ""));
        self.event_row(&event.id, heading, body, action)
    }

    /// Render an event row whose heading stays whole, so only its body starts folded.
    ///
    /// Task rows name their task by title, and a closed fold over the heading's own wrapped rows
    /// would cut that title mid-phrase. The heading wraps in full instead, as `Plan submitted`
    /// does, and the fold covers only the lines after it.
    fn event_row(
        &mut self,
        identity: &str,
        heading: &str,
        body: &str,
        action: Option<TranscriptAction>,
    ) -> Result<()> {
        let heading = format!("◇ {heading}");
        let heading_rows = TranscriptRenderer::new(self.content_width())?
            .literal(BlockId(identity.into()), &heading, 2)?
            .text
            .row_count();
        let text = if body.is_empty() {
            heading
        } else {
            format!("{heading}\n{body}")
        };
        self.literal(identity, &text, action)?;
        if let Some(block) = self.block.last_mut() {
            block.heading_rows = heading_rows;
        }
        Ok(())
    }

    /// Render a task start or continuation as one notice whose Harness-authored input stays folded.
    ///
    /// The provider receives the input, but the user reads only the notice heading; a multi-line
    /// literal starts as a closed fold, so the complete instruction remains inspectable without
    /// filling the transcript.
    fn task_notice(&mut self, identity: &str, heading: &str, input: &str) -> Result<()> {
        self.event_row(identity, heading, input, None)?;
        self.prompt.push(BlockId(identity.to_owned()));
        Ok(())
    }

    fn tool(
        &mut self,
        call: &crate::exchange::ThoughtCall<'_>,
        scope: Option<&str>,
        group: &str,
        exchange: &Exchange,
        instant: crate::turn::ToolInstant,
    ) -> Result<(super::identity::DisplayId, bool)> {
        let interaction = call.turn.id();
        let tool = call.tool;
        let display = self.display.tool(
            crate::turn::ToolAddress {
                turn: call.turn.provider().clone(),
                item_id: forge_provider_api::ItemId::new(tool.id.clone())
                    .expect("retained tool has a validated item identity"),
            },
            scope,
        );
        let call_id = display;
        let outcome = super::tool_outcome::outcome_line(exchange, call);
        let timed_out = super::tool_outcome::timed_out(exchange, call).is_some();
        let mut output = if tool.state() == crate::turn::ToolState::Denied {
            ToolOutputView::new(call_id, outcome.as_deref().unwrap_or("Permission denied"))
        } else if let Some((root, object)) = exchange.output_store.as_ref().zip(
            exchange
                .archived_output
                .get(&format!("{interaction}:{}", tool.id)),
        ) {
            let objects = crate::storage::objects::ObjectStore::open(root)?;
            let path = objects.path(object)?;
            let bytes = std::fs::metadata(&path)?.len();
            ToolOutputView::file(call_id, path, bytes)
        } else if let Some(root) = &exchange.output_store {
            ToolOutputView::stored(
                call_id,
                root,
                exchange.execution_exchange_id(),
                interaction,
                &tool.id,
            )
        } else {
            ToolOutputView::from_stream(call_id, tool.output.clone())
        };
        output.heading(tool, instant);
        // A denial already shows its reason as the body; any other unsuccessful end keeps its
        // output and states how the call ended beneath it. The provider reports a call its
        // deadline stopped as interrupted; Harness knows it failed.
        output.conclude(
            outcome.filter(|_| tool.state() != crate::turn::ToolState::Denied),
            timed_out.then_some(crate::turn::ToolState::Failed),
        );
        output.group = group.to_owned();
        let id = format!("{call_id}:tool");
        let target = TargetId(id.clone());
        let width = self.content_width();
        let renderer = TranscriptRenderer::new(width)?;
        let choice = self.expansion.get(&format!("{call_id}:tool")).copied();
        let expanded = !group.is_empty() && choice == Some(true);
        let mut heading = crate::buffer::transcript::ToolHeading::of(tool, instant, expanded);
        if let Some(state) = output.heading_state() {
            heading.state = state;
        }
        let block = renderer.tool_header(BlockId(id), target.clone(), heading)?;
        self.action
            .insert(target, TranscriptAction::Tool { call_id });
        self.push(block)?;
        if expanded {
            let limit = self
                .tool_limit
                .get(&format!("{call_id}:tool"))
                .copied()
                .unwrap_or(super::tool::INITIAL_INLINE_BYTES);
            output.load_prefix(limit)?;
            for chunk in 0..output.inline_prefix_chunks(limit)? {
                let block = renderer.tool_body(&call_id, &output, expanded, chunk)?;
                for target in &block.metadata.target {
                    self.action
                        .insert(target.id.clone(), TranscriptAction::Tool { call_id });
                }
                self.push(block)?;
            }
            let hidden = renderer.tool_hidden(&call_id, &output, expanded)?;
            for target in &hidden.metadata.target {
                self.action
                    .insert(target.id.clone(), TranscriptAction::Tool { call_id });
            }
            self.push(hidden)?;
        } else {
            for suffix in ["preview", "hidden"] {
                self.push(BufferBlock {
                    id: BlockId(format!("{call_id}:{suffix}")),
                    text: Default::default(),
                    metadata: Default::default(),
                })?;
            }
        }
        let limit = self
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(super::tool::INITIAL_INLINE_BYTES);
        let more = if choice == Some(true) {
            output.inline_prefix_chunks(limit)? < output.inline_chunks()?
        } else {
            false
        };
        self.tool.insert(call_id, output);
        Ok((call_id, more))
    }

    fn diff(
        &mut self,
        id: &str,
        label: &str,
        text: &str,
        suffix: &str,
        file_label: Option<(&str, &str)>,
        declaration: Option<(&crate::exchange::DeclarationRevision, bool)>,
    ) -> Result<()> {
        if text.is_empty() {
            return Ok(());
        }
        let tree = super::changes::ChangeTree::render(
            &TranscriptRenderer::new(self.content_width())?,
            id,
            label,
            suffix,
            text,
            file_label,
            declaration,
        )?;
        self.push_change_tree(tree)
    }

    fn push_change_tree(&mut self, tree: ChangeTree) -> Result<()> {
        self.action.extend(tree.action);
        for block in tree.block {
            self.push(block)?;
        }
        Ok(())
    }

    fn markdown(&mut self, id: &str, text: &str, role: MarkdownRole) -> Result<()> {
        let block = self.markdown_block(id, text, role)?;
        self.push(block)
    }

    /// Render positive native user content with the same sender treatment as submitted prompts.
    fn native_user_message(&mut self, id: &str, text: &str) -> Result<()> {
        let block =
            TranscriptRenderer::new(self.content_width())?.prompt(BlockId(id.into()), text)?;
        self.prompt.push(block.id.clone());
        self.push(block)
    }

    fn markdown_block(&mut self, id: &str, text: &str, role: MarkdownRole) -> Result<BufferBlock> {
        let mut width = self.content_width();
        let comment = matches!(role, MarkdownRole::Comment);
        if comment {
            width = width.inset(2);
        }
        let block_id = BlockId(id.into());
        let math = self.excerpts.math.get(&block_id);
        let renderer = TranscriptRenderer::new(width)?.with_math(math);
        let mut rendered = match role {
            MarkdownRole::Response => renderer.response(block_id, text)?,
            MarkdownRole::Commentary => renderer.commentary(block_id, text)?,
            MarkdownRole::Message => {
                let mut rendered = renderer.render_markdown(block_id, text)?;
                rendered.block.metadata.markdown = true;
                rendered
            }
            MarkdownRole::Detail | MarkdownRole::Comment => match math {
                Some(math) => forge_buffer::markdown::MarkdownRenderer::render_with_math(
                    block_id, text, width, math,
                )?,
                None => forge_buffer::markdown::MarkdownRenderer::render(block_id, text, width)?,
            },
        };
        super::source_excerpt::project(&mut rendered, self.excerpts)?;
        let metadata = &mut rendered.block.metadata;
        let code_target: HashSet<_> = rendered
            .link
            .iter()
            .filter(|link| link.kind != MarkdownLinkKind::Inline)
            .map(|link| &link.target)
            .collect();
        // Fenced targets retain their language highlighting across the entire activation range.
        metadata.decoration.extend(
            metadata
                .target
                .iter()
                .filter(|target| !code_target.contains(&target.id))
                .map(|target| Decoration {
                    range: target.range.clone(),
                    capture: "ForgeHarnessLink".into(),
                    priority: 200,
                }),
        );
        metadata
            .decoration
            .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
        if matches!(
            role,
            MarkdownRole::Response | MarkdownRole::Commentary | MarkdownRole::Message
        ) && let Some(tail) = super::message::MessageTail::record_projection(
            text,
            !matches!(role, MarkdownRole::Message),
            rendered
                .source_tail
                .filter(|_| rendered.code.is_empty() && rendered.math.is_empty()),
        ) {
            self.message_tail.insert(rendered.block.id.clone(), tail);
        }
        if comment {
            rendered.block.metadata.layout = Some(ContentLayout {
                indent: 4,
                marker: Some(TextChunk {
                    text: "◦".into(),
                    capture: "Normal".into(),
                }),
                source_indent: 0,
            });
        }
        rendered
            .code
            .retain(|code| forge_diff::syntax::SyntaxLanguage::from_name(&code.language).is_some());
        let math: Vec<_> = rendered
            .math
            .into_iter()
            .filter(|formula| math.is_none_or(|output| !output.contains_key(&formula.expression)))
            .collect();
        if !rendered.code.is_empty() || !rendered.linked_fence.is_empty() || !math.is_empty() {
            let target = TargetId(format!("{id}:markdown-syntax"));
            self.syntax.insert(
                target.clone(),
                super::syntax::MarkdownSyntax {
                    target,
                    block: rendered.block.id.clone(),
                    text: rendered.block.text.clone(),
                    code: Arc::new(rendered.code),
                    message: (!rendered.linked_fence.is_empty() || !math.is_empty())
                        .then(|| Arc::from(text)),
                    linked_fence: Arc::new(rendered.linked_fence),
                    math: Arc::new(math),
                    role,
                    indent: self.margin.0.get() + 2,
                    columns: width.columns(),
                },
            );
        }
        let mut node = NodeState::new(
            FoldId(id.into()),
            if matches!(role, MarkdownRole::Commentary) {
                NodeKind::Thought
            } else {
                NodeKind::Message
            },
            NodeDisplay::Full,
        );
        if matches!(role, MarkdownRole::Response) {
            node.lifecycle = NodeLifecycle::Live;
        }
        rendered.block.metadata.node = Some(node);
        for link in rendered.link {
            self.action.insert(
                link.target,
                match link.kind {
                    MarkdownLinkKind::SourceLine { prefix } => TranscriptAction::SourceLine {
                        url: link.destination,
                        prefix,
                    },
                    _ => TranscriptAction::Url {
                        url: link.destination,
                        column: None,
                    },
                },
            );
        }
        Ok(rendered.block)
    }

    fn read_row(&mut self, id: &str, read: ReadRow<'_>) -> Result<()> {
        let (label, path) = match read {
            ReadRow::Instruction(read) => (
                format!("≡ Instruction · {}", instruction_display_path(&read.path)),
                &read.path,
            ),
            ReadRow::Skill(read) => (format!("≡ Skill · {}", read.name), &read.path),
        };
        self.literal(
            id,
            &label,
            Some(TranscriptAction::File {
                path: path.clone(),
                line: 1,
                column: None,
            }),
        )
    }

    fn literal(&mut self, id: &str, text: &str, action: Option<TranscriptAction>) -> Result<()> {
        let mut block =
            TranscriptRenderer::new(self.content_width())?.literal(BlockId(id.into()), text, 2)?;
        TranscriptRenderer::heading_marker(&mut block, "Normal");
        if let Some(action) = action {
            let target = TargetId(id.into());
            block.metadata.target.push(TargetRange {
                id: target.clone(),
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: block.text.row_count(),
                        column: 0,
                    },
                },
            });
            self.action.insert(target, action);
        }
        self.push(block)
    }

    fn push(&mut self, block: BufferBlock) -> Result<()> {
        self.block.push(RenderBlock::new(block));
        Ok(())
    }

    fn offset_layout(&mut self, start: usize, depth: usize) {
        for block in &mut self.block[start..] {
            block.layout.indent += depth * 2;
        }
    }

    fn content_width(&self) -> LayoutWidth<'profile> {
        self.width.inset(self.margin.0.get())
    }

    fn begin_section(&mut self, child_indent: usize) -> Section {
        Section {
            start: self.block.len() - 1,
            margin: self.margin.enter(child_indent),
            child_indent,
        }
    }

    fn finish_section(&mut self, section: Section, identity: &str, closed: bool) -> &mut NodeState {
        drop(section.margin);
        self.offset_layout(section.start + 1, section.child_indent / 2);
        self.fold(section.start, identity, closed, NodeKind::Group)
    }

    fn fold(
        &mut self,
        start: usize,
        identity: &str,
        closed: bool,
        kind: NodeKind,
    ) -> &mut NodeState {
        let node = NodeState::new(
            FoldId(identity.into()),
            kind,
            if closed {
                NodeDisplay::Heading
            } else {
                NodeDisplay::Full
            },
        );
        let selected = &self.block[start..];
        if selected
            .iter()
            .map(|block| block.text.row_count())
            .sum::<usize>()
            < 2
            && kind != NodeKind::Tool
        {
            return self.block[start].metadata.node.insert(node);
        }
        let heading = &self.block[start];
        let end = self.block[start + 1..].last().unwrap_or(heading);
        let anchor = BlockAnchor {
            block: end.id.clone(),
            position: TextPosition {
                row: end.text.row_count(),
                column: 0,
            },
        };
        self.block[start].metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
            id: FoldId(identity.into()),
            start: TextPosition { row: 0, column: 0 },
            end: anchor,
            closed,
        });
        let heading = &mut self.block[start];
        TranscriptRenderer::fold_layout_marker(&heading.content.text, &mut heading.layout);
        heading.metadata.node.insert(node)
    }
}

/// Describe the native limiting condition without treating normal completion as a notice.
pub(crate) fn turn_stop_notice(
    reason: forge_provider_api::turn::TurnCompletionReason,
) -> Option<&'static str> {
    use forge_provider_api::turn::TurnCompletionReason;
    match reason {
        TurnCompletionReason::Normal => None,
        TurnCompletionReason::Refusal => Some("The provider refused to continue."),
        TurnCompletionReason::TokenLimit => {
            Some("The provider stopped because it reached its token limit.")
        }
        TurnCompletionReason::RequestLimit => {
            Some("The provider stopped because this turn reached its model-request limit.")
        }
    }
}

/// Get the prior and next heading when the child body and fold defaults stay compatible.
pub(crate) fn observed_heading_text_change(
    previous: &crate::agent::ObservedAgentHead,
    head: &crate::agent::ObservedAgentHead,
) -> Option<(String, String)> {
    use crate::agent::{ObservedAgentAvailability, ObservedAgentState};

    if previous.availability() != ObservedAgentAvailability::Available
        || head.availability() != ObservedAgentAvailability::Available
        || matches!(previous.state(), ObservedAgentState::Finished(_))
        || matches!(head.state(), ObservedAgentState::Finished(_))
        || previous.description().task != head.description().task
    {
        return None;
    }
    Some((
        observed_heading_text(
            previous.description(),
            observed_state_label(previous.state()),
        ),
        observed_heading_text(head.description(), observed_state_label(head.state())),
    ))
}

fn observed_heading_text(
    description: &forge_provider_api::agent::AgentDescription,
    state: &str,
) -> String {
    let label = [&description.nickname, &description.definition]
        .into_iter()
        .filter_map(|label| label.as_deref())
        .find(|label| !label.trim().is_empty())
        .unwrap_or("child");
    format!("Native agent {label} · {state}")
}

fn observed_state_label(state: crate::agent::ObservedAgentState) -> &'static str {
    use crate::agent::ObservedAgentState;
    use forge_provider_api::agent::{AgentActiveState, AgentOutcome};

    match state {
        ObservedAgentState::NotObserved => "observed",
        ObservedAgentState::Active(AgentActiveState::Starting) => "starting",
        ObservedAgentState::Active(AgentActiveState::Running) => "running",
        ObservedAgentState::Active(AgentActiveState::Waiting) => "waiting",
        ObservedAgentState::Finished(AgentOutcome::Completed) => "completed",
        ObservedAgentState::Finished(AgentOutcome::Failed(_)) => "failed",
        ObservedAgentState::Finished(AgentOutcome::Interrupted) => "cancelled",
        ObservedAgentState::Finished(AgentOutcome::Closed) => "closed",
    }
}

/// A delegation resolved to its child agent, the exchange it delegated, and the child's own
/// delegated children.
struct DelegatedAgent<'source> {
    delegation: &'source crate::agent::Delegation,
    run: &'source crate::agent::Agent,
    exchange: &'source Exchange,
    children: &'source [TimelineEntry],
    retained_files: Option<usize>,
}

impl<'source> DelegatedAgent<'source> {
    fn resolve(
        delegation: &'source crate::agent::Delegation,
        entry: &'source TimelineEntry,
    ) -> Option<Self> {
        let TimelineEntry::AgentLifecycle {
            run,
            exchange,
            agent,
            ..
        } = entry
        else {
            return None;
        };
        let exchange = exchange
            .iter()
            .find(|exchange| exchange.id == delegation.child_exchange_id)?;
        Some(Self {
            delegation,
            run,
            exchange,
            children: agent,
            retained_files: None,
        })
    }
}

/// Format a child's resolved model and speed as `model +`.
pub(crate) fn agent_model_label(selection: &crate::agent::AgentSelection) -> String {
    let speed = match selection.service_tier {
        crate::provider::ServiceTier::Standard => "",
        crate::provider::ServiceTier::Fast => " +",
        crate::provider::ServiceTier::Ultrafast => " ++",
    };
    format!("{}{speed}", selection.model)
}

fn agent_selection_label(run: &crate::agent::Agent) -> String {
    run.selection
        .as_ref()
        .map(|selection| {
            format!(
                " · {} · {}",
                selection.provider.as_str(),
                agent_model_label(selection)
            )
        })
        .unwrap_or_default()
}

fn agent_summary(run: &crate::agent::Agent, exchange: Option<&Exchange>, now_ms: i64) -> String {
    if let Some(exchange) = exchange {
        let lifecycle = if run.state == crate::agent::AgentState::Closing {
            "Closing"
        } else {
            match exchange.state() {
                ExchangeState::Queued => "Starting",
                ExchangeState::Running
                    if exchange.activity() == ExchangeActivity::AwaitingApproval =>
                {
                    "Waiting for approval"
                }
                ExchangeState::Running
                    if exchange.activity() == ExchangeActivity::AwaitingInput =>
                {
                    "Waiting for your answer"
                }
                ExchangeState::Running if exchange.activity() == ExchangeActivity::Paused => {
                    "Paused"
                }
                ExchangeState::Running
                    if exchange.activity() == ExchangeActivity::WaitingForAgent =>
                {
                    "Waiting for agents"
                }
                ExchangeState::Running
                    if matches!(exchange.activity(), ExchangeActivity::Compacting { .. }) =>
                {
                    "Compacting"
                }
                ExchangeState::Running => "Running",
                ExchangeState::Finalizing => finalization_label(exchange.finalization_outcome()),
                ExchangeState::Complete => "Ran",
                ExchangeState::Failed => "Failed",
                ExchangeState::Cancelled => "Cancelled",
                ExchangeState::Interrupted => "Interrupted",
            }
        };
        let selection = agent_selection_label(run);
        let heading = format!(
            "● {lifecycle} {}s · {}{selection}",
            exchange.elapsed(now_ms) / 1000,
            run.label()
        );
        return agent_metrics_summary(exchange, now_ms, heading, None);
    }

    use crate::agent::AgentState;

    let elapsed_seconds = now_ms
        .min(run.updated_at_ms.max(run.created_at_ms))
        .saturating_sub(run.created_at_ms)
        .max(0)
        / 1_000;
    let lifecycle = match run.state {
        AgentState::Starting => format!(
            "Starting {}",
            super::duration::elapsed_label(
                now_ms.saturating_sub(run.created_at_ms).max(0) as u64 / 1_000
            )
        ),
        AgentState::Ready => "Ready".into(),
        AgentState::Closing => format!(
            "Closing {}",
            super::duration::elapsed_label(
                now_ms.saturating_sub(run.updated_at_ms).max(0) as u64 / 1_000
            )
        ),
        AgentState::Closed => format!(
            "Closed {}",
            super::duration::elapsed_label(elapsed_seconds as u64)
        ),
    };
    format!("● {lifecycle} · {}", run.label())
}

fn session_event_text(event: &SessionEventKind) -> String {
    match event {
        SessionEventKind::TaskAdvancement { message } => message.clone(),
        SessionEventKind::TaskStarted { start, .. } => start.heading(),
        SessionEventKind::TaskFinished { outcome } => {
            let label = match outcome.kind {
                crate::task::TaskKind::Goal => "Goal",
                crate::task::TaskKind::Plan => "Plan",
                crate::task::TaskKind::Implement => "Execution",
            };
            let state = match outcome.state {
                crate::task::TaskOutcomeState::Complete => "completed",
                crate::task::TaskOutcomeState::Cancelled => "cleared",
            };
            let summary = if outcome.summary.is_empty() {
                String::new()
            } else {
                format!("\n{}", outcome.summary)
            };
            format!("{label} {state}: {}{summary}", outcome.title)
        }
        SessionEventKind::Configuration {
            state,
            field,
            reason,
            ..
        } => {
            let mut text = format!("Settings {state}: {}", field.join(", "));
            if let Some(reason) = reason {
                text.push_str(&format!(" — {reason}"));
            }
            text
        }
        SessionEventKind::Compaction { .. } => "Context compaction".into(),
        SessionEventKind::Renamed { name } if name.is_empty() => "Session name cleared".into(),
        SessionEventKind::Renamed { name } => format!("Session renamed to {name}"),
        SessionEventKind::Forked {
            source_session_id,
            source_session_name,
            unfinished_exchange_omitted,
            retained_ordinal,
        } => {
            // The omission leads the line: a session ID and name fill most of a transcript row,
            // and a wrapped event folds every row after its first.
            let mut text = if let Some(ordinal) = retained_ordinal {
                format!("Forked after Exchange {ordinal} from {source_session_id}")
            } else if *unfinished_exchange_omitted {
                format!("Forked before the unfinished exchange of {source_session_id}")
            } else {
                format!("Forked from {source_session_id}")
            };
            if !source_session_name.is_empty() {
                text.push_str(&format!(" ({source_session_name})"));
            }
            text
        }
    }
}

fn agent_group_heading(
    now_ms: i64,
    latest_run_count: usize,
    finished: &[&DelegatedAgent<'_>],
) -> String {
    let completed = finished
        .iter()
        .filter(|delegated| delegated.exchange.state() == ExchangeState::Complete)
        .count();
    // Children run concurrently, so the heading reports the span from the first child's
    // creation to the last child's settlement rather than the sum of their durations.
    let first_created_ms = finished
        .iter()
        .map(|delegated| delegated.exchange.created_at_ms)
        .min();
    let last_completed_ms = finished
        .iter()
        .filter_map(|delegated| delegated.exchange.completed_at_ms())
        .max();
    let longest_ms = finished
        .iter()
        .map(|delegated| delegated.exchange.elapsed(now_ms))
        .max()
        .unwrap_or_default();
    let wall_ms = match (first_created_ms, last_completed_ms) {
        (Some(created), Some(completed)) => u64::try_from(completed - created)
            .unwrap_or_default()
            .max(longest_ms),
        _ => longest_ms,
    };
    let mut sections = vec![format!(
        "Agents · {completed}/{} completed · {}s",
        latest_run_count,
        wall_ms / 1000
    )];
    let tally = finished
        .iter()
        .fold(ToolTally::default(), |tally, delegated| ToolTally {
            successful: tally.successful + delegated.exchange.tool_counter.completed,
            denied: tally.denied + delegated.exchange.tool_counter.denied,
            total: tally.total + delegated.exchange.tool_counter.total,
        });
    let tool_ms = finished
        .iter()
        .map(|delegated| {
            delegated
                .exchange
                .metrics
                .tool_ms(delegated.exchange.elapsed(now_ms))
        })
        .sum::<Option<u64>>();
    if let Some(tools) = tool_count_label(tally, tool_ms) {
        sections.push(tools);
    }
    let mut usage = finished[0].exchange.usage();
    for delegated in &finished[1..] {
        usage.accumulate(&delegated.exchange.usage());
    }
    if let Some(tokens) = token_usage_label(&usage) {
        sections.push(tokens);
    }
    sections.join(" │ ")
}

fn agent_result_label(now_ms: i64, delegated: &DelegatedAgent<'_>) -> String {
    let exchange = delegated.exchange;
    let (marker, outcome) = match exchange.state() {
        ExchangeState::Complete => ("✓", "Ran"),
        ExchangeState::Cancelled => ("✗", "Cancelled"),
        ExchangeState::Interrupted => ("✗", "Interrupted"),
        _ => ("✗", "Failed"),
    };
    let mut heading = format!(
        "{marker} {outcome} {}s · {}",
        exchange.elapsed(now_ms) / 1000,
        delegated.run.label(),
    );
    if let Some(selection) = &delegated.run.selection {
        heading.push_str(&format!(" · {}", agent_model_label(selection)));
    }
    agent_metrics_summary(exchange, now_ms, heading, delegated.retained_files)
}

/// Distinguish workspace history from the preserved execution outcome.
fn history_prefix(disposition: crate::exchange::HistoryDisposition) -> &'static str {
    match disposition {
        crate::exchange::HistoryDisposition::Current => "",
        crate::exchange::HistoryDisposition::RolledBack => "Rolled back · ",
        crate::exchange::HistoryDisposition::Superseded => "Superseded · ",
    }
}

/// Report whether a manual compaction stopped this exchange's turn, which then ran again.
///
/// `/compact` during a turn records the attempt inside the exchange it stopped; every turn that
/// started after the compaction began is the replay on the compacted context.
fn compaction_restarted(
    exchange: ConversationSection<'_>,
    compaction: &crate::provider::Compaction,
) -> bool {
    compaction.manual
        && compaction.state == crate::provider::CompactionState::Completed
        && compaction.started_at_ms.is_some_and(|started_at_ms| {
            exchange
                .turns()
                .iter()
                .any(|turn| turn.started_at_ms() >= started_at_ms)
        })
}

fn token_display(tokens: u64) -> String {
    match tokens {
        tokens if tokens >= 1000 => format!("{:.1}k", tokens as f64 / 1000.0),
        tokens => tokens.to_string(),
    }
}

/// Label an exchange whose result is being saved. A cancelled exchange reads as cancelled
/// already, because the reader is not shown the interval its settlement takes.
fn finalization_label(outcome: Option<crate::exchange::ExchangeOutcome>) -> &'static str {
    if outcome == Some(crate::exchange::ExchangeOutcome::Cancelled) {
        "Cancelled"
    } else {
        "Saving exchange"
    }
}

fn exchange_lifecycle_label(
    state: ExchangeState,
    outcome: Option<crate::exchange::ExchangeOutcome>,
) -> Option<&'static str> {
    match state {
        ExchangeState::Queued => Some("Starting"),
        ExchangeState::Finalizing => Some(finalization_label(outcome)),
        ExchangeState::Failed => Some("Failed"),
        ExchangeState::Cancelled => Some("Cancelled"),
        ExchangeState::Interrupted => Some("Interrupted"),
        ExchangeState::Running | ExchangeState::Complete => None,
    }
}

/// Render a historical exchange's activity from its visible phase and committed clock.
pub(crate) fn retained_exchange_heading(
    width: &WidthProfile,
    id: BlockId,
    phase: &crate::exchange::ExchangePhase,
    elapsed_ms: Option<u64>,
    tools: Option<crate::exchange::ToolCounter>,
) -> Result<BufferBlock> {
    let state = phase.state();
    let label = exchange_lifecycle_label(state, phase.outcome()).unwrap_or(match state {
        ExchangeState::Complete => "Thought",
        _ => "Thinking",
    });
    let mut summary = format!("● {}{label}", history_prefix(phase.disposition()));
    if let Some(elapsed_ms) = elapsed_ms {
        summary.push(' ');
        summary.push_str(&super::duration::elapsed_label(elapsed_ms / 1000));
    }
    let tools = tools.and_then(|counter| tool_count_label(counter.into(), None));
    let summary = format_exchange_metrics(summary, tools, None, None, None);
    activity_heading_block(
        width.into(),
        id,
        &summary,
        matches!(phase, crate::exchange::ExchangePhase::Finished(_)),
    )
}

/// Retain edit counts and the timing facts of a rendered follow-up section.
pub(super) struct FileChangeTail {
    pub(super) anchor: BlockId,
    pub(super) order: usize,
}

pub(super) struct ExchangeHeading {
    activity: &'static str,
    compaction: Option<(i64, Option<i64>)>,
    changes: forge_diff::patch::PatchStats,
    clock_sensitive_fold: bool,
    pub(super) current_file_change: Option<FileChangeTail>,
    file_change_timing: HashMap<
        BlockId,
        (
            crate::exchange::ToolCounter,
            Option<crate::exchange::tool_duration::ToolInterval>,
        ),
    >,
    follow_up_tools: Option<(
        crate::exchange::ToolCounter,
        crate::exchange::tool_duration::ToolDurationIndex,
    )>,
}

struct ExchangeHeadingFrame<'source> {
    exchange: &'source Exchange,
    id: &'source str,
    clock: ToolClock,
    finished: bool,
    finalization_error: Option<&'source str>,
}

impl<'source> ExchangeHeadingFrame<'source> {
    fn for_section(section: ConversationSection<'source>, id: &'source str) -> Self {
        Self {
            exchange: section.exchange,
            id,
            clock: section.tool_clock(),
            finished: section.is_finished(),
            finalization_error: section.finalization_error(),
        }
    }
}

impl ExchangeHeading {
    #[cfg(test)]
    fn new(exchange: &Exchange) -> Self {
        Self::for_section(ConversationSection::whole(exchange))
    }

    fn for_section(section: ConversationSection<'_>) -> Self {
        let (activity, compaction) = exchange_activity_kind(section);
        let follow_up_tools = section
            .is_split()
            .then(|| {
                let mut counter = crate::exchange::ToolCounter::default();
                let mut intervals = crate::exchange::tool_duration::ToolDurationIndex::default();
                for (_, tool) in section.tools() {
                    counter.add(crate::exchange::ToolCounter::contribution(tool));
                    intervals.replace(None, crate::exchange::tool_duration::ToolInterval::of(tool));
                }
                (counter, intervals)
            })
            .or_else(|| {
                let exchange = section.exchange;
                (exchange.id != exchange.execution_exchange_id()).then(|| {
                    (
                        exchange.tool_counter,
                        exchange.tool_duration_index().clone(),
                    )
                })
            });
        Self {
            activity,
            compaction,
            changes: crate::exchange::ProviderChangeIndex::workspace_stats(section),
            clock_sensitive_fold: false,
            current_file_change: None,
            file_change_timing: HashMap::new(),
            follow_up_tools,
        }
    }

    fn clock_elapsed(&self, clock: &ToolClock, now_ms: i64) -> Option<u64> {
        match self.compaction {
            Some((start, None)) => Some(now_ms.saturating_sub(start).max(0) as u64),
            Some((_, Some(_))) => None,
            None => clock.clock.started_at_ms().map(|_| clock.elapsed(now_ms)),
        }
    }

    fn tool_duration(
        &self,
        frame: &ExchangeHeadingFrame<'_>,
        instant: crate::turn::ToolInstant,
    ) -> Option<u64> {
        self.follow_up_tools.as_ref().map_or_else(
            || frame.exchange.tool_duration_index().elapsed(instant),
            |(_, intervals)| intervals.elapsed(instant),
        )
    }

    fn tool_counter(&self, exchange: &Exchange) -> crate::exchange::ToolCounter {
        self.follow_up_tools
            .as_ref()
            .map_or(exchange.tool_counter, |(counter, _)| *counter)
    }

    fn render(
        &self,
        frame: ExchangeHeadingFrame<'_>,
        now_ms: i64,
        width: LayoutWidth<'_>,
        show_token_usage: bool,
    ) -> Result<BufferBlock> {
        render_exchange_activity_heading(self, frame, now_ms, width, show_token_usage)
    }

    /// Refresh this heading using its section clock and cached facts.
    pub(super) fn refresh(
        &self,
        section: ConversationSection<'_>,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        show_token_usage: bool,
    ) -> Result<BufferBlock> {
        self.refresh_frame(
            ExchangeHeadingFrame::for_section(section, &section.id()),
            previous,
            width,
            now_ms,
            show_token_usage,
        )
    }

    /// Add or revise the cached tool contribution for a split section.
    pub(super) fn update_tool(
        &mut self,
        before: Option<&crate::turn::ToolCall>,
        after: &crate::turn::ToolCall,
    ) {
        use crate::exchange::{ToolCounter, tool_duration::ToolInterval};
        if let Some((counter, intervals)) = &mut self.follow_up_tools {
            counter.replace(
                before.map(ToolCounter::contribution).unwrap_or_default(),
                ToolCounter::contribution(after),
            );
            intervals.replace(before.and_then(ToolInterval::of), ToolInterval::of(after));
        }
    }

    /// Include the first live tool under a retained commentary fold.
    pub(super) fn attach_live_tool(&mut self, tool: &crate::turn::ToolCall) {
        self.clock_sensitive_fold = true;
        self.update_tool(None, tool);
    }

    /// A newly current commentary can leave earlier folds alone when none depends on current activity.
    pub(super) fn has_clock_sensitive_fold(&self) -> bool {
        self.clock_sensitive_fold
    }

    pub(super) fn settle_current_activity(&mut self) {
        self.clock_sensitive_fold = false;
    }

    pub(super) fn refresh_file_change(
        &mut self,
        section: ConversationSection<'_>,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        show_token_usage: bool,
    ) -> Result<BufferBlock> {
        self.changes = crate::exchange::ProviderChangeIndex::workspace_stats(section);
        self.refresh(section, previous, width, now_ms, show_token_usage)
    }

    fn record_file_change_timing(&mut self, anchor: &BlockId, tool: &crate::turn::ToolCall) {
        if self.follow_up_tools.is_some() {
            self.file_change_timing.insert(
                anchor.clone(),
                (
                    crate::exchange::ToolCounter::contribution(tool),
                    crate::exchange::tool_duration::ToolInterval::of(tool),
                ),
            );
        }
    }

    /// Refresh the scoped time and count contribution without visiting the section's other tools.
    pub(super) fn update_file_change_timing(
        &mut self,
        anchor: &BlockId,
        tool: &crate::turn::ToolCall,
    ) -> bool {
        let Some((counter, intervals)) = &mut self.follow_up_tools else {
            return true;
        };
        let Some((previous, interval)) = self.file_change_timing.remove(anchor) else {
            return false;
        };
        let next = crate::exchange::ToolCounter::contribution(tool);
        let next_interval = crate::exchange::tool_duration::ToolInterval::of(tool);
        counter.replace(previous, next);
        intervals.replace(interval, next_interval);
        if tool.state() == crate::turn::ToolState::Running {
            self.file_change_timing
                .insert(anchor.clone(), (next, next_interval));
        }
        true
    }

    /// Change the activity label while retaining the presentation's heading facts.
    pub(super) fn refresh_activity(
        &mut self,
        section: ConversationSection<'_>,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        show_token_usage: bool,
    ) -> Result<BufferBlock> {
        (self.activity, self.compaction) = exchange_activity_kind(section);
        self.refresh(section, previous, width, now_ms, show_token_usage)
    }

    pub(super) fn refresh_after_pause(
        &mut self,
        exchange: &Exchange,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        show_token_usage: bool,
    ) -> Result<Option<BufferBlock>> {
        if self.clock_sensitive_fold
            || exchange.tool_counter.running != 0
            || exchange.has_follow_up()
        {
            return Ok(None);
        }
        self.refresh_activity(
            ConversationSection::whole(exchange),
            previous,
            width,
            now_ms,
            show_token_usage,
        )
        .map(Some)
    }

    fn refresh_frame(
        &self,
        frame: ExchangeHeadingFrame<'_>,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        show_token_usage: bool,
    ) -> Result<BufferBlock> {
        let mut block = self.render(
            frame,
            now_ms,
            heading_width(width, previous),
            show_token_usage,
        )?;
        let decoration = std::mem::take(&mut block.metadata.decoration);
        block.metadata = previous.metadata.clone();
        block.metadata.decoration = decoration;
        TranscriptRenderer::resolve_marker(&mut block)?;
        Ok(block)
    }
}

fn file_change_group_label(count: usize) -> String {
    format!(
        "▸ Edits · {count} {}",
        if count == 1 {
            "operation"
        } else {
            "operations"
        }
    )
}

fn file_change_group_status(
    count: usize,
    running: usize,
    denied: usize,
    unsuccessful: usize,
) -> String {
    let mut label = file_change_group_label(count);
    if running > 0 {
        label.push_str(&format!(" · {running} running"));
    }
    if denied > 0 {
        label.push_str(&format!(" · {denied} denied"));
    }
    if unsuccessful > 0 {
        label.push_str(&format!(" · {unsuccessful} unsuccessful"));
    }
    label
}

fn changing_files_label(tool: &crate::turn::ToolCall) -> String {
    let count = tool.change.files().len();
    if count == 0 {
        "Changing files".into()
    } else {
        format!(
            "Changing {count} {}",
            if count == 1 { "file" } else { "files" }
        )
    }
}

fn exchange_activity_kind(
    section: ConversationSection<'_>,
) -> (&'static str, Option<(i64, Option<i64>)>) {
    let interaction = section.exchange;
    let complete = section.is_finished();
    let status = section.activity();
    let paused = status == ExchangeActivity::Paused;
    let mut compaction = None;
    let activity = if let Some(overdue) = section
        .collection()
        .and_then(crate::exchange::ExchangeCollection::overdue_label)
    {
        overdue
    } else if section.collection().is_some() {
        // The turn is still being collected, which the reader is not shown: a cancelled
        // exchange already reads as cancelled, and a turn stopped to run again as thinking.
        if interaction.cancellation_requested {
            "Cancelled"
        } else {
            "Thinking"
        }
    } else if let Some(label) =
        exchange_lifecycle_label(section.state(), interaction.finalization_outcome())
    {
        label
    } else if status == ExchangeActivity::AwaitingApproval {
        "Waiting for your approval"
    } else if status == ExchangeActivity::AwaitingInput {
        "Waiting for your answer"
    } else if status == ExchangeActivity::WaitingForAgent {
        "Waiting for agents"
    } else if let Some((started_at_ms, completed_at_ms)) = heading_compaction(section, status) {
        // A compaction stops the turn it interrupts, so the exchange has no live execution and
        // reads as paused; the status row names the compaction and counts it from its start,
        // and so does the heading, until the stopped turn runs again.
        compaction = Some((started_at_ms, completed_at_ms));
        "Compacting"
    } else {
        if complete {
            "Thought"
        } else if paused {
            "Paused"
        } else {
            "Thinking"
        }
    };
    (activity, compaction)
}

#[cfg(test)]
fn exchange_activity_heading(
    interaction: &Exchange,
    now_ms: i64,
    width: &WidthProfile,
    show_token_usage: bool,
) -> Result<BufferBlock> {
    ExchangeHeading::new(interaction).render(
        ExchangeHeadingFrame::for_section(ConversationSection::whole(interaction), &interaction.id),
        now_ms,
        width.into(),
        show_token_usage,
    )
}

fn render_exchange_activity_heading(
    facts: &ExchangeHeading,
    frame: ExchangeHeadingFrame<'_>,
    now_ms: i64,
    width: LayoutWidth<'_>,
    show_token_usage: bool,
) -> Result<BufferBlock> {
    let duration = facts.compaction.map_or_else(
        || frame.clock.elapsed(now_ms),
        |(start, end)| end.unwrap_or(now_ms).saturating_sub(start).max(0) as u64,
    ) / 1000;
    let mut summary = format!(
        "● {}{} {}",
        history_prefix(frame.exchange.disposition()),
        facts.activity,
        super::duration::elapsed_label(duration)
    );
    let changes = facts.changes;
    let mut count_spans = Vec::new();
    if changes.file_count > 0 {
        let noun = if changes.file_count == 1 {
            "file"
        } else {
            "files"
        };
        summary.push_str(&format!(" │ {} {noun} ·", changes.file_count));
        for (count, capture) in [
            (format!("+{}", changes.additions), "ForgeAddRange"),
            (format!("-{}", changes.deletions), "ForgeDeleteRange"),
        ] {
            summary.push(' ');
            let start = summary.len();
            summary.push_str(&count);
            count_spans.push((start..summary.len(), capture));
        }
    }
    let tools = tool_count_label(
        facts.tool_counter(frame.exchange).into(),
        facts.tool_duration(&frame, frame.clock.instant(now_ms)),
    );
    let tokens = (show_token_usage && facts.follow_up_tools.is_none())
        .then(|| exchange_token_label(frame.exchange))
        .flatten();
    let summary = format_exchange_metrics(summary, tools, tokens, None, frame.finalization_error);
    let id = BlockId(format!("{}:summary", frame.id));
    let mut block = activity_heading_block(width, id, &summary, frame.finished)?;
    if !count_spans.is_empty() {
        // Plain wrapping retains source bytes and inserts only the continuation indentation.
        let continuation_indent = 2.min(width.columns() - 1);
        let mut offset = 0;
        for (row, text) in block.text.wire_rows().iter().enumerate() {
            let indent = if row == 0 { 0 } else { continuation_indent };
            let end = offset + text.len() - indent;
            for (range, capture) in &count_spans {
                let start = offset.max(range.start);
                let finish = end.min(range.end);
                if start < finish {
                    block.metadata.decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row,
                                column: indent + start - offset,
                            },
                            end: TextPosition {
                                row,
                                column: indent + finish - offset,
                            },
                        },
                        capture: (*capture).into(),
                        priority: 110,
                    });
                }
            }
            offset = end;
        }
    }
    Ok(block)
}

fn activity_heading_block(
    width: LayoutWidth<'_>,
    id: BlockId,
    summary: &str,
    finished: bool,
) -> Result<BufferBlock> {
    let mut block = TranscriptRenderer::new(width)?.literal(id, summary, 2)?;
    let capture = if finished {
        "ForgeHarnessThought"
    } else {
        "ForgeHarnessThinking"
    };
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: capture.into(),
        priority: 100,
    });
    TranscriptRenderer::heading_marker(&mut block, capture);
    Ok(block)
}

/// Find the compaction that holds the exchange heading, as its start and, once it has ended,
/// its end.
///
/// A running compaction holds it, as it holds the status row. A manual compaction that stopped
/// the turn and has completed keeps holding it while the exchange waits, paused, for that turn
/// to run again; the first turn started after the compaction began releases it.
fn heading_compaction(
    section: ConversationSection<'_>,
    status: ExchangeActivity,
) -> Option<(i64, Option<i64>)> {
    if let ExchangeActivity::Compacting { started_at_ms } = status {
        return Some((started_at_ms, None));
    }
    if status != ExchangeActivity::Paused {
        return None;
    }
    if let Some(started_at_ms) = section.compaction_started_at_ms() {
        return Some((started_at_ms, None));
    }
    section.compactions().rev().find_map(|compaction| {
        let started_at_ms = compaction.started_at_ms?;
        (compaction.manual
            && compaction.state == crate::provider::CompactionState::Completed
            && section
                .turns()
                .iter()
                .all(|turn| turn.started_at_ms() < started_at_ms))
        .then_some((started_at_ms, compaction.completed_at_ms))
    })
}

fn agent_metrics_summary(
    interaction: &Exchange,
    now_ms: i64,
    summary: String,
    retained_files: Option<usize>,
) -> String {
    let files = retained_files.unwrap_or_else(|| {
        let mut changes = crate::exchange::ProviderChangeIndex::default();
        changes.record(interaction);
        changes
            .paths()
            .iter()
            .filter(|path| !crate::plan::is_authoring_path(path))
            .count()
    });
    let file_label = (files > 0).then(|| {
        let noun = if files == 1 { "file" } else { "files" };
        format!("{files} {noun} changed")
    });
    exchange_metrics_summary(interaction, now_ms, summary, file_label, true)
}

fn exchange_metrics_summary(
    interaction: &Exchange,
    now_ms: i64,
    summary: String,
    trailing_files: Option<String>,
    show_token_usage: bool,
) -> String {
    let tokens = if show_token_usage {
        exchange_token_label(interaction)
    } else {
        None
    };
    format_exchange_metrics(
        summary,
        exchange_tool_label(interaction, now_ms),
        tokens,
        trailing_files,
        interaction.finalization_error.as_deref(),
    )
}

fn format_exchange_metrics(
    summary: String,
    tools: Option<String>,
    tokens: Option<String>,
    trailing_files: Option<String>,
    finalization_error: Option<&str>,
) -> String {
    let mut sections = vec![summary];
    sections.extend(tools);
    sections.extend(tokens);
    sections.extend(trailing_files);
    let mut summary = sections.join(" │ ");
    if let Some(error) = finalization_error {
        summary.push_str(&format!(" — {}", error.replace(['\n', '\r'], " ")));
    }
    summary
}

fn exchange_token_label(interaction: &Exchange) -> Option<String> {
    let mut tokens = Vec::new();
    // The input sums every turn, and the output is that of the turns that produced the answer,
    // the same turns the speed divides by their time.
    let mut usage = interaction.usage();
    usage.output = interaction.metrics.reported_output_tokens;
    if let Some(usage) = token_usage_label(&usage) {
        tokens.push(usage);
    }
    tokens.extend(exchange_speed(interaction));
    (!tokens.is_empty()).then(|| tokens.join(" · "))
}

/// Format throughput only when output and native duration cover the same calls.
pub(super) fn exchange_speed(interaction: &Exchange) -> Option<String> {
    interaction
        .metrics
        .reported_output_tokens
        .zip(interaction.metrics.reported_response_ms)
        .filter(|(output, duration)| {
            *output > 0 && *duration > 0 && interaction.metrics.timing_complete
        })
        .map(|(output, duration)| format!("{:.0} tps", output as f64 * 1000.0 / duration as f64))
}

/// Format an exchange's successful and total tool calls with their union execution time.
///
/// The Thought heading and the Agents summary share this label.
pub(super) fn exchange_tool_label(interaction: &Exchange, now_ms: i64) -> Option<String> {
    tool_count_label(
        ToolTally::from(interaction.tool_counter),
        interaction.tool_duration(now_ms),
    )
}

/// Count a set of tool calls the way every tool summary reports them.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct ToolTally {
    pub(crate) successful: usize,
    pub(crate) denied: usize,
    pub(crate) total: usize,
}

impl From<crate::exchange::ToolCounter> for ToolTally {
    fn from(counter: crate::exchange::ToolCounter) -> Self {
        Self {
            successful: counter.completed,
            denied: counter.denied,
            total: counter.total,
        }
    }
}

/// Format `successful/total tools`, the denied count when any, and the tool duration when known.
///
/// Durations use the same formatter as the Tools group label, so a heading and its group never
/// disagree on units or spacing.
pub(crate) fn tool_count_label(tally: ToolTally, tool_ms: Option<u64>) -> Option<String> {
    (tally.total > 0).then(|| tool_tally_label(tally, tool_ms, " tools"))
}

/// The one formatter behind every tool summary: `successful/total{noun}`, then the denied
/// count when any, then the occupied duration when known. The Thought heading and its Tools
/// group differ only in `noun`, so their counts and durations cannot drift apart.
fn tool_tally_label(tally: ToolTally, tool_ms: Option<u64>, noun: &str) -> String {
    let mut label = format!("{}/{}{noun}", tally.successful, tally.total);
    if tally.denied > 0 {
        label.push_str(&format!(" · ({} denied)", tally.denied));
    }
    if let Some(duration) = tool_ms {
        label.push_str(&format!(" · {}", super::duration::duration_label(duration)));
    }
    label
}

/// Format token expenditure as `input (N% cached) -> output`, omitting unavailable counts.
fn token_usage_label(usage: &crate::provider::usage::TokenUsage) -> Option<String> {
    let input = usage.input.map(|input| {
        let mut label = token_display(input);
        // Input sums every request in the exchange, so a bare percentage beside it reads
        // as context fill; name it as the cached share of that input.
        if let Some(percent) = usage.cached_percent() {
            label.push_str(&format!(" ({percent}% cached)"));
        }
        label
    });
    match (input, usage.output) {
        (Some(input), Some(output)) => Some(format!("{input} -> {}", token_display(output))),
        (Some(input), None) => Some(format!("in {input}")),
        (None, Some(output)) => Some(format!("out {}", token_display(output))),
        (None, None) => None,
    }
}

fn instruction_display_path(path: &str) -> String {
    use std::path::Path;

    let path = Path::new(path);
    if let Ok(working_directory) = std::env::current_dir()
        && let Ok(relative_path) = path.strip_prefix(&working_directory)
    {
        return relative_path.display().to_string();
    }
    for home_directory in ["HOME", "USERPROFILE"]
        .into_iter()
        .filter_map(std::env::var_os)
        .map(std::path::PathBuf::from)
    {
        if let Ok(relative_path) = path.strip_prefix(home_directory) {
            return format!("~{}{}", std::path::MAIN_SEPARATOR, relative_path.display());
        }
    }
    path.display().to_string()
}

#[cfg(test)]
pub(crate) mod tests {

    use super::project_at;

    use forge_buffer::width::WidthProfile;
    use serde_json::json;
    use std::collections::HashMap;

    use crate::{exchange::Exchange, timeline::TimelineEntry};

    fn project_exchange_at(
        exchange: &Exchange,
        now_ms: i64,
    ) -> anyhow::Result<super::ProjectedEntry> {
        super::project_with_options(
            super::ProjectionSource::Exchange(exchange),
            &WidthProfile::default(),
            now_ms,
            super::ProjectionOptions {
                excerpts: &Default::default(),
                leading_separator: false,
                show_token_usage: true,
            },
            &HashMap::new(),
            &HashMap::new(),
            &mut Default::default(),
        )
    }

    /// Persist one instruction row per turn and show its full navigation path.
    #[test]
    fn instruction_reads_render_paths_and_preserve_navigation_after_reload() -> anyhow::Result<()> {
        let mut exchange = crate::storage::test::running_exchange("instruction-timeline");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let read = forge_provider_api::InstructionRead {
            path: "/fixture/nested/AGENTS.md".into(),
            file_name: "AGENTS.md".into(),
        };
        let event = crate::provider::test_support::native_event(
            crate::provider::EventScope::Invocation {
                invocation: address.scope.clone(),
            },
            forge_provider_api::ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: forge_provider_api::TurnEvent::InstructionRead(read),
            },
        );
        assert!(exchange.observe_event(&event, 1)?);
        assert!(!exchange.observe_event(&event, 1)?);
        let exchange: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
        let mut display = crate::buffer::identity::DisplayRegistry::default();
        let projected = super::project(
            super::ProjectionSource::Exchange(&exchange),
            &WidthProfile::default(),
            2,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut display,
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            text.contains(&format!(
                "Instruction · {}",
                super::instruction_display_path("/fixture/nested/AGENTS.md")
            )),
            "{text}"
        );
        assert_eq!(
            exchange
                .node_list
                .iter()
                .filter(|node| matches!(
                    node,
                    crate::exchange::ExchangeNode::InstructionRead { .. }
                ))
                .count(),
            1
        );
        assert!(projected.action.values().any(|action| matches!(action, super::TranscriptAction::File { path, .. } if path == "/fixture/nested/AGENTS.md")));
        Ok(())
    }

    /// A planning exchange's heading counts the workspace files it changed, not its plan drafts.
    ///
    /// The planner writes its design and proposed files in the plan's authoring tree under the
    /// Harness state directory, so a plan draft read `3 files changed` while the workspace had
    /// no change at all.
    #[test]
    fn exchange_heading_counts_workspace_files_only() -> anyhow::Result<()> {
        use forge_provider_api::{
            InspectableArguments, ItemCompletion, ItemEvent, ItemStart, ToolCompletion,
            ToolDescriptor, ToolItemEvent,
        };
        let mut exchange = crate::storage::test::running_exchange("plan-draft");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let state = crate::storage::state::directory(std::path::Path::new("D:/forge-data"));
        let authoring = state
            .join("plan-workspaces")
            .join(exchange.session_id.as_str())
            .join("plan");
        let paths = [
            authoring.join("docs").join("overview.md"),
            authoring.join("files").join("src").join("order.ts"),
            std::path::PathBuf::from("src/order.ts"),
        ];
        for (index, path) in paths.iter().enumerate() {
            crate::turn::test_support::tool(
                &mut exchange,
                &address,
                &format!("change-{index}"),
                ItemStart::FileChange(ToolDescriptor {
                    semantics: Default::default(),
                    name: "edit".into(),
                    title: "edit".into(),
                    arguments: InspectableArguments::new(json!({})),
                }),
                [
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Changes(crate::provider::ProviderChangeSet::from(
                            vec![crate::provider::ProviderFileChange {
                                path: path.display().to_string(),
                                move_path: None,
                                kind: crate::provider::ProviderChangeKind::Update,
                                diff: "@@ -1 +1,2 @@\n-old\n+new\n+extra\n".into(),
                            }],
                        )),
                    },
                    ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
                        outcome: forge_provider_api::ToolOutcome::Succeeded,
                        descriptor: None,
                        output: None,
                        changes: Default::default(),
                    })),
                ],
                1,
            )?;
        }
        let width = WidthProfile::default();
        let heading = super::exchange_activity_heading(&exchange, 2, &width, true)?;
        assert!(
            heading
                .text
                .row(0)
                .unwrap()
                .contains("│ 1 file · +2 -1 │ 3/3 tools")
        );
        for columns in [80, 20, 3] {
            let width = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let heading = super::exchange_activity_heading(&exchange, 10_000, &width, true)?;
            for (capture, text) in [("ForgeAddRange", "+2"), ("ForgeDeleteRange", "-1")] {
                let count: String = heading
                    .metadata
                    .decoration
                    .iter()
                    .filter(|span| span.capture == capture)
                    .map(|span| {
                        let range = &span.range;
                        let row = heading.text.row(range.start.row).unwrap();
                        &row[range.start.column..range.end.column]
                    })
                    .collect();
                assert_eq!(count, text, "width {columns}");
            }
        }
        Ok(())
    }

    /// Retain internal evidence for replay without duplicating the visible check categories.
    #[test]
    fn check_result_inputs_do_not_add_timeline_rows() -> anyhow::Result<()> {
        let mut exchange = crate::storage::test::running_exchange("check-timeline");
        let result = forge_provider_api::forge::CheckResult {
            run_id: "run".into(),
            exchange_id: exchange.id.to_string(),
            state: forge_provider_api::forge::CheckResultState::Passed,
            complete: true,
            checks: Vec::new(),
        };
        exchange.append_input(
            crate::exchange::InputIntent::User {
                content: crate::input::UserInputContent::CheckResult {
                    result: Box::new(result),
                    additional_results: Vec::new(),
                },
            },
            "Check run passed".into(),
            1,
        )?;
        exchange.append_input(
            crate::exchange::InputIntent::user_text("Keep this steering message".into()),
            "Keep this steering message".into(),
            2,
        )?;
        let mut display = crate::buffer::identity::DisplayRegistry::default();
        let projected = super::project(
            super::ProjectionSource::Exchange(&exchange),
            &WidthProfile::default(),
            3,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut display,
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(!text.contains("Check run passed"), "{text}");
        assert!(text.contains("Keep this steering message"), "{text}");
        assert_eq!(
            exchange
                .node_list
                .iter()
                .filter(|node| matches!(node, crate::exchange::ExchangeNode::ExchangeInput { .. }))
                .count(),
            2
        );
        Ok(())
    }

    /// Keep live output behind each tool's expansion across updates and reflow.
    #[test]
    fn live_tool_output_requires_individual_expansion() -> anyhow::Result<()> {
        use forge_buffer::node::{NodeDisplay, NodeKind};
        use forge_provider_api::{ItemEvent, ItemStart, TextUpdate, ToolItemEvent};

        for agent in ["primary", "child"] {
            let mut exchange: Exchange = serde_json::from_value(json!({
                "id":"live-output", "session_id":"session", "agent_id":agent, "ordinal":1,
                "prompt":"Inspect", "state":"running", "created_at_ms":0,
                "attributed_matches_checkpoint":false, "node_list":[]
            }))?;
            exchange.resume(0)?;
            let address = crate::turn::test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 0)?;
            for id in ["first", "latest"] {
                crate::turn::test_support::tool(
                    &mut exchange,
                    &address,
                    id,
                    ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                        semantics: Default::default(),
                        name: "command".into(),
                        title: format!("Run {id}"),
                        arguments: forge_provider_api::InspectableArguments::new(json!({})),
                    }),
                    [
                        ItemEvent::Tool {
                            event: ToolItemEvent::ExecutionStarted,
                        },
                        ItemEvent::Tool {
                            event: ToolItemEvent::Output(TextUpdate::Replace(format!(
                                "{id}-one\n{id}-two\n{id}-three\n{id}-four\n{id}-five"
                            ))),
                        },
                    ],
                    1,
                )?;
            }
            let mut display = crate::buffer::identity::DisplayRegistry::default();
            let mut expansion = HashMap::new();
            for columns in [80, 24] {
                let width = WidthProfile {
                    columns,
                    ..WidthProfile::default()
                };
                let collapsed = super::project(
                    super::ProjectionSource::Exchange(&exchange),
                    &width,
                    2,
                    false,
                    &expansion,
                    &HashMap::new(),
                    &mut display,
                )?;
                if columns == 80 {
                    assert_eq!(
                        collapsed
                            .entry
                            .block
                            .iter()
                            .flat_map(|block| block.text.wire_rows())
                            .filter(|row| row.contains("Considering initial steps"))
                            .count(),
                        1
                    );
                }
                let tools = collapsed
                    .entry
                    .block
                    .iter()
                    .filter_map(|block| {
                        block
                            .metadata
                            .node
                            .as_ref()
                            .filter(|node| node.kind == NodeKind::Tool)
                    })
                    .collect::<Vec<_>>();
                assert_eq!(tools.len(), 2);
                assert!(
                    tools
                        .iter()
                        .all(|node| node.display == NodeDisplay::Heading)
                );
                assert!(collapsed.entry.block.iter().all(|block| {
                    !block
                        .text
                        .wire_rows()
                        .iter()
                        .any(|row| row.contains("-one") || row.contains("-five"))
                }));
                let latest = tools.last().unwrap().id.0.clone();
                let group = collapsed.tool.values().next().unwrap().group.clone();
                let group_node = collapsed
                    .entry
                    .block
                    .iter()
                    .filter_map(|block| block.metadata.node.as_ref())
                    .find(|node| node.kind == NodeKind::ToolGroup)
                    .unwrap();
                assert_eq!(group_node.display, NodeDisplay::Heading);
                let visible = crate::buffer::sections::preview(collapsed.entry)?;
                let headings = visible
                    .block
                    .iter()
                    .filter_map(|block| {
                        block
                            .metadata
                            .node
                            .as_ref()
                            .filter(|node| node.kind == NodeKind::Tool)
                    })
                    .collect::<Vec<_>>();
                assert_eq!(
                    headings.len(),
                    0,
                    "the live group must keep its tool headings folded"
                );
                expansion.insert(group.clone(), true);
                expansion.insert(latest.clone(), true);
                let expanded = super::project(
                    super::ProjectionSource::Exchange(&exchange),
                    &width,
                    2,
                    false,
                    &expansion,
                    &HashMap::new(),
                    &mut display,
                )?;
                let text = expanded
                    .entry
                    .block
                    .iter()
                    .flat_map(|block| block.text.wire_rows())
                    .collect::<Vec<_>>()
                    .join("\n");
                assert!(
                    text.contains("latest-one") && text.contains("latest-five"),
                    "{text}"
                );
                assert!(
                    !text.contains("first-one"),
                    "expanding one tool exposed another: {text}"
                );
                let renderer = super::TranscriptRenderer::new(&width)?;
                for (call_id, output) in &expanded.tool {
                    assert_eq!(
                        renderer
                            .tool_body(call_id, output, false, 0)?
                            .text
                            .row_count(),
                        0
                    );
                    assert_eq!(
                        renderer
                            .tool_hidden(call_id, output, false)?
                            .text
                            .row_count(),
                        0
                    );
                }
                expansion.insert(latest, false);
                expansion.remove(&group);
            }
            let update = crate::turn::test_support::item_event(
                &address,
                "latest",
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append("\nnew-output".into())),
                },
            );
            exchange.observe_event(&update, 3)?;
            let collapsed = super::project(
                super::ProjectionSource::Exchange(&exchange),
                &WidthProfile::default(),
                3,
                false,
                &expansion,
                &HashMap::new(),
                &mut display,
            )?;
            assert!(collapsed.entry.block.iter().all(|block| {
                !block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("new-output") || row.contains("latest-five"))
            }));
        }
        Ok(())
    }

    /// A call that never executed shows no duration on its row or in its group, on every
    /// provider.
    ///
    /// Codex announces a command as running before it asks to run it, so a denied Codex call
    /// carried an interval (`0.1s`) while the same denial on Claude Code, which never starts the
    /// call, showed `—`.
    #[test]
    fn denied_calls_have_no_duration() {
        use crate::turn::{ToolCall, ToolInstant, ToolState};
        let denied = ToolCall::projection(
            "denied".into(),
            "command".into(),
            "sleep 4sec".into(),
            ToolState::Denied,
            Some(0),
            Some(92),
        );
        assert_eq!(denied.elapsed_ms(ToolInstant::wall(1_000)), None);
        assert_eq!(
            super::tool_group_label([&denied], ToolInstant::wall(1_000)),
            "▸ Tools · 0/1 · (1 denied)",
        );
    }

    /// Count concurrent and sequential tool intervals without charging overlaps or idle gaps.
    #[test]
    fn tool_group_duration_counts_occupied_time_once() {
        use crate::turn::{ToolCall, ToolInstant, ToolState};

        for (intervals, expected) in [
            (vec![(0, 1_000), (0, 2_000), (0, 3_000)], "3s"),
            (vec![(0, 1_000), (1_000, 2_000), (2_000, 3_000)], "3s"),
            (vec![(0, 1_000), (3_000, 4_000)], "2s"),
            (vec![(2_000, 4_000), (0, 3_000), (1_000, 2_000)], "4s"),
        ] {
            let calls: Vec<_> = intervals
                .into_iter()
                .enumerate()
                .map(|(id, (start, end))| {
                    ToolCall::projection(
                        id.to_string(),
                        "command".into(),
                        "Inspect".into(),
                        ToolState::Completed,
                        Some(start),
                        Some(end),
                    )
                })
                .collect();
            assert_eq!(
                super::tool_group_label(&calls, ToolInstant::wall(10_000),),
                format!("▸ Tools · {0}/{0} · {expected}", calls.len()),
            );
        }
    }

    #[test]
    fn tool_group_summary_distinguishes_failed_and_denied() {
        use crate::turn::{ToolCall, ToolInstant, ToolState};
        let calls: Vec<_> = [ToolState::Completed, ToolState::Failed, ToolState::Denied]
            .into_iter()
            .enumerate()
            .map(|(index, state)| {
                ToolCall::projection(
                    index.to_string(),
                    "command".into(),
                    "Inspect".into(),
                    state,
                    None,
                    None,
                )
            })
            .collect();
        assert_eq!(
            super::tool_group_label(&calls, ToolInstant::wall(0)),
            "▸ Tools · 1/3 · (1 denied)",
        );
        assert!(calls[1].failed);
        assert_eq!(calls[2].state(), ToolState::Denied);
        assert!(!calls[0].failed);
    }

    /// Explain each stopped call on its own row, and count a denial the same way in the Thought
    /// heading and its Tools group.
    ///
    /// A call the user cancelled used to show only an interrupted marker with no line saying the
    /// turn stopped, and a call interrupted before it finished had no line at all. The heading
    /// counted denials as unsuccessful calls while the group named them, so the two disagreed.
    #[test]
    fn stopped_and_denied_calls_explain_themselves_and_agree_in_every_summary() -> anyhow::Result<()>
    {
        use crate::provider::ToolStatus;
        use forge_provider_api::ItemStart;

        let outcomes = [
            ToolStatus::Succeeded,
            ToolStatus::Denied,
            ToolStatus::Interrupted,
            ToolStatus::Cancelled,
        ];
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"stopped-calls", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"Inspect", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        for (index, status) in outcomes.iter().enumerate() {
            let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: "command".into(),
                title: format!("Run {index}"),
                arguments: forge_provider_api::InspectableArguments::new(json!({})),
            });
            let updates =
                crate::turn::test_support::tool_updates(&start, *status, None, Default::default());
            crate::turn::test_support::tool(
                &mut exchange,
                &address,
                &index.to_string(),
                start,
                updates,
                1,
            )?;
        }
        exchange
            .approval_resolution
            .push(crate::provider::PermissionApprovalEvent::Cancelled(
                crate::provider::PermissionApprovalCancellation {
                    request_id: crate::provider::ApprovalRequestId::new("cancelled")?,
                    scope: crate::provider::ApprovalScope::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: forge_provider_api::ItemId::new("3")?,
                    },
                    reason: crate::provider::ApprovalCancellationReason::UserCancelled,
                    cancelled_at_ms: 1,
                },
            ));
        exchange.rebuild_tool_counter();
        let project = |expansion: &HashMap<String, bool>| {
            super::project(
                super::ProjectionSource::Exchange(&exchange),
                &WidthProfile::default(),
                2,
                false,
                expansion,
                &HashMap::new(),
                &mut crate::buffer::identity::DisplayRegistry::default(),
            )
        };
        let folded = project(&HashMap::new())?;
        let expansion = folded
            .entry
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .map(|node| (node.id.0.clone(), true))
            .collect::<HashMap<_, _>>();
        let rows = project(&expansion)?
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .map(str::to_owned)
            .collect::<Vec<_>>();
        for line in [
            "Interrupted before it finished.",
            "Cancelled by you; the turn stopped.",
        ] {
            assert!(
                rows.iter().any(|row| row.contains(line)),
                "missing {line:?}: {rows:#?}"
            );
        }
        let heading = super::exchange_tool_label(&exchange, 2).expect("tools are counted");
        assert!(heading.starts_with("1/4 tools · (1 denied)"), "{heading}");
        let group = rows
            .iter()
            .find(|row| row.contains("Tools ·"))
            .expect("the group has a heading");
        assert!(group.contains("Tools · 1/4 · (1 denied)"), "{group}");
        Ok(())
    }

    /// A file change that policy refused counts as denied in its Edits group, not unsuccessful.
    ///
    /// A refused change never ran, and the Edits group used to count it with failed changes, so a
    /// Harness policy denial read as an edit that had broken.
    #[test]
    fn denied_file_change_counts_as_denied_in_its_edits_group() -> anyhow::Result<()> {
        use crate::provider::ToolStatus;
        use forge_provider_api::ItemStart;

        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"denied-change", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"Edit", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let start = ItemStart::FileChange(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: "apply_patch".into(),
            title: "Edit notes.txt".into(),
            arguments: forge_provider_api::InspectableArguments::new(json!({})),
        });
        let updates = crate::turn::test_support::tool_updates(
            &start,
            ToolStatus::Denied,
            None,
            Default::default(),
        );
        crate::turn::test_support::tool(&mut exchange, &address, "change", start, updates, 1)?;
        exchange.rebuild_tool_counter();
        let rows = project_rows(&crate::timeline::TimelineEntry::Exchange {
            id: "denied-change".into(),
            created_at_ms: 0,
            exchange: Box::new(exchange),
            agent_by_id: HashMap::new(),
        })?;
        let edits = rows
            .iter()
            .find(|row| row.contains("Edits ·"))
            .unwrap_or_else(|| panic!("no Edits group: {rows:#?}"));
        assert!(edits.contains("1 denied"), "{edits}");
        assert!(!edits.contains("unsuccessful"), "{edits}");
        Ok(())
    }

    /// Mark each tool row by its own outcome, so a stopped call never reads as a success.
    #[test]
    fn tool_rows_mark_each_terminal_outcome() -> anyhow::Result<()> {
        use crate::provider::ToolStatus;
        use forge_buffer::node::NodeKind;
        use forge_provider_api::ItemStart;

        let outcomes = [
            (ToolStatus::Succeeded, "ForgeHarnessToolSuccess"),
            (ToolStatus::Failed, "ForgeHarnessToolFailure"),
            (ToolStatus::Denied, "ForgeHarnessToolDenied"),
            (ToolStatus::Cancelled, "ForgeHarnessToolInterrupted"),
            (ToolStatus::Interrupted, "ForgeHarnessToolInterrupted"),
            // The provider reports a call its tool deadline stopped as interrupted; the host's
            // timeout record marks it failed.
            (ToolStatus::Interrupted, "ForgeHarnessToolFailure"),
        ];
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"tool-outcomes", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"Inspect", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        for (index, (status, _)) in outcomes.iter().enumerate() {
            let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: "command".into(),
                title: format!("Run {index}"),
                arguments: forge_provider_api::InspectableArguments::new(json!({})),
            });
            let updates =
                crate::turn::test_support::tool_updates(&start, *status, None, Default::default());
            crate::turn::test_support::tool(
                &mut exchange,
                &address,
                &index.to_string(),
                start,
                updates,
                1,
            )?;
        }
        exchange
            .tool_timeout
            .push(crate::provider::tool_timeout::ToolTimeoutRecord {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: forge_provider_api::ItemId::new((outcomes.len() - 1).to_string())?,
                title: format!("Run {}", outcomes.len() - 1),
                timeout_ms: 600_000,
            });
        let projected = super::project(
            super::ProjectionSource::Exchange(&exchange),
            &WidthProfile::default(),
            2,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let markers = projected
            .entry
            .block
            .iter()
            .filter(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.kind == NodeKind::Tool)
            })
            .map(|block| {
                block
                    .metadata
                    .decoration
                    .iter()
                    .find(|decoration| decoration.capture.starts_with("ForgeHarnessTool"))
                    .map(|decoration| decoration.capture.as_str())
            })
            .collect::<Vec<_>>();
        assert_eq!(
            markers,
            outcomes
                .iter()
                .map(|(_, capture)| Some(*capture))
                .collect::<Vec<_>>()
        );
        Ok(())
    }

    /// Freeze completed intervals and measure live overlap on the approval-paused clock.
    #[test]
    fn tool_group_duration_uses_active_clock_for_live_and_completed_calls() {
        use crate::turn::{ToolCall, ToolInstant, ToolState};

        let mut completed = ToolCall::projection(
            "completed".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Completed,
            Some(1_000),
            Some(10_000),
        );
        completed.started_active_ms = Some(0);
        completed.completed_active_ms = Some(1_000);
        let mut running = ToolCall::projection(
            "running".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Running,
            Some(1_500),
            None,
        );
        running.started_active_ms = Some(500);
        let calls = [completed, running];
        assert_eq!(
            super::tool_group_label(
                &calls,
                ToolInstant {
                    wall_ms: 20_000,
                    active_ms: Some(2_000),
                },
            ),
            "▸ Tools · 1/2 · 2s",
        );
    }

    /// Use one wall clock for mixed records without adding failure labels.
    #[test]
    fn tool_group_duration_handles_wall_fallback_and_missing_endpoints() {
        use crate::turn::{ToolCall, ToolInstant, ToolState};

        let mut active = ToolCall::projection(
            "active".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Completed,
            Some(1_000),
            Some(3_000),
        );
        active.started_active_ms = Some(0);
        active.completed_active_ms = Some(100);
        let wall = ToolCall::projection(
            "wall".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Failed,
            Some(2_000),
            Some(4_000),
        );
        let mut calls = [active, wall];
        let now = ToolInstant {
            wall_ms: 10_000,
            active_ms: Some(5_000),
        };
        assert_eq!(super::tool_group_label(&calls, now), "▸ Tools · 1/2 · 3s",);
        calls[1].started_at_ms = None;
        assert_eq!(
            super::tool_group_label(&calls, now),
            "▸ Tools · 1/2 · 100ms",
        );
    }

    /// Announcing a tool cannot erase elapsed execution from the rest of its group.
    #[test]
    fn tool_group_duration_survives_unstarted_calls() {
        use crate::turn::{ToolCall, ToolInstant, ToolState};
        let finished = ToolCall::projection(
            "finished".into(),
            "tool".into(),
            "Inspect".into(),
            ToolState::Completed,
            Some(100),
            Some(1_100),
        );
        let waiting = ToolCall::projection(
            "waiting".into(),
            "tool".into(),
            "Inspect".into(),
            ToolState::Running,
            None,
            None,
        );
        assert_eq!(
            super::tool_group_label([&finished, &waiting], ToolInstant::wall(2_000)),
            "▸ Tools · 1/2 · 1s"
        );
        assert_eq!(
            super::tool_group_label([&waiting], ToolInstant::wall(2_000)),
            "▸ Tools · 0/1"
        );
    }

    /// Show the output and speed of the turn that ran again when the turn it replaced was stopped
    /// before its output count was known.
    ///
    /// A compaction or a configuration change stops a turn and runs it again in the same
    /// exchange. The stopped turn's unknown output made the exchange total unknown, so the
    /// heading dropped the rerun's output and speed although the rerun reported both.
    #[test]
    fn a_turn_that_ran_again_shows_the_output_of_its_rerun() -> anyhow::Result<()> {
        use forge_provider_api::{TurnUsageReport, UsageReportId};
        let mut exchange = crate::storage::test::running_exchange("rerun");
        let stopped = crate::turn::test_support::address(&exchange, "stopped");
        let rerun = crate::turn::test_support::address(&exchange, "rerun");
        for (address, report_id, observed_at_ms, output, duration_ms) in [
            (&stopped, "stopped-call", 1_000, None, 4_000),
            (&rerun, "rerun-call", 6_000, Some(40), 2_000),
        ] {
            exchange.start_turn(address.clone(), observed_at_ms - 1)?;
            exchange.observe_event(
                &crate::provider::test_support::native_event(
                    crate::provider::EventScope::Invocation {
                        invocation: address.scope.clone(),
                    },
                    forge_provider_api::ProviderEvent::Turn {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        event: forge_provider_api::TurnEvent::Usage(TurnUsageReport::accounting(
                            UsageReportId::new(report_id)?,
                            observed_at_ms,
                            Some(forge_provider_api::usage::TokenUsage {
                                input: Some(150),
                                cached_input: Some(120),
                                output,
                                ..Default::default()
                            }),
                            Some(duration_ms),
                        )?),
                    },
                ),
                observed_at_ms,
            )?;
            if output.is_none() {
                exchange.settle_running_turns(
                    crate::exchange::ExchangeOutcome::Interrupted,
                    observed_at_ms,
                )?;
            }
        }

        let session_id = exchange.session_id.clone();
        let heading_id = format!("{}:summary", exchange.id);
        let entry = TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            exchange: exchange.into(),
            agent_by_id: HashMap::new(),
        };
        let heading = project_rows(&entry)?.join("\n");
        let usage = "300 (80% cached) -> 40 · 20 tps";
        assert!(heading.contains(usage), "{heading}");
        let mut presentation = crate::buffer::session::SessionPresentation::new(session_id);
        presentation.initialize(vec![entry])?;
        let document = forge_buffer::identity::DocumentId("token-usage".into());
        let mut replica = presentation
            .open(
                document.clone(),
                forge_buffer::identity::ViewId("token-usage-view".into()),
                WidthProfile::default(),
            )?
            .transcript;
        for enabled in [false, true] {
            presentation.set_show_token_usage(enabled)?;
            let synced = presentation.sync(&document, replica.revision)?;
            if let Some(snapshot) = synced.snapshot {
                replica = snapshot;
            }
            for patch in &synced.patch {
                replica = forge_buffer::patch::apply_snapshot_reference(&replica, patch)?;
            }
            let heading = replica
                .block
                .iter()
                .find(|block| block.id.0 == heading_id)
                .unwrap();
            let heading = heading.text.wire_rows().join("\n");
            assert_eq!(heading.contains(usage), enabled, "{heading}");
            assert_eq!(heading.contains(" │ "), enabled, "{heading}");
        }
        Ok(())
    }

    /// Keep a call's throughput when its end arrives as an endpoint no call identity claims.
    ///
    /// Copilot reports a model call's tokens and duration under the call's identity, then ends
    /// the call with an event that carries neither. Counting that endpoint as a second call
    /// without timing erased the first call's duration, so the heading lost its rate.
    #[test]
    fn throughput_survives_a_call_end_without_call_identity() -> anyhow::Result<()> {
        use forge_provider_api::{ModelCallId, TurnUsageReport, UsageReportId};
        let mut exchange = crate::storage::test::running_exchange("throughput");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let usage = |report| {
            crate::provider::test_support::native_event(
                crate::provider::EventScope::Invocation {
                    invocation: address.scope.clone(),
                },
                forge_provider_api::ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: forge_provider_api::TurnEvent::Usage(report),
                },
            )
        };
        let heading = |exchange: &Exchange| -> anyhow::Result<String> {
            Ok(project_exchange_at(exchange, 6_000)?
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join("\n"))
        };
        exchange.observe_event(
            &usage(TurnUsageReport::call(
                UsageReportId::new("call-1")?,
                Some(ModelCallId::new("call-1")?),
                1_000,
                Some(forge_provider_api::usage::TokenUsage {
                    output: Some(6),
                    ..Default::default()
                }),
                Some(2_000),
            )?),
            1_000,
        )?;
        let reported = heading(&exchange)?;
        assert!(reported.contains("· 3 tps"), "{reported}");
        exchange.observe_event(
            &usage(TurnUsageReport::interval(
                UsageReportId::new("copilot:call-end:event")?,
                None,
                1_060,
                None,
                Some(1_060),
            )?),
            1_060,
        )?;
        let ended = heading(&exchange)?;
        assert!(ended.contains("· 3 tps"), "{ended}");
        Ok(())
    }

    /// A native user item echoing a Forge submission must not repeat the admitted prompt row.
    #[test]
    fn native_echo_of_a_submission_renders_one_prompt_row() -> anyhow::Result<()> {
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"echo", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"What is this repo?", "opening":{"kind":"user","content":{"kind":"user_text","text":"What is this repo?"}}, "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        for event in [
            forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                forge_provider_api::UserMessageStart {
                    text: "What is this repo?".into(),
                    submission_id: Some(forge_provider_api::SubmissionId::try_from(
                        "submission".to_owned(),
                    )?),
                },
            )),
            forge_provider_api::ItemEvent::Completed(
                forge_provider_api::ItemCompletion::UserMessage(
                    forge_provider_api::MessageCompletion {
                        text: "What is this repo?".to_owned().into(),
                        outcome: forge_provider_api::MessageOutcome::Completed,
                    },
                ),
            ),
        ] {
            exchange.observe_event(
                &crate::turn::test_support::item_event(&address, "native-echo", event),
                1,
            )?;
        }
        assert_eq!(exchange.turn[0].messages().len(), 1);
        let projected = project_at(
            &TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: 0,
                exchange: exchange.into(),
                agent_by_id: HashMap::new(),
            },
            &WidthProfile::default(),
            2,
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(text.matches("What is this repo?").count(), 1, "{text}");
        Ok(())
    }

    /// Steering waits outside the transcript, anchors never render, and unconfirmed rows keep
    /// their text without the marker that response reveal anchors on.
    #[test]
    fn steering_rows_follow_their_consumption_state() -> anyhow::Result<()> {
        use anyhow::Context as _;
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"steered", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"Summarize the repo", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let early = forge_provider_api::SubmissionId::try_from("early".to_owned())?;
        exchange.observe_event(
            &crate::turn::test_support::item_event(
                &address,
                "early-echo",
                forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                    forge_provider_api::UserMessageStart {
                        text: "Anchored before acknowledgement".into(),
                        submission_id: Some(early),
                    },
                )),
            ),
            1,
        )?;
        exchange.append_acknowledged_input(
            &address.scope,
            Some("waiting".into()),
            Some(forge_provider_api::SubmissionId::try_from(
                "waiting".to_owned(),
            )?),
            crate::exchange::InputIntent::user_text("Prefer the short form".into()),
            "Prefer the short form".into(),
            2,
        )?;
        let render = |exchange: &Exchange| project_exchange_at(exchange, 3);
        let text = |projected: &super::ProjectedEntry| {
            projected
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join("\n")
        };
        let live = render(&exchange)?;
        assert!(
            !text(&live).contains("Prefer the short form"),
            "{}",
            text(&live)
        );
        assert!(!text(&live).contains("Anchored before"), "{}", text(&live));

        exchange.append_input(
            crate::exchange::InputIntent::user_text("Use a short title".into()),
            "Use a short title".into(),
            3,
        )?;
        let consumed = render(&exchange)?;
        assert!(text(&consumed).contains("Use a short title"));
        assert!(!text(&consumed).contains("Steering: Use a short title"));
        let row = consumed
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("Use a short title"))
            })
            .context("consumed steering row")?;
        assert!(
            row.metadata
                .decoration
                .iter()
                .any(|decoration| decoration.capture == "ForgeHarnessPrompt")
        );

        exchange.finish(crate::exchange::ExchangeOutcome::Interrupted, 4)?;
        let settled = render(&exchange)?;
        assert!(
            text(&settled)
                .lines()
                .filter(|row| *row == "● Prefer the short form")
                .count()
                == 1,
            "{}",
            text(&settled)
        );
        assert!(
            !text(&settled).contains("Anchored before"),
            "{}",
            text(&settled)
        );
        let row = settled
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "waiting:prompt")
            .context("unconfirmed row")?;
        let marker = row
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .context("unconfirmed row marker")?;
        assert_eq!(marker.capture, "ForgeHarnessUnconfirmedPrompt");
        assert!(
            row.metadata
                .decoration
                .iter()
                .any(|decoration| decoration.capture == "ForgeHarnessPrompt"),
            "unconfirmed input lost its prompt styling"
        );
        assert!(
            settled.prompt.contains(&row.id),
            "prompt navigation skipped the row"
        );
        Ok(())
    }

    /// Project one timeline entry and return its transcript rows.
    pub(crate) fn project_rows(entry: &TimelineEntry) -> anyhow::Result<Vec<String>> {
        Ok(project_at(entry, &WidthProfile::default(), 6_000)?
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .map(str::to_owned)
            .collect())
    }

    /// Project one timeline entry with every fold open, as a reader who expanded each row sees it.
    pub(crate) fn project_rows_expanded(entry: &TimelineEntry) -> anyhow::Result<Vec<String>> {
        let mut expansion = HashMap::new();
        loop {
            let projected = super::project(
                entry,
                &WidthProfile::default(),
                6_000,
                false,
                &expansion,
                &HashMap::new(),
                &mut crate::buffer::identity::DisplayRegistry::default(),
            )?;
            let opened = expansion.len();
            for node in projected
                .entry
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
            {
                expansion.insert(node.id.0.clone(), true);
            }
            // Opening a fold can reveal folds nested inside it, so stop once nothing new appears.
            if expansion.len() == opened {
                return Ok(projected
                    .entry
                    .block
                    .iter()
                    .flat_map(|block| block.text.wire_rows())
                    .map(str::to_owned)
                    .collect());
            }
        }
    }

    /// Build a delegated child record for agent presentation fixtures.
    pub(crate) fn child_agent(id: &str, task_name: &str) -> crate::agent::Agent {
        serde_json::from_value(json!({
            "id": id,
            "session_id": "session",
            "provider_thread_id": null,
            "definition": "code-explorer",
            "nickname": null,
            "task_name": task_name,
            "task_path": format!("/root/{task_name}"),
            "source": "model",
            "selection": null,
            "inbox": [],
            "state": "ready",
            "created_at_ms": 10,
            "updated_at_ms": 10,
        }))
        .expect("child agent fixture")
    }

    /// Build a parent exchange that delegated one child per task name, returning the timeline
    /// entry and each child's exchange identity in delegation order.
    pub(crate) fn delegating_exchange(
        task_names: &[&str],
        child_outcome: &[Option<crate::exchange::ExchangeOutcome>],
    ) -> anyhow::Result<TimelineEntry> {
        let mut parent = crate::storage::test::running_exchange("parent");
        let address = crate::turn::test_support::address(&parent, "turn");
        parent.start_turn(address, 0)?;
        let mut agent_by_id = HashMap::new();
        for (index, (task_name, outcome)) in task_names.iter().zip(child_outcome).enumerate() {
            let run_id = format!("child-{index}");
            assert!(parent.append_delegation(&run_id, &format!("call-{index}"), "explore", 40)?);
            let Some(crate::exchange::ExchangeNode::AgentReference { agent: delegation }) =
                parent.node_list.last()
            else {
                unreachable!("delegation appends a reference")
            };
            let mut child = crate::storage::test::running_exchange(&delegation.child_exchange_id);
            child.created_at_ms = 50 + index as i64;
            if let Some(outcome) = outcome {
                child.finish(*outcome, 5_000)?;
            }
            agent_by_id.insert(
                run_id.clone(),
                TimelineEntry::AgentLifecycle {
                    id: run_id.clone(),
                    created_at_ms: 50 + index as i64,
                    run: Box::new(child_agent(&run_id, task_name)),
                    exchange: vec![child],
                    agent: Vec::new(),
                },
            );
        }
        Ok(TimelineEntry::Exchange {
            id: parent.id.clone(),
            created_at_ms: parent.created_at_ms,
            exchange: parent.into(),
            agent_by_id,
        })
    }

    /// Record each delegation as one static event and summarize only finished children.
    #[test]
    fn delegations_render_spawn_events_and_summarize_finished_children() -> anyhow::Result<()> {
        use crate::exchange::ExchangeOutcome;
        let entry = delegating_exchange(
            &["explorer-done", "explorer-running", "explorer-cancelled"],
            &[
                Some(ExchangeOutcome::Complete),
                None,
                Some(ExchangeOutcome::Cancelled),
            ],
        )?;
        let projected = project_at(&entry, &WidthProfile::default(), 6_000)?;
        let rows = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>();
        for task_name in ["explorer-done", "explorer-running", "explorer-cancelled"] {
            assert!(
                rows.contains(&format!("◇ Spawned {task_name}").as_str()),
                "{rows:#?}"
            );
        }
        assert!(rows.contains(&"Agents · 1/3 completed · 4s"), "{rows:#?}");
        assert!(
            rows.iter()
                .any(|row| row.starts_with("✓ Ran ") && row.ends_with(" · explorer-done"))
        );
        assert!(
            rows.iter().any(
                |row| row.starts_with("✗ Cancelled ") && row.ends_with(" · explorer-cancelled")
            )
        );
        assert!(
            !rows
                .iter()
                .any(|row| row.contains("explorer-running") && !row.starts_with("◇ Spawned")),
            "a running child appears only as its spawn event: {rows:#?}"
        );
        let spawn = rows
            .iter()
            .position(|row| *row == "◇ Spawned explorer-done")
            .unwrap();
        let summary = rows
            .iter()
            .position(|row| *row == "Agents · 1/3 completed · 4s")
            .unwrap();
        assert!(spawn < summary, "spawn events precede the exchange summary");
        let agent_block = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "parent:agents")
            .expect("agents root block");
        let node = agent_block
            .metadata
            .node
            .as_ref()
            .expect("agents root node");
        assert_eq!(node.id.0, "parent:agents");
        let opened = projected
            .action
            .values()
            .filter_map(|action| match action {
                super::TranscriptAction::Agent { run_id } => Some(run_id.as_str()),
                _ => None,
            })
            .collect::<Vec<_>>();
        for run_id in ["child-0", "child-1", "child-2"] {
            assert!(opened.contains(&run_id), "{opened:?}");
        }
        Ok(())
    }

    /// A child the parent ran twice in one exchange is summarized once, by its latest run. The
    /// summary once listed it twice with the two runs' different results.
    #[test]
    fn agents_summary_names_a_child_run_twice_once() -> anyhow::Result<()> {
        use crate::exchange::ExchangeOutcome;
        let mut parent = crate::storage::test::running_exchange("parent");
        let address = crate::turn::test_support::address(&parent, "turn");
        parent.start_turn(address, 0)?;
        let mut child_exchange = Vec::new();
        for (index, completed_at_ms) in [(0, 2_000), (1, 5_000)] {
            assert!(parent.append_delegation(
                "child-0",
                &format!("call-{index}"),
                "explore",
                40
            )?);
            let Some(crate::exchange::ExchangeNode::AgentReference { agent: delegation }) =
                parent.node_list.last()
            else {
                unreachable!("delegation appends a reference")
            };
            let mut child = crate::storage::test::running_exchange(&delegation.child_exchange_id);
            child.created_at_ms = 50 + index;
            child.finish(ExchangeOutcome::Complete, completed_at_ms)?;
            child.tool_counter.completed = 2;
            child.tool_counter.total = 3;
            child_exchange.push(child);
        }
        let mut run = child_agent("child-0", "explorer");
        run.selection = Some(crate::agent::AgentSelection {
            profile: "code-explorer".into(),
            instructions: String::new(),
            builtin: None,
            provider: crate::provider::ProviderId::new("codex")?,
            forked: false,
            model: "gpt-6-luna".into(),
            reasoning_effort: String::new(),
            context_window: None,
            service_tier: crate::provider::ServiceTier::Fast,
            access: Default::default(),
            approval_mode: Default::default(),
        });
        let entry = TimelineEntry::Exchange {
            id: parent.id.clone(),
            created_at_ms: parent.created_at_ms,
            agent_by_id: HashMap::from([(
                "child-0".to_owned(),
                TimelineEntry::AgentLifecycle {
                    id: "child-0".into(),
                    created_at_ms: 50,
                    run: Box::new(run),
                    exchange: child_exchange,
                    agent: Vec::new(),
                },
            )]),
            exchange: parent.into(),
        };
        let rows = project_at(&entry, &WidthProfile::default(), 6_000)?
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .map(str::to_owned)
            .collect::<Vec<_>>();
        assert!(
            rows.iter()
                .any(|row| row.starts_with("Agents · 1/1 completed")),
            "{rows:#?}"
        );
        let leaves = rows
            .iter()
            .filter(|row| row.starts_with("✓ Ran "))
            .collect::<Vec<_>>();
        assert_eq!(leaves.len(), 1, "{rows:#?}");
        assert!(
            leaves[0].starts_with("✓ Ran 4s · explorer · gpt-6-luna + │ 2/3 tools"),
            "{rows:#?}"
        );
        Ok(())
    }

    /// A stop cancels every child of the exchange it stops while the status area still lists
    /// them, and that area closes only when the exchange settles. The Agents summary once gained
    /// the cancelled children as soon as the last of them settled, a frame before the status
    /// closed, so the transcript above moved twice. The cancelled children now join the summary
    /// when the exchange settles, and a child that ended before the stop stays as it was.
    #[test]
    fn a_stopping_exchange_summarizes_its_cancelled_children_once_it_settles() -> anyhow::Result<()>
    {
        use crate::exchange::ExchangeOutcome;
        enum Parent {
            Running,
            Stopping,
            Cancelled,
        }
        let agent_rows = |outcomes: &[Option<ExchangeOutcome>],
                          parent: Parent|
         -> anyhow::Result<Vec<String>> {
            let mut entry = delegating_exchange(&["explorer-first", "explorer-second"], outcomes)?;
            let TimelineEntry::Exchange { exchange, .. } = &mut entry else {
                unreachable!("the fixture is an exchange entry")
            };
            match parent {
                Parent::Running => {}
                Parent::Stopping => {
                    exchange.collection = Some(crate::exchange::ExchangeCollection::Pending);
                    exchange.cancellation_requested = true;
                    exchange.pause(5_500);
                }
                Parent::Cancelled => exchange.finish(ExchangeOutcome::Cancelled, 5_500)?,
            }
            let projected = project_at(&entry, &WidthProfile::default(), 6_000)?;
            Ok(projected
                .entry
                .block
                .iter()
                .filter(|block| block.id.0.starts_with("parent:agents"))
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect())
        };
        let partly = agent_rows(&[Some(ExchangeOutcome::Cancelled), None], Parent::Stopping)?;
        assert!(
            partly.is_empty(),
            "the summary showed a stop's first cancelled child: {partly:#?}"
        );
        let all_cancelled = [
            Some(ExchangeOutcome::Cancelled),
            Some(ExchangeOutcome::Cancelled),
        ];
        let collected = agent_rows(&all_cancelled, Parent::Stopping)?;
        assert!(
            collected.is_empty(),
            "the summary gained the cancelled children before the stop settled: {collected:#?}"
        );
        let settled = agent_rows(&all_cancelled, Parent::Cancelled)?;
        assert!(
            settled
                .first()
                .is_some_and(|row| row.starts_with("Agents · 0/2 completed")),
            "{settled:#?}"
        );
        assert_eq!(
            agent_rows(
                &[
                    Some(ExchangeOutcome::Complete),
                    Some(ExchangeOutcome::Cancelled)
                ],
                Parent::Stopping
            )?,
            agent_rows(&[Some(ExchangeOutcome::Complete), None], Parent::Running)?,
            "a child that finished before the stop must keep the summary it had"
        );
        Ok(())
    }

    /// A configuration change restarts the delegating turn and cancels its children, and the
    /// restarted turn may delegate again before the user stops it. The Agents summary withheld
    /// every cancelled child while any collection ran, so it blanked during the restart, and the
    /// later stop removed the children the restart had cancelled and shortened the heading's
    /// span. Each frame now keeps every row the one before it showed, and only the children the
    /// stop itself cancels wait for the exchange to settle.
    #[test]
    fn the_agents_summary_keeps_every_row_it_showed_through_a_restart_and_a_stop()
    -> anyhow::Result<()> {
        use crate::exchange::{ExchangeCollection, ExchangeOutcome};
        fn parent_mut(entry: &mut TimelineEntry) -> &mut Exchange {
            let TimelineEntry::Exchange { exchange, .. } = entry else {
                unreachable!("the fixture owns its parent exchange");
            };
            exchange
        }
        fn delegate(entry: &mut TimelineEntry, run_id: &str, at_ms: i64) -> anyhow::Result<()> {
            let TimelineEntry::Exchange {
                exchange: parent,
                agent_by_id,
                ..
            } = entry
            else {
                unreachable!("the fixture owns its parent exchange");
            };
            assert!(parent.append_delegation(
                run_id,
                &format!("call-{run_id}"),
                "explore",
                at_ms
            )?);
            let Some(crate::exchange::ExchangeNode::AgentReference { agent: delegation }) =
                parent.node_list.last()
            else {
                unreachable!("delegation appends a reference")
            };
            let mut child = crate::storage::test::running_exchange(&delegation.child_exchange_id);
            child.created_at_ms = at_ms;
            agent_by_id.insert(
                run_id.to_owned(),
                TimelineEntry::AgentLifecycle {
                    id: run_id.to_owned(),
                    created_at_ms: at_ms,
                    run: Box::new(child_agent(run_id, run_id)),
                    exchange: vec![child],
                    agent: Vec::new(),
                },
            );
            Ok(())
        }
        fn finish_child(
            entry: &mut TimelineEntry,
            run_id: &str,
            outcome: ExchangeOutcome,
            at_ms: i64,
        ) -> anyhow::Result<()> {
            let TimelineEntry::Exchange { agent_by_id, .. } = entry else {
                unreachable!("the fixture owns its parent exchange");
            };
            let Some(TimelineEntry::AgentLifecycle { exchange, .. }) = agent_by_id.get_mut(run_id)
            else {
                unreachable!("the fixture owns its delegated exchange");
            };
            exchange[0].finish(outcome, at_ms)
        }
        fn frame(entry: &TimelineEntry, now_ms: i64) -> Vec<String> {
            project_at(entry, &WidthProfile::default(), now_ms)
                .expect("the parent projects")
                .entry
                .block
                .iter()
                .filter(|block| block.id.0.starts_with("parent:agents"))
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect()
        }
        let leaf_names = |rows: &[String]| -> Vec<String> {
            rows.iter()
                .filter(|row| row.starts_with("✓ ") || row.starts_with("✗ "))
                .filter_map(|row| row.split(" │ ").next()?.split(" · ").nth(1))
                .map(str::to_owned)
                .collect()
        };
        let heading_seconds = |rows: &[String]| -> u64 {
            rows.first()
                .and_then(|heading| heading.split(" │ ").next())
                .and_then(|heading| heading.rsplit(" · ").next())
                .and_then(|span| span.trim_end_matches('s').parse().ok())
                .unwrap_or_default()
        };

        let mut parent = crate::storage::test::running_exchange("parent");
        parent.start_turn(crate::turn::test_support::address(&parent, "first"), 0)?;
        let mut entry = TimelineEntry::Exchange {
            id: parent.id.clone(),
            created_at_ms: parent.created_at_ms,
            exchange: parent.into(),
            agent_by_id: HashMap::new(),
        };
        delegate(&mut entry, "explorer-1", 100)?;
        delegate(&mut entry, "explorer-2", 200)?;
        // The restart cancels the first turn's children before it marks the exchange stopping.
        finish_child(&mut entry, "explorer-1", ExchangeOutcome::Cancelled, 900)?;
        finish_child(&mut entry, "explorer-2", ExchangeOutcome::Cancelled, 950)?;
        let mut frames = vec![("the restart cancelled the children", frame(&entry, 960))];
        let parent = parent_mut(&mut entry);
        parent.collection = Some(ExchangeCollection::Pending);
        parent.pause_for_restart(1_000)?;
        frames.push(("the restart is collecting", frame(&entry, 1_100)));
        let parent = parent_mut(&mut entry);
        parent.collection = None;
        parent.start_turn(crate::turn::test_support::address(parent, "second"), 2_000)?;
        delegate(&mut entry, "explorer-3", 2_100)?;
        delegate(&mut entry, "explorer-4", 2_200)?;
        finish_child(&mut entry, "explorer-4", ExchangeOutcome::Complete, 4_000)?;
        frames.push(("the restarted turn runs", frame(&entry, 5_000)));
        let parent = parent_mut(&mut entry);
        parent.collection = Some(ExchangeCollection::Pending);
        parent.cancellation_requested = true;
        parent.pause(5_100);
        frames.push(("the user stopped the turn", frame(&entry, 5_200)));
        finish_child(&mut entry, "explorer-3", ExchangeOutcome::Cancelled, 5_300)?;
        let stopping = frame(&entry, 5_400);
        assert_eq!(
            leaf_names(&stopping),
            leaf_names(&frames[frames.len() - 1].1),
            "the child the stop cancelled joined the summary before the stop settled"
        );
        frames.push(("the stop cancelled the last child", stopping));
        parent_mut(&mut entry).finish(ExchangeOutcome::Cancelled, 5_500)?;
        let settled = frame(&entry, 5_600);
        assert_eq!(
            leaf_names(&settled),
            ["explorer-1", "explorer-2", "explorer-3", "explorer-4"],
            "{settled:#?}"
        );
        frames.push(("the stop settled", settled));
        for pair in frames.windows(2) {
            let ((earlier_name, earlier), (later_name, later)) = (&pair[0], &pair[1]);
            let shown = leaf_names(later);
            for name in leaf_names(earlier) {
                assert!(
                    shown.contains(&name),
                    "{name} left the summary between \"{earlier_name}\" and \"{later_name}\": \
                     {earlier:#?} then {later:#?}"
                );
            }
            assert!(
                heading_seconds(later) >= heading_seconds(earlier),
                "the summary's span fell between \"{earlier_name}\" and \"{later_name}\": \
                 {earlier:#?} then {later:#?}"
            );
        }
        Ok(())
    }

    /// A stop pauses the exchange clock, yet the newest thought it interrupts keeps its open fold
    /// until the exchange settles, so the rows the stop leaves change in place.
    #[test]
    fn a_stop_leaves_the_newest_thought_open_until_the_exchange_settles() -> anyhow::Result<()> {
        use crate::provider::ToolStatus;
        use forge_provider_api::ItemStart;
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"stopping", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"Inspect", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        exchange.observe_event(
            &crate::turn::test_support::message(
                &address,
                "commentary",
                Some(forge_provider_api::AgentMessageRole::Commentary),
                "Reading the files",
            ),
            1,
        )?;
        let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: "command".into(),
            title: "Run".into(),
            arguments: forge_provider_api::InspectableArguments::new(json!({})),
        });
        let updates = crate::turn::test_support::tool_updates(
            &start,
            ToolStatus::Succeeded,
            None,
            Default::default(),
        );
        crate::turn::test_support::tool(&mut exchange, &address, "read", start, updates, 2)?;
        let thought_display =
            |exchange: &Exchange| -> anyhow::Result<forge_buffer::node::NodeDisplay> {
                let projected = super::project(
                    super::ProjectionSource::Exchange(exchange),
                    &WidthProfile::default(),
                    3,
                    false,
                    &HashMap::new(),
                    &HashMap::new(),
                    &mut crate::buffer::identity::DisplayRegistry::default(),
                )?;
                projected
                    .entry
                    .block
                    .iter()
                    .filter_map(|block| block.metadata.node.as_ref())
                    .find(|node| node.kind == forge_buffer::node::NodeKind::Thought)
                    .map(|node| node.default_display)
                    .ok_or_else(|| anyhow::anyhow!("the commentary has no thought node"))
            };
        assert_eq!(
            thought_display(&exchange)?,
            forge_buffer::node::NodeDisplay::Full
        );
        exchange.collection = Some(crate::exchange::ExchangeCollection::Pending);
        exchange.pause(3);
        assert_eq!(
            thought_display(&exchange)?,
            forge_buffer::node::NodeDisplay::Full,
            "the stop folded the thought it interrupted"
        );
        Ok(())
    }

    /// Keep the Agents root absent until a delegated child reaches a terminal state.
    #[test]
    fn agents_root_waits_for_a_finished_child() -> anyhow::Result<()> {
        let entry = delegating_exchange(&["explorer"], &[None])?;
        let projected = project_at(&entry, &WidthProfile::default(), 6_000)?;
        assert!(
            projected
                .entry
                .block
                .iter()
                .all(|block| block.id.0 != "parent:agents")
        );
        Ok(())
    }

    /// Every task row keeps its whole title visible, as `Plan submitted` does: a closed fold may
    /// hide the row's body, never the rest of a wrapped title.
    #[test]
    fn task_rows_keep_their_whole_title_visible() -> anyhow::Result<()> {
        let title = "Add one Vitest case to tests/tax.test.ts that checks taxCompute with a zero                      amount, then call check_run with apply set to true for the format check";
        let event = |id: &str, mut detail: serde_json::Value| -> anyhow::Result<TimelineEntry> {
            detail["id"] = id.into();
            detail["session_id"] = "session".into();
            detail["owner"] =
                serde_json::to_value(crate::timeline::TimelineOwner::session("session"))?;
            detail["created_at_ms"] = 1.into();
            Ok(TimelineEntry::SessionEvent {
                id: id.into(),
                created_at_ms: 1,
                event: serde_json::from_value(detail)?,
            })
        };
        let started = event(
            "started",
            json!({"kind":"task_started","start":{"kind":"plan","title":title},
                "prompt":"Harness instruction that stays folded"}),
        )?;
        let cleared = event(
            "cleared",
            json!({"kind":"task_finished","outcome":{"id":"task","kind":"plan","title":title,
                "state":"cancelled","summary":"Task cleared"}}),
        )?;
        for entry in [started, cleared] {
            let projected = project_at(&entry, &WidthProfile::default(), 6_000)?;
            let block = &projected.entry.block[0];
            let fold_start = block
                .metadata
                .fold
                .first()
                .map_or(block.text.row_count(), |fold| fold.start.row);
            let visible = block.text.wire_rows()[..fold_start].join(" ");
            assert!(
                visible.contains("for the format check"),
                "the title was folded: {visible:?}"
            );
            assert!(!visible.contains("Task cleared") && !visible.contains("Harness instruction"));
        }
        Ok(())
    }

    /// A task start paused before its provider showed anything, and closed when the task resumed
    /// in a new exchange, keeps its start notice but draws no empty heading beneath it. The same
    /// exchange still draws its heading while it is paused.
    #[test]
    fn closed_output_free_task_start_draws_no_empty_heading() -> anyhow::Result<()> {
        let mut exchange = crate::storage::test::running_exchange("goal-start");
        exchange.opening = crate::exchange::ExchangeOpening::TaskStarted {
            start: crate::exchange::TaskStart {
                kind: crate::task::TaskKind::Goal,
                title: "Create notes/d.txt".into(),
            },
        };
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address, 0)?;
        exchange.pause_for_restart(1)?;
        let rows = |exchange: &Exchange| -> anyhow::Result<Vec<String>> {
            let mut display = crate::buffer::identity::DisplayRegistry::default();
            let projected = super::project(
                super::ProjectionSource::Exchange(exchange),
                &WidthProfile::default(),
                2,
                false,
                &HashMap::new(),
                &HashMap::new(),
                &mut display,
            )?;
            Ok(projected
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect())
        };
        let paused = rows(&exchange)?;
        assert!(
            paused.iter().any(|row| row.contains("Paused 0s")),
            "{paused:#?}"
        );
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 2)?;
        let closed = rows(&exchange)?;
        assert!(
            closed
                .iter()
                .any(|row| row.contains("Goal started: Create notes/d.txt")),
            "{closed:#?}"
        );
        assert!(
            closed.iter().all(|row| !row.contains("Thought")),
            "{closed:#?}"
        );
        Ok(())
    }

    /// Plan execution rows name their plan by title too, so `Plan complete` and `Plan failed`
    /// wrap the whole title instead of folding its wrapped rows away.
    #[test]
    fn plan_execution_rows_keep_their_whole_title_visible() -> anyhow::Result<()> {
        let title = "Add a function moneyAllocate(amount, shares) to src/money.ts that splits an                 amount across equal shares and gives the remainder to the first share";
        let mut exchange = crate::storage::test::running_exchange("plan-execution-title");
        for (id, event) in [
            ("complete", json!({"kind":"completed","title":title})),
            (
                "failed",
                json!({"kind":"failed","title":title,"reason":"checks failed"}),
            ),
        ] {
            exchange.node_list.push(serde_json::from_value(json!({
                "kind":"plan_event","event":{
                    "id":id,"node_count":exchange.node_list.len(),
                    "content":{"kind":"execution","event":event}
                }
            }))?);
        }
        let mut display = crate::buffer::identity::DisplayRegistry::default();
        let projected = super::project(
            super::ProjectionSource::Exchange(&exchange),
            &WidthProfile::default(),
            1,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut display,
        )?;
        for id in ["complete", "failed"] {
            let block = projected
                .entry
                .block
                .iter()
                .find(|block| block.id.0 == id)
                .expect("plan execution row");
            let fold_start = block
                .metadata
                .fold
                .first()
                .map_or(block.text.row_count(), |fold| fold.start.row);
            let visible = block.text.wire_rows()[..fold_start].join(" ");
            assert!(
                visible.contains("to the first share"),
                "the title was folded: {visible:?}"
            );
        }
        Ok(())
    }
}
