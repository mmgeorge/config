use super::*;
use serde::{Deserialize, Serialize};
/// Identifies the ownership boundary behind one reviewer-visible entity reference.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanReviewReferenceKind {
    PlannedEntity,
    WorkspaceEntity,
    ExternalEntity,
}

/// Identifies the exact canonical object represented by one rendered line.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "target_type", rename_all = "snake_case")]
pub enum PlanReviewTarget {
    /// Opens the destination attached to a rendered Markdown label.
    MarkdownLink {
        destination: String,
    },
    InlineSymbol {
        name: String,
    },
    Check {
        id: String,
    },
    TestCase {
        path: String,
        name: String,
    },
    Section {
        section: PlanSection,
    },
    Entity {
        name: String,
    },
    EntityMember {
        entity: String,
        member: String,
    },
    EnumVariant {
        entity: String,
        variant: String,
    },
    EnumVariantField {
        entity: String,
        variant: String,
        field: String,
    },
    Dependency {
        name: String,
    },
    DependencyManifest {
        manifest: String,
    },
    Flow {
        title: String,
    },
    FlowStep {
        reference_kind: PlanReviewReferenceKind,
        target_name: String,
        target_is_type: bool,
        workspace_path: Option<String>,
        workspace_line: Option<usize>,
    },
    FlowEdge {
        callable_kind: Option<PlanCallableKind>,
        callable_name: Option<String>,
        reference_kind: PlanReviewReferenceKind,
        target_name: String,
        target_is_type: bool,
        workspace_path: Option<String>,
        workspace_line: Option<usize>,
    },
    FlowEdgeResult {
        type_name: String,
    },
    FlowBranch {
        condition: String,
    },
    Stage {
        id: String,
        title: String,
    },
    TaskDetail,
    Task {
        title: String,
    },
    File {
        path: String,
    },
    /// Identifies an authored walkthrough comment in the saved review.
    Walkthrough {
        index: usize,
        path: String,
        symbol: String,
    },
    Declaration {
        path: String,
        side: String,
        line: u32,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        column: Option<u32>,
    },
    Call {
        #[serde(default, skip_serializing_if = "super::CallKind::is_call")]
        kind: super::CallKind,
        path: String,
        side: String,
        owner: String,
        name: String,
    },
    Behavior {
        path: String,
        side: String,
        owner: String,
        offset: u32,
    },
    FileDirectory {
        path: String,
    },
    FileTreeFile {
        path: String,
    },
    FileTreeEntity {
        name: String,
        path: String,
    },
    FileTreeTest {
        name: String,
        action: ChangeAction,
        path: String,
        category: TestCategory,
    },
    Subtask {
        path: String,
    },
    Test {
        category: TestCategory,
    },
    Assumption {
        assumption_index: usize,
    },
}

/// Maps one rendered line back to its exact canonical JSON location and source boundary.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanNavigationAnchor {
    pub line: u32,
    /// Byte columns of the anchored entry when one rendered line carries several entries.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub columns: Option<[u32; 2]>,
    pub target: PlanReviewTarget,
    pub json_path: String,
    pub path: Option<String>,
    pub label: String,
}
/// Represents one raw review comment before Rust resolves its rendered range.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanAnnotationInput {
    pub start_line: u32,
    pub end_line: u32,
    pub body: String,
    /// Ordered source selections from the authored feedback.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<std::path::PathBuf>,
    /// Earlier messages supplied separately so leading skill selectors stay at the start of the body.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub thread_context: Option<String>,
    /// Authored text and ordered discussion messages for the timeline.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub review: Option<PlanReviewComment>,
    /// Preserve the displayed diff independently of editable feedback and internal plan offsets.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub diff: Option<ReviewDiffExcerpt>,
}

/// Record the selection as displayed in its original saved comparison.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ReviewDiffExcerpt {
    pub caption: String,
    pub excerpt: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub quote: Option<String>,
}

/// Represents one canonical plan subject covered by a review comment.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanAnnotationSubject {
    pub target: PlanReviewTarget,
    pub json_path: String,
    pub label: String,
    pub path: Option<String>,
}

/// Represents one review comment anchored to an ordered canonical subject range.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanAnnotation {
    pub subject: Vec<PlanAnnotationSubject>,
    pub label: String,
    pub body: String,
    /// Review display content, independent of the planner's input.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub review: Option<PlanReviewComment>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub diff: Option<ReviewDiffExcerpt>,
}

/// Display one authored comment with the thread visible at the time it was saved.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanReviewComment {
    /// Authored change request text.
    pub body: String,
    /// Saved annotation identity.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub annotation_id: Option<String>,
    /// Saved discussion thread identity.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub thread_id: Option<String>,
    /// Discussion messages preceding the comment.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub messages: Vec<PlanReviewMessage>,
}

/// Display one review thread message at its original position.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanReviewMessage {
    /// Visual role in the review timeline.
    pub kind: PlanReviewMessageKind,
    /// Message Markdown or the displayed discussion status.
    pub body: String,
    /// Zero-based review card row group, where zero identifies its opening message.
    pub reply_index: u32,
}

/// Choose the timeline marker used for a review thread message.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanReviewMessageKind {
    /// Reviewer question or instruction.
    Prompt,
    /// Discussion response or its current status.
    Response,
}
impl ReviewDiffExcerpt {
    /// Format captured comparison evidence without mixing in the reviewer's message.
    pub fn evidence(&self) -> String {
        let mut text = format!("Selection: {}\n{}", self.caption, self.excerpt.join("\n"));
        if let Some(quote) = &self.quote {
            text.push_str(&format!("\nSelected discussion text:\n{quote}"));
        }
        text
    }

    /// Keep the original comparison beside revision feedback even if its anchor disappears.
    pub fn feedback(&self, body: &str) -> String {
        format!("{}\n\nReviewer comment:\n{body}", self.evidence())
    }
}
