//! Comparison identity is independent of where a file appears in a document.
use crate::file_header::FileChange;
use crate::presentation::FoldPolicy;
use crate::view::{DiffViewAction, DiffViewRequest, source::DiffFailure};
use forge_buffer::{
    block::Decoration,
    change::ChangeLine,
    identity::{DocumentId, DocumentRevision, FoldId, InputSequence, TargetId},
};
use forge_diff::display::{DisplayHunk, DisplayRow};

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct DiffViewInstanceId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ScopeId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct SectionId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FileId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ComparisonId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct GroupId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct RowId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct SubjectId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ThreadId(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ListCursor(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Epoch(pub u64);

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DiffViewInstance {
    pub document: DocumentId,
    pub id: DiffViewInstanceId,
    pub scope: ScopeId,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FilePlacement {
    pub section: SectionId,
    pub file: FileId,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FileVersion {
    pub file: FileId,
    pub comparison: ComparisonId,
}

#[derive(Clone)]
pub struct ChangeCount {
    pub added: u64,
    pub removed: u64,
}

#[derive(Clone)]
pub struct DiffSection {
    pub id: SectionId,
    pub heading: Option<String>,
    pub file_count: Option<usize>,
    pub changes: Option<ChangeCount>,
    pub fold: InitialFold,
}

#[derive(Clone)]
pub enum InitialFold {
    Fixed,
    Foldable(FoldPolicy),
}

#[derive(Clone)]
pub struct DiffFile {
    pub version: FileVersion,
    pub path: String,
    pub previous_path: Option<String>,
    pub label: FileLabel,
    pub counts: Option<ChangeCount>,
    pub membership: Membership,
    pub fold: InitialFold,
}

#[derive(Clone)]
pub enum FileLabel {
    Change(FileChange),
    Untracked,
    Text(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Membership {
    Whole,
    Lines(Vec<ChangeLine>),
    Subjects(Vec<SubjectId>),
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ViewStamp {
    pub instance: DiffViewInstance,
    pub epoch: Epoch,
    pub options: Option<DiffViewRequest>,
}

#[derive(Clone)]
pub struct SectionRequest {
    pub view: ViewStamp,
    pub cursor: Option<ListCursor>,
}

#[derive(Clone)]
pub struct FileRequest {
    pub view: ViewStamp,
    pub section: SectionId,
    pub cursor: Option<ListCursor>,
}

#[derive(Clone)]
pub struct ContentRequest {
    pub view: ViewStamp,
    pub version: FileVersion,
}

#[derive(Clone)]
pub struct SectionPage {
    pub sections: Vec<DiffSection>,
    pub next: Option<ListCursor>,
}

#[derive(Clone)]
pub struct FilePage {
    pub files: Vec<DiffFile>,
    pub next: Option<ListCursor>,
}

#[derive(Clone)]
pub enum GroupItem {
    Group(DiffGroup),
    Row(DiffRow),
}

#[derive(Clone)]
pub struct DiffGroup {
    pub id: GroupId,
    pub kind: GroupKind,
    pub heading: Option<String>,
    pub fold: InitialFold,
    pub items: Vec<GroupItem>,
}

#[derive(Clone)]
pub enum GroupKind {
    Hunk(DisplayHunk),
    Declaration(SubjectId),
    Structured(SubjectId),
    Excerpt(SubjectId),
}

#[derive(Clone)]
pub struct DiffRow {
    pub id: RowId,
    pub body: RowBody,
    pub navigation: Option<TargetId>,
    pub discussion: Option<SubjectId>,
}

#[derive(Clone)]
pub enum RowBody {
    Source(DisplayRow),
    Generated {
        text: String,
        style: GeneratedStyle,
        decoration: Vec<Decoration>,
        subject: Option<SubjectId>,
    },
    Notice(String),
}

#[derive(Clone)]
pub enum GeneratedStyle {
    Plain,
    Added,
    Removed,
    Context,
}
#[derive(Clone)]
pub struct SectionUpdate {
    pub section: DiffSection,
    pub removed: Vec<FileId>,
    pub upsert: Vec<PositionedFile>,
}

#[derive(Clone)]
pub struct PositionedFile {
    pub file: DiffFile,
    pub before: Option<FileId>,
}
#[derive(Clone)]
pub struct ViewInput {
    pub instance: DiffViewInstance,
    pub revision: DocumentRevision,
    pub sequence: InputSequence,
    pub command: ViewCommand,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NodeRef {
    pub id: FoldId,
    pub generation: u64,
}

#[derive(Clone)]
pub enum ViewCommand {
    SetOpen { node: NodeRef, open: bool },
    Demand { node: NodeRef, loaded_rows: usize },
    Retry(NodeRef),
    Reveal(TargetId),
    Options(DiffViewAction),
}

#[derive(Clone)]
pub struct ViewReceipt {
    pub sequence: InputSequence,
    pub revision: DocumentRevision,
    pub result: Result<(), DiffFailure>,
}
