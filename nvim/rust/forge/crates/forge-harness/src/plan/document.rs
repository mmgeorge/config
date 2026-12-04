use anyhow::{Context, Result};
use schemars::JsonSchema;
use serde::{Deserialize, Deserializer, Serialize};
use std::borrow::Cow;

use super::validation::{validate_plan_edit, validate_plan_submission};

/// Defines whether one planned entity enters, changes, or leaves the codebase.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ChangeAction {
    Add,
    Modify,
    Remove,
    Rename,
}

#[derive(JsonSchema)]
#[schemars(rename = "DependencyChangeAction", rename_all = "snake_case")]
pub enum DependencyChangeAction {
    Add,
    Modify,
    Remove,
}

impl ChangeAction {
    /// Map nested declaration renames onto modification behavior.
    pub fn base_action(self) -> Self {
        match self {
            Self::Rename => Self::Modify,
            action => action,
        }
    }
}

/// Defines whether one top-level program entity enters, changes, leaves, or changes its name.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum EntityChangeAction {
    Add,
    Modify,
    Remove,
    Rename,
}

impl EntityChangeAction {
    /// Map entity-specific lifecycle semantics onto the shared add/modify/remove graph behavior.
    pub fn base_action(self) -> ChangeAction {
        match self {
            Self::Add => ChangeAction::Add,
            Self::Modify | Self::Rename => ChangeAction::Modify,
            Self::Remove => ChangeAction::Remove,
        }
    }
}

/// Represents one concrete caller interaction and its observable result.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanUsage {
    pub command: String,
    pub expected_result: String,
}

/// Defines the semantic role of one named program entity.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum EntityKind {
    Class,
    AbstractClass,
    Struct,
    Enum,
    Trait,
    Interface,
    App,
    Config,
    #[serde(alias = "fn")]
    Function,
    Constant,
    Resource,
    Cache,
    Adapter,
}

/// Defines one member role inside a program entity.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum MemberKind {
    Field,
    Method,
    #[serde(alias = "fn")]
    Function,
    Constant,
    Property,
}

/// Accepts the optional redundant discriminator shared by field-like declarations.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum FieldKind {
    Field,
}

/// Defines the reviewer-visible visibility of one planned member.
#[derive(
    Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Ord, PartialOrd, Serialize,
)]
#[serde(rename_all = "snake_case")]
pub enum Visibility {
    Public,
    Protected,
    Internal,
    Private,
}

/// Represents one ordered function or method parameter.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct FunctionParameter {
    pub name: String,
    #[serde(rename = "type")]
    pub type_name: String,
}

/// Represents one changed field exposed by an enum variant.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct EnumVariantFieldChange {
    pub action: ChangeAction,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub renamed_from: Option<String>,
    pub name: String,
    #[serde(rename = "type")]
    pub type_name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub kind: Option<FieldKind>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub visibility: Option<Visibility>,
}

/// Represents one changed enum case and its optional variant fields.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct EnumVariantChange {
    pub action: ChangeAction,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub renamed_from: Option<String>,
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub fields: Vec<EnumVariantFieldChange>,
}

/// Represents one changed field or operation nested inside a program entity.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProgramEntityMemberChange {
    pub action: ChangeAction,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub renamed_from: Option<String>,
    pub kind: MemberKind,
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub visibility: Option<Visibility>,
    #[serde(rename = "type")]
    pub type_name: Option<String>,
    #[serde(default)]
    pub parameters: Vec<FunctionParameter>,
    pub return_type: Option<String>,
}

/// Defines whether one referenced flow participant names a type or an endpoint.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ReferencedEntityKind {
    Type,
    Endpoint,
}

/// Identifies one planned, workspace-owned, or external architectural boundary.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum EntityReference {
    PlannedEntity {
        entity: String,
    },
    WorkspaceEntity {
        entity_kind: ReferencedEntityKind,
        name: String,
        path: String,
        line: usize,
    },
    ExternalEntity {
        entity_kind: ReferencedEntityKind,
        name: String,
        dependency: Option<String>,
    },
}

/// Represents one named program entity and its planned implementation lifecycle.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProgramEntityChange {
    pub action: EntityChangeAction,
    pub kind: EntityKind,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub renamed_from: Option<String>,
    pub name: String,
    pub description: String,
    pub path: String,
    pub members: Vec<ProgramEntityMemberChange>,
    pub variants: Vec<EnumVariantChange>,
    pub extends: Option<EntityReference>,
    pub conforms_to: Vec<EntityReference>,
}

/// Represents one auditable package dependency and its manifest declaration.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanDependencyChange {
    #[schemars(with = "DependencyChangeAction")]
    pub action: ChangeAction,
    pub name: String,
    pub version: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(skip)]
    pub resolved_version: Option<String>,
    pub manifest: String,
    pub license: Option<String>,
    pub justification: String,
}

/// Defines the verification boundary exercised by one test subtask.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TestCategory {
    Unit,
    Integration,
}

/// Defines whether one invoked callable is a free function or a method.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanCallableKind {
    Function,
    Method,
}

/// Identifies one callable without embedding presentation punctuation in its name.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanCallable {
    pub kind: PlanCallableKind,
    pub name: String,
}

/// Defines one runtime relationship between two flow participants.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanFlowRelation {
    /// Creates one instance of the target type.
    Construct,
    /// Invokes a callable for its returned value or behavior.
    Call,
    /// Obtains data through a callable without assigning ownership semantics from prose.
    Read,
    /// Mutates or persists state through a callable.
    Write,
    /// Transfers one typed payload to the target.
    Send,
    /// Produces one typed payload at the target.
    Emit,
    /// Transfers one typed payload back to the target.
    Return,
}

/// Describes the success and failure types returned by one callable.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanFlowReturnType {
    pub value_type: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error_type: Option<String>,
}

/// Connects one flow participant to a concrete runtime receiver.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq)]
#[serde(try_from = "PlanFlowEdgeWire")]
#[schemars(with = "PlanFlowEdgeWire")]
pub struct PlanFlowEdge {
    pub operation: PlanFlowOperation,
    pub target: EntityReference,
    pub expansion: Vec<PlanFlowEdge>,
    pub branches: Vec<PlanFlowBranch>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PlanFlowOperation {
    Construct,
    Call(PlanFlowCall),
    Read(PlanFlowCall),
    Write(PlanFlowCall),
    Send(String),
    Emit(String),
    Return(String),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PlanFlowCall {
    pub callable: PlanCallable,
    pub payload_type: Option<String>,
    pub return_type: Option<PlanFlowReturnType>,
}

#[derive(Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
struct PlanFlowEdgeWire {
    pub relation: PlanFlowRelation,
    pub target: EntityReference,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub callable: Option<PlanCallable>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Transferred payload, or callable parameters excluding self (a tuple for multiple inputs).
    pub payload_type: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub return_type: Option<PlanFlowReturnType>,
    pub expansion: Vec<PlanFlowEdge>,
    pub branches: Vec<PlanFlowBranch>,
}

impl TryFrom<PlanFlowEdgeWire> for PlanFlowEdge {
    type Error = anyhow::Error;

    fn try_from(mut edge: PlanFlowEdgeWire) -> Result<Self> {
        let operation = match edge.relation {
            PlanFlowRelation::Call => PlanFlowOperation::Call(edge.take_call()?),
            PlanFlowRelation::Read => PlanFlowOperation::Read(edge.take_call()?),
            PlanFlowRelation::Write => PlanFlowOperation::Write(edge.take_call()?),
            PlanFlowRelation::Construct => {
                anyhow::ensure!(
                    edge.callable.is_none()
                        && edge.payload_type.is_none()
                        && edge.return_type.is_none(),
                    "construction does not accept callable or payload fields"
                );
                PlanFlowOperation::Construct
            }
            PlanFlowRelation::Send => PlanFlowOperation::Send(edge.take_payload()?),
            PlanFlowRelation::Emit => PlanFlowOperation::Emit(edge.take_payload()?),
            PlanFlowRelation::Return => PlanFlowOperation::Return(edge.take_payload()?),
        };
        Ok(Self {
            operation,
            target: edge.target,
            expansion: edge.expansion,
            branches: edge.branches,
        })
    }
}

impl PlanFlowEdgeWire {
    fn take_call(&mut self) -> Result<PlanFlowCall> {
        Ok(PlanFlowCall {
            callable: self
                .callable
                .take()
                .context("callable is required for callable relations")?,
            payload_type: self.payload_type.take(),
            return_type: self.return_type.take(),
        })
    }

    fn take_payload(&mut self) -> Result<String> {
        anyhow::ensure!(
            self.callable.is_none() && self.return_type.is_none(),
            "payload relations do not accept callable fields"
        );
        self.payload_type
            .take()
            .context("payload_type is required for payload relations")
    }
}

impl Serialize for PlanFlowEdge {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        use serde::ser::SerializeStruct;

        let callable = self.callable();
        let payload_type = self.payload_type();
        let return_type = self.return_type();
        let field_count = 4
            + usize::from(callable.is_some())
            + usize::from(payload_type.is_some())
            + usize::from(return_type.is_some());
        let mut edge = serializer.serialize_struct("PlanFlowEdgeWire", field_count)?;
        edge.serialize_field("relation", &self.relation())?;
        edge.serialize_field("target", &self.target)?;
        if let Some(callable) = callable {
            edge.serialize_field("callable", callable)?;
        }
        if let Some(payload_type) = payload_type {
            edge.serialize_field("payload_type", payload_type)?;
        }
        if let Some(return_type) = return_type {
            edge.serialize_field("return_type", return_type)?;
        }
        edge.serialize_field("expansion", &self.expansion)?;
        edge.serialize_field("branches", &self.branches)?;
        edge.end()
    }
}

impl PlanFlowEdge {
    pub fn relation(&self) -> PlanFlowRelation {
        match self.operation {
            PlanFlowOperation::Construct => PlanFlowRelation::Construct,
            PlanFlowOperation::Call(_) => PlanFlowRelation::Call,
            PlanFlowOperation::Read(_) => PlanFlowRelation::Read,
            PlanFlowOperation::Write(_) => PlanFlowRelation::Write,
            PlanFlowOperation::Send(_) => PlanFlowRelation::Send,
            PlanFlowOperation::Emit(_) => PlanFlowRelation::Emit,
            PlanFlowOperation::Return(_) => PlanFlowRelation::Return,
        }
    }

    pub fn callable(&self) -> Option<&PlanCallable> {
        match &self.operation {
            PlanFlowOperation::Call(call)
            | PlanFlowOperation::Read(call)
            | PlanFlowOperation::Write(call) => Some(&call.callable),
            _ => None,
        }
    }

    pub fn callable_mut(&mut self) -> Option<&mut PlanCallable> {
        match &mut self.operation {
            PlanFlowOperation::Call(call)
            | PlanFlowOperation::Read(call)
            | PlanFlowOperation::Write(call) => Some(&mut call.callable),
            _ => None,
        }
    }

    pub fn payload_type(&self) -> Option<&String> {
        match &self.operation {
            PlanFlowOperation::Call(call)
            | PlanFlowOperation::Read(call)
            | PlanFlowOperation::Write(call) => call.payload_type.as_ref(),
            PlanFlowOperation::Send(payload)
            | PlanFlowOperation::Emit(payload)
            | PlanFlowOperation::Return(payload) => Some(payload),
            _ => None,
        }
    }

    pub fn payload_type_mut(&mut self) -> Option<&mut String> {
        match &mut self.operation {
            PlanFlowOperation::Call(call)
            | PlanFlowOperation::Read(call)
            | PlanFlowOperation::Write(call) => call.payload_type.as_mut(),
            PlanFlowOperation::Send(payload)
            | PlanFlowOperation::Emit(payload)
            | PlanFlowOperation::Return(payload) => Some(payload),
            _ => None,
        }
    }

    pub fn return_type(&self) -> Option<&PlanFlowReturnType> {
        match &self.operation {
            PlanFlowOperation::Call(call)
            | PlanFlowOperation::Read(call)
            | PlanFlowOperation::Write(call) => call.return_type.as_ref(),
            _ => None,
        }
    }

    pub fn return_type_mut(&mut self) -> Option<&mut PlanFlowReturnType> {
        match &mut self.operation {
            PlanFlowOperation::Call(call)
            | PlanFlowOperation::Read(call)
            | PlanFlowOperation::Write(call) => call.return_type.as_mut(),
            _ => None,
        }
    }
}

/// Represents one conditional continuation from a runtime relationship.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanFlowBranch {
    pub condition: String,
    pub edges: Vec<PlanFlowEdge>,
}

/// Represents one independent runtime, data, request, or recovery flow.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanFlow {
    pub title: String,
    pub description: String,
    pub source: EntityReference,
    pub edges: Vec<PlanFlowEdge>,
}

/// Defines one local architectural move inside a source file.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SubtaskAction {
    Expose,
    Encapsulate,
    Move,
    Centralize,
    Distribute,
    Extract,
    Inline,
    Split,
    Merge,
    Compose,
    Embed,
    Create,
    Destroy,
    Register,
    Unregister,
    Attach,
    Detach,
    Start,
    Stop,
    Route,
    Resolve,
    Defer,
    Configure,
    Relax,
    Enable,
    Disable,
    Reuse,
    Generalize,
    Specialize,
}

impl SubtaskAction {
    /// Resolve the reviewer-visible imperative that prefixes a subtask description.
    pub(crate) const fn label(self) -> &'static str {
        match self {
            Self::Expose => "Expose",
            Self::Encapsulate => "Encapsulate",
            Self::Move => "Move",
            Self::Centralize => "Centralize",
            Self::Distribute => "Distribute",
            Self::Extract => "Extract",
            Self::Inline => "Inline",
            Self::Split => "Split",
            Self::Merge => "Merge",
            Self::Compose => "Compose",
            Self::Embed => "Embed",
            Self::Create => "Create",
            Self::Destroy => "Destroy",
            Self::Register => "Register",
            Self::Unregister => "Unregister",
            Self::Attach => "Attach",
            Self::Detach => "Detach",
            Self::Start => "Start",
            Self::Stop => "Stop",
            Self::Route => "Route",
            Self::Resolve => "Resolve",
            Self::Defer => "Defer",
            Self::Configure => "Configure",
            Self::Relax => "Relax",
            Self::Enable => "Enable",
            Self::Disable => "Disable",
            Self::Reuse => "Reuse",
            Self::Generalize => "Generalize",
            Self::Specialize => "Specialize",
        }
    }
}

/// Represents one local architectural move inside a source file.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanWorkSubtask {
    #[serde(rename = "operation")]
    pub action: SubtaskAction,
    pub description: String,
    pub entities: Vec<String>,
}

/// Defines the sole operation accepted by a test subtask.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TestSubtaskOperation {
    Test,
}

/// Represents one concrete test edit inside its owning source file.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanTestSubtask {
    #[serde(rename = "operation")]
    pub operation: TestSubtaskOperation,
    pub action: ChangeAction,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub renamed_from: Option<String>,
    pub name: String,
    pub category: TestCategory,
    pub behavior: String,
    #[serde(default)]
    pub covers_entities: Vec<String>,
}

/// Represents one implementation or test responsibility inside a source file.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(untagged)]
pub enum PlanSubtask {
    Test(PlanTestSubtask),
    Work(PlanWorkSubtask),
}

impl PlanSubtask {
    /// Resolve program entities owned by an implementation subtask.
    pub fn owned_entities(&self) -> &[String] {
        match self {
            Self::Test(_) => &[],
            Self::Work(subtask) => &subtask.entities,
        }
    }

    /// Resolve mutable program-entity ownership for an implementation subtask.
    pub fn owned_entities_mut(&mut self) -> Option<&mut Vec<String>> {
        match self {
            Self::Test(_) => None,
            Self::Work(subtask) => Some(&mut subtask.entities),
        }
    }

    /// Resolve optional production-entity traceability for a test subtask.
    pub fn covered_entities(&self) -> &[String] {
        match self {
            Self::Test(subtask) => &subtask.covers_entities,
            Self::Work(_) => &[],
        }
    }

    /// Resolve the nested test when this subtask authors verification code.
    pub fn test(&self) -> Option<&PlanTestSubtask> {
        match self {
            Self::Test(subtask) => Some(subtask),
            Self::Work(_) => None,
        }
    }
}

/// Defines how one task changes a concrete source-file boundary.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "action", rename_all = "snake_case")]
pub enum PlanFileChange {
    Add { path: String },
    Modify { path: String },
    Remove { path: String },
    Rename { from: String, to: String },
}

#[derive(Deserialize, JsonSchema)]
#[serde(tag = "action", rename_all = "snake_case", deny_unknown_fields)]
enum PlanFileWire {
    Add {
        path: String,
        subtasks: Vec<PlanSubtask>,
    },
    Modify {
        path: String,
        subtasks: Vec<PlanSubtask>,
    },
    Remove {
        path: String,
        subtasks: Vec<PlanSubtask>,
    },
    Rename {
        from: String,
        to: String,
        subtasks: Vec<PlanSubtask>,
    },
}

impl PlanFileChange {
    /// Resolve the file path that owns planned subtasks after this change.
    pub fn path(&self) -> &str {
        match self {
            Self::Add { path } | Self::Modify { path } | Self::Remove { path } => path,
            Self::Rename { to, .. } => to,
        }
    }

    /// Resolve the source path removed by a rename.
    pub fn source_path(&self) -> Option<&str> {
        match self {
            Self::Rename { from, .. } => Some(from),
            _ => None,
        }
    }

    /// Resolve the entity lifecycle constraint imposed by this file change.
    pub fn entity_action(&self) -> ChangeAction {
        match self {
            Self::Add { .. } => ChangeAction::Add,
            Self::Modify { .. } | Self::Rename { .. } => ChangeAction::Modify,
            Self::Remove { .. } => ChangeAction::Remove,
        }
    }
}

/// Represents one concrete source-file boundary owned by a task.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct PlanFile {
    #[serde(flatten)]
    pub change: PlanFileChange,
    pub subtasks: Vec<PlanSubtask>,
}

impl<'de> Deserialize<'de> for PlanFile {
    fn deserialize<D>(deserializer: D) -> std::result::Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        Ok(match PlanFileWire::deserialize(deserializer)? {
            PlanFileWire::Add { path, subtasks } => Self {
                change: PlanFileChange::Add { path },
                subtasks,
            },
            PlanFileWire::Modify { path, subtasks } => Self {
                change: PlanFileChange::Modify { path },
                subtasks,
            },
            PlanFileWire::Remove { path, subtasks } => Self {
                change: PlanFileChange::Remove { path },
                subtasks,
            },
            PlanFileWire::Rename { from, to, subtasks } => Self {
                change: PlanFileChange::Rename { from, to },
                subtasks,
            },
        })
    }
}

impl JsonSchema for PlanFile {
    fn schema_name() -> Cow<'static, str> {
        "PlanFile".into()
    }

    fn schema_id() -> Cow<'static, str> {
        concat!(module_path!(), "::PlanFile").into()
    }

    fn json_schema(generator: &mut schemars::SchemaGenerator) -> schemars::Schema {
        generator.subschema_for::<PlanFileWire>()
    }
}

/// Represents one architectural execution unit and its complete source subtree.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanTask {
    pub id: String,
    pub requires: Vec<String>,
    pub title: String,
    pub description: String,
    pub files: Vec<PlanFile>,
}

pub const PROVISIONAL_PLAN_TITLE: &str = "Planning in progress";
pub const PLAN_SCHEMA_VERSION: u32 = 24;

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Owns independent tasks behind an ordered execution barrier.
pub struct PlanStage {
    pub id: String,
    pub title: String,
    pub tasks: Vec<PlanTask>,
}

/// Owns the complete canonical plan consumed by review and execution.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanDocument {
    pub schema_version: u32,
    pub version: u64,
    pub plan_id: String,
    pub title: String,
    #[serde(default)]
    pub prompt: String,
    pub overview: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub design: Option<super::DeclarationDesign>,
    pub usage: Option<PlanUsage>,
    #[serde(default)]
    pub entity_changes: Vec<ProgramEntityChange>,
    #[serde(default)]
    pub dependencies: Vec<PlanDependencyChange>,
    #[serde(default)]
    pub flows: Vec<PlanFlow>,
    #[serde(default)]
    pub stages: Vec<PlanStage>,
    #[serde(default)]
    pub assumptions: Vec<String>,
}

/// Borrows one task and its owning stage from a single immutable plan revision.
pub(crate) struct PlanTaskEntry<'plan> {
    stage: &'plan PlanStage,
    task: &'plan PlanTask,
    path: String,
}

impl<'plan> PlanTaskEntry<'plan> {
    pub(crate) fn stage(&self) -> &'plan PlanStage {
        self.stage
    }

    pub(crate) fn task(&self) -> &'plan PlanTask {
        self.task
    }

    pub(crate) fn path(&self) -> &str {
        &self.path
    }
}

impl PlanDocument {
    /// Report whether a reviewed document plans the same work as the submitted revision.
    ///
    /// A check toggle rewrites how the selection is spelled, such as an explicit list in place
    /// of the default, and regenerates `docs/checks.md` and the authoring fingerprint that binds
    /// it, so the documents compare by their effective selection instead. The fingerprint is a
    /// digest of the authored text and baselines the comparison already reads, and text compares
    /// with LF line endings, because a provider on Windows writes CRLF files that Harness's own
    /// rewrite of the planning directory turns into LF.
    pub(crate) fn plans_same_work(&self, reviewed: &Self) -> Result<bool> {
        let comparable = |document: &Self| -> Result<serde_json::Value> {
            let mut value = serde_json::to_value(document)?;
            value["version"] = serde_json::Value::Null;
            let Some(design) = value
                .get_mut("design")
                .and_then(serde_json::Value::as_object_mut)
            else {
                return Ok(value);
            };
            let selection = design
                .get("check_preview")
                .and_then(serde_json::Value::as_array)
                .map(|checks| {
                    checks
                        .iter()
                        .map(|check| {
                            serde_json::json!([check["id"], check["scope"], check["selected"]])
                        })
                        .collect::<Vec<_>>()
                })
                .unwrap_or_default();
            for field in [
                "check_preview",
                "check_preview_source",
                "authoring_fingerprint",
            ] {
                design.remove(field);
            }
            design.insert("check_selection".into(), selection.into());
            if let Some(text) = design
                .get_mut("artifact_text")
                .and_then(serde_json::Value::as_object_mut)
            {
                text.remove(super::PlanArtifact::Checks.path());
            }
            for field in ["artifact_text", "proposed_source"] {
                if let Some(text) = design
                    .get_mut(field)
                    .and_then(serde_json::Value::as_object_mut)
                {
                    for value in text.values_mut() {
                        if let Some(authored) = value.as_str() {
                            *value = super::design_artifact::lf_line_endings(authored).into();
                        }
                    }
                }
            }
            if let Some(plan) = design
                .get_mut("document")
                .and_then(serde_json::Value::as_object_mut)
            {
                plan.remove("checks");
                plan.remove("disabled_checks");
            }
            Ok(value)
        };
        Ok(self == reviewed || comparable(self)? == comparable(reviewed)?)
    }

    /// Apply one optimistic declaration patch without exposing the immutable baseline to edits.
    pub fn patch_design(
        &self,
        workspace: &std::path::Path,
        request: super::DesignPatchRequest,
    ) -> Result<Self> {
        anyhow::ensure!(
            request.plan_id == self.plan_id,
            "design plan id does not match the active plan"
        );
        anyhow::ensure!(
            request.expected_version == self.version,
            "design version conflict: expected_version must be {}",
            self.version
        );
        let mut candidate = self.clone();
        let (design, title) = self
            .design
            .as_ref()
            .context("obsolete plan format. Create a new declaration design.")?
            .patch(
                workspace,
                &request.source_digests,
                &request.patch,
                &self.title,
            )?;
        candidate.design = Some(design);
        candidate.title = title;
        if candidate.design == self.design && candidate.title == self.title {
            return Ok(self.clone());
        }
        candidate.version = self
            .version
            .checked_add(1)
            .context("design version overflow")?;
        candidate.validate()?;
        Ok(candidate)
    }
    /// Visit executable tasks in stage order.
    pub fn tasks(&self) -> impl Iterator<Item = &PlanTask> {
        self.stages.iter().flat_map(|stage| &stage.tasks)
    }

    /// Visit tasks with their owning stage and canonical address in this revision.
    pub(crate) fn task_entries(&self) -> impl Iterator<Item = PlanTaskEntry<'_>> {
        self.stages
            .iter()
            .enumerate()
            .flat_map(|(stage_index, stage)| {
                stage
                    .tasks
                    .iter()
                    .enumerate()
                    .map(move |(task_index, task)| PlanTaskEntry {
                        stage,
                        task,
                        path: format!("/stages/{stage_index}/tasks/{task_index}"),
                    })
            })
    }

    /// Resolve a stable task identity into its current address and value.
    pub fn task_by_id(&self, id: &str) -> Option<(String, &PlanTask)> {
        self.task_entries()
            .find(|entry| entry.task.id == id)
            .map(|entry| (entry.path, entry.task))
    }

    /// Resolve a canonical task pointer without accepting descendant paths.
    pub fn task_at(&self, pointer: &str) -> Option<&PlanTask> {
        let parts = pointer.split('/').collect::<Vec<_>>();
        if parts.len() != 5 || !parts[0].is_empty() || parts[1] != "stages" || parts[3] != "tasks" {
            return None;
        }
        let stage: usize = parts[2].parse().ok()?;
        let task: usize = parts[4].parse().ok()?;
        if pointer != format!("/stages/{stage}/tasks/{task}") {
            return None;
        }
        self.stages.get(stage)?.tasks.get(task)
    }

    /// Produce a positional reviewer label independent of stable identity.
    pub fn task_label(&self, id: &str) -> Option<String> {
        self.task_by_id(id)
            .and_then(|(path, _)| Self::label_for_path(&path))
    }

    /// Format a revision-scoped task address for execution history.
    pub fn label_for_path(path: &str) -> Option<String> {
        let parts = path.split('/').collect::<Vec<_>>();
        if parts.len() == 5 && parts[0].is_empty() && parts[1] == "stages" && parts[3] == "tasks" {
            let stage_index: usize = parts[2].parse().ok()?;
            let task_index: usize = parts[4].parse().ok()?;
            let mut number = task_index.checked_add(1)?;
            let mut suffix = Vec::new();
            while number > 0 {
                number -= 1;
                suffix.push((b'a' + (number % 26) as u8) as char);
                number /= 26;
            }
            return Some(format!(
                "{}{}",
                stage_index.checked_add(1)?,
                suffix.into_iter().rev().collect::<String>()
            ));
        }
        None
    }
    /// Validate references and structural invariants after every semantic edit.
    pub fn validate(&self) -> Result<()> {
        if let Some(design) = &self.design {
            anyhow::ensure!(
                self.schema_version == PLAN_SCHEMA_VERSION,
                "obsolete plan format. Create a new declaration design."
            );
            anyhow::ensure!(
                self.version > 0 && !self.plan_id.is_empty() && !self.title.trim().is_empty(),
                "design identity, title, and version are required"
            );
            return design.validate();
        }
        validate_plan_edit(self)
    }

    /// Validate that one working document can enter mandatory review.
    pub fn validate_for_submission(&self) -> Result<()> {
        if let Some(design) = &self.design {
            self.validate()?;
            design.parsed()?;
            let overview =
                super::design_artifact_text(super::PlanArtifact::Overview, &self.title, design)?;
            anyhow::ensure!(
                !overview.trim().is_empty(),
                "plan:overview.md must contain non-whitespace text"
            );
            return Ok(());
        }
        validate_plan_submission(self)
    }

    /// Serialize the semantic planning surface without Harness-derived state.
    pub fn model_json(&self) -> Result<String> {
        Ok(super::codec::to_string_pretty(&self.model_value()?)?)
    }

    /// Include effective reviewer choices alongside the submitted artifacts.
    pub(crate) fn execution_json(&self) -> Result<String> {
        let mut value = self.model_value()?;
        if let Some(design) = &self.design {
            value["accepted_checks"] = serde_json::json!({
                "enabled": design.document.checks,
                "disabled": design.document.disabled_checks,
                "invocations": design.document.check_invocations,
                "test_scopes": design.document.test_scopes,
                "planned_cases": design.document.tests,
                "manual_actions": design.document.manual_checks,
            });
        }
        Ok(super::codec::to_string_pretty(&value)?)
    }

    fn model_value(&self) -> Result<serde_json::Value> {
        self.model_value_with(true)
    }

    /// Present the plan as the artifact text the agent edits, so a prompt never shows a parsed
    /// document older than the agent's latest edit.
    fn model_value_with(&self, include_verification: bool) -> Result<serde_json::Value> {
        if let Some(design) = &self.design {
            let mut value = serde_json::json!({"plan_id":self.plan_id,"version":self.version,"title":self.title,"request":self.prompt,"declaration_files":design.file_inventory()});
            value["artifacts"] = serde_json::to_value(super::design_artifact::model_artifacts(
                &self.title,
                design,
                include_verification,
            )?)?;
            return Ok(value);
        }
        let mut value = super::codec::to_value(self)?;
        if let Some(object) = value.as_object_mut() {
            object.remove("prompt");
        }
        hide_derived_state(&mut value);
        Ok(value)
    }
}

fn hide_derived_state(value: &mut serde_json::Value) {
    match value {
        serde_json::Value::Array(item_list) => {
            for item in item_list {
                hide_derived_state(item);
            }
        }
        serde_json::Value::Object(object) => {
            object.remove("resolved_version");
            for child in object.values_mut() {
                hide_derived_state(child);
            }
        }
        _ => {}
    }
}

#[cfg(test)]
mod flow_edge_tests {
    use super::*;

    #[test]
    fn flow_edge_codec_preserves_nested_wire_fields_and_validates_relations() -> Result<()> {
        let wire = concat!(
            r#"{"relation":"call","target":{"kind":"planned_entity","entity":"Service"},"#,
            r#""callable":{"kind":"method","name":"start"},"payload_type":"Request","#,
            r#""return_type":{"value_type":"Response","error_type":"Failure"},"#,
            r#""expansion":[{"relation":"send","target":{"kind":"planned_entity","entity":"Worker"},"#,
            r#""payload_type":"Job","expansion":[],"branches":[]}],"#,
            r#""branches":[{"condition":"ready","edges":[{"relation":"construct","#,
            r#""target":{"kind":"planned_entity","entity":"Response"},"expansion":[],"branches":[]}]}]}"#,
        );
        let edge: PlanFlowEdge = serde_json::from_str(wire)?;
        assert_eq!(serde_json::to_string(&edge)?, wire);

        let invalid = wire.replace(r#""relation":"send""#, r#""relation":"construct""#);
        let error = serde_json::from_str::<PlanFlowEdge>(&invalid).unwrap_err();
        assert!(
            error
                .to_string()
                .contains("construction does not accept callable or payload fields")
        );
        Ok(())
    }
}

#[cfg(test)]
pub(crate) fn test_fixture(plan_id: &str, overview: &str) -> PlanDocument {
    PlanDocument {
        schema_version: PLAN_SCHEMA_VERSION,
        version: 1,
        plan_id: plan_id.into(),
        title: "Structured plan".into(),
        prompt: "Create a structured plan.".into(),
        overview: overview.into(),
        design: None,
        usage: None,
        entity_changes: vec![ProgramEntityChange {
            action: EntityChangeAction::Add,
            kind: EntityKind::Struct,
            renamed_from: None,
            name: "PlanDocument".into(),
            description: "Own canonical planning data.".into(),
            path: "src/plan.rs".into(),
            members: Vec::new(),
            variants: Vec::new(),
            extends: None,
            conforms_to: Vec::new(),
        }],
        dependencies: Vec::new(),
        flows: vec![PlanFlow {
            title: "Execution".into(),
            description: "Start from the accepted plan and produce executable work. Keep planning ownership distinct from execution state.".into(),
            source: EntityReference::PlannedEntity {
                entity: "PlanDocument".into(),
            },
            edges: vec![crate::plan::PlanFlowEdge {
operation: crate::plan::PlanFlowOperation::Return("ExecutablePlan".into()),
target: EntityReference::ExternalEntity {
                    entity_kind: ReferencedEntityKind::Endpoint,
                    name: "execution scheduler".into(),
                    dependency: None,
                },
expansion: Vec::new(),
branches: Vec::new()
}],
        }],
        stages: vec![PlanStage { id: "foundation".into(), title: "Establish plan state".into(), tasks: vec![PlanTask {
            id: "plan-state".into(), requires: Vec::new(),
            title: "Create plan state".into(),
            description: "Give planning one owner.".into(),
            files: vec![PlanFile {
                change: PlanFileChange::Add {
                    path: "src/plan.rs".into(),
                },
                subtasks: vec![PlanSubtask::Work(PlanWorkSubtask {
                    action: SubtaskAction::Create,
                    description: "Keep state durable.".into(),
                    entities: vec!["PlanDocument".into()],
                })],
            }],
        }] }],
        assumptions: Vec::new(),
    }
}
