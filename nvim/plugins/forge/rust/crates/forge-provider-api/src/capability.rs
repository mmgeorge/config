use crate::{ProviderDescriptor, ProviderId};
use serde::{Deserialize, Serialize};

/// Distinguishes supported behavior from provider limitations.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum Support {
    /// The operation preserves its full Harness contract.
    Supported,
    /// The operation works with the reported restriction.
    Limited {
        /// Actionable typed restrictions; producers include at least one restriction for Limited support.
        restrictions: Vec<CapabilityRestriction>,
    },
    /// The adapter rejects the operation before dispatch.
    Unsupported,
}

impl Support {
    pub(crate) fn requires_startup(&self) -> bool {
        matches!(self, Self::Limited { restrictions }
            if restrictions.contains(&CapabilityRestriction::StartupOnly))
    }
}

/// Encode actionable limits independently of user-facing explanatory text.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityRestriction {
    /// Enforce filesystem scopes only for operations which use normalized permission callbacks.
    PermissionCallbacksOnly,
    /// Only tool calls with a provider-supplied child identity can be restricted.
    AttributedCallsOnly,
    /// The selected read scope is not enforced as operating-system read confinement.
    UnconfinedReads,
    /// Native edit tools may omit structured diff output; host checkpoint review remains available.
    UnstructuredDiffs,
    /// Provider enterprise terminal policy can execute without normalized approval callbacks.
    EnterpriseTerminalPolicy,
    /// Inherited project-native skills remain available despite the explicit portable selection.
    InheritedSkills,
    /// Require the exact source checkpoint for history mutation.
    CheckpointRequired,
    /// Require settled foreground execution before applying configuration or history mutation.
    SettledOnly,
    /// Select the value when launching a process. A live binding cannot replace it.
    StartupOnly,
    /// Only file-backed custom roles are visible, without proof of enablement.
    CustomRoleFiles,
    /// Only the fields reported by the native catalog are available.
    RoleMetadata,
    /// Changes after compaction require a newer checkpoint.
    AfterCompaction,
}

/// Identify a provider-implemented capability independently of provider names or native
/// protocol methods. Harness-owned workflows are host capabilities, not provider capabilities.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityId {
    /// Tracked model input admission.
    Prompt,
    /// Exact invocation cancellation and settlement.
    Cancel,
    /// Durable history resume through a fresh binding.
    Resume,
    /// Native foreground collection, automatic on completion and part of cancel/close.
    Cleanup,
    /// Invocation-scoped host control tools.
    Tools,
    /// Separate native history through a recorded checkpoint.
    NativeFork,
    /// Copy the latest native history while the source may be executing.
    LiveFork,
    /// Multiple isolated thread bindings use one native instance.
    ProviderMultiplexing,
    /// Retain a copied history as a configured binding with its own reader.
    LiveForkAdoption,
    /// Explicit correlated native history compaction.
    NativeCompact,
    /// Exact active-invocation input delivery.
    NativeSteer,
    /// Checked cancelled-input history retraction.
    NativeTurnRollback,
    /// Settled thread history rewind to a recorded turn checkpoint.
    #[serde(rename = "native_conversation_rewind")]
    NativeThreadRewind,
    /// Native compaction lifecycle observations.
    CompactionLifecycle,
    /// Compaction observations outside active input execution.
    BackgroundCompaction,
    /// Provider-exposed compaction summary evidence.
    CompactionSummary,
    /// Provider-exposed compaction usage evidence.
    CompactionMetrics,
    /// Opaque normalized model selection.
    ModelSelection,
    /// Normalized reasoning effort selection.
    EffortSelection,
    /// Fast service policy selection.
    FastMode,
    /// Ultrafast service policy selection.
    UltrafastMode,
    /// Native skill definition discovery and enforceable selection.
    SkillCatalog,
    /// Configured and observed MCP discovery.
    McpCatalog,
    /// Normalized permission callbacks for native tool requests.
    PermissionCallbacks,
    /// Enforceable operating-system isolation policy.
    OsSandbox,
    /// Select a platform-specific sandbox backend.
    IsolationMode,
    /// Binding-owned shell inventory.
    BackgroundTerminals,
    /// Structured provider file-change observations.
    FileDiff,
    /// Independent binding-owned shell termination.
    BackgroundTermination,
    /// Text generation in a separate thread that never appends to main history.
    IsolatedGeneration,
    /// Enforcement of host-owned delegation authority.
    NativeAgentSuppression,
    /// Skill enablement applied through complete session configuration.
    SkillMutation,
    /// Override enablement for a provider-discovered MCP server.
    McpMutation,
    /// Replace Forge-managed MCP launches or restore provider defaults.
    McpDefinition,
    /// Read-only observed MCP readiness.
    McpRuntimeStatus,
    /// Read-only observed MCP tools.
    McpToolCatalog,
    /// Normalized filesystem authority and its typed restrictions.
    FilesystemAccess,
    /// List provider-reported instruction sources.
    InstructionCatalog,
    /// Exclude or restore a native instruction source.
    InstructionSelection,
    /// Discover the provider's agent definitions.
    AgentCatalog,
    /// Permit the provider to dispatch a child.
    NativeSpawn,
    /// Control automatic and explicit selection of a named role.
    AgentEnablement,
    /// Override a role's default model.
    AgentModel,
    /// Override a role's default reasoning effort.
    AgentEffort,
    /// Override the service tier independently of the parent.
    AgentServiceTier,
    /// Expose registered Forge tools to native children.
    ChildToolInheritance,
    /// Remove one registered tool from every child catalog.
    ChildToolExclusion,
    /// Prevent children from executing Forge operations reserved for Main.
    MainToolIsolation,
    /// Authenticate the native caller of a registered tool.
    ChildCallerIdentity,
    /// Route native child approval requests to the owner.
    ChildApproval,
    /// Collect a single child without interrupting the parent.
    ChildInterrupt,
    /// Observe native child activity as it happens.
    ChildActivity,
    /// Read retained child events after execution.
    ChildReplay,
    /// Associate a native edit with its originating child.
    ChildEditAttribution,
    /// Apply the execution preference to model-initiated shell commands.
    ShellTimeout,
    /// Apply the execution preference to inherited MCP tool calls.
    McpTimeout,
}

/// Identify the state used to answer an explicit capability query.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilitySource {
    /// Static registration before a thread has opened.
    #[default]
    Registration,
    /// State retained for the addressed binding.
    Binding,
}

/// Explain why an adapter declines a feature, independently of its implementation.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum UnavailableReason {
    /// The adapter has no operation with the required semantics.
    Unsupported,
    /// Forge has explicitly disabled the path.
    Disabled,
}

/// Describe how the integration delivers an available operation.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityMethod {
    /// Use an operation on the native transport.
    #[default]
    Native,
    /// Inspect native definition files directly.
    FileScan,
    /// Apply settings through a private copy of the native configuration.
    TemporaryConfiguration,
    /// Resolve ownership from multiple native events.
    EventCorrelation,
    /// Recover events from a retained transcript.
    TranscriptReplay,
    /// Implement a host-owned operation independently of the provider.
    Forge,
}

/// Order application boundaries from live updates through rejection. The strongest
/// requirement governs a batch of settings applied together.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityApplication {
    /// Apply during a running turn.
    Immediate,
    /// Use the new value on the next turn without interrupting the current one.
    NextTurn,
    /// Configure the idle binding in place.
    Idle,
    /// Reopen the native session while retaining the provider process.
    ReopenSession,
    /// Replace the native provider process.
    RestartProcess,
    /// Restart the host before the change can take effect.
    RestartHost,
    /// Reject the change because the capability is absent or unavailable.
    Unsupported,
}

/// Report one provider capability's support and when a change to it takes effect.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct Capability {
    /// Identifies the operation across providers and refreshes.
    pub id: CapabilityId,
    /// Reports support independently of discovery availability.
    pub support: Support,
    /// Describes the configuration application boundary.
    pub application: CapabilityApplication,
    /// Identify the active adapter path when the operation is available.
    #[serde(default)]
    pub method: CapabilityMethod,
    /// Explain a declined operation when the reason is more specific than unsupported.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unavailable: Option<UnavailableReason>,
    /// Describe an adapter-specific limitation without exposing provider configuration.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub explanation: Option<String>,
    /// Alternative steps or the indirect method Forge uses for this operation.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub workaround: Option<String>,
}

impl Capability {
    /// Describe the workaround separately from the operation's limits.
    #[must_use]
    pub fn with_workaround(mut self, workaround: &str) -> Self {
        self.workaround = Some(workaround.to_owned());
        self
    }

    /// Describe an operation that Forge enforces at dispatch.
    pub fn forge(id: CapabilityId, explanation: &str) -> Self {
        Self {
            id,
            support: Support::Supported,
            application: CapabilityApplication::Immediate,
            method: CapabilityMethod::Forge,
            unavailable: None,
            explanation: Some(explanation.to_owned()),
            workaround: None,
        }
    }

    /// Describe a supported native operation.
    pub fn native(id: CapabilityId, application: CapabilityApplication) -> Self {
        Self {
            id,
            support: Support::Supported,
            application,
            method: CapabilityMethod::Native,
            unavailable: None,
            explanation: None,
            workaround: None,
        }
    }

    /// Describe a restricted operation and the method that supplies it.
    pub fn limited(
        id: CapabilityId,
        method: CapabilityMethod,
        restriction: CapabilityRestriction,
        explanation: &str,
    ) -> Self {
        Self {
            id,
            support: Support::Limited {
                restrictions: vec![restriction],
            },
            application: CapabilityApplication::Immediate,
            method,
            unavailable: None,
            explanation: Some(explanation.to_owned()),
            workaround: None,
        }
    }

    /// Explain an operation that the adapter cannot currently perform.
    pub fn unavailable(id: CapabilityId, reason: UnavailableReason, explanation: &str) -> Self {
        Self {
            explanation: Some(explanation.to_owned()),
            ..Self::declined(id, reason)
        }
    }

    fn declined(id: CapabilityId, reason: UnavailableReason) -> Self {
        Self {
            id,
            support: Support::Unsupported,
            application: CapabilityApplication::Immediate,
            method: CapabilityMethod::Native,
            unavailable: Some(reason),
            explanation: None,
            workaround: None,
        }
    }
}

/// Own one coherent baseline or negotiated support snapshot for admission.
/// Registration supplies baseline support; open/configure return effective binding snapshots
/// and ordered capability observations publish later changes. Loading/failure state belongs
/// to host discovery, not placeholder availability fields in this manifest. The host composes
/// menus and Harness-owned workflow availability from these facts.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct CapabilityManifest {
    /// Identify a registration or a binding in an explicit snapshot read.
    #[serde(default)]
    pub source: CapabilitySource,
    /// Name the adapter transport without launch arguments or credentials.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub transport: Option<String>,
    /// Identifies the selected provider.
    pub provider: ProviderId,
    /// Capability schema version, independent of event sequencing and negotiated support changes.
    pub revision: u64,
    /// Binding-local support revision, advanced by the adapter when negotiated support changes.
    pub effective_revision: u64,
    /// Retains the negotiated agent version when the transport exposes it.
    pub provider_version: Option<String>,
    /// Reports unavailable default resources without exposing credential values.
    pub notice: Vec<String>,
    /// Contains supported and unsupported operations.
    pub capability: Vec<Capability>,
}

impl CapabilityManifest {
    /// Create a baseline inventory from the supplied descriptor with effective revision zero.
    /// Adapters refine binding-specific support and its revision before publishing effective snapshots;
    /// registry metadata alone does not prove that a runtime negotiated optional support.
    pub fn from_descriptor(descriptor: ProviderDescriptor) -> Self {
        use CapabilityApplication::{Idle, Immediate};
        let flags = &descriptor.capability;
        let integration = &flags.integration;
        let mut capability: Vec<Capability> = [
            (CapabilityId::Prompt, true, Immediate),
            (CapabilityId::Cancel, true, Immediate),
            (CapabilityId::Resume, true, Immediate),
            (CapabilityId::Cleanup, true, Immediate),
            (CapabilityId::Tools, true, Immediate),
            (CapabilityId::NativeFork, flags.native_fork, Immediate),
            (CapabilityId::LiveFork, flags.live_fork, Immediate),
            (CapabilityId::NativeCompact, flags.native_compact, Immediate),
            (CapabilityId::NativeSteer, flags.native_steer, Immediate),
            (
                CapabilityId::NativeTurnRollback,
                flags.native_turn_rollback,
                Immediate,
            ),
            (
                CapabilityId::NativeThreadRewind,
                flags.native_thread_rewind,
                Immediate,
            ),
            (
                CapabilityId::CompactionLifecycle,
                flags.compaction.lifecycle,
                Immediate,
            ),
            (
                CapabilityId::BackgroundCompaction,
                flags.compaction.background,
                Immediate,
            ),
            (
                CapabilityId::CompactionSummary,
                flags.compaction.summary,
                Immediate,
            ),
            (
                CapabilityId::CompactionMetrics,
                flags.compaction.metrics,
                Immediate,
            ),
            (CapabilityId::ModelSelection, flags.model_selection, Idle),
            (
                CapabilityId::EffortSelection,
                flags.effort_selection,
                Idle,
            ),
            (CapabilityId::FastMode, flags.fast_mode, Idle),
            (CapabilityId::UltrafastMode, flags.ultrafast_mode, Idle),
            (CapabilityId::SkillCatalog, flags.catalog.skill, Immediate),
            (CapabilityId::McpCatalog, flags.catalog.mcp, Immediate),
            (
                CapabilityId::PermissionCallbacks,
                flags.permission_control,
                Immediate,
            ),
            (CapabilityId::OsSandbox, flags.os_sandbox, Idle),
            (CapabilityId::IsolationMode, !integration.isolation_modes.is_empty(), Idle),
            (
                CapabilityId::BackgroundTerminals,
                flags.background_terminals,
                Immediate,
            ),
            (CapabilityId::FileDiff, true, Immediate),
            (
                CapabilityId::BackgroundTermination,
                integration.terminal_termination,
                Immediate,
            ),
            (
                CapabilityId::IsolatedGeneration,
                integration.isolated_generation,
                Immediate,
            ),
            (
                CapabilityId::NativeAgentSuppression,
                integration.native_agent_suppression,
                Idle,
            ),
            (CapabilityId::SkillMutation, flags.catalog.skill, Idle),
            (CapabilityId::McpMutation, flags.catalog.mcp, Idle),
            (CapabilityId::McpDefinition, flags.catalog.mcp, Idle),
            (
                CapabilityId::McpRuntimeStatus,
                flags.catalog.mcp && integration.mcp_runtime_status,
                Immediate,
            ),
            (
                CapabilityId::McpToolCatalog,
                flags.catalog.mcp && integration.mcp_tool_catalog,
                Immediate,
            ),
        ]
        .into_iter()
        .map(|(id, supported, application)| Capability {
            id,
            method: CapabilityMethod::Native,
            unavailable: None,
            explanation: None,
            workaround: None,
            support: if supported {
                Support::Supported
            } else {
                Support::Unsupported
            },
            application,
        })
        .collect();
        capability.push(Capability {
            id: CapabilityId::FilesystemAccess,
            method: CapabilityMethod::Forge,
            unavailable: None,
            explanation: None,
            workaround: None,
            support: Support::Limited {
                restrictions: vec![CapabilityRestriction::PermissionCallbacksOnly],
            },
            application: Idle,
        });
        if flags.native_thread_rewind
            && (flags.thread_rewind_requires_checkpoint
                || flags.thread_rewind_stops_at_compaction)
            && let Some(rewind) = capability
                .iter_mut()
                .find(|entry| entry.id == CapabilityId::NativeThreadRewind)
        {
            let mut restrictions = Vec::new();
            if flags.thread_rewind_requires_checkpoint {
                restrictions.push(CapabilityRestriction::CheckpointRequired);
            }
            if flags.thread_rewind_stops_at_compaction {
                restrictions.push(CapabilityRestriction::AfterCompaction);
            }
            rewind.support = Support::Limited { restrictions };
        }
        for limitation in &integration.limitations {
            if let Some(entry) = capability
                .iter_mut()
                .find(|entry| entry.id == limitation.id)
                && !matches!(entry.support, Support::Unsupported)
            {
                entry.support = limitation.support.clone();
            }
        }
        for &(id, application) in &integration.applications {
            if let Some(entry) = capability.iter_mut().find(|entry| entry.id == id) {
                entry.application = application;
            }
        }
        Self {
            provider: descriptor.kind,
            source: CapabilitySource::Registration,
            transport: None,
            revision: 8,
            effective_revision: 0,
            capability,
            provider_version: None,
            notice: Vec::new(),
        }
    }

    /// Get the reported support for one capability.
    pub fn support(&self, id: CapabilityId) -> Option<&Support> {
        self.capability
            .iter()
            .find(|capability| capability.id == id)
            .map(|capability| &capability.support)
    }

    /// Get how a change to one capability takes effect on this binding.
    ///
    /// Returns `None` when the capability is absent or unsupported, because an unsupported
    /// change is rejected before any application phase.
    pub fn application(&self, id: CapabilityId) -> Option<CapabilityApplication> {
        self.capability
            .iter()
            .find(|capability| capability.id == id)
            .filter(|capability| !matches!(capability.support, Support::Unsupported))
            .map(|capability| capability.application)
    }

    /// Plan one atomic configuration change against this binding's negotiated support.
    pub fn plan_configuration(&self, changed: &[CapabilityId]) -> CapabilityApplication {
        changed
            .iter()
            .map(|&id| {
                self.application(id)
                    .unwrap_or(CapabilityApplication::Unsupported)
            })
            .max()
            .unwrap_or(CapabilityApplication::Immediate)
    }

    /// Check whether only a newly launched provider can apply this setting.
    pub fn requires_startup(&self, id: CapabilityId) -> bool {
        self.support(id).is_some_and(Support::requires_startup)
    }

    /// Report whether one capability is available, fully or with typed restrictions.
    pub fn supports(&self, id: CapabilityId) -> bool {
        matches!(
            self.support(id),
            Some(Support::Supported | Support::Limited { .. })
        )
    }

    /// Replace the reported support for one capability.
    pub fn set_support(&mut self, id: CapabilityId, support: Support) {
        if let Some(capability) = self
            .capability
            .iter_mut()
            .find(|capability| capability.id == id)
        {
            if !matches!(support, Support::Unsupported) {
                capability.unavailable = None;
            }
            capability.support = support;
        }
    }

    /// Align a report with the capabilities consumed by the same binding's admission path.
    ///
    /// The caller fences the binding before this merge. Never expose an event ahead of its
    /// owner or let an older query replace a newer consumed decision.
    pub fn apply_observation(&mut self, report: &Self) -> Result<(), crate::ProviderError> {
        if self.source != CapabilitySource::Binding
            || self.provider != report.provider
            || self.revision != report.revision
            || self.effective_revision > report.effective_revision
        {
            return Err(crate::ProviderOperationError::new(
                crate::ProviderOperation::Inspect,
                crate::ProviderErrorKind::OperationConflict,
            )
            .into());
        }
        self.effective_revision = report.effective_revision;
        self.provider_version.clone_from(&report.provider_version);
        self.notice.clone_from(&report.notice);
        for entry in &report.capability {
            if let Some(previous) = self.capability.iter_mut().find(|item| item.id == entry.id) {
                previous.clone_from(entry);
            } else {
                self.capability.push(entry.clone());
            }
        }
        Ok(())
    }

    /// Attach adapter evidence to the existing negotiated snapshot for a read-only query.
    ///
    /// An adapter must explicitly opt in to every additional operation. Preserve effective
    /// decisions on the ordered stream when an adapter already negotiates one of them.
    pub fn report(
        mut self,
        binding: Option<&crate::BindingId>,
        transport: &str,
        declarations: impl IntoIterator<Item = Capability>,
    ) -> Self {
        use CapabilityId::*;
        self.source = if binding.is_some() {
            CapabilitySource::Binding
        } else {
            CapabilitySource::Registration
        };
        self.transport = Some(transport.to_owned());
        let operations = [
            ProviderMultiplexing,
            LiveForkAdoption,
            InstructionCatalog,
            InstructionSelection,
            AgentCatalog,
            NativeSpawn,
            AgentEnablement,
            AgentModel,
            AgentEffort,
            AgentServiceTier,
            ChildToolInheritance,
            ChildToolExclusion,
            MainToolIsolation,
            ChildCallerIdentity,
            ChildApproval,
            ChildInterrupt,
            ChildActivity,
            ChildReplay,
            ChildEditAttribution,
            ShellTimeout,
            McpTimeout,
        ];
        let mut declared = declarations
            .into_iter()
            .map(|entry| (entry.id, entry))
            .collect::<std::collections::HashMap<_, _>>();
        for id in operations {
            if self.support(id).is_none() {
                self.capability.push(declared.remove(&id).unwrap_or_else(|| {
                    Capability::declined(id, UnavailableReason::Unsupported)
                }));
            }
        }
        self
    }
}

/// Rejects an optional operation without reporting empty discovery as success.
#[derive(Clone, Debug)]
pub struct UnsupportedCapabilityError(pub ProviderFeature);

/// Identify an unsupported normalized feature without interpreting arbitrary strings.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProviderFeature {
    /// Complete normalized resource selection.
    ResourceSelection,
    /// Separate durable native history fork.
    NativeFork,
    /// Copy the latest native history while the source may be executing.
    LiveFork,
    /// Forking from an immutable provider checkpoint.
    CheckpointFork,
    /// Read the binding's current todo list.
    Todos,
    /// Binding-owned terminal inventory.
    BackgroundTerminals,
    /// Independent terminal termination.
    BackgroundTermination,
    /// Text generation in a fresh temporary thread.
    TextGeneration,
    /// Opaque normalized model selection.
    ModelSelection,
    /// Explicit provider-default model selection.
    ModelDefaultReset,
    /// Normalized reasoning effort selection.
    EffortSelection,
    /// Explicit provider-default reasoning selection.
    ReasoningDefaultReset,
    /// Native operating-system sandbox enforcement.
    OsSandbox,
    /// An explicitly selected native isolation mode.
    IsolationMode,
    /// Normalized context-window tier selection.
    ContextWindowSelection,
    /// Normalized service-tier selection.
    ServiceTier,
    /// Native skill definition discovery.
    SkillCatalog,
    /// Skill enablement through complete session configuration.
    SkillMutation,
    /// Configured and observed MCP discovery.
    McpCatalog,
    /// MCP enablement through complete session configuration.
    McpMutation,
    /// Enforcement of normalized MCP launch authority.
    McpLaunchRequirements,
    /// Correlated native history compaction.
    NativeCompact,
    /// Exact active-invocation input delivery.
    NativeSteer,
    /// Checked exact cancelled-input history retraction.
    NativeTurnRollback,
    /// Idle thread history rewind to a recorded turn checkpoint.
    #[serde(rename = "native_conversation_rewind")]
    NativeThreadRewind,
    /// Admitted image attachment input.
    ImageInput,
}

impl std::fmt::Display for UnsupportedCapabilityError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "unsupported provider capability: {:?}", self.0)
    }
}

impl std::error::Error for UnsupportedCapabilityError {}

/// Records a restriction supplied by the integration that owns the operation.
///
/// Restrictions are typed facts; the host derives any explanation shown to the user.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct FeatureLimitation {
    /// Normalized feature whose baseline support is restricted.
    pub id: CapabilityId,
    /// Typed supported subset; this cannot upgrade an unsupported baseline feature.
    pub support: Support,
}
