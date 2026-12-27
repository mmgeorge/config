# Native child agents and inspection

The active provider manages delegation. It chooses the role, context, model, capacity and scheduling policy, and returns the result to the parent turn. Harness records the child activity the provider reports and checks access to Forge tools. An unavailable role, disabled delegation or exhausted native capacity never causes Forge to select another provider or launch a replacement child. [Exchange lifecycle](harness.md#exchanges-and-cancellation)

## Child events

Main can start [project checks](project-checks.md#explicit-selection-and-execution) while a child works. The provider can launch children while checks run. These operations share a workspace, so edits during a run can affect the inputs a check reads.

The provider runtime registers a child against the original parent turn before forwarding its items. The registration can also identify the tool that delegated the work. The session matches each child event to its registered binding, thread and turn before updating the child exchange. The binding identity prevents delayed events from reaching a replacement thread. A child result updates that child's record and summary. The parent turn settles on its own provider result. [Provider registration](../../rust/crates/forge-provider-runtime/src/agent.rs) · [Session event handling](../../rust/crates/forge-harness/src/session/agent_events.rs)

The session keeps one record per child reported by a binding. Each record identifies the parent exchange and turn. The timeline uses those records for spawn rows, `Agents` summaries and running child status. The picker uses the same records for live destinations. When the parent exchange settles, the writer saves it and its children in one SQLite transaction. [Agent records](../../rust/crates/forge-harness/src/session/agents/agent.rs) · [Timeline](timeline.md#exchange-content)

A launch acknowledgement, a returned handle, a final message and confirmed collection describe different stages of work. When the event stream closes unexpectedly, the child outcome and the state of its writes can remain unknown.

Harness counts distinct workspace paths and cumulative line additions and deletions from successful edits it can attribute to each child. Repeated edits contribute their own line counts. The parent exchange's [checkpoint comparison](checkpoints.md) measures the net workspace change and may include activity that no child reported.

Harness writes the child's line counts with its summary at parent settlement. Expanding a saved Agents fold loads those counts from the summary row. Older summary rows leave the counts unset, and the fold displays the file count alone when line counts are unavailable.

## Child attribution

An adapter can skip conflicting child metadata while preserving the original route and reporting the conflict. The adapter checks authorization when handling the callback and rejects a request that supplies an unknown child identity. Transport failures and missing evidence that the child has ended still require separate recovery.

Codex V2 reports the recipient in an `interacted` item. Messages to Main and peers create no ownership edge or Harness message. An existing parent can reuse its child route for a follow-up when Codex also reports a child turn. Stop and callback routing must agree on which launches Forge accepted.

## Provider boundaries

Interactive delegation and main-only tool isolation are separate capabilities. **Native** isolation means the provider restricts tool availability to Main. When Forge emulates that restriction, an inherited tool may still appear in a child's catalog. Forge rejects calls it attributes to that child. A disabled isolation capability leaves native delegation available.

| Adapter | Interactive delegation | Main-only tool isolation |
| --- | --- | --- |
| Codex | App-server V2 with an eligible model | Forge emulates isolation by checking thread and turn IDs on dynamic tool calls. |
| Claude Code | Blocking Agent calls | Forge emulates isolation by correlating SDK tool-use IDs with parent and child events. Native role limits also apply. |
| Copilot | Native task tools | Best effort. Forge restricts attributed child tool calls. Calls without child attribution may use Main's tool context. |
| Antigravity | Native tools in the interactive ACP profile | Disabled. Shared MCP requests do not reliably distinguish Main from a child. |

A provider can route [approval requests](permissions.md#native-child-callbacks) without identifying the child. Permission prompts and tool isolation use separate evidence. The editor exposes parent Stop and read-only child inspection. A parent interruption does not guarantee that every detached descendant stopped. Forge offers no manual spawn, child messaging, follow-up queue or individual cancellation action. The mock provider emits native child events through the same event stream as interactive providers.

## Agent definitions

Provider configuration determines which roles Forge can inspect or customize. The provider can reject a role, apply its own tool restrictions or resolve a different model. Forge displays the settings the provider reports for that run. [Agent preferences](provider-configuration.md#agent-preferences)

Claude Code and Copilot supply a profile through their native agent metadata when available. Antigravity has no linked profile in its child metadata. Codex uses the profile on the child thread event when present. If the event omits it, the adapter reads the thread metadata once in the background, without loading turns, and sends the result as a child update.

Harness counts a reported child immediately and holds its individual status and timeline rows while profile lookup is pending. A resolved profile determines the initial grouping. If lookup ends without a profile, Forge shows the reported task and available settings. Profile lookup runs alongside child activity and does not delay Stop or exchange settlement.

## Session inspection

Forge can recover some missing replies while reading the provider's events. Codex reads a persistent child turn when the parent, thread and turn match. Live traffic takes priority over that read. Claude uses a completed Agent result only when it identifies one child from a blocking Agent call. Copilot can complete a partial message from SDK history for the same task and message. Antigravity requires a fresh log linked by ACP and an unambiguous answer. These paths preserve live answers and leave unverified details incomplete.

Saved inspection reads Forge's recorded evidence from history. It keeps provider processes and native transcript directories outside the inspection path.

At settlement, Session supplies child metadata and borrows the child's exchange records for the History writer. When a reader selects a saved child, History returns the addressed rows and Session rebuilds the child record used by the view. [Settlement writer](../../rust/crates/forge-harness/src/history/settlement.rs) · [Saved child reader](../../rust/crates/forge-harness/src/history/mod.rs) · [Child restoration](../../rust/crates/forge-harness/src/session/agents/agent.rs)

Each parent exchange renders a collapsed `Agents` fold from child summaries, counting each identity once across names and turns. Live and saved folds use the same labels and child links. Children with a matching profile and model share a group when at least one of those settings is known. Group headings carry no action. [Child summaries](../../rust/crates/forge-transcript/src/agent/summary.rs)

When only summary text changes, the live transcript checks the existing row identities and order before refreshing the labels and fold endpoint. A change in membership, grouping or spawn activity rebuilds the entry. [Summary updates](../../rust/crates/forge-transcript/src/render/agent_summary.rs) · [Entry updates](../../rust/crates/forge-transcript/src/update.rs)

Selecting a child from the expanded fold or the agent picker opens that child's transcript. The view uses the session's live child record when available and loads addressed history otherwise. An open live child view receives incremental updates. The model and thinking level reported by the child take precedence over role preferences. Missing measurements stay unknown.

When a session forks, the picker lists saved native children from the exchanges the fork inherited. The timeline keeps the same read-only `Agents` summary rows. Selecting a child checks its original exchange against that history before opening the transcript. Later work in the source session stays outside the fork.

Inspection reads saved history through a read-only snapshot. Access depends on the caller's permission to read the target workspace. The target session's grants do not transfer. Results are paged, and diagnostic log inspection omits private fields. Reading history never acquires execution ownership of the inspected session.
