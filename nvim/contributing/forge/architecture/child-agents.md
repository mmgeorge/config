# Native child agents and inspection

The active provider owns delegation. It chooses the role, context, model, capacity and scheduling policy, and returns the result to its parent. Harness owns the [exchange](harness.md#exchanges-and-cancellation), records what it can observe and controls admission to Forge tools. An unavailable role, disabled delegation or exhausted native capacity never causes Forge to select another provider or launch a replacement child.

## Execution and observation

Main can start [project checks](project-checks.md#explicit-selection-and-execution) while a child works. The provider can launch children while checks run. These operations share a workspace, so edits during a run can affect the inputs a check reads.

The [provider runtime](../../../rust/forge/crates/forge-provider-runtime/src/agent.rs) registers a child against the original parent turn before publishing its items. The link can also identify the delegating tool. Each child has its own turn address and activity writer on the provider stream. The [broker](../../../rust/forge/crates/forge-harness/src/broker/observed_agents.rs) scopes child identities and threads to the binding, keeping delayed events separate from a replacement conversation. `ObservedChildren` stores each live `ObservedAgent` in a flat map and validates binding, thread, and turn ownership against the registered head before mutating the child's exchanges in place. A child completion updates its own record. It cannot settle the parent's turn or advance a task.

The [timeline](timeline.md#exchange-content) mirrors live children into a flat `observed_agents` side store keyed by `(parent_exchange_id, history_key)` and updates those records as observations arrive. The parent exchange uses the child record for its spawn row and `Agents` summary. The status area reads running children from the same store. A `SelectAgent` view opens the child's own transcript on demand and receives updates while open. At parent settlement, the settlement writer commits the observed children and parent together in one SQLite transaction.

A launch acknowledgement, a returned handle, a final message and confirmed collection describe different stages of work. Losing observation can leave the outcome unconfirmed. It does not establish that a writer stopped.

Harness counts distinct workspace paths and cumulative line additions and deletions from successful edits it can attribute to each child. Repeated edits contribute their own line counts. The parent exchange's [checkpoint comparison](checkpoints.md) measures the net workspace change and may include activity outside those observations.

Harness writes the child's line counts with its summary at parent settlement. Expanding a saved Agents fold loads those counts from the summary row. Older summary rows leave the counts unset, and the fold displays the file count alone when line counts are unavailable.

## Child attribution

Providers own delegation. An adapter can skip conflicting child metadata while preserving the original route and reporting the specific conflict. An observation alone cannot authorize a callback. Reject a request with an explicit unknown child identity at its own callback boundary. Transport failures and missing completion evidence for admitted work still require separate recovery.

Codex V2 reports the recipient in an `interacted` item. Messages to Main and peers create no ownership edge or Harness message. An existing parent can reuse its child route for a follow-up when Codex also reports a child turn. Stop and callback routing must agree on which launches Forge accepted.

## Provider boundaries

Interactive delegation and main-only tool isolation are separate capabilities. **Native** isolation means the provider restricts tool availability to Main. When Forge emulates that restriction, an inherited tool may still appear in a child's catalog. Forge rejects the call at dispatch if it can identify the child. A disabled isolation capability leaves native delegation available.

| Adapter | Interactive delegation | Main-only tool isolation |
| --- | --- | --- |
| Codex | App-server V2 with an eligible model | Forge emulates isolation by checking thread and turn IDs on dynamic tool calls. |
| Claude Code | Foreground Agent calls | Forge emulates isolation by correlating SDK tool-use IDs with parent and child events. Native role limits also apply. |
| Copilot | Native task tools | Best effort. Forge restricts attributed child tool calls. Calls without child attribution may use Main's tool context. |
| Antigravity | Native tools in the interactive ACP profile | Disabled. Shared MCP requests do not reliably distinguish Main from a child. |

A provider can route [approval requests](permissions.md#native-child-callbacks) without identifying the child. Permission prompts and tool isolation use separate evidence. The editor exposes parent Stop and read-only child inspection. A parent interruption does not guarantee that every detached descendant stopped. Forge offers no manual spawn, child messaging, follow-up queue or individual cancellation action. The mock provider emits native child events through the same observation path as interactive providers.

## Agent definitions

[Provider configuration](provider-configuration.md#agent-preferences) determines which roles Forge can inspect or customize. A reported name provides no execution authority. The provider may still reject a role, apply its own tool restrictions or resolve a different model. Reported execution settings belong to the observed run.

Claude Code and Copilot supply a profile through their native agent metadata when available. Antigravity has no linked profile in its observed child data. Codex uses the profile on the child thread notification when present. If the notification omits it, the adapter reads the thread metadata once in the background, without loading turns, and publishes the result as a child update.

Harness counts an observed child immediately and holds the child's individual status and timeline rows while profile resolution is pending. A resolved profile determines the initial grouping. If resolution ends without a profile, Forge shows the observed task and available settings. Profile lookup runs alongside child activity and does not delay Stop or exchange settlement.

## Session inspection

Forge can recover some missing replies during active observation. Codex reads a persistent child turn when the parent, thread and turn match. Live traffic takes priority over that read. Claude uses a completed Agent result only when it identifies one foreground child. Copilot can complete an observed message fragment from SDK history for the same task and message. Antigravity requires a fresh log linked by ACP and an unambiguous answer. These paths preserve live answers and leave unverified details incomplete.

Reopening a session reads the evidence Forge saved. It does not start a provider or search native transcript directories.

Live and saved parent timelines share the same non-embedded presentation. Each parent exchange renders a collapsed `Agents` summary fold from `ChildSummary` records, counting child identities independently of display names or the number of reported turns. Expanding `Agents` shows one row per child, and selecting a row or choosing a child from the agent picker opens an on-demand `SelectAgent` view. `SelectAgent` reads active children from the live `observed_agents` side store first and falls back to saved SQLite history for settled children, receiving live incremental updates while open. The child's observed model and thinking level take precedence over role preferences. Missing measurements stay unknown.

When a session forks, the picker lists saved native children from the exchanges the fork inherited. The timeline keeps the same read-only `Agents` summary rows. Selecting a child checks its original exchange against that history before opening the transcript. Later work in the source session stays outside the fork.

Inspection reads saved history through a read-only snapshot. Access depends on the caller's permission to read the target workspace. The target session's grants do not transfer. Results are paged, and diagnostic log inspection omits private fields. Reading history never acquires execution ownership of the inspected session.
