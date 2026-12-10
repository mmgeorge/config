# Harness slash command overhaul

## Problem

The Neovim composer already translates most slash commands into structured RPCs on normal submit. Steer can bypass that dispatch, Rust also parses slash text on prompt and queued-input paths, and Ctrl-Q queues `/compact` as literal text. The same spelling can therefore take different execution paths depending on the submit key. For example, Lua treats `/goal resume <message>` as a new goal, while the Rust text parser treats it as a resume.

The current entry points are [composer dispatch](../nvim/lua/forge/views/harness/controller.lua#L2651), [completion](../nvim/lua/forge/views/harness/completion/command_source.lua#L15), [structured command routing](../nvim/lua/forge/command_intent.lua), and [Rust task text parsing](../nvim/rust/forge/crates/forge-harness/src/task/command.rs#L219).

## Goals and scope

Lua owns Harness slash syntax. Rust receives structured intent and remains authoritative for settings, permissions, session state, task transitions, and execution. An editor-only action needs no command RPC. A picker can still fetch data from Rust and submit a structured change when the user confirms.

Keep the existing completion design. Fixed variants such as `/plan accept on` can appear alongside the base command, while provider-dependent arguments such as model IDs complete after `/model `. Do not redesign picker contents or rename public RPCs as part of this work.

## Proposal

Use one Lua parser across submit, queue, and steer. Each path either dispatches the parsed operation or rejects it for that key. None forwards a recognized command as executable chat text. Preserve the original spelling for composer recall if needed, but never use recall text to decide what Rust executes.

On **Ctrl-S**, leave Insert mode once Lua accepts a slash command, before opening a picker or sending an RPC. Do not wait for the host. If Lua rejects invalid or incomplete input, keep the draft and remain in Insert mode. A command that deliberately opens a new text editor can enter Insert mode there.

### Tasks and input

The main task change is to remove text-based dispatch from Rust. A task start carries its initial request and attachments in one structured operation.

| Command | Today | Proposed RPC or behavior |
| --- | --- | --- |
| `/plan` | Opens saved plans in a Lua picker. | Keep `session.plan.list`. Confirmation sends a structured resume, execute, attach, or fork action. |
| `/plan <text>` | Lua sends a start-plan action on normal submit. Rust also recognizes the raw spelling on input paths. | `session.command.apply` with `{action: "plan", text, attachments}`. Rust creates the task and starts its first turn without a separate prompt. |
| `/plan accept on`, `/plan accept off` | Changes the current task's auto-accept policy. | Keep `session.command.apply` with `{action: "plan_accept", enabled}`. No provider turn or change to tool approvals. |
| `/goal` | Asks for an objective. | No RPC. Keep the draft for editing. |
| `/goal <objective>` | Lua sends a structured goal action on normal submit. | Use `session.goal.set` with `{text: objective, attachments}`. Rust creates the goal and starts its first turn. |
| `/task resume`, `/goal resume`, `/plan resume`, `/plan retry` | Resume aliases. `/plan retry` is accepted but not listed in completion. | Normalize to `session.goal.resume`, the existing generic task-resume RPC despite its name. |
| `/goal resume <message>` | Rust recognizes resume with a message. Normal Lua submit treats it as a new goal. | Match this form before `/goal <objective>` and send `session.goal.resume` with `{message}`. |
| `/task pause`, `/goal pause` | Pause the current task. | Normalize to `session.goal.pause`. |
| `/task clear`, `/goal clear`, `/plan cancel` | Normal submit sends the task `clear` action. | Normalize to `session.goal.clear`. Keep the separate plan-review cancellation RPC for review decisions. |
| `/task` | Shows current task controls or falls back to the plans picker. | No RPC to open current controls. Send the chosen action on confirmation. |
| `/task new` | Opens a Lua chooser for Plan, Implement, or Goal. | Plan and Goal prepare a draft. Implement lists saved plans and starts the selected revision through `session.plan.accept`. |
| `/task refresh` | Refreshes the session snapshot. | Remove the slash command and its completion entry. Keep the shared `session.state.get` RPC for automatic state synchronization and other callers. Remove any command-only code left unused. |
| `/compact` | Normal submit sends a structured action. Ctrl-Q queues literal `/compact` for Rust to recognize. | Use `session.compact` for immediate execution. Add a typed compact operation to `session.input.apply` for Ctrl-Q so it retains its queue position. |
| `/queue clear` | Discards local drafts and removes host-owned queue entries individually. | Keep `session.input.apply` with a `remove` action per host entry. |
| `/goal continue`, `/replan <plan-id> <revision>` | Rust recognizes these forms, but the composer does not expose corresponding commands. | Do not add completion entries just to preserve the parser. Use typed continuation for internal callers and `session.command.apply` with `{action: "replan", plan_id, revision}` where an explicit replan is needed. |

### Models, settings, and permissions

These commands already send structured changes on normal submit. Keep catalog reads separate from confirmation and keep permission toggles authoritative in Rust.

| Command | Today | Proposed RPC or behavior |
| --- | --- | --- |
| `/model`, `/effort` | Lua opens a picker using the cached or fetched catalog. | Keep `session.provider.model.list` when needed and `session.configure` on confirmation. |
| `/model <model> [effort]`, `/effort <level>` | Lua resolves the typed value without opening a picker. Ctrl-Q can queue a model change. | Keep `session.configure` for immediate changes. Use the `config` field of `session.input.apply` for explicitly queued model changes. |
| `/model <model> [effort] <prompt>` | Lua splits queued configuration from the prompt. | Keep one `session.input.apply` submission with `config` and only the prompt body as executable text. No standalone configuration call that could affect earlier queue entries. |
| `/fast`, `/ultrafast` | Toggles the selected model's supported speed. | Keep `session.configure` with `{service_tier}`, including `default` when toggling off. |
| `/autocompact <N>`, `/autocompact clear` | Changes the session's auto-compaction policy. | Keep `session.configure` with `{auto_compaction}`. Lua converts `N` from thousands of tokens. |
| `/ask`, `/deny`, `/allow` | Sends a structured permission action with the chosen mode. | Use `session.permission.set` with `{kind: "set_approval", mode}`. |
| `/read full`, `/write`, `/write full`, `/yolo` | Sends a structured permission toggle. | Use `session.permission.set` with the corresponding toggle. Rust resolves it against authoritative state. |
| `/tui` | Toggles session approval for `tui-test`. | Keep `session.tui_test.toggle`. |
| `/checks edit on`, `/checks edit off` | Changes check-editing permission directly. | Keep `session.check.editing.set` with `{enabled}`. |
| `/agents on`, `/agents off` | Enables or disables subagent tools. | Keep `session.configure` with `{subagent_tools: enabled}`. |
| `/config` | Opens a Lua settings picker with host-backed fields. | Keep the picker. Send the setting-specific RPC when edited. |
| `/log`, `/log open` | Opens the log-level picker or log buffer. | Keep `host.trace.status` for backing data and `host.trace.configure` on picker confirmation. |
| `/log none`, `/log error`, `/log warn`, `/log info`, `/log trace` | Sets the log level directly. | Keep `host.trace.configure` with `{level}`. |
| `/log clear` | Clears the current session log. | Keep `session.trace.clear`. |

### Sessions, pickers, and agents

Lua opens and controls these views. The table lists primary calls, not every refresh or picker follow-up.

| Command | Today | Proposed RPC or behavior |
| --- | --- | --- |
| `/new [name]`, `/clear` | Creates a fresh session. `/new` opens a new tab and `/clear` replaces the current one. | Keep `session.new` with the optional name. Lua chooses where to open it. |
| `/provider` | Opens a provider picker, then asks whether to start or resume a chat. | Keep `session.new` or `session.resume` after selection. Do not change the provider of the current conversation. |
| `/sessions`, `/s` | Opens the session browser. | Keep `session.list`, `session.preview`, and the selected action such as `session.resume`, `session.stop`, or `session.delete`. |
| `/fork [name]` | Forks the current session. | Keep `session.fork` with the optional name. |
| `/fork-at` | Lists eligible exchanges and forks from the selected turn. | Keep `session.exchange.list`, then `session.fork` with the selected exchange and turn IDs. |
| `/btw`, `/btw <question>` | Bare form asks for a question. With text, forks an aside and submits the question there. | No RPC for the bare form. Otherwise keep `session.fork` with `{aside: true}`, then `session.input.apply` in the aside with only the question and attachments. |
| `/rename [name]`, `/r [name]` | Saves an explicit name or generates one first. | Keep `session.rename`. Without a name, first call `session.document` with `{operation: "session_name"}`. |
| `/undo` | Opens the exchange chooser and offers conversation or workspace rollback. | Keep `session.exchange.list` and the structured rollback path. Workspace rollback uses `session.exchange.rollback.prepare` and `session.exchange.rollback.apply`. Conversation-only rollback currently uses `session.command.apply` with `action: "undo"`. |
| `/activate`, `/deactivate` | Sets or clears the editor's active Harness destination. | Lua only. No command RPC. |
| `/info` | Shows the current session ID. | Lua only. No command RPC. |
| `/detach` | Opens a picker to remove an attachment from the draft. | Lua only. No command RPC. |
| `/artifacts` | Opens the artifact picker from current state. | No RPC to open the list. Fetch a selected plan via `session.plan.get`. |
| `/questions` | Reopens a pending question or approval from current state. | No RPC just to reopen when state is present. Refresh via `session.state.get` if needed. Keep the existing answer and approval RPCs. |
| `/checks` | Opens project checks and run history. | Keep `session.check.list` and the selected check operation. |
| `/capabilities` | Opens the provider capabilities picker. | Keep `session.provider.capabilities.get`. |
| `/usage` | Opens session and provider-account usage. | Keep `session.provider.usage.get`, `session.usage.tokens.get`, and `session.usage.breakdown.get` as needed. |
| `/context` | Opens the context breakdown. | Keep `session.provider.context.get`. |
| `/recap` | Generates a recap outside chat history. | Keep `session.document` with `{operation: "recap"}`. |
| `/bg` | Lists background terminals and can terminate the selected one. | Keep `session.document` with `background_terminals` or `terminate_terminal`. |
| `/skills`, `/mcp` | Opens provider resource pickers. | Keep `session.provider.skill.list` or `session.provider.mcp.list`, and `settings.skill.set_enabled` or `settings.mcp.set_enabled` on change. |
| `/instructions` | Opens Copilot's instruction sources and exclusions. | Keep `session.provider.instructions.list` and `session.provider.instructions.set`. |
| `/agents`, `/agents <selector>` | Opens the agents picker or switches the viewed timeline. | Lua handles selection. Explicit child actions use their existing `session.agent.*` RPCs. |
| `/agents edit [profile]` | Opens the profile editor, optionally on a named profile. | Keep `agent.profile.get` and `agent.profile.save` on edit. |
| `/agents spawn [--read\|--write] [profile] [text]` | Opens a picker when details are missing or starts the child directly. | Keep `agent.profile.get` for the picker and `session.agent.start` with the resolved profile, access, task text, and attachments. |

## Alternatives

Keeping both parsers preserves existing raw callers but leaves submission-key behavior dependent on which parser sees the text. Sending all slash commands to Rust for dispatch would make syntax consistent but require backend involvement for editor-only actions. Parsing once in Lua preserves editor ownership while giving Rust the same structured inputs from each submission path.

## Risks and mitigations

Removing text parsing before updating every submission path can turn a task command into a provider prompt. Cover Ctrl-S, Ctrl-Q, steer, and queue editing at the Lua boundary. Verify that recognized commands either emit the expected structured request or preserve the draft with a rejection. Cover `/goal resume <message>`, attachments on task start, completion, and Insert-mode behavior explicitly.

Reject the retired `/task refresh` spelling rather than forwarding it as chat. Verify that automatic session synchronization still works without the manual command.

Keep queued compaction in FIFO order. It must not become an immediate RPC just because the legacy text parser is removed. Preserve ordinary prompt and path handling, and keep provider skill invocation separate from built-in Harness slash syntax.

## Cutover

Identify and update callers that still send executable slash text before removing the Rust text parser. Review how existing queued `/compact` entries are persisted and recovered before choosing a cutover. If the typed queue operation requires an incompatible state change, obtain explicit approval before altering the persisted format or version.

## Open questions

Decide which commands steer should dispatch and which it should reject, without letting either path send a recognized command as chat. Confirm how existing queued compaction entries are handled at cutover.
