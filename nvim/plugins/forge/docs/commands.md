# Forge commands

These commands are registered by `nvim/lua/plugins/forge.lua`. This reference
describes the current local plugin configuration. The source registration defines
argument parsing and completion. Contributor documentation starts at
[Contributing to Forge](../contributing/README.md).

## Editor host

Run `forge editor` to serve one editor over standard input and output. Running `forge` without a command does the same thing. Existing launchers can still use `forge nvim`.

When inspecting the installation with `harness_config`, read `locations.editor_source` in place of `locations.forge_lua`. This field is null when the client supplies no editor source path. Reporting a path does not grant access to it.

## Keyboard help

Press `?` in Normal mode for [Keyhelp](../../keyhelp/README.md). It shows the current
buffer's mappings, including custom keys and the actions available in this view.

## Picker layout

Forge pickers show at least 12 content rows when space allows. In shorter
windows, they fit the available space. Bottom-aligned pickers place their lower
border over the status line. The top border shows the picker name and highlights
the active tab. A pin at the left border marks a pinned worktree, session or model.

[Local text correction](text-correction.md) documents the optional local spelling service,
its eligible prose regions, and immediate Backspace rejection. It does not add a slash
command or a provider request.

## Instruction reads

Claude, Copilot, and Codex conversations show `Instruction · <path>` rows beside skill reads. Selecting a row opens its full source path. The first exchange includes confirmed startup instructions; later rows report native loads or successful explicit instruction-file reads. Conditional Copilot rules appear when their bodies load, and repeated reports of the same path within a turn produce one row. Codex's unreported internal reloads and Antigravity instruction tracking are not displayed.

In a Copilot conversation, `/instructions` lists file names under **User** and
**Workspace**. **Applies to** shows Copilot's file globs, or **Always** when no
file match is required. Highlight a row to preview its source. A filled circle
means the file is eligible to load. An empty circle means your saved preference
for this worktree excludes it. The picker does not report whether a rule has loaded.
Press Enter to open the selected file or Space to toggle its saved exclusion.
The change applies on the next Copilot open or resume, without interrupting
the current session. Other providers report that the command is unsupported.

For Copilot, an optional `.forge/config.toml` adds instruction directories.
Without the file, Copilot uses its normal discovery locations.

```toml
[providers.copilot.instructions]
include = ["../.github/instructions/"]
```

Each `include` entry names a directory of Copilot-native instructions. Forge
resolves relative entries from the real config file, including through a
linked `.forge` directory. A picker toggle saves a private workspace preference
and leaves the TOML file intact. Worktrees can share discovery roots without sharing exclusions.

## Harness inspection

Run `/activate` in a Harness composer to select that session across the current
Neovim instance. The bottom bar shows the speed icon for fast and ultrafast tiers,
then the model and thinking level. A pulsing dot appears to the left of the
model indicator while that session works. Navigating to another session or
project, or closing the session's tab, keeps the selection.
The Harness **Status thoughts** setting controls thought visibility in the
timeline status area. Thoughts there use the `ForgeHarnessFooterThought`
highlight group, which links to italic `ForgeHarnessCommentary` by default.
In a Harness timeline or composer, press `Space a` in Normal mode to make its
session active, or press it again to deactivate it. The active session's timeline
winbar displays `active`. Press `oa` to run `:ForgeHarnessNew` and create a
fresh session. When the current tab has a single window showing an empty unnamed
buffer, Harness opens there. Otherwise it opens a new rightmost tab. The
transcript appears as `Harness://<session>` in the buffer list.

In those same buffers, `Space f` opens the `/fork-at` exchange picker,
`Space b` focuses the composer and prefixes its draft with `/btw `, and
`Space m` opens the `/model` picker. Submit the aside question when it is ready.

Run `/deactivate` from any Harness composer to clear it. Deleting the selected
session, clearing Harness history, or exiting Neovim also clears the selection.
The bottom bar leaves the indicator blank until a session is active.

Run `/info` to open the shared picker with information about the current Harness
session. It currently shows the session ID. Press `l` to copy the ID.

Opening, creating, or resuming an interactive conversation starts its provider
in the background for Claude, Copilot, Codex, and Antigravity. Highlighting a
row in `/sessions` only previews its saved transcript. Pressing Enter resumes
the selected chat. `/new` starts a fresh provider session, and `/fork` starts
the child's session once its history is ready. This sends no prompt and starts
no model turn.

Codex and Copilot conversations in the same Forge host and workspace share a CLI
when their launch command and state directory match. Each keeps its own history,
permissions and approvals. Stopping one session leaves the others running.
If the CLI exits unexpectedly, several turns can be interrupted together. Forge
tries to reopen eligible conversations and send queued or confirmed unconsumed
input. It never automatically repeats a prompt whose delivery is uncertain.
Check the transcript and workspace before retrying. If automatic recovery fails,
select the conversation in `/sessions` and press Enter to retry after cleanup.

Use `/skills` and `/mcp` to inspect the current provider's resources. Install
or update resources in the provider's own configuration. If you generate those
files, run your generator before opening a new conversation. Forge asks the
provider which resources it recognizes and saves preferences separately.

In `/skills`, press Space to toggle a skill and Tab to see its source. For
providers that only accept changes on open, use `e` or `d` to enable or disable
a future default where the skill has an editable scope.

In `/mcp`, ● means enabled and ○ means disabled. Where supported, press Space
to toggle the selected server. The indicator changes when the provider reports
the new state, which may require reopening. Codex can also report servers
supplied only by a plugin. Pressing Space on one explains why Forge cannot
toggle it and leaves your preferences unchanged.

The Status column appears when a server reports a failure or requires
authentication. Forge refreshes these errors while the picker is open.
Copilot can queue a prompt while selected servers finish starting. A slow
server can delay the turn until Copilot's startup timeout. Check the session
for errors that the provider reports only as session notices.

Harness agents can inspect configuration with `harness_config` and recall previous
work through `harness_session_list`, `harness_session_search`,
`harness_session_exchange_list`, `harness_session_exchange`, `harness_session_tool`,
`harness_session_status`, and `harness_session_log`. These are model tools, not
editor commands. **Session history** under **Tools** in `/config` controls
availability of all seven history tools. Configuration inspection and the `forge-sessions` skill remain
available when history is off. Session-specific reads default to the current
session. Unfiltered listing/search considers all accessible sessions.
`harness_session_tool` includes the recorded failure diagnostic when one is available.
Raw tool output remains available from the live session. Reopened history
shows the tool outcome and structured file changes.
`harness_session_exchange_list` lists only the current conversation: exchanges an
`/undo` removed are left out, and a direct read or a search result marks such an
exchange `history: rolled_back`. A task's opening, such as `Goal started: …`, has
the role `harness` rather than `user`, because Harness wrote it.

`:ForgePrune` removes unreachable history rows, plan files, and captured objects
from the current history version. Deleting a session hides it immediately.
Its files remain on disk until a prune can reclaim them. Prune requires an idle
history version and reports when a running Forge host still holds it.

`:ForgeHistoryClear` stops its Forge host and attempts to delete every version
under `stdpath("data")/forge/harness/state/`. It removes unlocked versions completely:
sessions, Background conversations, transcripts, plans, captured files, journals,
and private provider runtimes. A live owner or locked database preserves that whole
version; the command reports its path and reason while clearing unlocked siblings.
It removes `state/` when empty. Settings, model preferences and pins, permissions,
repository files, and unsent composer text survive. Reopen `:ForgeHarness` afterward
to start a new session. Breaking state versions select a new directory automatically,
so old editors do not prevent new hosts from starting. The one-time old-layout
cleanup described below also belongs to this command.

Forge opens `state/v117/` with history schema 123. On the first writable
startup, Forge upgrades schema 122 in place and preserves existing sessions.
If another host still holds this directory, close that host and retry.
Earlier builds cannot open the upgraded database.

Sessions, transcripts, plans and checkpoints from earlier state directories
remain in those directories. This host cannot
list, preview, resume or fork them. Older hosts can finish their work there.
`:ForgeHistoryClear` skips versions with active owners. Preferences and
permissions remain outside the versioned history directory.

You can type while a session opens. Once the composer connects to the host,
you can submit a prompt while the provider is still starting. If startup
fails, keep the tab open to recover your draft.

Queued messages stay in memory until delivery. Closing Neovim discards
unsent messages, even when the host remains running. Stopping a turn keeps
the session's queue available.

Antigravity uses the bundled ACP server in Antigravity CLI 1.5.13 or newer. Install the CLI on your search path and sign in with `agy acp --login`. The first start with the bundled adapter opens a fresh history for all providers and loads existing persistent preferences. Older hosts can finish with their original history version.

Remove any `harness.providers.antigravity.command` override that launches `agy_acp_server` to use the bundled default. If Neovim cannot find `agy` on its search path, set that override to the absolute path to `agy` followed by `acp` and `--process-per-session`, as separate command entries.

After steering an Antigravity response, separate replies may first stream together. When the turn settles, Forge separates them if the CLI's saved transcript confirms the boundary. If you stop the later reply, a confirmed earlier reply stays visible.

If Antigravity ends a prompt immediately after a denied tool call, Forge sends the decision and its reason once in the same conversation so the agent can finish permitted work. Forge leaves the original request and the denied command in history without resending them.

Antigravity reports configured MCP servers through its CLI. It does not report live readiness or a skill list.

The first startup of a recognized retired layout asks you to run `:ForgeHistoryClear`. The command clears retired history after its owners release it. It also clears remembered model and provider choices with the versioned state directory. TOML configuration and permission rules survive a history clear. Forge leaves the retired `settings.db` on disk and starts with TOML settings and built-in defaults. Reapply old preferences in `:ForgeConfig`.

Use `harness_session_exchange_list` to follow the conversation or
`harness_session_search` to find an exchange by prompt text. Then open its messages
and activity with `harness_session_exchange`. Use the same session and exchange
IDs in `harness_session_log` to read diagnostics from that exchange's time window.
Combine this with exact event names in `events` or inclusive Unix millisecond
bounds in `from_ms` and `to_ms`. The window also includes untagged session events.
Each page contains up to `limit` complete matches, 1,000 by default. Follow
`next_cursor` with the same arguments to read older records from the captured
files. [Debugging Forge](../contributing/debugging.md#protocol-trace) covers log retention.

When a provider observation fails, the notification includes the adapter's
diagnostic and available operation details. Look for `adapter.observation_failure`
in the session log to identify the provider and stage. Session log inspection
includes error messages and causes with recognized credentials redacted.

Use `/log trace` before reproducing a failure. Look for `session.configure`
to see which settings the request named. Match `adapter.request` with
`adapter.response` by operation ID. Follow `adapter.observation` by binding ID
and event sequence to see provider warnings and failures. Match incoming
`adapter.tool.request` and `adapter.permission.request` events with their
responses by tool ID and request ID respectively. Forge omits request and
response bodies. Restore your previous log level after reproducing the issue.

For editor requests, match `ipc.request` and `ipc.response` by request ID in
the session log. The response time includes the wait for Rust to flush the
reply to Lua. A multipart reply also has `ipc.response.part` records.

For an interrupted turn, compare `adapter.turn.native_result` with
`adapter.turn.collection`. The first records how the native turn ended.
The second records whether the adapter finished cleanup. If Forge needs to
replace the provider, `provider.recovery.joined` links additional reports
to the first recovery request.

Codex can also report a warning while the turn continues. A missing reasoning
fragment, invalid usage report or unavailable child reply can leave a gap in
the timeline. Forge uses the native turn result to determine completion.

Provider cleanup errors show the retained original cause separately from cleanup
failures when available. Terminal protocol errors identify missing or invalid
inventory fields without exposing command text. A failed cleanup still blocks
provider restart until collection succeeds; these diagnostics do not authorize
replaying an uncertain prompt.

## Editor prompts

In a regular buffer, select text with `v` or whole lines with `V`, then press `A`
to append the selection to the active session's composer. Forge adds the file or buffer
name and source line numbers, keeps any existing draft, and leaves the prompt
unsent. Buffer-local ForgeStatus, timeline, and Plan Review bindings keep their
own behavior. Activate a session first if none is active.

Drag to select text in an editor buffer or a Harness timeline. Release the mouse
to show a small menu above the selection, or below it near the top of the screen.
**Quote** does the same as `A`. **Explain** immediately asks about the selection
in a new `/btw` aside and leaves the original draft intact. The menu uses the
timeline's own session or, in an editor buffer, the active session. Explain
appears only when that session supports forks. Press Escape or click elsewhere
to dismiss the menu. Keyboard selections keep their usual behavior.

Run `:ForgeInline [request]` to ask the agent to edit the file, or
`:ForgeAsk [question]` to ask about the code. Omit the argument to type it into
an input prompt. With a cursor, Forge sends the file path, line, byte column,
and the current line's text. Use a Visual selection with `:` to send the
selected lines, or map `<Cmd>ForgeInline<CR>` and `<Cmd>ForgeAsk<CR>` in
Visual mode to send the exact selected text.

Both commands send ordinary user prompts to the active session's timeline and
keep focus in the editor. If no session is active, Forge starts and activates
one in the Harness workspace when you submit. Press `oa` to open the
timeline and read the answer or review the changes. The excerpt includes
unsaved editor text. ForgeInline asks the agent to check that the relevant code
matches on disk before editing an unsaved buffer.

Line-wise quotes from `A` and ranged `:ForgeAsk` or `:ForgeInline` write the
selection as a linked fence, such as ```` ```lua lua/cache.lua#L120-L145 ````,
followed by the verbatim lines. After `A` inserts a fence, the composer enters
Insert mode on the line below it. Characterwise selections keep the quote format,
because a fence holds whole lines. Files outside the session workspace keep
their previous format.

Agents may reply with a `suggestion START-END` fence when the request carries
such a selection and a concrete replacement helps. The numbers are inclusive
lines inside the linked fence. The fence body holds only the replacement lines,
and an empty body deletes the span. Forge checks the selection against the
current source and previews the replacement in the context of the whole file.
The prompt still contains only the selected lines. The file heading shows the numbers
of added and deleted lines. Hunk headings and gutters use the original file's
line numbers. Press Tab on the file or hunk heading to fold just that part
of the reply. Scroll towards the end of a long preview to load more rows.
Enter still applies the complete proposed replacement after confirmation.
**Diff applied** replaces the preview after acceptance or when Forge finds
the proposed result instead of the selection. **Suggestion outdated** means
Forge cannot identify either version. Deleting an entire selection can show
as outdated on reopen because no proposed lines remain to match. Restoring
the original lines makes the suggestion available again.
A reply with more than one suggestion
fence, or a malformed, reversed, or out-of-range one, shows the fence as code
with a one-line reason.

Start a message with `$suggest` to ask for a suggestion explicitly. The agent
then explains its recommendation and does not edit files. Press Enter on a
preview row in the Harness timeline to open `Replace code?`, then press `y` to replace exactly the
suggested span as one undoable, unsaved edit. Forge first checks that the
captured lines are still at their position, or that exactly one other exact
match exists. If the lines changed, several matches exist, or the buffer is
read-only, Forge explains why and changes nothing. `n`, `q`, or Esc leaves the
preview in place.

## Git review

| Command | Arguments | Behavior |
| --- | --- | --- |
| `:ForgeStatus` | None | Open the current repository's Git review view |
| `:ForgeBranchDiff <revision>` | One branch or revision | Show changes since the merge base with `HEAD` |
| `:ForgeBranchDiffFile <file> <revision>` | File, then branch or revision | Open that comparison for one file |
| `:ForgeFileRevision <file> <commit>` | File, then revision | Open a read-only historical file |
| `:ForgeDiffBeforeAfter [revision]` | Optional integration baseline revision | Compare paired files in the current directory tree, or open BranchDiff for the revision |

Press `ok` or run `:ForgeStatus` to open Status in a new tab or focus the
existing Status tab for the current workspace. This also works from BranchDiff
and BranchDiffFile, leaving the comparison open. The winbar reads `Status`.
Branch comparisons open `BranchDiff` or `BranchDiffFile` buffers.
They start at the merge base of the chosen revision and `HEAD`, so changes
made only on `main` stay out of `:ForgeBranchDiff main`. The diff includes
your branch's commits, staged changes and saved unstaged edits
(`git diff --merge-base <revision>`). Forge reports an error if the two
revisions have no common ancestor.
Unwritten buffer edits and untracked files stay out of the comparison.
Use `A` to ask about a change or request edits in the active Harness session,
as in Status. Commit reviews use the same shortcut.
Both branch commands use the same saved discussions for the worktree,
checked-out branch, and selected comparison reference or commit. A detached
checkout uses its commit instead of a branch name. Filtering to one file does
not create a separate thread.
Press `S` on a file heading to mark the file viewed, or on a changed line in
Normal mode to mark its hunk. To mark only some lines, select them with `V`
and press `S`. Press `U` in **Viewed Changes** to move the selection back.
On a file heading, both commands collapse the file as it moves to the other section.
They keep the cursor in the same column when
advancing to another file, or at the end of the heading if it is shorter.
These buffer-local shortcuts run without waiting for longer global mappings
such as `Sa`. The `o` key starts a chord and has no standalone Status action.
A partially viewed file appears in both sections. Reopening the same comparison
restores its review progress, including after a Neovim restart. If a file's
saved contents or mode have changed, it reopens as unviewed. Changing review marks
does not modify the Git index.

Press `J` on a file heading, a hunk, or selected changed lines to discard that
change **from the working file only**. The confirmation dialog keeps the
keys in its footer while you scroll. Confirm with `y` or cancel with `n`,
`q` or `Esc`. Staged contents and commits remain unchanged.
Forge refuses the discard if a selected file has unsaved edits in this Neovim
instance (even in a hidden buffer), or if the saved file no longer matches
the selection. Conflicted or renamed paths cannot be discarded with `J`.
In a commit-to-commit comparison, `J` shows an error without changing anything.
On an AI thread, `J` archives the thread instead.

In a new Status tab, the cursor starts on the first Unstaged or Staged heading
in display order, or on the first row if neither is present.
Status, BranchDiff and BranchDiffFile list changed paths without waiting for
line counts. The `+/-` suffixes fill in
as you move the cursor, in batches of up to 100 files. Jumping to a distant file
does not load counts for all the files in between.
If the Status buffer is already displayed, `:ForgeStatus` focuses that tab.
When invoked from a saved file on a changed line, it opens the matching diff row
and keeps it as close as possible to the original row on the screen. Unstaged
changes take priority over staged changes. If no exact row is available, Status
opens normally or keeps its previous position.

Status refreshes automatically when another program edits the worktree,
stages files, or changes the current branch. Status uses Git ignore rules to
filter changes to untracked files, including build output. Tracked files still
trigger updates even if they match an ignore rule. Press `R` for an immediate
refresh.

When Status refreshes or you return to its tab, it keeps the same source line
or discussion message on the same screen row where possible. If an edit removes
the line, Status keeps the preceding row still and moves to the replacement or
the next surviving line. When a discussion disappears, the cursor returns to
its source. If the source disappeared too, the same line and file rules apply.
Press `?` to see the current Status mappings.

Expand a file with `<Tab>`, select diff lines in Visual mode, and press `S` to
stage them or `U` to unstage them. Each selected added or deleted row counts as a
whole line. Select both sides of a replacement to move both changes. Context
rows and hidden fold contents carry no line edits. In Normal mode, `S` and `U`
on a changed row act on the displayed hunk under its `@@` heading, including
nearby edits grouped together. An arrow in the gutter expands context and
has no staging target. A Visual selection skips it. Use `VS` or `VU` on a changed
line to move just that line.
On a file heading the commands act on the whole file. `I` ignores whole files in Forge,
including when invoked from a Visual selection. When `S`, `U`, or `I` moves a
whole file out of its section, the destination file collapses and the cursor advances
when the move appears on screen.
Repeating the same command before the move appears selects successive files
without scrolling past the expanded diff. Partial edits, including public-only staging, wait for the updated
diff before choosing a successor.

Continue reviewing the original section after staging or unstaging. A line
selection advances to the following source line, even if you selected upward.
Removing a hunk or file advances to the next heading of that kind, falling
back to the previous one at the end. When the section empties, the cursor
lands on the other change section. Moving while an update is pending takes
priority over automatic advancement. If you unstage a whole file with the
view at the top, Status keeps the header visible as **Unstaged changes** grows,
as long as the next cursor position fits in the window.

Use `S` on **Unstaged changes** or `U` on **Staged changes** for a whole
section. An unfiltered section can use Git's worktree-root operation when
its selection covers all eligible changes, even when queued behind another
write. Forge checks that coverage when it runs the command. File, hunk, and
Visual selections never become whole-worktree operations.

When staging a whole file moves the same diff to **Staged changes**, its
displayed line counts move with it.

Quitting Neovim does not wait for Status stage, unstage or submitted commit actions. If the
host has accepted them, it finishes them in worktree queue order after the
editor exits. Requests still waiting in the editor are not accepted writes.
Check the previous editor's `startup-<pid>.jsonl` for `status.detached.settled`
and its `success` and `exit_code` fields. An explicit host stop is not a handoff.

### Worktrees in WezTerm

Run Forge from a local WezTerm pane with the WezTerm CLI on your path.
The repository root must have a `.git` file pointing to `./.bare`, with linked
checkouts underneath it. For example, `D:/code/ferrous/main` and
`D:/code/ferrous/mmgeorge/topic` share `D:/code/ferrous/.bare`.

Press `wn` in `:ForgeStatus` to choose a local or remote base branch. The picker preselects
the first available local branch in this order: `main`, `trunk`, `master`. Edit the new branch
name and press Enter. The bottom border previews the checkout path as you type.
Slashes in the branch name create subdirectories under the repository root.
Cancel the picker or dismiss the name prompt in Normal mode to leave Git unchanged.

In the Harness composer, `/worktree <prompt>` continues the same conversation
in a new checkout based on the current local branch. After checking Git and
WezTerm, Forge waits for the source session to stop before closing its tab and
creating the checkout. If the stop fails, Forge restores the draft and reports
the error. The Utility model names the branch with two words. Forge adds the
same configured prefix as `wn` and runs the same copy, link and setup steps.
Uncommitted edits stay in the original checkout unless a setup step copies them.

The new WezTerm workspace opens in the background. Forge notifies you when
the destination accepts the prompt, not when the agent finishes. If startup
times out, check the destination before resending. If branch creation fails,
the stopped conversation remains available in `/sessions`.

Both `wn` and `wb` show **Activity**, **Branch** and **HEAD** (short commit ID
and subject). Pinned branches come first. Each group sorts by newest commit
time, then by branch name. Highlighted local branches already have a checkout.
`*` marks the current checkout in `wo` and its local branch in `wb` and `wn`.
Activity dates omit the year until the first anniversary, then show `Last Year`
or the number of completed years.

Press `wb` in `:ForgeStatus` to open a branch. The **Local** tab opens first.
Forge reuses the branch's checkout or creates one if needed. The **Remote**
tab creates a tracking branch without the remote prefix. If that local name
already exists, select it on **Local** instead.

In `wn` and `wb`, press `Tab` to switch between **Local** and **Remote**.
`p` pins or unpins a branch in both pickers. On **Local**, press `J` to
review deletion. Press `y` to delete the local branch or `n` to cancel.
If the branch has a worktree, a red warning explains that `y` also deletes
the worktree. To keep the branch, use `wo` instead. Neither picker deletes
remote branches.
One warning shows up to four unpushed commits with short IDs and subjects,
then `...and N more`. It lists local changes, whether the branch will be
deleted, and any WezTerm switch. Confirming removal of the current
checkout switches to another worktree from the same repository already open
in WezTerm. Forge moves the invoking Neovim pane there so it can finish
the removal. If none is open, Forge leaves the checkout intact.
Forge checks locally known remote branches without fetching.

Confirming worktree removal discards local files even if the preview lists
no changes. Once you confirm, the picker hides the row while Git removes
the worktree or branch. If deletion fails, the row reappears. If Git removed the checkout
but kept the branch, the branch reappears without its checkout highlight.

Press `Ctrl-F` in `wb`, `wn` or `wo` to edit the repository's shared filters.
For detached worktrees, `wo` matches the repository-relative checkout path.
Enter one literal prefix per line. The list updates as you type even when
filtering was off. Closing the editor restores the previous toggle. Press
`Ctrl-S` to save or `Ctrl-C` to restore the saved filters. A branch
must match at least one prefix unless pinned. Remote names do not count,
so `team/` matches `origin/team/topic`. The right side of the header shows
`Filters: On` in salmon or `Filters: Off` before any counters.
Press `F` to toggle filtering without erasing the list.
To clear it, delete all lines and save.

Press `wo` in `:ForgeStatus` to choose an existing checkout by branch and path.
Run `:ForgeWorktreeOpen` or press `og` with the current window's working
directory at the shared root (`D:/code/ferrous`) or inside a linked checkout
(`D:/code/ferrous/main`). Both locations show the same linked checkouts.
The picker floats at the bottom of the tab. Its height follows the list
within the shared minimum and the space available across the tab.
Highlight the current checkout (marked `*`) to see your existing editor
above the list without starting a status scan. Other checkouts show a
read-only ForgeStatus preview with branch, upstream and PR information,
changed files and recent commits. When you move between other checkouts,
the previous snapshot stays visible until the next one is ready.
The picker shows the branch name or relative checkout path alongside the short HEAD
revision and commit subject. **Activity**
uses the HEAD commit time.
The space before **HEAD** shows a salmon `↓` when a local branch is behind
or has diverged from its upstream. The pickers share a background `git fetch --all`
and a bulk tracking check. Opening a picker refreshes results older than
60 seconds. Remote and detached rows stay blank.

Press `P` in `wo` or on **Local** in `wb` and `wn` to fast-forward the
selected branch from its upstream. Forge skips dirty checkouts and never
rebases, stashes or creates a merge commit. Branches without a checkout
update without switching your current branch. Lowercase `p` still pins.
`◉` pulses during the pull. If Git cannot proceed, the dialog explains
why. Press `y` to dismiss it.

The PR column reserves 30% of the picker width even when empty, so other
columns stay in place as titles load. A green `` marks open PRs and a gray
`` marks drafts. **Remote** shows only these two states.

For local branches without an open PR, Forge shows the newest merged
(``, purple) or closed (``, red) PR whose branch name and original tip
match the local HEAD. This includes squash merges. The upstream arrow
can appear alongside any PR state.

`wo`, `wb` and `wn` share one background lookup for all open PRs in the
repository. They display cached results immediately and refresh on open
after 60 seconds. Failed requests keep the last results. Status still checks
the current branch separately, including closed PRs.

Checkouts with a matching WezTerm workspace appear first, directly
below the column headers. When both groups are visible, a blank row and an
**Inactive** heading separate them. Forge starts the WezTerm lookup alongside
the Git read. If Git finishes first, the picker waits up to 100 ms to show
the groups together. When a pane has
no working directory, Forge uses the exact workspace
name (for example, `ferrous:main`) unless another pane reports a conflicting
path. Each group shows pins first, then recent commits.

Use these keys in the worktree picker.

| Key | Action |
| --- | --- |
| `/` | Search by branch, path, revision, upstream or commit subject. |
| `p` | Pin or unpin the selection. |
| `A` | Archive the checkout or restore it from the archived list. |
| `Ctrl-a` | Switch between the regular and archived lists. |
| `J` | Review removal of the selected worktree and optionally its local branch. |
| `G` | Toggle the selected checkout's PR Overview preview. Moving to another checkout restores the usual preview. |
| `Enter` | Open the selected checkout, even while previewing its PR. |

Forge remembers pins and archives locally by checkout path. Archiving leaves
files and workspaces untouched. `J` asks once even for a clean checkout.
Review the listed paths and press `y` to remove just the worktree, `b` to
also delete its local branch, or `n` to cancel. Detached worktrees have no
branch to delete. Git also removes ignored files in the directory.
Save any editor buffers first. After confirmation, Forge closes the matching
WezTerm workspace before asking Git to remove the checkout. This stops jobs
and can discard unsaved edits in other panes. Closing panes requires the
WezTerm CLI. If Forge cannot verify or close the workspace, it leaves the
checkout intact. If Git then refuses removal, closed panes stay closed.

On opening, Forge selects the checkout's Neovim pane, opens an editor
tab if needed, or creates a workspace named `repo:branch`. Detached workspaces
use the checkout path. Both commands keep the original editor, unsaved buffers
and working directory intact. When Nushell is available, Forge starts Neovim
inside it. Quitting Neovim returns to a shell in the worktree and keeps the
workspace open. Without Nushell, Forge launches Neovim directly and WezTerm
can close the pane when Neovim exits.

Copy [forge_worktree.lua](../../../../wezterm/forge_worktree.lua) next to
`wezterm.lua`. Add this line after any environment settings and before
`return config`:

```lua
require('forge_worktree').setup(config)
```

Reload WezTerm and start Neovim in a new pane. The module enables native
pane discovery, launch and focus without replacing other environment settings.
Older panes use the CLI. Without the handler, switch workspaces manually.

Forge switches to a new pane as soon as WezTerm creates it. The original
editor still checks that Neovim starts and reports a failure there if it
does not confirm within five seconds. A failure can leave the new pane open.
Use `:ForgeStartupLog` in the original editor to inspect `worktree.*` timings.

Set your default branch prefix in `/config` → **Worktree**. Press Enter to
edit and Enter again to save. Clear the field for no prefix.

For repository overrides, edit `.forge/config.toml` beside `.bare`, not in
the branch being checked out. This is trusted configuration: `setup` runs
with your editor's permissions. Each supplied value replaces the corresponding
Lua repository setting. Terminal `layout` stays in Lua.

```toml
[worktree]
default_branch = "main"
branch_prefix = "team/"
setup = ["pnpm", "install", "--frozen-lockfile"]

[worktree.symlink_paths]
".screenshots" = "screenshots"
".forge" = ".forge"
```

After copying files, Forge links each top-level checkout name on the left
to the existing directory under the shared root on the right. It uses
directory junctions on Windows. An existing link to the same target is
reusable. A missing target or conflicting destination stops setup.

Set defaults in your Neovim configuration. Each entry applies to every checkout
of that exact repository. All settings are optional.

```lua
require("forge").setup({
  worktree = {
    repositories = {
      ["D:/code/ferrous"] = {
        default_branch = "main",
        branch_prefix = "mmgeorge/",
        copy_paths = {
          "Cargo.lock",
          "target/debug/build",
          "target/x86_64-pc-windows-msvc/debug/build",
          ".bin/mcp",
        },
        setup = { "python", "~/Developer/tools/setup-ferrous.py" },
        layout = {
          { title = "main", panes = { { direction = "Bottom", size = 0.25 } } },
          { title = "tools" },
        },
      },
    },
  },
})
```

`default_branch` accepts a branch name or a full ref such as
`refs/remotes/origin/main`. If a configured name is missing or ambiguous,
choose a base explicitly. Without `branch_prefix`, the prompt uses the
branch prefix from your **Worktree** preference.

`copy_paths` is optional. **Forge copies nothing by default.** After Git
creates the checkout, `wn` or `wb` copies the listed files and directories to the
same relative paths before running `setup`. The source is the registered
`main` checkout, falling back to `trunk` then `master`, regardless of your selected base.
If none is checked out, Forge skips copying. It also skips missing sources
and existing destinations. `wo` never copies files.

Use literal checkout-relative paths. Forge rejects traversal, Git metadata
and links. It copies directory entries in parallel and preserves file
modification times. Avoid building in the source checkout during the copy.
Each path appears only after its copy finishes. On failure, retry to copy
the remaining paths without recreating the branch. To see elapsed time,
look for `worktree.copy.complete` in `:ForgeStartupLog`.

`layout` describes tabs for a newly opened workspace. The first tab runs
Neovim. Extra tabs and splits start `cmd.exe` on Windows or `/bin/sh` on
macOS. With no layout, Forge opens a single editor pane. Existing workspaces keep
their tabs and splits.

`wn` and `wb` run `setup` only for new checkouts, before opening the editor.
Forge runs the argument list directly in the new checkout. It expands leading
`~/` in roots and arguments and inherits the editor environment.
Unconfigured repositories skip setup.
The command receives these additional variables.

| Variable | Value |
| --- | --- |
| `FORGE_REPOSITORY_ROOT` | Canonical directory containing `.bare` |
| `FORGE_SOURCE_WORKTREE` | Checkout shown in Status |
| `FORGE_WORKTREE_PATH` | Absolute path of the new checkout |
| `FORGE_WORKTREE_BRANCH` | Local branch name without `refs/heads/` |

If setup fails, inspect the diagnostic and confirm the retry to run just
that command again. If opening fails, use `wo` to retry. Forge leaves the
branch and checkout in place. It never prunes stale registrations.

### Stashes

The **Stashes** section appears when the repository has a saved Git stash and
starts folded. Press `Tab` to expand the section, then press `Tab` on a stash to
show its staged and unstaged changes inline. Press `Tab` on a file to show its
diff. Saved new files appear under **Unstaged changes**.

| Key | Action |
| --- | --- |
| `<Enter>` | Make the stash under the cursor active |
| `Z` | Move a file, hunk, or Visual selection of changed lines into the active stash |
| `z n` | Name a new active stash |
| `z a` | Apply the stash under the cursor and keep it |
| `zp` | Pop the stash under the cursor |
| `J` | Archive an agent thread, or confirm and drop the selected stashes on stash headings |
| `j` | Use Discard to drop the stash under the cursor or a selection of stash headings after confirmation |
| `z u` | Move a file, hunk, or Visual selection from an unfolded stash into the checkout |

The active row shows `[active]`. If there is no active stash, `Z` opens the Forge
picker to choose or name one. The first transfer into a named stash saves a Git
entry. Every later transfer updates that entry. An overlapping change can
prevent a transfer, so Forge reports the conflict and preserves the original work.

Apply and pop restore the saved index as well as the working tree. A successful
pop removes the stash. If applying it leaves conflicts, Status shows them and
keeps the stash available.

### Diff questions

Press `A` on a changed line, a diff selection, or a loaded file heading to open
a discussion. Select an active Harness session first. `Ctrl-S` sends the prompt
and its captured source to that session, using its current model and permissions.
Ask a question or request edits through the same composer. Forge does not fork
the session or grant writes. If sending fails, the draft stays open. Press `Esc`
to dismiss a draft.

The composer shows the selected file and line range, for example
`Ask · source.rs:12-14`. Press `A` on a card to reply in the same thread.
Switch active sessions to send a reply to a different agent. An expanded card
shows only the exchanges linked to it, not the receiving sessions' other turns.

Press `J` on an AI thread, including a folded heading or reply, to archive
that thread without stopping any running turn or archiving a Harness session.
Legacy AI discussion links are no longer shown in reviews. Their messages
remain in Harness history.

Restored discussions start collapsed. Press `Tab` on a card to load its
questions and answers, or `A` to continue the discussion. Select text in a card
and press `A` to prefill the draft with an editable quote. When the selected
new-side rows are contiguous in one live file, the discussion also sends them
as a `Selected source:` linked fence, so a suggestion can target those lines.
Forge uses the selected file's language to highlight the
suggestion diff. Press Enter or `.` on the `suggestion` heading or any diff row to open
`Replace code and save?`. Press `y` to save the change and refresh Status
or `n` to cancel. Status refuses the edit if the target buffer has unsaved changes.
Wrapped lines in the preview stay intact in the saved file.
Use `W` inside the preview to select and copy lines with their diff gutter.
The card border stays out of the copy. `v` and `V` select the text alone.
Expanded cards show
the discussion's elapsed time, successful and total tool calls, and the current
thought when enabled, as in `Working · 2s · 1/2 tools · Thinking through the problem`.
An interrupted exchange
without an answer keeps its prompt and shows **Interrupted**. Threads follow
selected lines through edits, staging and unstaging while
the worktree stays on the same commit. Folding a file or hunk hides its
cards. Reopening it shows them at the same source lines. If an edit removes
the selection, the card follows the nearest surviving line.
If the file leaves the diff or the
base commit changes, the discussion remains available in Harness history.
Forge keeps the reviewed file in its private checkpoint store. Threads on
identical content share one copy.

Press `Enter` or `.` outside a suggestion to open the discussion, even while
the answer is streaming. Forge jumps to the selected question or answer
when it has a visible row. Otherwise the timeline stays open at its current
position. On a working row, the same keys jump to that
exchange's activity heading. If the exchange is still queued and has no
heading yet, Forge focuses its prompt. Forge reuses an open tab and resumes the discussion if it needs to
open the session. If another editor holds the lease, Forge shows the saved
transcript. Jump again after the lease is released to resume in the same tab.
Use the timeline's jump-back command (`,` by default) to return to the source message.
Discussions start read-only. Their workspace access can be changed through the
normal session permission controls.

Diff card headers show the filename and original line or range, such as
`Diff • worker.rs:42-47`.

When you expand a diff, Forge keeps the heading under your cursor on the same
screen row where space allows. Loading more lines preserves your current
position in each split. In a live timeline, expanding an edit takes priority
over following output that arrives with it.

File rows in ForgeStatus, Plan Review's Viewed and Unviewed Changes, and PR Review
shorten long paths as you resize the window. They keep the filename and nearby
directories, with room for change counts. In very narrow windows the decorations
give way to the filename. File actions still use the full path.

ForgeStatus file rows, file-specific comparison labels, and single-file discard
confirmations show paths relative to the editor cwd in the window that opened the view.
Git actions continue to use native file identities and repository paths.

Unfolding an unloaded file keeps its heading visible until the first diff chunk has
syntax colors and hunk context. A syntax failure reports the error and still shows the diff.
An expanded editable file's heading counts the additions and removals in Forge's loaded
comparison. Those counts can change when matching by declaration exposes moved lines.

LFS files show a muted `lfs` label instead of line counts. Expand a locally
available text payload to review its changes as one group. `S` and `U` on that
group act on the whole file. Discard works on whole files and sections.
Visual line writes remain unavailable. Previews never download missing objects.

Expanding a binary file shows its before and after sizes in decimal MB, the
size difference, and the percentage change when the original size is nonzero.
The same row applies to ordinary Git blobs and LFS payloads.

Completed stage and unstage actions invalidate the native Git index cache before
settlement. Files retain their settled section even when the replacement index has
an older timestamp, without restarting Neovim.

For example, `:ForgeFileRevision README.md HEAD` opens the committed README.

Run `:ForgeDiffBeforeAfter` from a fixture checkout to review pairs such as
`case.before.rs` and `case.after.rs`. Forge searches the current Neovim working
directory recursively and pairs files in the same directory with the same
stem and extension. Names ending in `.before` and `.after` work too.
Unpaired files, symbolic links and Git metadata are skipped. Use the file
headings to open each comparison and the usual diff controls to inspect it.
Forge reads the saved files as UTF-8 and lists identical pairs as unchanged.
Paired files open with compact context and inline replacements. Removed fragments
appear struck through. Press Tab on a replacement to split it into original and
revised rows, then press Tab again to recombine them. A note identifies changes
to the final newline between nonempty versions.

For integration examples, pass the baseline recorded in the case notes,
such as `:ForgeDiffBeforeAfter fc98d1a6`. This opens the repository comparison
against the saved tracked worktree, including staged changes. Add new
integration sources to the index if they should appear in that comparison.
Revision arguments use the shared revision completion source. File-specific
commands complete the file argument before the revision argument.

Opening a file from ForgeStatus with `.` or `<CR>` uses the Status window by
default. Press `,` to return to the diff. Set
`status_open_target = "tab"` in `require("forge").setup({ ... })` to open files in
a new tab. The default is `status_open_target = "buffer"`. Working-tree files
keep their own line-number settings when opened from Status or Harness.

In **Ignored changes**, ForgeStatus labels untracked files `New` and tracked files
deleted from the worktree `Deleted`.

## GitHub authentication

Run `:GithubAuth` to check the active account on each host known to GitHub CLI.
Use `j` and `k` to select a row. Press `Enter` on **Add host** and type a
hostname to start browser sign-in with SSH. GitHub CLI stores the credentials.

`✓` means the account has `repo`, `read:org` and `read:project`. `!` marks
missing or unverifiable scopes. Press `Enter` to refresh permissions or to
sign in again on a `✗` row. The picker rechecks hosts after authorization.
Press `r` to recheck manually and `q` or `Esc` to close.

If an environment variable supplies the token, `Enter` opens the host's token
settings instead. Update the token or remove the override and start Neovim
from a fresh shell before refreshing CLI permissions.

## GitHub pickers

Each picker shows a read-only issue or PR Overview above the list. Issue
previews show the description and indexed metadata. Opening an issue loads
the latest discussion and editable project fields from GitHub. Wide previews
show metadata on the right. Narrow previews keep it below the title. Move
the selection to preview another document. Press `Enter` to open it or `q`
to return to the original buffer.

If saving a project edit loses confirmation, refresh the document. Forge checks
whether GitHub applied the edit. If the remote value still matches the original,
the edit stays staged for an explicit save. A conflict keeps your local edit
available for review.

| Keys | Command | Initial list |
| --- | --- | --- |
| `oni` | `:GithubIssue` | Synced open issues in this repository |
| `onr` | `:GithubReview` | Open PRs requesting your review across repositories |
| `onp` | `:GithubPR` | Your open PRs in the current repository |

In both PR pickers, `Tab` switches between **Current** and **All Repositories**.
`onp` starts in **Current** and `onr` starts in **All Repositories**.
**Author** follows **Activity** in **Current**. **All Repositories** inserts
**Repository** between **Activity** and **Author**.
In issues, `Tab` switches between **Current** and **All Repositories**.
The latter searches across repositories for open issues involving you. Press
`/` to search. In **Current**, `oni` searches titles across all synced open
issues and loads 100 results at a time as you scroll. For example, `pea har`
matches “Pear harvest”. If there are no word-prefix matches, Forge tries
the letters in order. Labels and descriptions do not affect title matches.
**All Repositories** searches the loaded GitHub results.

The first SQLite sync rebuilds the index from GitHub without importing or
deleting the old cache. It indexes open issues. If interrupted, it resumes
at the last committed page with its saved count. The spinner shows
**Syncing Issues** and the count when known. Later syncs check recent
changes to both open and closed issues. For closed issues Forge requests
only the number and update time, so they leave the picker without another
description download. Automatic checks can reuse results for ten minutes.
Run `:GithubIssueSync` to check immediately.

In `oni`, **R** shows the milestone and **C** the comment count. **Type**
shows `feat` or `bug`. Only issues without a GitHub type fall back to labels
containing `feat` or `bug`, in that order. The right side of the header
shows **Filters: On** or **Filters: Off**. Press `Ctrl-f` to edit filters
and `F` to toggle them. Each line adds matches. Conditions on the same
line must all match. For example:

```text
project:org/2 status:"In Progress" priority:High
assignee:fern milestone:"Fall release"
label:bug type:bug
```

In **Current**, project fields on a line must match the same membership.
Quote names with spaces, as in `"Due Date":<2027-01-01`. Use `estimate:>=5`
for numeric comparisons. Project fields reflect the last sync of that issue.

**W** marks an existing worktree whose directory starts with the issue
number. `G` opens it without starting a conversation. Press `O` to choose
a Markdown file from `.forge/issues/actions/` in the matching local repository.
In an open issue buffer, press `<leader>o` in Normal mode for the same actions.
`q` or `Esc` returns to the list or buffer. `Enter` sends the selected prompt
and issue discussion to a fresh Harness session.

Forge reuses the matching checkout or creates one from the configured
default branch, runs normal worktree setup and opens the workspace.
New branch names combine the configured prefix, issue number and a
two-word description, for example `team/72_nest-count`. If the editor
is already open, Forge adds a Neovim tab there. Restart editors opened
before installing this feature once to register their WezTerm panes.

The PR pickers show comment counts under **C**. **CI** shows a green `✓`
for success, a red `✗` for failure and `!` for pending
checks. The column stays blank when there are no checks. **PR** marks open PRs with
`` and drafts with ``. **HEAD** shows only the first seven characters
of the latest commit ID. Search by PR number even though the list omits it.

In `onp` and `onr`, `Enter` opens PR Overview. The first column shows ``
when the branch exists locally, even without a worktree. A red `↓` means
the local branch lacks the PR tip. Press `P` to fast-forward it. Forge
refuses to overwrite local changes or merge divergent branches.

Press `G` to open the branch in WezTerm. Forge reuses an existing checkout
or creates one using the same setup and workspace settings as `wb`. It
looks for a matching GitHub remote in the current directory and configured
worktree roots. For a fork, Forge uses `pr/<number>-<head branch>` so it
does not overwrite a same-named branch in the base repository.

Press `p` to pin or unpin an entry, `A` to archive or restore it, and
`Ctrl-a` to switch between the regular and archived lists. Forge remembers
these choices locally by GitHub host, repository and number. Archiving only
hides the entry in the regular picker list.

Use `:GithubIssue 123` or `:GithubPR owner/repo 123` to open a document
directly. Both commands accept an optional repository before the number.

### Repository notifications

Press `onn` or run `:GithubNotifications` for conversations you participate
in or were mentioned in. Use Tab and Shift+Tab to switch between **Issues** and
**Pull Requests**, including while searching. The picker remembers each tab's
search and selection. In the list, the arrow and bracket keys also switch tabs.
The first column shows unread (`●`) and read (`○`) threads. Moving through
previews and opening a subject both leave the read state alone.

| Key | Action |
| --- | --- |
| `Enter` | Close the picker and open the issue or PR |
| `Shift+Enter` | Open it in a background tab and keep the picker focused |
| `Space` | Mark read on GitHub or mark unread locally |
| `p` | Pin or unpin this notification locally |
| `a` | Mark the thread Done on GitHub |
| `A` | Switch between the inbox and Done threads |
| `U` | Unsubscribe from the conversation on GitHub |
| `b` | Open the subject in the browser |
| `R` | Refresh the current list |

Unsubscribing leaves the thread in the inbox. Mentions or repository
watch settings may still generate notifications.

## Editing GitHub issues and pull requests

Press `opr` in ForgeStatus to open PR Overview. Use `<leader>r` to
switch between Overview and Review. On a protected Overview row, `or` also starts Review.
Use `:GithubReview` to pick a PR that requests your review. From a pinned window,
such as the Harness composer, Forge opens PRs and issues
in a separate tab. Issue tabs show `i:<title>` and PR tabs show `pr:<title>`.
Like `ai:` tabs, each shows up to 16 characters after the prefix.
Closing an issue with `q` keeps unsaved edits for reopening.
PR Overview, Review, and issues appear as `pr-<number>`, `review-<number>`,
and `Issue:///<document>` in the buffer list. The issue winbar shows `Issue #<number>` when there is room beside the
command hints.

Issues and PR Overview keep the title and conversation on the left. The
borderless right pane shows each field name above its value. It starts with
Status for issues and Head for PRs. Use `]e` and
`[e` to move between editable fields across panes. Press Enter on a name or
value to open its picker. Saving from either pane saves the document.
Picker previews show the same header layout and project fields.
An asterisk marks fields and messages awaiting sync. It stays visible on
unpublished review drafts and disappears when GitHub confirms the change.
The sidebar takes 20% of the available width up to 24 columns. Fields move
back above the conversation when the left pane would have fewer than 60 columns.

Press Enter anywhere on a header row, including its name, to open the input
picker at the value column. Title opens with the current text ready to edit.
For the other fields, type to filter. Move with the arrows or `<C-n>` and
`<C-p>`. Escape enters Normal mode, where `j` and `k` or `t` and `s` move
through results. Press `/` to resume filtering. Cancel with `<C-c>` or
with `q` or Escape in Normal mode. In a choice list, press `p` in Normal mode
to pin or unpin the highlighted option. Pinned matches appear first. Forge
remembers pins locally per repository and field, even if you cancel the picker.

Enter saves a title, status, milestone or PR base branch to GitHub immediately.
Choose No milestone to clear it. For labels, assignees and PR reviewers,
Enter toggles the highlighted item. Selections survive filtering. Press
`<C-s>` in the picker to save the checked items. For assignees and reviewers,
check the names and press `y` to confirm or `n` to leave them unchanged.
Each picker saves only its own field.

The Projects row shows assigned project names. Press Enter to toggle projects
and `<C-s>` to apply the list. Each selected project's inputs appear below.
Press Enter on a field to choose options or an iteration, or enter text,
a number or a date (`YYYY-MM-DD`). Clear a value by leaving it blank or
clearing its selection. Confirming the input saves it to GitHub. With
GitHub CLI, `read:project` permits viewing. Writes require `project` access.

Press `E` to edit your GitHub comment or the issue description. Press `A`
in an issue or `C` in PR Overview to compose a new conversation comment.
Press `<C-s>`, `:w` or Enter in Normal mode in the composer to publish.
If another comment arrived while you were writing, press `y` to post anyway
or `n` to continue editing in the same composer. Forge checks again before posting.

In issues, the description starts a single Markdown thread.
Use `y` and `z` for the next and previous message. You can fold the issue
description independently of its replies.
If delivery is uncertain, check GitHub before resolving it with `<leader>R`.
Use `J` to dismiss a retained local copy after checking delivery.

In PR Overview, edit Description directly as Markdown. Head and
Activity are read-only. Active Review keeps PR metadata protected.

Use `<C-s>` or `:w` in the document to save direct Markdown edits or retry
remaining unsynced fields.
GitHub checks permissions on write.

The default leader here is Space. These commands work from a field.

| Keys | Action |
| --- | --- |
| `]e`, `[e` | Move to the next or previous editable field |
| `b` | Browse on GitHub |
| `<leader>gp` | Preview the issue description |
| `R` | Refresh the document |
| `<leader>R` | Resolve an uncertain write |
| `<leader>r` | Change PR view |
| `?` | Show commands |
| `q` | Close the document |

The editable PR and issue descriptions render as Markdown: heading markers,
emphasis delimiters, and fence lines are hidden. The row under the cursor shows
its Markdown source, so edits always act on the text you see.

GitHub comment boxes fill the available text width. Press `Tab` on an issue
or PR comment to replace its body with `...`. The header and other comments
stay visible. Press `Tab` on `...` to restore the body. AI discussions still
fold as a whole. Press `Enter` on an
editable GitHub comment to open its inline editor. In a started review, press
`C` on a pending comment to reopen its composer.

In GitHub documents, press Backspace in Insert mode
immediately after a completed `#` issue number or `@` mention to delete it in
one edit.

## Pull request review

Selecting a PR from `onr` or `onp` opens PR Overview (`pr-<number>`), even if
you previously reviewed that PR. Start Review (`<leader>r`) switches it to the
diff and renames it `review-<number>`. The header shows the PR,
base and head revisions, and the number of GitHub draft comments and replies.
Use `S` and `U` on a file, hunk, or Visual selection to move changes between
Unviewed and Viewed. `A` sends a private discussion prompt to the active Harness
session. `J` on a private discussion archives the thread, not its session.
The draft count and the submitted GitHub review never include those discussions.

Drop a PNG, JPEG, GIF or WebP file into an issue or PR description, comment editor or review summary. A terminal paste of a single absolute image path works too. Forge inserts Markdown with the filename as editable alt text. Graphics-capable terminals show a local preview. Non-PNG previews require ImageMagick or FFmpeg.

Keep the file unchanged until you confirm the composer, save a direct edit or submit the review. Forge uploads to GitHub.com and replaces the local reference with the hosted URL. This requires [push access](https://docs.github.com/en/github-cli/github-cli/attaching-files-with-github-cli). Remove the image tag to skip the upload. If you reopen a draft after restarting Neovim, replace any remaining `forge-image://` tags by dropping the files again.

| Key | Where | Action |
| --- | --- | --- |
| `C` | Review | Open the composer on the selected diff rows, a saved draft card, or a published thread. Saving stores the comment or reply as a draft. |
| `C` | Overview | Compose a conversation comment. Confirming publishes to GitHub immediately. |
| `J` | Review | Archive an agent-only thread or delete the selected review draft. Walkthroughs and published comments stay in place. |
| `cc` | Review | Open the final comment editor. `Ctrl-S` saves the draft locally. `Esc` returns to the diff without submitting. |
| `<C-s>`, `J` | Overview | Save or delete your published GitHub comment. PR title, description, and reviewers stay editable. |
| `<leader>gc` | Overview | Switch to Review and open the composer at the published thread. |
| `oY`, `oN`, `oC` | Review | Approve, request changes, or comment. Confirm with `y` to send the saved final comment and inline drafts. `n` keeps the draft. |
| `gB` | Any | Resolve a submission whose outcome is unknown. |

After you confirm a verdict, Forge records the submission before it contacts GitHub. A confirmed review clears the summary and draft cards. A rejected review unlocks the intact draft and shows the reason. An unknown outcome keeps the draft frozen until `gB` resolves it, including after Forge restarts. Other pull requests stay editable.

## Pull request walkthrough

A walkthrough is an ordered set of review comments that a Harness session writes for a
pull request. Each comment appears as a read-only card beneath the declaration it
describes in the pull request view, in both the overview and a started review. The
cards are local reading aids. Forge never posts them to GitHub.

| Key | Action |
| --- | --- |
| `ow` | Ask the active Harness session to write the walkthrough |
| `z` or `]w` | Jump to the next walkthrough comment |
| `y` or `[w` | Jump to the previous walkthrough comment |

`ow` requires an activated Harness session. The request queues as an ordinary prompt
in that session, so it appears in the session timeline and waits its turn when the
session is busy. The title bar shows progress such as `Walkthrough: Writing`. Forge
checks the answer against the pull request. A comment that names an unknown file or a
declaration the diff does not change goes back to the session for correction, twice at
most, before Forge reports the rejection. Generating again replaces the walkthrough.

Starting forward goes to the first comment, and starting backward goes to the last.
Comments follow the order the session wrote them in, so a jump can return to an earlier
file. A jump loads the file's diff when needed, opens the folds that hide the card, and
places the cursor on it. With the cursor inside a card, navigation starts from that
card. The title bar shows the position as `Walkthrough 2/7`.

Forge stores the walkthrough with the pull request's local review draft, so it returns
when the pull request is reopened. It describes one head commit. After the pull request
receives new commits, the title bar shows `Walkthrough outdated` and the cards stay
hidden until you generate it again.

Press `A` on a diff line or walkthrough card to send a private prompt to the
active Harness session. Press `A` on an AI thread to reply using the active
session. `C` still writes human review comments, and AI threads are never
submitted to GitHub.

A card follows the row that ends its declaration's signature. When the diff does not
show that row, the card follows the declaration's heading in **Semantic** presentation
or the first hunk that touches the declaration in **Full** presentation. A comment on a
whole file follows the file's first diff row. **Public** visibility can hide a private
declaration's rows, and a jump to such a comment reports that it has no row in the
displayed diff.

## Diff controls

A combined replacement shows both line numbers. Removed text appears inline with strikethrough, while copying the revised line yields only the new source. Splitting exposes the original lines and keeps their separate navigation targets.

Rendered hunk headings show `@@ +added -removed`. Counts exclude unchanged
context, including folded lines. Raw Git patch text keeps its original ranges.

Status, branch comparisons, PR and commit reviews, walkthrough review excerpts,
and saved timeline diffs start with **Full** presentation and **All** visibility.
The controls apply to the owning document across its windows.

| Key | Control | Values |
| --- | --- | --- |
| `<leader>v` | Declaration visibility | All / Public |
| `<leader>x` | Diff presentation | Full / Semantic |
| `<leader>w` | Context around source edits | Enclosing syntax (default) / three unchanged lines on each side |
| `<leader>u` | Status and BranchDiff matching | Tree-sitter / line by line |
| `<leader>N` | Highlight changes to references after a rename in Status and BranchDiff | Hidden by default / Shown |
| `<leader>i` | Imports in Full and Semantic diffs | Hidden by default / Shown |
| `<leader>a` / `<leader>r` / `<leader>m` | Additions / deletions / modifications | Show / Hide independently |
| `<leader>c` | Source comment lines, including documentation | Show / Hide |
| `<leader>t` | Type aliases and interfaces | Show / Hide |

Change categories, comments and types start visible. Source-backed Full and
Semantic views filter the underlying edits. A declaration with no surviving
edit disappears even if the unfiltered outline labeled it modified. In Full view,
token edits on paired lines count as modifications. Unpaired inline insertions
and deletions count as additions and removals. Hiding comments leaves code with
trailing comments visible.

File counts describe the original changes. Status hides a file when none of
its edits match the active change filters. If you hid additions, press
`<leader>a` again to restore new files. Use `<leader>r` to restore deleted
files after hiding deletions. These display filters do not alter the files
or Git index.

**Tree-sitter diff** in `/config` → **System** → **Display** sets the default
for new Status and BranchDiff documents. It starts on. Press `<leader>u`
to switch the current document and its linked comparisons without
changing the default. The control works in Full and expanded Semantic bodies.
Use line matching to inspect formatting alongside content changes.
Structural context includes the binding declaration above changed properties
of a JavaScript, TypeScript or TSX object literal.

In Full / All, Tree-sitter hides an unchanged JavaScript, TypeScript or TSX
method reordered within its class when its attached comments also match and
the move occupies separate deletion and insertion hunks. Press `<leader>u`
to review the move line by line. Whole-file actions include the move.

Forge highlights renamed declarations and their uses by default. Enable
**Hide rename references** under System → Display to reduce repeated
highlights in Full / All Tree-sitter diffs, including `:ForgeDiffBeforeAfter`.
When Forge can match a reference to that declaration in both versions of the
same file, it shows the new name without highlighting the rename again.
Other edits on the line and uncertain matches stay highlighted. Press
`<leader>N` to switch the current document and its linked comparisons.
This changes only the display. Git hunks and staging targets stay the same.

**Highlight diff delimiters** in the same Display settings starts on.
Turn it off to hide emphasis on delimiter-only changes in new Status and
BranchDiff views. The lines, hunk headings, counts and staging targets
stay available even when the only change is a comma.

In Status and BranchDiff, press Tab anywhere on a combined modified line (`~`)
to show the original deletion above the addition. If the change combines several
original lines, the split shows them in source order. Splitting a bracket also
separates its visible matching bracket without expanding the whole block.
An unchanged closer keeps its context styling and shows a line number on
each side's own row. Press Tab on either side to refold the replacement.

Opening a Semantic declaration explicitly loads its body before revealing it.
For automatically opened declarations, `Additional source rows are available` means Forge has not
finished loading the expanded declaration's diff. It disappears when the last
page arrives. It is not a source line or an indication that the file changed.

**Detect extractions** starts on in the same settings. In Full / All with
Tree-sitter enabled, Status and BranchDiff can recognize a multiline initializer
that moved into a new helper in the same Rust, TypeScript, TSX or JavaScript file.
A struck-through `<inline>` marks the old expression. Press Enter or `.` on
the marker, or `gd` on the call, to jump to the helper's name. Forge compares the moved
body there and highlights new statements as additions. A selectable label such
as `↳ extracted L143–153`
starts in the gutter above the helper and its documentation. It uses the same colors and
cursor highlight as an expandable gap. Press `.` or Enter on the label to
return to the call or the first line of the expanded original.

Standalone comments directly above a statement or declaration follow it
when they share its indentation and scope. A blank line breaks the attachment.
For paired single-line comments, Forge compares the wording inside `//`,
`///`, `/* … */` and `/** … */` and keeps the new markers visible.
Forge compares the comments at a moved owner's destination. When an extraction
collapses, the original comment collapses with it if the deletion belongs
only to that extraction. Expand the call to see the original wording.
Ordinary deletions and independent comment edits stay visible.

**Stage and unstage include all linked edits while the call is collapsed**, even
when you select a single line in the helper. Press Tab anywhere on the call to
show the original above it and select the edits independently. Press Tab again
on the call or any line of the expanded original to collapse it.
Turn off **Detect extractions** to open new views with the
ordinary diff.

Forge matches statements across line breaks and intervening blank lines.
For example, when a return value changes from a call to a variable,
Tree-sitter keeps `return` visible once and highlights the two values.
When either version of a matched statement fits on one line, Forge can show
edits inline across the new layout. For example, expanding a reducer can
show the rename on the first row and the changed calculation on its own
`~` row. Replacing a multiline
callback with an unmatched call shows the old block and the new line separately. A reformatted
call keeps its new layout, with green highlights on new tokens such as a
trailing comma. Blank lines between additions or between deletions share
their background. Other blank lines stay neutral. Braces around preserved code get
inline highlights. When an entire block is added or deleted, its standalone
delimiters share the block's background, including the last line.
These rows retain their change filters and staging targets. New
content such as a property or operator gets `+`. **Selecting a row in a reflowed
statement for a Visual write selects the whole matched statement**, including
its original lines. Switch to line matching for finer raw selections.

In syntax-aware inline diffs, a paired Rust, JavaScript, TypeScript, or TSX
code line that only changes indentation appears once at its **new indentation**.
Forge does not insert the old spaces as struck-through text.
If the code changes too, the row keeps its modification marker and token
highlights at the new indentation.

When disabled, for other formatting-only edits, or when syntax matching cannot
establish a correspondence, Forge highlights changed text in lines that share
a recognizable name or enough words in order. An extra insertion or deletion
can shift the matching line. Ambiguous matches keep just their line backgrounds.
In Status with Full view and All visibility, a matched pair appears once at
the new line's position. Content edits, including token insertions and deletions,
use a yellow `~` row with both line numbers. Red struck-through text shows what
disappeared and green marks added text.
In Status and BranchDiff, search and selection include the struck-through text.
Inline pairs appear in source order. Unmatched deletions following a paired
function header stay below that header. For a multiline signature, Forge can
also pair the final signature rows of the same callable when that pairing does
not conflict with another line match.

Press Enter or `.` on a code row in Status, BranchDiff or a local PR review
to open the working file. This also works on deleted rows and removed tokens.
Forge uses the recorded position even when the file has changed. If the line
or column is past the end, Forge jumps to the closest available position.
If the file is missing, Forge shows a warning and leaves the diff open.
Press `,` to return to the diff.

Copies made with `v`, `V`, or `W` wrap the selected deletion in
tildes, for example `~<inline>~`. A normal `yy` copies the new source.
Visual staging selects both sides
of the pair. The modifications filter controls the entire row.

With a change, comment, or type filter active, Status and BranchDiff check
collapsed files for matching edits without opening them. Pressing `Tab` while
that check is pending remembers the open request. A nonmatching heading
disappears without displaying context or gap arrows. A read error leaves the
file listed. Opening a view without those filters starts no file-matching pass.

Configure these keys through `keymaps.diff.toggle_tree_sitter_diff`,
`keymaps.diff.toggle_rename_references`, `keymaps.diff.toggle_visibility`,
`keymaps.diff.toggle_presentation`, and `keymaps.diff.toggle_imports`. Harness binds visibility and presentation in the transcript, leaving
the composer available for editing.

### Reveal unchanged lines

A dark band shows how many unchanged lines remain hidden. Move onto the
band in Normal mode and use the open or toggle command. Each press reveals
up to ten more lines. The band disappears when the count reaches zero.

| Gutter | Enter (open) | Tab (toggle) |
| --- | --- | --- |
| `↑ 22` | Show the ten lines just below the band | Same |
| `↓ 8` | Show all eight lines just above the band | Same |
| `↑ 36 ↓` | Extend the upper hunk downward | Extend the lower hunk upward |

Both ends share the count. The original hunk headings and changes stay
separate. Switching between Full and Semantic keeps their expansion choices
separate. Saved diffs use captured source only. A passive omission without
arrows cannot expand.

### Declaration visibility and presentation

With compact context off, Full view can show the enclosing class and method
above a body edit even when their signatures are unchanged. Other languages
can show a section heading, selector, or configuration key. Compact context
limits surrounding lines to the immediate neighborhood of the edit.

Semantic presentation shows declaration signatures. A `~` marker also identifies
body-only edits. Folded sibling declarations keep a blank line when the source
separates them. A documented sibling also has a blank line before its comment
block, even when the declarations are adjacent in the source. This spacing stays neutral even when the blank line was added
or removed. Full view still shows the underlying edit. Attached documentation and decorators stay in the declaration
heading, with line numbers and diff colors for their own source rows. Full/Public and expanded Semantic hunks show enclosing context
for visible edits, such as the callback containing a changed statement or
the TypeScript type alias containing a changed field.
Classes and implementation blocks open by default so their changed members
are visible. TypeScript interfaces, methods, and field initializers start
collapsed. Interface properties are details, not separate headings. Expand the
interface to see them. Adding and removing a property use the same rule.
Full and Semantic views hide recognized imports, their attached comments, and blank lines between them by default. In Status and BranchDiff, expanding a file whose only changes are imports shows them when no other filters are active. Use `<leader>i` to show or hide imports explicitly. A blank line between a comment and an import leaves the comment visible. Semantic view also omits decorative section banners.
Press `<leader>i` to see import lines in their source positions, without an extra heading.
Unfold the declaration to
read its source diff. TypeScript classes start open, with method headings at
their source indentation. When the diff starts at a declaration's signature,
the first source row doubles as the expanded heading. Imports, grouping comments, and module-level statements
appear between declarations in source order when they change. Nearby unchanged
declarations do not appear just because they share a diff hunk. When filters
hide declarations, the outline keeps at most one separator between surviving
entries and none before the first or after the last. A property
keeps its attached comments. When an attached comment changes, the field opens
to show the edit with the property line as context.
PlanReview starts with All declarations and hides tests and imports.
It supports Semantic presentation only. Its unfolded declarations contain
the saved Change or Algorithm. Plans store no Calls, Constructs, or Accesses, so
unchanged functions show only their signatures.

Public visibility retains unclassified source changes. If there are no declaration
headings, a fallback label identifies those rows. Unsupported syntax or unavailable historical source cannot silently remove
those changes. Saved timeline diffs use captured checkpoint sources, and opening
their source view preserves that historical comparison after worktree edits.

## Generated commit messages

During a merge, **About** shows the subject Git prepared for this worktree.
Forge skips automatic AI generation, even after you resolve all conflicts.
`cc` opens a local draft immediately, even while staging is in progress.
Its footer shows the staged and unstaged files visible in Status when the draft
opens. Untracked files appear under **Changes not staged for commit**.
During a merge it starts with the worktree's full `MERGE_MSG`. Press `Ctrl-A`
only if you want an AI rewrite. `Ctrl-C Ctrl-C` queues the message and takes
you straight back to Status. Earlier staging goes into this commit and later
staging waits for it. Forge doesn't check the staged files again before
committing. Git's hooks still run and can change or reject the message.
`Ctrl-Q` closes an unsubmitted draft without touching Git.

Automatic About drafts use only staged changes when any exist. With no staged
changes, they use unstaged tracked changes and untracked files, excluding ignored
files. A partially staged file contributes its staged contents only. Commit-message
generation sends a compact diff to the selected model without progress, waiting, or completion popups. Generation failures
produce error notifications and preserve the existing draft, including edits made while waiting.

Reopening ForgeStatus reuses its cached About draft without checking changes made
while Status was closed. Press `Ctrl-A` in Normal mode to regenerate About from
the current staged changes, or non-ignored worktree changes when nothing is staged.
It cancels any previous About generation and keeps waiting commit editors attached
to the replacement request. Changes detected while the same Status context remains
alive still trigger automatic regeneration.

For a new commit, the editor copies the existing About draft or waits for its in-progress
generation. It does not start another generation. About and the commit editor's first
line show an animated `Generating with <model>` status, including thinking and speed.
The commit editor shows the blank line above the file summary as soon as it opens.
The subject uses normal text and the file headings use the bold white Forge Status style.
The summary uses Forge Status colors for changes and shortens long paths from the left to fit the editor when it opens.
Failures and cancellation restore the previous subject. In the commit editor, `Ctrl-A` cancels the previous
generation request before regenerating from staged changes, or from the latest commit
when amending. Late results from the cancelled request cannot replace the new draft.
Entering Insert mode while generation is pending detaches the editor and removes
the spinner, preserving the current text for manual editing. A request the editor
started with `Ctrl-A` is cancelled. An About request that Status started keeps
running, so About and a later commit editor still receive its draft. `Ctrl-A` can
start generation again explicitly.

Git LFS files are excluded from both the changed-file inventory and compact diff before
Forge reads their content. This applies to automatic drafts, staged regeneration, amend
generation, and pull-request descriptions, including untracked files and renamed LFS
paths. LFS-only changes produce no generation request.

Commit generation uses a fresh temporary conversation through the selected provider.
It supplies no Harness tools and denies permission requests; native tools and hooks
are disabled where supported. It creates no saved Harness conversation and never
resumes a background thread. Each request includes the current diff and the last ten complete
Git commit messages as style examples.

`/config` and `:ForgeConfig` provide a **Utility model** section in **Models** for
one-shot tasks such as generating commit messages and session names. It keeps your
existing Commit provider, model, thinking, and speed choices. Background preferences
seed the initial selection if you have never saved one. Closing the last
consumer cancels unfinished commit generation.

The **Background model** settings and service remain available for future persistent
workflows.

`:ForgeDebugBackgroundTimeline [session_id]` opens a saved Background conversation in the
current workspace without changing the active chat or sending model input. It opens the
most recently active Background conversation by default. Supply a session ID or use **H**
to select an earlier conversation. Use **Tab** to expand rows, **c** for its compaction
configuration, and **q** to close.

`background_provider` sets the Background provider until `/config` saves another choice.

```lua
require("forge").setup({
  background_provider = "codex",
  background_generation = {
    codex = { model = "gpt-6-luna", reasoning_effort = "low", service_tier = "fast" },
    copilot = { model = "gpt-6-luna", reasoning_effort = "low" },
  },
})
```

The context starts with changed files and added/deleted line counts.
Source excerpts retain function signatures. Modified functions include the first 20
changed body lines and two nearby unchanged lines. Added and removed functions retain
only their attributes and signatures. Test functions follow the same rule.
Changed old/new signature pairs appear together. Body lines
stay in original diff order, including inline
callbacks and nested functions. Test/spec files follow other files. Standalone imports
remain in the counts but are omitted from excerpts. Mixed import/code rows and runtime
import calls remain visible. Markdown and plain-text changes retain all
changed lines instead of applying the 20-line limit.

The constructed input is capped at 500,000 UTF-8 bytes. At that limit, further excerpts
stop, including signatures. Files without an included excerpt appear only in the file
list. Omitted ranges within an excerpt show `... N lines (+A -D)`.
Whitespace-only gaps have no marker. A single omitted line is shown directly, even
when the function body would otherwise be hidden, subject to the global byte limit.
Unsupported or malformed syntax uses ordinary diff excerpts rather than signature-aware excerpts.
License files and common dependency lockfiles keep their paths and change counts in the
file list but have no excerpts, including license files with Markdown or text extensions.

## Harness and permissions

Forge stores global permission rules in `$XDG_CONFIG_HOME/forge/permissions.toml`. If `XDG_CONFIG_HOME` is unset, Forge places `forge/` beside Neovim's config directory. If `permissions.toml` is missing, Forge creates it with the default rules.

`Alt+,` and `Alt+.` preview each thinking-level step immediately in the winbar.
Harness applies the final selection after 400 ms without another step, so stepping
through an intermediate level does not restart a running turn twice.
Forge sends one settings change at a time: changes you make while one is being
applied wait and go out together as one change, with the last value of each
setting winning, so a burst of changes restarts a running turn at most twice.
When a running turn restarts, Harness keeps it in the same exchange and reuses
its original input with the new thinking level. If the restart fails after the
change applies, Harness reports that the settings changed but the turn did not resume.

If another editor controls the session you open with `:ForgeHarness`,
Forge opens its saved transcript in a read-only tab. Press `c-r` to try opening
that session again. If the other editor still controls it, Forge loads a fresh
saved transcript. If it has released the session, the live transcript and
composer open in the same tab. Use `:ForgeHarnessNew` to open a fresh session.
Press `?` in the saved transcript for section navigation, recorded usage, and
fork controls when the provider supports them.
In the session list, Enter and Shift-Enter try to open the session live even
when its row shows active. If another editor still owns it, Forge opens the
saved transcript in the requested tab, where `c-r` tries to take control again.
In Normal mode, `f` forks the highlighted session directly.

**Transcript guides** under `/config` → **System** → **Display** is on by default.
Guides run beside continuation lines, wrapped tables, and visible section content. The last gutter
symbol in an exchange curves if it is a guide. A final fold arrow stays as-is. Prompt
guides match the prompt's salmon color. Turning the setting off leaves fold
markers and transcript text unchanged. Inside a session, this changes that
session. Open `/config` from the editor to change the default for new sessions.

Markdown links in the transcript appear in light blue and underlined. Move the
cursor onto a link and press `.` or `Enter`. HTTP and HTTPS links open in your
default browser. File links open in the current window at the linked line.
Markdown file links accept workspace-relative paths and absolute paths, such
as `/home/me/project/src/lib.rs#L42`. Absolute links also accept a line suffix
such as `D:/project/src/lib.rs:42` or `/D:/project/src/lib.rs:42` on Windows.

Agents can also link code excerpts with a fence header such as
`` ```rust src/lib.rs#L42-L48 ``. Include both endpoints, repeating the number
for a single line. Press `.` or `Enter` on verified code to open the source at
the character under the cursor. The header and excerpts that differ from
the file open the range's first line. Paths are relative to the session workspace.

Verified excerpts show source line numbers in the gutter. Forge includes the
enclosing declaration when available. Shaded rows show gaps only inside
that declaration. Press `Enter` to reveal lines from the top of a gap or
`Tab` to reveal them from the bottom. Each press reveals up to ten lines.

Markdown table headers use the body row highlight by default.
Wrapped Markdown table cells occupy real buffer rows. Use normal cursor motion
and Visual mode to select them. A characterwise yank within a single cell joins
its selected continuations in reading order, including the spaces at a wrap.

`Up` and `Down` move through suggestions while the completion menu is open.
With the menu closed, `Up` starts browsing prompt history from an empty composer.
Once browsing, `Up` moves to older prompts and `Down` moves toward the empty composer.
Any other key or leaving the composer ends browsing and keeps the selected prompt as a draft.

Type `$` anywhere in the composer to complete an enabled, user-invocable skill.
Forge sends a `$skill` at the start of the prompt as a structured skill invocation.
An inline `$skill` travels as prompt text.

`/skills`, skill completion, `/instructions` and `/mcp` use the provider's
reports. Saving a preference or importing a resource does not add it to these
lists. A provider may need an open conversation or a first turn before it can
report a catalog. MCP readiness and tool details depend on the provider.

Run `/debug` in the affected chat to open a fresh tab and immediately ask
an agent to reproduce, fix and test a Forge issue. The original chat can keep
working. Add details after the command, for example
`/debug The status split flickers when I steer`, or attach a screenshot.

Forge sends the source session ID, provider, status, time, available exchange
ID and current diagnostic notices along with your description and attachments.
The agent can inspect the original session and its logs when **Session history**
is enabled. The new session uses the same workspace and provider as `/new`.
Normal access rules apply, so a session in another project may lack permission
to edit Forge.

Use `/report bug [description]` or `/report feat [description]` in the main
Harness composer to ask the agent to draft a report about Forge. The agent uses
the current conversation and any description you supply. Its `report_create` call
opens a rendered Markdown review. Press `oY` to save or `oN` to reject the
draft. Close the review with `q` or close its window to return to the
conversation without saving. Give the agent feedback there and it can open a
fresh review with the revised draft.

The tool saves the approved Markdown under `reports/bug/` or `reports/feat/`
in the configured Forge directory and returns the path. It creates new files
only. You can save a reviewed report with project writes off. Approval applies
only to that draft and leaves project permissions unchanged. Review is required
even in Allow mode. Saved tool or path denials still apply. Review excerpts for
private details before saving.

`@` uses `fd` or `fdfind` to find files and directories in the prompt's
workspace, including hidden paths, ignored files, and empty directories.
It also works outside Git repositories. The walker skips `.git` and
`node_modules` directories. The `harness_files`
Blink provider in `nvim/lua/plugins/blink.lua` adds `target` and `dist` through
`opts.walker_skip`. Add directory names there to exclude more trees.

Bare `@` favors recent selections and open buffers. Type `@rust/skill` to fuzzy
match the full path without regard to case, or `@src/` to favor direct children
of directories named `src`. The menu shortens long labels, but selecting a match
inserts its full path relative to the workspace. Directory paths end in `/`.

Press Backspace in Insert mode directly after an accepted path to delete it in
one edit, including the leading `@`. The Normal-mode equivalent is unbound by
default. Set `keymaps.harness.delete_completed_path = "q"` to bind it to `q` in
the composer. On the last character of an accepted path, it deletes the whole
path. Elsewhere it behaves like Normal-mode `x`, including counts and registers.

Start with `@../` to browse files and directories one level above the workspace,
or `@../../` to go up two levels. Parent browsing lists
direct children only. Select `@../sibling/`, then type `rea` to fuzzy-match
names such as `@../sibling/README.md` inside it. Bare `@` still searches
only beneath the workspace.

Ctrl-Q queues `/model <model> [effort]` without changing the active turn, even
when the command contains no follow-up prompt. The model change applies when its
entry reaches the front of the follow-up queue. Ctrl-S submits a settings-only
model change immediately through the configuration coordinator. A `/model` that names the model, and
effort if given, the session already uses clears the composer and says that nothing changed.
`/model` names its model by id, or by the display name the winbar and the model picker show,
compared without regard to case, so `/model Haiku 5.5` selects `haiku`; a thinking level may
follow the name. Harness resolves the name against the provider's model catalog before it sends
anything, so a name that matches no model, or several, is refused with a notice listing the models
it could have meant, the command stays in the composer, and the winbar never shows the refused
selection.

`/model` shows a **Speed** column when the provider offers an accelerated tier for
at least one model. Tab focuses the selected model’s editable fields. Left and Right
cycle through its supported values, and Enter applies the model and its settings together.

For Copilot models with two context tiers, the `/model` picker shows each tier's
reported context limit without adding the model's output budget.
When the provider reports live usage, the timeline winbar shows the percentage
free and the reported window size on the right, for example `75% free · 272K`.
If automatic compaction is enabled and its threshold is lower, the winbar measures
free space against that threshold instead and marks it `(A)`, as in `32% free · 100K (A)`.
The model picker still shows the provider's context size.
Use `/autocompact N` to enable automatic compaction for the session's main model at
`N` thousand tokens. For example, `/autocompact 100` sets a 100,000-token threshold.
Use `/autocompact clear` to disable it without changing the saved threshold.
The winbar shows the current exchange's output tokens per second immediately before
the context meter when measured, normally completed turns have matching token
counts. Forge estimates model-active time by removing inferred tool waits.
**System → Token usage** controls the timeline heading. The winbar shows its own
TPS reading.

New interactive sessions start with full reads, workspace writes, and `ask` approval.
Reopening a session preserves its filesystem access and tool approval independently.
The winbar separates every field with a small gray `·`. The access/approval code
appends `dx` for Deny or `ax` for Allow to the filesystem abbreviation. Ask adds no suffix.
Codes with writes enabled, such as `rxwxax`, use salmon. Codes with writes off, such as
`rxax`, use green.
Enabled sandbox status precedes the model.
Opening Harness waits for the session snapshot before showing permission and model
fields. New sessions reuse the last confirmed model for the selected provider while
refreshing its catalog in the background. Without a cached model, the field
shows `resolving model` until the provider responds. A model, thinking, context
or speed change applies to the current session once the provider confirms it.
Forge remembers the selection for new sessions across workspaces.
The model field reads `<speed icon> <model> <thinking>`: Fast uses a gray outlined
lightning glyph (`󱐌`), Ultrafast a filled glyph (`󱐋`) in YOLO's neon red, and Standard no icon.
Forge keeps a saved model and thinking level while the provider still offers them.
With no saved choice, Forge selects the provider's named default or the first
concrete option in catalog order. The same rule resolves `default` in a command.
Routing entries such as `auto` cannot identify a model. If there is no concrete
model, Forge reports that the provider has none available. Models without
configurable levels omit Thinking. The displayed selection is what Forge requests.
The provider may route the request internally.

Open **Jumplist** in the `/model` picker to edit the provider’s saved combinations. If a model offers multiple speeds, press Tab to focus **Speed**
and use Left or Right to choose a tier. Enter saves the selected speed with the row.
Select a row and press `B` to insert before it, `A` to insert after
it, or `J` to delete it. Each provider shares its list across sessions.

`M-,` and `M-.` step through the current model’s thinking levels until the selected
model, level, and speed match a jumplist row. From that row the keys visit the previous
or next entry, stopping at the ends. Selecting a matching combination in `/model` enters
the list immediately. Each jump applies the destination row’s saved speed.
Older entries use standard speed.
The same keys work in the main ForgeStatus and Plan Review buffers. Status changes
the session activated for editor actions and previews the selection in the statusline.
Plan Review changes the session that owns the plan and previews it in the review
winbar. These shortcuts do not change the separate Ask settings in the plan comment
composer.
In the Jumplist picker, use Left and Right to edit the focused field. Tab and
Shift-Tab move between the model’s editable Thinking, Speed, and Context fields.
Edits save directly to the jumplist. Press Enter to apply the row’s settings.
The jump keys apply the destination row’s saved Context too. Rows without a
saved Context use the current tier if supported, or the model’s default tier.

Model, thinking, or speed changes waiting for existing work share one trailing `*`
after thinking, and the field shows the values they select. This covers a `/model`
entry queued with Ctrl-Q, from the moment it is queued until its hand-off applies it,
and a change made with the effort keys or a picker during a turn, which restarts the
turn on the new settings, until that restart applies it. A change made while the turn's
prompt is still being sent waits until the provider has started the turn, then restarts it
the same way. Running checks continue across a model change. The provider controls
how the restart affects its native children. Restarting a turn usually keeps the
same CLI and conversation. Claude relaunches for skill changes, native MCP
preferences and subagent tools. Forge-managed MCP servers update in place on
Claude. See [when provider settings apply](../contributing/architecture/provider-configuration.md#configuration-timing)
for the full comparison. An idle or paused change shows
its value at once and no marker, though the host takes a second or two to check it
against the provider's model list before it applies. The marker disappears when all
selected values are applied, and a rejected change leaves the field with the applied
values.
Full reads, full writes, `allow`, and sandbox off produce the red
`YOLO · rxwxax` indicator. Working, planning, revision, and review labels remain white
regardless of the selected policy.

| Access | Read scope | Write scope |
| --- | --- | --- |
| `r` | Workspace | Off |
| `rx` | Full | Off |
| `rw` | Workspace | Workspace |
| `rxw` | Full | Workspace |
| `rwx` | Workspace | Full |
| `rxwx` | Full | Full |

The suffix `x` means full filesystem scope for the preceding operation.

Open `/permissions` to set the current conversation's read and write scopes,
approval mode, check editing, TUI test approval and sandbox override.
New conversations start with Workspace reads, Workspace writes, Ask, check
editing off, and TUI test approval off. Existing file settings that disable
writes or set approval to Deny can supply stricter defaults. On providers with
sandbox support, **Sandbox** follows the default in `/config` until you set an
override for the conversation. Press `J` on that row to follow the default
again.

Permission changes follow the same session when you reopen it in the same
workspace. New sessions and forks start with their own policy. **Access
defaults** opens `/config` for extra directories and inherited settings.
`:ForgePermissions` edits the saved permission rules document.

| Command | Effect |
| --- | --- |
| `/permissions` | Open the current session's permission picker. |
| `/read full` | Toggle workspace/full reads, preserving writes and approval. |
| `/write` or Shift-Tab | Toggle writes between off and workspace, preserving reads and approval. |
| `/write full` | Toggle workspace/full writes, enabling full writes from off. |
| `/tui` | Toggle automatic approval for `tui-test` in this session. |
| `/ask` | Apply saved rules and ask for remaining tool requests. |
| `/deny` | Apply saved rules and reject requests that still need approval. |
| `/allow` | Apply saved rules and approve remaining tool requests once. |
| `/yolo` | Toggle the combination the winbar labels YOLO. Enter with full reads/writes, `allow`, and sandbox off. Exit with full reads/writes, `ask`, and sandbox enabled where supported. |

`/ask`, `/deny`, and `/allow` take effect at once, even during a turn: they never stop or
restart the response. A request already waiting for approval is decided as a new one would
be: `/allow` approves it once, `/deny` rejects it with the reject-all reason, and `/ask`
leaves it waiting.

An idle write toggle updates the session immediately on its existing provider connection.
While the permission bar says `change pending`, the displayed permissions still apply.
This includes writes you have asked Forge to disable. While a change waits on child
work, you can queue prompts, steer, or use Ctrl-I on an unread steer. The root cannot
start additional delegated work during this wait. A later approval choice takes precedence.

Native agents use provider permissions and definition-specific tool restrictions.
When a provider forwards an approval, Forge identifies the child if known.
Cancelling a native permission request declines the operation.

During a response, Forge lets admitted tool work settle, then resumes the same request
on that connection under the new scope while independent checks keep running.
Stop can supersede that resumption.
The composer marker turns green when writes are off. The timeline uses the original
turn's access to color prompts and steers, including in resumed sessions. Read-only input is green and writable input is salmon.

`/tui` also takes effect during a turn. The same toggle appears under Approval
in `/permissions`. The permission bar shows `t` while it is enabled. Forge refuses
`tui-test` when the toggle is off, its default. While it is on, Forge approves any
parsed `tui-test` invocation except ones rejected by a saved deny rule. Each
other command in the shell request still receives its own permission decision.

Disabling full writes discards that full selection. The next `/write` enables
workspace writes. Approval commands do not enable writes or change scope. Enabling
the sandbox removes the `YOLO` indicator. Bare `/read`, `/mode`, and the `all` forms are removed.

Saved denies, protected targets, malformed shell commands, and write-off remain
authoritative in every approval mode. An out-of-scope file request can receive an
explicit grant under `ask`, an automatic rejection under `deny`, or a once-only
approval under `allow`. Automatic approval never saves a rule or directory grant.
Built-in Harness tools do not require opt-in, even under `/deny`. Saved tool
rules and the tool's own access and task checks still apply.

Rejecting a Copilot tool request sends the model an explicit reason and states
that the operation was not executed. The model can continue with permitted work
or explain the blocker, but must not retry or bypass the denial. Saved-policy
denials, approval-mode denials, timeouts, and user rejections retain distinct reasons.
In reject-all approval mode (`/deny`), rejection feedback tells the model to continue
autonomously using permitted tools and whitelisted commands without waiting for approval.
Filesystem access labels such as `rx` do not select the approval mode.
Cancel stops the response rather than requesting a continuation. If Copilot ends
after a rejection without a final answer or a Harness control handoff, Harness
reports the exchange as failed with the rejection reason instead of silently completing.
Approval expiry dismisses its popup automatically and sends timeout feedback,
without saving a deny rule. A final response after that denial settles the turn
without scheduling another timeout-driven continuation.

Expand **An approval timed out** to inspect the original request, action details,
complete commands and reported tool arguments, and the automatic timeout outcome.
The entry distinguishes expiry from a user rejection.

Copilot can read and write its current session's notes directory without approval,
when writes are enabled. Write-off also rejects session-note writes. Harness gets
that directory from the native CLI, so the
location can differ across platforms and installations. The exception does not
include other sessions, Copilot configuration, or symlink targets outside that
directory. Explicit deny rules and protected Harness files still apply.

When a provider rejects a request or a turn fails, Forge shows the provider's
message when available. Otherwise it describes the failure by category.
Provider messages can include sensitive details in notices and saved exchanges.
Review them before sharing a transcript.

If Codex says a thread already has an active writer, wait for the other client
to release the thread, then reopen the same session. Forge keeps the saved
conversation and leaves the other client connected.

Harness automatically retries recognized network and model-capacity failures
before any tool or model output, up to five times with delays of 1, 5, 30, 60, and
300 seconds. The status shows the retry count and a countdown, such as
`Working · retry 2/5 · retrying in 5s`. Cancellation remains available while
waiting. If recovery fails, Forge shows the last attempt's error. Authentication, quota, tool,
unknown, and potentially partially executed failures do not trigger this retry.

If the provider instance stops during a session, Forge tries to reconnect to the
same conversation after collecting the old instance. The session history keeps
partial output, tool results and recorded workspace effects. Forge keeps a known
terminal result and marks unfinished work `Interrupted`. A confirmed end whose
result is unavailable shows `Unknown`.

After reconnecting, Forge can send queued prompts and input it knows the
provider did not consume. Review the saved exchange before asking Forge to
repeat work it may have started. An explicitly closed or blocked session stays
closed to new work. If reconnection fails, Forge reports the error and keeps the
saved conversation available in `/sessions`.

Failed prompt delivery preserves your input and attachments. Your next prompt
includes earlier input only when Forge knows it was never delivered. Your newest
instruction can amend or cancel that earlier context. If delivery is uncertain,
Forge checks provider history before sending again. When acceptance cannot be
confirmed, Forge keeps both prompts saved and displays the failure instead of
risking duplicate execution. This also applies to live steering.

If the workspace checkpoint times out before a prompt can be sent, Forge reports
that it did not send the prompt or make any edits. This is not uncertain delivery.

A reported write while writing is off is rejected without a mode-switch popup.
Use `/write` explicitly to enable workspace writes. Plan, Implement, Goal, and task
resumption retain selected filesystem access.

Built-in Harness tools, including LSP tools, are allowed without a tool-approval
popup by default. Saved tool rules still apply. File access, write mode, and
protected-path checks remain enforced. External MCP and provider tools keep their
normal approval behavior.

Forge suppresses competing native question, plan and task tools where the
provider supports suppression. File, shell and web tools remain available.
Antigravity retains its native task and question tools. Its private Forge profile
excludes delegation, messaging and the CLI scheduler. Codex's separate `send_message_to_user_async`
tool may still appear when its model catalog enables it.

Choose **Always allow exact: shell copilot --version** to save permission for
that executable and argument list, not for other Copilot commands or added
arguments. **Allow once** runs the current request without saving a rule.
Exact allow and deny choices save `= ` rules in `permission.bash`; existing
unmarked rules keep their prefix behavior.

For a command such as `git merge-tree main feature`, the approval picker offers
`git merge-tree *` as a persistent allow or deny rule alongside `git *`. Choose
the subcommand rule to cover other revisions without granting every Git command.

Editors share saved approval rules. An allow saved in one editor can satisfy
the next request in another without a popup. Answering an open popup does not
overwrite a restriction another editor saved in the meantime.

File-write permission popups offer **Always allow writes in this workspace** for
paths inside the current workspace. The choice persists a workspace-specific rule,
not filesystem-wide access. Explicit denials and protected files remain restricted.
Directory grants for writes use the containing Git worktree root when available,
including linked worktrees and nested repositories. Non-Git paths use the nearest
existing directory. The popup shows the selected root before approval.
Permission popups, like every Forge picker, close with `q` or `Esc` without
approving or rejecting the tool; the request stays pending until you decide it.
A permission popup opens with no decision selected, so an Enter typed into the
composer just as the popup takes focus decides nothing; choose a decision with its
key or the arrow keys first. A permission or question popup never opens by itself while
the editor is in Insert, Replace, or Command-line mode, in any buffer: the request waits as if
you had closed it with `q`, a notice such as **Approval waiting · oe** says so until the popup opens or the request is
answered or cancelled, and the popup
opens when you leave that mode with the session in the current tab, or when you press `<leader>e`.
Answering or closing a popup that waited this way returns you to the window and mode you were
in when the request arrived, so you continue typing in the composer where you stopped. Once you
submit the last answer, the question popup closes at once: keys typed right after the submit key
land in that window, not in the closing popup. A
question opens by itself, like a permission request, when focus is in the session's transcript
or composer. Every such popup ignores keys, except `q`, `Esc`, and `Ctrl-C`, for about a third
of a second after it opens and until you stop typing for that long, and its footer reads
**Waiting for typing to stop** meanwhile. When such a popup closes without your decision, as
on expiry, keys pressed in the next third of a second are ignored too, rather than landing in
the composer. Keys that a popup does not map do nothing in it, including keys you mapped
globally, such as a `Y` mapped to paste. The status row, the transcript, and a popup's
countdown keep updating while you sit at a `:` prompt. When another picker replaces a pending permission
popup, the popup returns once that picker closes.

Rust code fences in the Harness transcript display four-space indentation levels
as two spaces. Copying the code preserves its source indentation.

Reopening a saved session shows all of its local exchanges in order, with their
detail folds closed. Scroll to any exchange and open the fold you want to read.
Expanding a Tools group shows all of its calls. Expand an individual call to
read its output.

Folded prompts show one display line. Forge joins nonblank lines with a space
and shows as much as fits. Each quoted block becomes `<quote>`. A fenced block
shows its filename, such as `<lib.rs>`, or its language, such as `<rust>`.
An unlabeled fence shows `<code>`. Expand the prompt to read the original
text and formatting. Response previews show up to three display lines.
For a signed example in a `diff`, `diff:language` or `text` fence, the preview favors the first
removed and added lines in their original order. Expand the response to read
the surrounding context.

In main chat, diff examples keep their Markdown fence label, such as `diff` or `diff:rust`.
Forge combines matched replacements on `~` rows and shows removed text inline.
Unpaired lines keep their `+` or `-` markers. A language such as
`diff:typescript` also enables syntax highlighting. Valid unified hunk headers
supply the old and new line numbers. Informal examples omit those numbers.

**Linked diff** shows committed changes. An empty `diff src/provider.ts@abc123`
fence shows that file's changes against the commit's first parent. A root commit
compares against an empty tree. Use `diff src/provider.ts@main..feature` to compare
two tips directly. Both endpoints accept branches or commit IDs from the local
repository. Forge records the resolved commit IDs when the answer settles.
Append `#L42-L48` to select complete hunks overlapping those lines in the new file.
Use a repository-relative path with spaces and literal `@` encoded as `%20` and `%40`.
Both forms are read-only. Use ForgeStatus to review working changes.

**Sticky prompt** is on by default under `/config` → **System** → **Display**.
Scroll past a prompt to pin its one-line preview beneath the winbar. Each
split follows the exchange at the top of its own view. Steering messages
keep the opening prompt pinned. The header overlays the first text row and
steps aside when the cursor or a selection reaches that row. Scroll back to
the prompt to see it in place again. Turning the setting off removes the
header immediately and keeps the usual prompt folds.

Each exchange shows one answer. Earlier answers within that exchange appear as
commentary, and an empty reply leaves the latest answer visible.
When the agent replies while waiting for checks it requested, Forge treats that
reply as commentary. You can steer while the provider is still in a turn.
Once the agent has the complete results, its next answer can appear below
Thought. Check results and the turns they trigger stay in the same exchange.
A queued prompt starts its own exchange after that work finishes.
Response previews omit trailing blank lines and keep blank lines between text.
Prompts fold when sent, and the two latest prior responses stay open during the
current exchange. Submitting another prompt folds the third-to-last response.
Thinking and tool sections keep their usual folding behavior.
Use the normal expansion command on
the caret or message body to show or hide the complete text.
Submitting another prompt preserves Markdown formatting in earlier responses while the new
exchange starts.

An interrupted response disappears from the transcript when Forge records its interruption.
Ctrl-C records it at once on every provider, so the partial answer leaves the transcript in
the frame that shows `Cancelled`, while reasoning, commentary, and tool rows stay.
Its text remains in session history. Completed responses remain visible, including those
completed before the provider consumes a steering message.

When the provider confirms a turn ended but Forge cannot establish its outcome,
the exchange shows a yellow dot and the `Unknown` label. You can send a follow-up
after the exchange settles. Automatic retries and plan or goal advancement require
their usual confirmed outcomes.

Copilot can finish processing after commentary without a separately labeled final
answer. In that case, Forge also displays the last commentary as a final response,
with the same text in both places. The original commentary keeps its tools.
An explicitly empty final answer does not produce a replacement response.

`Tools · successful/total` groups stay folded while calls run. A nonzero denied count
appears in parentheses before the duration. Expand a group to see its calls, then expand
a call to read its output. Green dots mark running or successful calls, red marks failed,
orange marks denied, and gray marks cancelled. Interrupted calls and calls with an
unknown result both use yellow, with a separate label for each outcome.
Completion folds the group again.
The group duration counts overlapping calls once and excludes gaps between calls.
Individual rows show each call's duration, so their sum can exceed the group duration.

Open a skill or instruction row to visit its source. Consecutive skill reads, instruction loads, or agent assignments each fold into a group. Skill and instruction groups keep the `≡` icon when collapsed and expanded. Expand the group to select an individual row.

The live check status shows test progress as counts, including for a single test. Test names and IDs appear in check details.

Open `/agents` to inspect Main and the running or finished children the provider
reports. Select an entry with Enter, or use `/agents main` to return to Main.
On a linked agent row, press `.` or Enter to inspect the timeline and `,` to
return to the parent position. Child timelines are read-only. Return to Main
before sending a prompt or stopping the turn. A draft stays in the composer.

The **Agents** fold lists each child once per exchange. Expand it to compare
outcomes, timing, tool calls and token usage. Children with the same profile,
model, and reasoning effort share a heading. A single child shows those
settings alongside its task name. Open a task row to inspect the child.

Expand **Thought** in a live or saved exchange to see spawn activity in context.
Open a spawn row to inspect the child. The row includes the profile, model,
and reasoning effort when available. Consecutive spawns share a collapsed
**Spawned N agents** heading. A single spawn appears inline. A missing child
transcript can limit the view to the invocation and its result.

When line counts are available, the **Agents** fold displays them alongside
the file count, as in `2 files +8 -3`. Additions and deletions accumulate over
successive reported edits. When either count is unavailable, the row displays
the file count alone.

The live status area groups running sibling agents by profile, model, and
reasoning effort. A group with one agent fits on one line with its task name,
available settings, elapsed time, and tool counts. Larger groups share a
heading and list task names in two columns when the window is wide enough.
Enable **Status thoughts** to see each running agent's latest reasoning summary
when the provider reports one and space permits.

Forge counts a child as soon as it observes the launch. If profile lookup is
pending, the individual row appears after the lookup finishes so it can start
in the right group. If the profile is unavailable, the row shows the known
settings.

In a saved exchange, expand **Questions** to see the sets introduced there.
Open a set to review its choices and discussion. An answer submitted in a later
exchange also appears in that exchange's opening.

If a provider reports conflicting child identities, Forge can warn and skip
the affected activity while Main continues. The child timeline may have gaps.

When Codex reports an interaction, **Thought** shows a row such as
`Interacted with sampler · worker`. Open the row to read the message when
Codex includes one. Consecutive interactions share a collapsed
**Interacted with N agents** heading.

After Stop, **Incomplete** means Forge stopped receiving updates before it saw
a final child result. Open the child to inspect its last reported state. A
last state of **running** records what the provider reported at that time.
It does not tell you whether the process is still running.

Use **Subagents** under **Tools** in `/config` to control native delegation
for the selected scope. Main can start checks while children work. A queued or running check
never blocks a new child. If a child changes the files under test, ask Main
to rerun the affected checks.

During Plan or Implement, Main can give a reviewer the active plan ID.
Children that inherit `plan_status` can use that ID to find the planning
directory, check the submitted revision and see which proposals changed.
They can read `docs/` and `files/` with their usual file tools, subject to
their role and file permissions. When the turn allows capture, children
can also use `plan_capture_file` to add an existing file to the draft.
Forge checks the source read and proposal write and preserves existing
proposal edits. Main retains submission and completion.

In `/capabilities`, **Main tool isolation** reports who can keep
tools such as `check_run` and `plan_complete` exclusive to Main. **Native**
means the provider enforces the restriction. Forge can also enforce it when
the provider identifies child calls. Delegation remains available even when
tool isolation is disabled.

| Provider | Interactive delegation | Main-only tool isolation |
| --- | --- | --- |
| Codex | Eligible V2 models | Forge rejects inherited Main-only tools by thread and turn. |
| Claude Code | Foreground agents | Forge matches tool calls to child activity and rejects Main-only calls. |
| Copilot | Native tasks | Best effort. Forge restricts calls identified as coming from a child. |
| Antigravity | When the ACP session exposes delegation tools | Disabled. The shared MCP connection does not distinguish children from Main. |

Where attribution is missing, children may be able to use Main's tools.
The usual approval popup can appear without a child name.

Antigravity reads the delegation setting when it starts an ACP session.
After changing it, reopen the session with a fresh provider process.
Enabling agents lets the provider expose delegation tools. Some sessions
still lack those tools, even when the setting is on.

Run `/agents edit` to inspect native definitions. Use `/agents edit <name>`
to select a unique definition. Press `.` to visit its source file if available.
Codex lists custom TOML files in its home and workspace agent directories.
A file alone cannot confirm enablement. Antigravity's configuration is hidden.
Its reported activity remains available through `/agents`.

Press Enter on an agent that supports model selection to open the same picker
as `/model`. It shows the current provider's eligible models and pins. Use
Left and Right to change thinking where supported. Enter saves the selection
for this agent and Escape returns to the list. Backspace resets the model and
thinking together. Space toggles availability where supported.

Tab opens individual preferences, including provider defaults, saved choices
and confirmed values. Backspace there resets only the highlighted preference.
For agents without model selection, Enter opens this detail view directly.
Forge leaves the original definition and Main's model unchanged. **Pending**
means the provider has yet to confirm the change.

| Provider | When saved preferences take effect |
| --- | --- |
| Codex | Reopen the session with agents enabled. Unique user roles can be edited before opening a thread. Workspace roles need a matching source path from Codex. A named child confirms its model and effort. |
| Claude Code | New turns use preferences for named foreground agents. Choose a model family. An explicit effort in the call takes precedence over the saved default. Forks inherit the parent settings. |
| Copilot | New turns apply preferences to eligible agents through the session's subagent settings. A saved choice may stay pending until a child runs. |

Disabling a role in Forge restricts its use. Enabling it still leaves the
provider's own restrictions in place. A provider that omits confirmation
can leave a working preference marked pending.

Thoughts with activity start collapsed and preserve the assistant's text in their heading.
Tool rows and tool summaries show milliseconds below one second. From one second, thought and tool durations show completed whole seconds. From one minute, they show tenths of a minute, such as `2.5m` for 150 seconds. Longer durations use hours or days.
Expanding a thought shows its events first, then its tool summary, then its file changes,
one indentation level deeper. Thoughts without activity keep the `○` marker. Your explicit
expansion choice survives incoming activity. Tools and file writes accumulate into two entries,
even when they alternate. **Edits** counts operations and preserves their order,
individual patches, pending status, and failure diagnostics. Repeated writes to one file
remain separate operations. A new assistant thought or question branch starts a new section.
While planning, file headings inside this **Edits** group show paths relative
to the editable plan workspace, such as `<session>/files/src/main.rs`.
When Copilot saves a truncated edit diff to disk, Forge shows the full patch if it can recover it.
Steering stays inside the current commentary and divides its activity into ordered groups.
Subsequent tools and edits remain under that commentary until the assistant starts another
one. Question answers and clarifications still start separate branches.

Outside Thought, the exchange groups **Edits**, **Checkpoint** and **Checks**.
The Checks summary shows elapsed time, run count, passed checks,
and passed test cases, and stays folded until expanded. The **Tests** row shows
elapsed time, run count and case totals when available. Expand a category to see
numbered runs. A passing run's ✓ uses the green of added lines, and a failed
run's ✗ uses the red of deleted lines. If a selected case is missing, the run
shows the count in red, such as **1 not found**. Each run groups its diagnostics
by severity and keeps its own **Output**. Open a diagnostic with a file location
to jump to the source.
During a check, Forge shortens long filters so the status and diagnostic counts
fit on one line.

**Edits** updates as file operations finish. It shows their combined effect on
the original files. Replacing one line twice counts as one replacement.
If an agent creates a file and moves it twice in the same exchange, **Edits**
counts the file once at its final path. Expand the Edits group under
commentary to inspect each operation separately.
File rows align with their change heading. Forge shortens long paths from the
left with `…/` to keep the filename and line counts visible. Widen the window
to see more of the path.
An **incomplete** label means Forge could verify only part of the reported work.

When an agent edits the plan draft, **Edits · plan files** opens its recorded
patches in order. The fold appears on live turns and in saved history.

**Checkpoint** compares the opening and closing workspace captures. It includes
changes from commands, formatters, child agents and other writers. **Matches
edits** means the captured changes agree with the reconstructed result, including
content and file modes. Both rows still open their own diffs. Older exchanges
may have only the checkpoint comparison.

Timeline uses Tree-sitter when both versions have compatible syntax.
When only a patch is available, Forge compares the lines in each hunk.
Both modes show matched replacements on one row with removed text struck through.
The raw patch keeps its original lines.

Press Enter or `.` on a code row to jump to the recorded position in the
current file, or the closest position if the file has become shorter.
Press `,` to return to the timeline. A missing file leaves the cursor in place
and shows a warning.

File Undo restores the recorded working-tree versions. It does not roll back staging,
and staging or unstaging unchanged bytes does not count as an edit. A staged-only
file restored from its Git blob can use Git's line endings instead of its previous
working-tree line endings.
If the host exits before saving a closing checkpoint, Checkpoint and File Undo report
the missing checkpoint. You can resume the session with a new exchange.
The raw diff opens in a separate read-only tab when the transcript window is
protected. Press `q` in that diff to return to the transcript.

During a Copilot turn the status area shows current todos. An empty circle
marks a pending step, a rotating circle marks work in progress and a check
mark shows completion. Copilot supplies the list. Checking off the last step
does not finish a plan, goal or check. Todos disappear when the turn ends
and do not appear in saved exchanges.

A file created and deleted within an exchange remains in the individual operations.
When both net results are empty, Forge omits both headings. Outside Git or with
checkpoint capture disabled, individual reports remain available without file undo.
During recapture, a nonempty previous comparison remains visible as **previous capture**.
Failed recapture retains that comparison with the
failure reason. Checkpoints remain available through `/undo`.

Checkpoints capture text files and symlink targets. Sockets, pipes, devices, and
files containing NUL in their first 8 KiB are excluded from comparison and file
restoration. The binary check runs during the existing read, without a separate
file scan.

`/fork [name]` opens a child with its own task, question, and agent state.
With live fork support, the provider copies its latest available conversation
state. The source can keep running, even during its first turn. Codex,
GitHub Copilot, Claude Code, and Antigravity can provide live forks.
Antigravity requires an ACP server that advertises fork support.

When a session supports only checkpoint forks, Forge uses its latest usable
completed checkpoint. That path requires a completed checkpoint in the source
or its inherited history.

The new tab accepts typing while Forge asks the provider to copy history.
Forge saves the child once the copy succeeds. A failed copy leaves no
saved child. The provider opens the copied conversation before receiving
the first queued message.

`/fork-at` lists finished exchanges in transcript order, including inherited
exchanges through each branch point. It starts on the newest one that can be
forked. You can select an earlier exchange without reopening the original chat.
Once the provider finishes copying a fork, using `/undo` in the original chat
leaves those copied checkpoints available in the fork.
Moving the selection scrolls to and highlights that exchange. Press Enter to open
a child whose provider conversation continues from the exchange's final turn.
It works while the source is running and while it has running child agents.
If that turn has no usable checkpoint, Forge explains why instead of falling back
to an earlier turn. Codex, GitHub Copilot, and Claude Code support checkpoint
forks. Claude cannot fork through a checkpoint made unreachable by compaction.

The child timeline marks where its own conversation begins with a diamond notice
such as `◇ Forked from Refactor API client · 1 minute ago`. The time refers to
when Forge created the child. Press Enter anywhere on the notice to open the
source session. If the source is unavailable, Forge reports the error and keeps
the child open.

`/btw <question>` opens an aside: a fork in a new tab whose agent is told that you are
asking about the session you came from. The question is sent to the aside at once, and
the origin session keeps running undisturbed. The aside's agent reads the origin's
history, including its running exchange, through the session history tools, which stay
on in an aside regardless of `/config`. It can also send the origin a message with its
`origin_message` tool, for example to pass on a finding. By default, the message
waits in the origin's queue behind the current turn. With `delivery="steer"`,
the aside sends it into the running turn under the same rules as a user steer.
Both routes label the message with the aside's name and ID. The origin's agent receives
it as a message from the aside rather than as your own words, so it acts on the message
only where it agrees with what you asked in the origin, and the message cannot widen the
origin's permissions. An
aside is an ordinary session in every other respect: continue the conversation, give
it unrelated work, or resume it later from `/sessions`. A fork of an aside remains an
aside of the same origin. `/btw` uses the same fork selection as `/fork`.

| Command | Arguments | Behavior |
| --- | --- | --- |
| `:ForgeHarness` | None | Focus the open Harness, or open it in a new tab |
| `:ForgeHarnessNew` | Optional prompt file and optional context | Create a fresh Harness session. With a prompt file, open a new tab and send the file as the first message |
| `:ForgeConfig` | None | Edit Global, User or Workspace preferences without opening a session |
| `:ForgeHarnessLog` | Optional logging level, `open`, or `clear` | Open the active session's log, select its recording threshold, or clear its files |
| `:ForgePermissions` | None | Edit the Harness permissions document |

`:ForgeHarnessNew prompts/triage.md https://example.com/issues/123` appends the
context argument as a separate paragraph. Escape spaces in the file path or
context with `\`. An unreadable or empty file stops the command before it opens
a session. With no arguments, the new composer starts empty.
An interactive Neovim launch into an empty editor inside a Git repository focuses
Status in the first tab and opens a fresh Harness session in the second.
Outside a Git repository, Neovim opens normally. File arguments, stdin,
restored sessions, and headless launches use their usual startup flow.

From Lua, pass the opening message as text and optionally select the new
session's provider, model ID, and thinking level:

```lua
require("forge").new_harness_session(prompt, {
  provider = "copilot",
  model = "gpt-6.2-sol",
  reasoning_effort = "high",
})
```

Harness checks the requested model and effort against the provider's catalog
before submitting the prompt. The selection applies to this session, not to
workspace or global defaults. Omit the selection to use normal session defaults.

Saved rules apply to the next turn and to new provider approval requests in the current turn.
A saved denial rejects a pending approval only when it denies that approval's own request; other rule changes leave pending approvals and running tools alone.

Use `:tc` or `:tabclose` to close the Harness tab. The session keeps running
and retains its unsent composer draft for when you reopen it. Harness has no
default close key; set `keymaps.harness.close = "q"` to bind one.

`/clear` replaces the session in the current Harness tab after creation succeeds.
`/new` opens a fresh session in a new tab using the source chat's provider. Forks and asides
also use their source chat's provider. Both `/clear` and `/new` leave the composer in Normal mode when you
submit them; a mode you enter while the host creates the session is kept. The new tab's
composer takes your keys at once, and a submit before the session exists keeps the draft
and reports that Harness is still initializing. A creation the host refuses closes the new
tab and reports the refusal in the tab where you typed the command.

When the first turn starts in an unnamed session, Forge sends the opening prompt
to the **Utility model** in a separate one-shot request. The tab shows `ai:[new]`
until the name arrives. You can keep working or set a name yourself while it runs.

`/rename` or `/r` sends the Utility provider a plain-text outline of the last
16 visible exchanges, including inherited exchanges when needed. Forge takes
the first 1,024 characters of each opening prompt or task title and each reply.
It skips steering messages, images, attachments, tool output, and progress
commentary. The model names the most recent substantive task, ignoring
brief tangents, in one or two PascalCase words of at most 16 characters total.
Add a name after
either command to set it directly, as in `/r Release notes`. In the Harness
timeline or composer, `<leader>g` opens a one-line rename popup. Press Enter or Ctrl-S
to use the typed name or generate one if the field is blank. The session picker
shows the full name, and the tab label shows `ai:` followed by its first 16 characters. Forge also asks supporting providers to update
the native thread title, including the initial name derived from the first prompt.
Claude Code and Copilot accept the request on the open session. Codex waits
for the first turn to finish on a new thread. Antigravity receives the request
when it advertises ACP title support. Forge keeps the name even if the provider
cannot apply it.

`ForgeHarnessLog` requires an open Harness session. Operation failures remain visible when logging is off.

Run `/last` or press `<leader>l` in Normal mode in the Harness composer or
transcript to return to the previous session you visited in this workspace.
Forge focuses its tab if it is open and otherwise resumes it in the current
tab. Repeat the command to switch back. The shortcut leaves drafts intact.

Forge remembers the two most recent distinct sessions across Neovim restarts.
If Harness starts on the last one you visited, `/last` opens the one before it.
Picker previews and background activity leave the order unchanged. If there
is no previous visit, Forge leaves the current session open.

Inside Harness, `<leader>s` opens the session picker in Normal mode.
The prompt commands `/sessions` and `/s` open the same picker.
The picker takes up 35% of the Harness area. `/undo` opens the interaction list directly.
Session search starts on **Worktree**, which lists sessions from the current workspace.
**Repo** lists sessions from linked worktrees of the same Git repository and appears
only in a Git worktree. **All** lists sessions from every workspace. Switch filters
with `Tab`, the left/right arrow keys, or `Ctrl-O`. Each tab retains its own search
query. **Repo** and **All** show each session's last workspace path. Every filter
shows the number of available artifacts per session in the **Artifacts** column,
leaving it blank for sessions with none.
The **Session** column gets 40% of the picker width. Press `/` to search by
session name or `?` to see all shortcuts.
Within each scope, sessions loaded in this Forge host appear first, directly
below the column headers, including sessions whose editor views are closed.
When both groups are visible, a blank row and an **Inactive** heading precede
the saved sessions that are not loaded. Searching keeps this order. All filters hide
sessions with no exchanges, inherited history, or pending prompts.
While a session is working, **Activity** shows elapsed seconds and the current
phase, such as `12s working` or `8s planning`. A `◉` pulses in the unlabeled
column to the right, just as it does beside the latest commentary in the timeline.
Idle sessions leave that column blank and show how long ago the
latest exchange closed, or when the session was created if none has closed.
Each filter sorts each group by that timestamp, most recent first.
Press `p` to pin or unpin the selected session. The cursor moves to the next
session in the current list, or to the previous session if you were on the last row. Pinned sessions
show a pin icon in the unlabeled column before **Activity** and appear first
within their own section, including in search results.
Press `A` to archive a session. `Ctrl-A` switches between unarchived sessions and
**Select Session · Archived** in any filter. Press `A` in the archived view to
unarchive a session. Archived sessions keep their history. Session archival
does not change review threads that reference their exchanges.
A list taller than the picker scrolls with the highlighted row, and the
picker's bottom border then reads, for example, `Rows 1–7 of 16`, as every Forge picker
does when its rows do not fit. The picker highlights the current session when it appears in the list.
The session you leave stays active.
The transcript area previews the highlighted session in a layer drawn over the transcript,
below its winbar. You can preview saved timelines before opening a session, including
from **Select other session** when another editor owns the session. Hovering does not
resume the highlighted session or switch providers. The preview uses the same collapsed history,
gutter guides, and Markdown styling as the live transcript. A session without exchanges says so.
The live transcript replaces the preview when you choose the session. The preview starts at the
top when the whole conversation fits above the picker. It scrolls to the latest exchange when
the conversation exceeds the available space, with a blank row reserved above the picker.
Highlighting the current session removes the preview and shows its own transcript. Closing the
picker preserves that transcript's scroll position and expanded sections. A session that no editor owns, such as
one whose editor was killed mid-turn, previews its unfinished exchange as **Interrupted**
at its last recorded active time, as resuming it will show. A session open in another
editor previews its stored state, with a timer that does not advance.
In `/sessions`, both `Enter` and `Shift-Enter` focus the chosen session's tab if
it is already open. If that tab shows a saved transcript, Forge tries live
control again in the same tab. For a session without an open tab, `Enter`
replaces the current tab after the destination renders. `Shift-Enter` opens
the session in a new tab. Startup recovery and the provider switch's
**Resume session…** share the session navigation shortcuts.
On first launch, recovery opens the session in the new tab already waiting for it.
Selecting a session opens it in Normal mode. Cancelling the picker restores the
mode you were in when it opened. Opening a detached session shows its saved
transcript without starting the provider. Forge closes
unfinished exchanges, pauses active tasks, and keeps unconfirmed deliveries as context for
the next new exchange. It does not resend the original prompt or rerun checks. Selecting a
live session leaves its work running.
In `/sessions`, press uppercase `S` in Normal mode to stop the highlighted
active session. Forge waits for the session's provider work, child agents, and
checks to settle before closing its tab. Other sessions on the same host keep
running, and file changes stay in the checkout. If cleanup fails, the picker
reports the failure and you can press `S` again. Select the inactive session
to resume the saved conversation. Queued prompts stay paused until you resume
the queue.
The tabs only filter the list. Selecting an inactive session from any tab resumes
it in the current workspace, including when its last workspace was in a different
repository. Stop an active session in its original workspace before resuming
it elsewhere. `J` in Normal mode deletes the selected saved session and closes
every tab that shows it.
Its row leaves the list at once and the selection moves to the next row; if Harness
refuses the deletion, the row returns with the reason.
The `/undo` list uses up to 30% of the Harness area and opens on the newest exchange
at the bottom. Press Up to move toward earlier exchanges. **Time** shows the
timeline's Thought duration. **Checkpoint** shows the changed file count, added lines,
and removed lines as `2 · +3 −3`. The three counts align across rows, with
green additions and red deletions. It leaves the cell blank for a confirmed empty comparison
and `—` when a completed comparison is unavailable. In the Main timeline,
the transcript follows the selection, highlights its opening row, and expands
folded responses. Closing
the list clears the highlight and restores the previous transcript position. Responses
opened while browsing stay expanded.
Selecting an exchange keeps it and every earlier exchange. Forge rolls back the exchanges
that follow and returns the first removed exchange's prompt to the composer when you wrote it.
The latest exchange is available for browsing. **Before first exchange** rolls back the
whole conversation when the provider supports it.

The **Restore checkpoint** confirmation lists files excluded from either checkpoint,
including files Forge could not read because another process locked them.
Restore leaves these paths untouched. Choose **More warnings** to see additional entries.

The file restore preview warns if the selected checkpoints include changes
outside reported edits or if Forge cannot verify the full range. Review these
warnings alongside any later edits or HEAD changes before choosing **Restore anyway**.

Choose **Conversation only** to keep current files or **Conversation and files** to restore
the closing checkpoint of the last exchange you keep. **Before first exchange**
uses the first exchange's opening checkpoint. After moving a session, file undo
can use snapshots from another worktree only when the affected exchanges belong
to the current repository. Legacy captures without repository identity can restore
only in their original worktree. The preview names the worktree it will write to.
Conversation-only rollback works
without a file checkpoint. A steer the provider reads after a completed
answer opens a new exchange without resending the prompt. If the provider did not
record a rewind point between the two exchanges, `/undo` marks that boundary
unavailable. The list also includes the exchange of a
running turn or a paused goal. A `/undo` that cannot open its list, because Harness refused it or a rollback is
already in progress, leaves `/undo` in the composer. Confirming conversation rollback collects active execution before changing history and
leaves a task that was working paused, while a plan waiting in review stays in review; choosing **Conversation and files** collects it before showing the
files to restore, so the preview describes settled files, and both options say that they
stop the running turn. Choosing **Cancel** on that preview rolls nothing back, and its
description says that the turn was already stopped. From confirmation until the rollback finishes, the status reads
`Rolling back the conversation` (or `… and files`), and a paused queue keeps its `paused`
heading. A restore that stopped part-way shows `Restore interrupted` and requires recovery
through `/undo` before other rollbacks; a restore that is still running never shows it.
When the files were restored but the provider refused the conversation rewind, the notice
says so and names both ways out: **Continue interrupted restore** retries the conversation,
and **Restore pre-restore files** puts the files back.
Rollback rewinds the
provider's own conversation, so it requires a provider that supports native rewind (Codex,
Copilot, and Claude). With Antigravity, `/undo` reports that conversation rollback is
unsupported and changes nothing. Claude can rewind only to the end of an earlier
interaction, not before the first one, and not to a point before its context was compacted,
because the compaction replaced the conversation before it. An unavailable rollback
destination shows the provider's reason. A failed rollback stays in `:messages` after its
notice fades.
Rolling back an interaction inside a goal leaves the goal paused; rolling back the
interaction that started it, or an earlier one, removes the goal. The transcript drops every
row of the rolled-back interactions, including task rows such as `Goal completed` and
`Goal cleared`. Rolling back the interaction that started a plan also removes the plan from
the artifact count and the artifact picker, whatever phase it reached. A completed rollback returns the rolled-back prompt to the composer, a
`/goal <objective>` or `/plan <request>` command as typed, only when you have not typed there since confirming
it, and it does not move focus out of another window. Rolling back every interaction of a
session with an automatically generated title clears that title. The next opening
prompt starts naming again. A name you chose with `/rename` stays.

Live status occupies a non-focusable split immediately above the composer. It stays visible
while the transcript scrolls through history. When no work, pending message, or local
notice remains, two empty status rows stay reserved so **Working** can return without
shifting the transcript. The split keeps **Working** visible while handing
off to the next queued message, and that message keeps its status row until its own
turn shows it in the conversation. A prompt sent while nothing is running goes straight
to the conversation and never appears as a queued message. If Harness cannot start it
within half a second, as during a stop or a provider restart, it appears in status,
and stays there until its turn starts. A message queued with `Ctrl-Q` appears in status at
once. Either queued row shows `[submitting]` only if the host has yet to acknowledge
storing the command after half a second. Provider delivery can happen later.
Pending steering and queued messages appear above **Working** and its spinner.
Check progress and local notices share the status split. Paused queues remain visible.
Normal window cycling skips status. The split keeps the phase indicator in view when
the input sections are tall.

The working indicator can show a command under review, an API retry, or a
service tier wait when the provider reports one. The reason clears when the
provider clears it, resumes sending messages or tool activity, or finishes the
turn. Neovim shows provider warnings and operational notices as notifications.
Forge skips routine Codex metadata and Copilot's disabled-tools announcements.
MCP connection and authentication failures still appear.
Forge also shows an error notification for recognized provider requests for
interactive input that it cannot present.

Delivered messages remain in conversation history.
Each entry previews only its first line on one display row, with an ellipsis when
that line exceeds the available width. Editing opens the complete message in the
prompt while live status remains above the composer.

When an exchange reports workspace edits, its Thinking or Thought heading shows
`N files · +N -N` after the elapsed time, with additions in green and removals
in red. The tool and token counts follow it.
Turn **Token usage** off under **System** → **Display** in `/config` to hide
input, cached share, output, and throughput from those headings. The setting
defaults to on. Changes from the timeline apply there immediately, and Forge
uses the saved choice when opening a session.

Turn **Context growth** on under **System** → **Display** in `/config` to add
`before → after` to every exchange heading, after the token section. It
shows the context size when the exchange's first turn started and after its last
turn, such as `42.1k → 58.7k`. The section is absent until both values are
known, and compacted tokens never appear in it. The setting is global and
defaults to off, independent of **Token usage**.

Enter `/usage` to inspect token usage and the active provider's account limits,
even during a turn. The picker occupies 30% of the host area's height, including
its borders. **Overview** opens on account quotas, balances, and reset
dates. **By session** shows total input and output tokens, followed by
**Main agent** and **Subagents**. Child totals depend on reported usage and
display rounded to the nearest thousand.
Missing measurements appear as blank cells.
Tokens from history inherited by a fork are not charged to the new session.

Use the picker’s page keys to open **By session**, **By model**, **By profile**,
or **By token type**. Each detail tab loads on first visit.
**By profile** groups children by agent name and shows the root session
separately as `main`.
**By token type** starts with the share of input tokens served from cache.
If some calls omit cache measurements, the rate covers only calls that
reported both input and cache reads. Copilot credit shares use provider billing
amounts and are hidden when the credit total is incomplete.
Unattributed rows appear only when they have usage to show.

The **Provider session** row in **By session** shows the native meter for the
main session. Copilot condenses unlimited quotas to the status and any reported
nonzero spend. Copilot shows **Credits** in thousands with two decimal places.
Positive amounts that round to zero display as `<0.01` in that unit.
Earned resets are grouped by local expiry date. Use the picker’s scroll keys
(Page Up and Page Down by default) when the content exceeds the window height.
Account limits appear only in the picker. Open `/usage` again to refresh them.
Press Escape to close the picker or `?` to see its mappings.

Enter `/health` to compare median turn timings for the models used in this
session. **Session** includes subagents. **Day**, **Wk**, and **Month** compare the same
model, thinking level, and recorded service tier across the last 24 hours, seven days,
and 30 days, respectively. **First output** starts with the first saved model item, **First
tool** measures when the first tool starts, and **Final output** measures when
the final assistant response finishes. All timings measure from turn start.
The **TPS** row shows median output tokens per second using estimated model-active time.
For Claude Code and Copilot, **Estimated** and **Native** tabs let you switch the TPS denominator. The Native tab uses turns with native wait measurements and shows only supported providers.
A dash indicates a missing measurement.

The provider determines which data is available. Claude Code reports the last
observed limits and estimated session cost on its stream. Codex and Copilot
can report native session consumption when their runtime supplies it.
Antigravity reports account quota by model group.

Enter `/context` to inspect the current conversation's context window. The first
line shows the provider and window usage. **Share** shows a row's percentage of
the used tokens from the same provider report. Press Tab to expand a section or
MCP server, Enter to open a known source file, and Escape to close the panel.
Reopen the command to refresh.

Claude can report loaded and deferred MCP tools and the cost of skill listing
entries. Copilot can report attributed skills and MCP servers. An observed
instruction load or skill read identifies its original exchange. Codex and
Antigravity show their last reported window usage when available. After reopening
a session, the usage from the new host's provider binding appears once the
provider reports it. Codex MCP
schema estimates appear on the server row with a blank Share. Antigravity
lists the selections Forge applied to the conversation.

**Exchange timestamps** under `/config` → **System** → **Display** is on by default.
It shows the start time above each exchange in muted text. Recent labels
such as **Just now**, **1 minute ago** and **2 hours ago** update every minute.
Older exchanges show the local time with **Yesterday**, the weekday or a date.
The year appears for dates outside the current year.

Live tool groups show a folded count heading until you expand them. Individual
tool output stays behind each tool's own expansion control while its exchange
is resident. In a standalone output window, press `E` to export its snapshot to
a temporary file. Closing the output window removes the file.
Expand a failed Copilot tool to see the error it reported, even when it returned no other output.
Tool details also show any input, progress, or denial reason the provider reported
for that call.
**Thinking** stays closed unless you open it. When there is no earlier
activity to fold, the full heading stays visible even if it wraps.
The latest assistant message
streams below **Checks** as soon as it has visible text. A pulsing dot marks
commentary. Expand **Tools** or **Edits** underneath it to inspect that update.
Instruction loads, skill reads and confirmed steers appear under their
commentary. Steers that remain pending for 64 ms appear in the status
area until the provider reports reading them. The next assistant
message replaces this whole group when its first visible text arrives. Expand
**Thinking** to see earlier activity and confirmed steers.
Reopening a canceled exchange with no completed answer leaves
the output area empty. The
"Considering initial steps" group can appear once before the first commentary.
Tool activity after check-result deliveries joins the preceding commentary.
Earlier commentary folds when its activity settles. After a reply finishes or
you reopen a saved session, expand **Thought** and then the commentary to see
its tool groups. A steer between groups stays in place under the same commentary.
Codex child interactions appear in the turn's commentary. Expand the interaction
to read its message when one is available.
Shell-backed tool headings show the underlying command rather than the shell tool
wrapper, both while running and after completion. Expanding the call retains its
full arguments. Native tools such as `rg` keep their structured call headings.
The live status line shows the current phase, elapsed time, and Cancel key.
Elapsed time counts active execution, not wall-clock time: the timer stops while an
approval or question popup waits for you and resumes when you answer, so the status line
and the exchange's final duration can read lower than the time since you submitted the
prompt. An exchange cut off because Forge itself stopped reports the active time at its
last recorded event.
Ctrl-C stops the execution timer and commits the interrupted exchange as
**Cancelled**. When a task has active work, Forge pauses the task at its current
phase. The command returns after the exchange owner commits the decision.
Forge then asks the provider to interrupt the turn, and the provider keeps
running for the next prompt. If the provider has not confirmed the interrupt
within two seconds, Forge ends the provider's processes and starts the
provider again before the next prompt runs. Forge also ends them at once when
the stopped work includes child agents or background terminals, or a prompt the
provider had not yet started. A prompt you send in the meantime waits for the
provider. Checks can still be closing. A paused task stops automatic continuation.
Prompts you send can still request work with the session's current permissions.
Use `/task resume`, `/plan resume`, or `/goal resume` to resume the current
task. Use `/goal resume <message>` to pass a message when resuming.

Starting a goal or a plan while a turn runs does not stop that turn. The new
task is current at once, and `/task` shows it. The running turn finishes on its
own, and the new task starts as the next turn. A new goal is also announced to
the running turn so the model can wrap up; a tool call that turn makes for the
replaced task is refused with the name of the new task.

When a plan acceptance waits for your answers to its execution questions,
`/task resume` opens those questions instead of resuming.
**Paused** appears while the session has no foreground work.

Use `/plan` to browse plans with a saved draft or submitted revision. **Resume task**
continues a matching paused or blocked task. **Start implementation** opens the
submitted revision for execution. **Reopen draft** starts a new planning task from
a cancelled plan's saved design, with a fresh workspace baseline. The picker asks
you to confirm when an action would replace another unfinished task.
On Windows, a Stop that ends the provider's processes on a Codex, Claude Code, or
Antigravity turn also ends a shell command's own processes when the provider ran it through the Microsoft Store build of
PowerShell, which Windows keeps outside the provider's process group. A command such as
`nu -c "sleep 25sec"` under Codex's PowerShell wrapper stops with the turn, and the next
prompt does not wait for it. If Forge cannot end such a process, the session reports
that it could not confirm cleanup of the stopped work. A process the command had already
detached from its wrapper before the Stop can keep running.
On Codex, an interrupted turn can settle as soon as Codex confirms the turn ended.
Codex owns any shell process that survives the interrupt.
Interrupting a turn also stops a Copilot shell command that the turn is still waiting on,
including the processes the command started, such as `nu -c "sleep 60sec"` under
Copilot's PowerShell wrapper.
Steering does not stop it. A command started in the
background, or one that outlasted its initial wait, keeps running across turns.
Thought headers show successful/total tools and append changed-file counts when
nonzero. Repeated successful edits to one file count once. Individual tool errors
and compaction details remain available in the expanded timeline.
Press `<leader>c` in the timeline or submit `/compact` in the composer to compact the
current session. The timeline shortcut keeps the composer draft. Configure or
disable it through `keymaps.harness.compact`.
Manual compaction requires provider support, which Antigravity lacks. Forge asks the
provider to compact the conversation's context and adds one
`Context compacted` row with the context size before and after the compaction, as the
provider reports them; a provider that reports no counts gets no figures. Both figures measure
the whole context, so on a short conversation they can rise: a summary longer than the few
messages it replaces outweighs them. Sent during a turn,
it stops the turn; the status and the exchange heading then read `Compacting` and count the
compaction's own time while the provider works, and the heading keeps that word until the turn
runs again on the compacted context. The row sits inside that
exchange, above the output of the turn that ran again, and ends with `turn ran again`.
When the provider declines, for example because nothing is left to compact, the row reads
`Context not compacted` followed by the provider's own explanation, such as Copilot's
"Nothing to compact." or Claude Code's "Not enough messages to compact.", and the notice
repeats it. A turn that `/compact` stopped runs again whether the provider compacted, declined,
or failed, so the exchange never rests on `Paused` waiting for a resume that nothing sends.
It runs again with the input it was given, also after a model, thinking-level, or permission
change: a plan revision keeps your change request, saved comments, and edits, and a turn that
was fixing failed checks keeps those checks and their output.
When Forge restarts a turn, a reply the old turn had completed moves into the exchange's
activity fold. The replacement reply appears below the fold as soon as it starts streaming.
A tool approval still waiting when a stop such as `/compact` ends the turn is cancelled, not
denied: the call reads as interrupted, and the turn that runs again may request it afresh.
Enable **Thoughts** in `/config` under **Display** to show the latest thought beside the
phase and its controls, after a `│` separator. The thought uses the remaining width,
with an ellipsis when it does not fit, and disappears when the controls need the whole
row. The option defaults to On, persists across sessions, and applies without interrupting an
active response. Thoughts never appear as commentary in the timeline. Only the latest
readable reasoning summary appears in status when this option is On. The preview
keeps its first sentence or standalone heading, including any ending punctuation.
Copilot supplies these summaries through its concise reasoning stream, independently of
the commentary shown in exchanges.
Reasoning completion updates the existing summary without restarting Thinking,
even when its snapshot arrives after response text. Received-byte progress and
tool-argument streaming do not count as reasoning text. Copilot remains active
until its session becomes idle, including native background work.

The live status heading shows how many checks have finished. When checks are the only
activity, the heading reads `Working` and shows the run's elapsed time. Each check
stays at the same indentation as other activity starts or finishes. Running checks
show progress and recent output, successful checks show the result and elapsed time,
and unsuccessful checks retain their reported cause. Pending questions follow the
checks, with their answer control beside the phase label.

Formatting checks show file counts only when the formatter supplies a total or reports
file outcomes. Otherwise, the running check shows its label and elapsed time.

**Auto-scroll at timeline end** under `/config` → **System** → **Display** is on
by default. Each transcript window follows new activity while it shows the bottom
of the timeline. Scroll up to keep your place, even while typing in the prompt.
Scroll back to the bottom to resume following. Turning the setting off stops
both live scrolling and the automatic reveal of completed responses.
Submitting a prompt always jumps to the bottom.
Folding progress or shrinking status can leave blank space below the transcript.
Active selections keep both endpoints and their selection type. If selected text
disappears, each endpoint moves to the nearest surviving position.

When an exchange finishes, Harness reveals the response only in windows that
were at the bottom. If the prompt and response fit, Harness aligns the exchange
to the bottom. Otherwise, it places the prompt at the top so you can read the
response from its beginning. Folded responses and exchanges that hand off to a
queued message skip this reveal. If the tab is hidden, Harness defers the
reveal until you show the tab again.

Codex and Copilot request concise reasoning summaries when the selected model supports them.
Claude Code always streams summarized thinking. Antigravity retains provider-defined summary detail
through its ACP integration.
Assistant commentary marked with an open circle is separate from the reasoning-summary setting.
To open the complete current status in a scrollable view, set
`keymaps.harness.status_details` to a key of your choice. Press `q` there to return.

While the turn waits for your answer to its questions, `Ctrl-S` and explicit
steering answer every pending question with the composer text, as **Other…**
does. The model waits inside its question tool and could not read a steer until
the question was answered. An optional question left over from finished work is
answered in its picker, and a prompt starts new work instead.
Explicit steering sends the current composer text to the active response while
preserving queued follow-ups. If the active turn ends before dispatch, the message
keeps its priority for the next eligible interaction. Harness never automatically
resends a message whose delivery is uncertain.
Use `Ctrl-S` for task commands such as `/goal resume`. Explicit steering leaves
these commands in the composer.
`Ctrl-S` submits the prompt and returns the focused composer to Normal mode.
When the session is idle, the prompt appears as the opening of its exchange.
When `Ctrl-S` accepts a slash command, the composer leaves Insert mode before
opening the command's picker or sending its request. Invalid or incomplete
commands stay in the composer for editing.
`Ctrl-Q` puts the prompt under **Queued follow-up inputs**. The host can show
a pending row while it handles earlier work. If submission fails, Forge
restores the draft when the composer is free or keeps it under **Drafts to
recover** while you continue typing.
Use `Ctrl-Q` with `/compact` to compact at that position in the queue.
Forge hands consecutive steers to the provider in submission order. When the
adapter confirms handoff separately, Forge can send the next steer while an
earlier acknowledgment is pending. Each steer keeps its own delivery status.
**Queued follow-up inputs** lists only messages you send. Forge schedules its
own task continuations without adding them to that list.
While a tool approval is pending, `Ctrl-S` can steer the active turn. The steer stays
under **Steering active turn** while the provider handles it. The approval still governs
its own tool request. An explicitly queued follow-up waits for the exchange to finish
and for any pending question to be answered.
Pending checks keep the exchange open and its status **Working**.
When the provider turn finishes, `Ctrl-S` can start another turn in that
exchange while checks are still running. Ready check results can travel
with that turn. If the provider accepts steering into an active turn, Forge
can deliver check results there. The provider handles native child replies.
`Ctrl-Q` waits to open a separate exchange after the existing exchange closes.
`Ctrl-I` (**Interrupt**) appears while user steering is pending on the active root turn.
Forge interrupts the root turn running when it handles the keypress and continues
that exchange while checks keep running. The provider controls what happens
to its native children during an interrupt. If the provider has
already confirmed every selected steer, the command does nothing. Forge sends the
steers still awaiting confirmation after the interrupt together in the replacement
turn, in order.
If the replacement fails before dispatch, Forge reports the cause and returns
proven-unsent steers as failed drafts for explicit retry. If the provider's
acceptance is uncertain, Forge reports that uncertainty. Ordinary queued
follow-ups wait.
For example, if **Show the failing test** has echoed and **Keep the fix local**
is still in status when you press Ctrl-I, the replacement starts with
**Keep the fix local**. The first steer stays in the interrupted turn.

`Ctrl-C` (**Cancel**) interrupts active work and discards queued user
follow-ups and unsent steers, including when the session is idle. A steer the
provider confirms during the interrupt stays in the interrupted exchange.
Forge leaves your current composer text alone. With a child timeline selected,
Ctrl-C interrupts that child and leaves the composer draft in place.
A message sent to a selected child returns to the composer if the child rejects it.

If Forge can prove the opening prompt never reached the provider, it removes the
provisional exchange and returns that opening draft to the composer. The composer
also keeps whatever you typed meanwhile.

During the opening turn of an exchange you started, Ctrl-C also tries to undo
that exchange if the agent has yet to produce commentary, answer text, or a tool
call. Reasoning leaves it eligible. Forge collects the interrupt first, so activity
that arrives during the interrupt still counts. Ctrl-C on a later turn cancels the exchange normally.
An early undo uses the same native conversation checkpoint as `/undo`. If the
provider can rewind to it, Forge removes the exchange from the visible transcript
and returns the opening draft to the composer. If the provider cannot rewind to
that boundary or the rewind fails, the exchange stays cancelled.

If delivery of an opening prompt remains unknown after the interrupt settles,
Forge keeps a draft with its delivery receipt. The queue shows **Delivery unknown**.
Use the retry key to send it again, or edit or remove the draft. New prompts can
start while that draft waits for your decision.

Ctrl-C sends the provider's own interrupt and keeps the provider process and its
conversation, whatever the turn was doing: answering, running a tool or a shell command,
waiting for the provider to confirm the prompt, or holding an unanswered steering
message. Forge first asks the provider to interrupt the turn. A command that
the provider leaves running after its interrupt is the provider's to end, and Ctrl-C
with nothing running does not end it either. Whether a parent interrupt reaches
native children depends on the provider. Ctrl-C does not interrupt a context
compaction that the provider has
already begun, which runs to its end.

The session reads as stopped as soon as you press Ctrl-C, and a prompt, `/goal resume`,
`/plan resume`, or `/task resume` sent afterwards reads as working at once. The provider
may still be handling the interrupt in the background, and the new work starts when it
has. Forge warns after 5 seconds without an answer to the interrupt. After 20 seconds,
or when the provider fails the interrupt, Forge reports an interrupt timeout or failure
that names the step it waited on. Forge tries to close the affected provider session.
If the session cannot close, Forge asks the provider instance to shut down.
Forge forces termination only if graceful shutdown fails or times out.
Successful cleanup leaves the original turn failure visible.
A prompt still in the queue can run after
recovery. A turn the host had already admitted fails with the same error.

Antigravity confirms a prompt only when its turn ends. Forge therefore treats a prompt as
accepted once Antigravity shows activity for it, such as reasoning, answer text, or a tool
call, and a Stop after that point keeps the prompt in the cancelled exchange without a
copy. A Stop before the first activity leaves the delivery unknown until Antigravity
answers the interrupt. It normally confirms the prompt with the cancelled turn's result
within a fraction of a second, and the prompt then stays in the cancelled exchange
without a copy. A Stop while a steering message is still unanswered keeps that message
queued as a `delivery unknown` copy, because Antigravity does not say which message its
output answers.

Task start and continuation headings keep their alignment when an exchange
settles. Wrapped headings stay visible. `◇` marks a notice without details,
`▸` marks folded details, and `▾` marks open details.

Stopping the first turn of a goal or plan preserves its start row. A goal or plan
stopped before its first turn begins has no row yet, and the row appears when you
resume it. Resuming a task sends its instruction again, even when the stopped
attempt may already have reached the provider, and leaves a paused composer queue
paused. Ctrl-C,
`/goal pause`, and `/task pause` pause the current task at its retained phase. The
exchange owner acknowledges the decision before native cleanup finishes. Already
committed output, check records, and worktree changes remain. Forge holds execution
ownership through cleanup and reports a cleanup failure if it cannot confirm what stopped.
A stopped exchange can lack a provider checkpoint. Conversation undo can still use
an earlier exchange with a recorded checkpoint.

When a turn fails in a way that leaves the provider's state unknown, such as a send
that ends without confirmation, Harness restarts the provider before it runs anything
else. New turns wait until the restart finishes. If the provider
cannot restart, the session shows an error, later commands fail immediately, and the
session must be reopened. Commands and prompts that were waiting for the restart fail
at that moment with the same error rather than when you leave Neovim. To reopen the
session, select it in `/sessions` and press `Enter`, even when it is the session you
are viewing. Harness retires the failed session's connection and loads the transcript
from storage. It prepares a new connection only when an operation needs the provider.
Choosing a working session only focuses it. If the shared provider runtime remains
unavailable, you can use `/provider` to open a chat with another provider.
A prompt Harness refuses before it reaches the provider, such as a bare `/read` or a
typed answer while a question needs its own reply, stays in the queue marked failed with
the reason. No turn runs or fails and the provider is not restarted; edit, retry, or
remove the entry there.

Forge shows observed child replies in the agent summary. They do not appear
under **Steering active turn**.

Forge sends your steer immediately. If the provider reads it within 64 ms,
it goes straight to the transcript. Otherwise it appears above queued follow-ups
in the status split under **Steering active turn**. Pending steers keep their
order even if the provider acknowledges them out of order. Each message stays
there until the provider reports that it joined the running turn. At that
point, the message moves to the transcript at the provider's reported position.
If the exchange ends without that report, Forge shows the unconfirmed message
directly below the folded heading. If Harness restarts the exchange, it carries
the steer in the replacement request without adding a second row. Stopping the
exchange does not start a replacement. Ctrl-C discards unsent steers and queued
user follow-ups, including earlier submissions still waiting for admission.
A new prompt sent after Ctrl-C can resume work. Sending a prompt clears the
composer immediately. The prompt appears in the transcript as soon as
the local host admits it into an exchange, while the provider may still be starting.
For Antigravity, Forge confirms a steer on the steer request's own
non-cancelled reply. ACP v1 has no separate live report that Forge can match to the steer.
The lower prompt buffer contains only the draft being edited.
The prompt grows with visual wrapped rows up to its configured maximum height.
Longer drafts scroll through wrapped rows without inserting newlines into the text.
Queued prompts remain visible until accepted. A submitted prompt that the session
neither starts nor steers at once, because other work holds it, joins the queued
messages after half a second; one that starts or steers at once never appears there.
If Harness rejects a submission before accepting it, the prompt and its attachments
return to the composer with the reason; when the composer already holds newer text,
they remain visible in red with the reason instead. `Alt-R` retries the first
failed message without changing the composer draft, and resumes a paused queue so
the message is sent. A message Harness marked unsent, such as one interrupted before
the model replied or before provider dispatch, can be retried while the queue is live.
Closing Neovim drops queued and failed messages. Switching Harness buffers or
reconnecting to the same live owner keeps them. With no failed message, `Alt-R`
resumes a paused queue. A failed
message pauses the queue, and a prompt you send after it runs as the next exchange
while the failed message stays, unsent, for `Alt-R`. Follow-ups queued behind a failed
message wait for it, and the heading then reads
`Queued follow-up inputs · paused · <M-r> retry`. For uncertain delivery, `Alt-R`
opens **Unconfirmed input**. Choose **Reconcile delivery** to check receipt and retry
only if the provider confirms it never received the message. Choose **Discard queue
entry** to let later prompts proceed. An unconfirmed editor
submission stays in the queue until the host confirms it or you discard it.
While checks run, a direct message steers the active turn or starts another turn
in the open exchange. Each completed check reports to the exchange that started
it, even while other checks are running. Queued follow-ups wait for the exchange
to close after its last check result and follow-up turn.
The prompt inherits ordinary text-buffer editing and navigation mappings. Harness
adds submission, queueing, steering, cancellation, mode, and effort controls there.
Use the composer to submit, edit, or retry queued prompts. Use the timeline for
diff visibility, diff presentation, and context compaction.
Normal mode also supports session commands, including `<leader>e` to reopen a pending
question or approval, `<leader>p` for artifacts, `<leader>g` to rename the session, `Space m` or `om` to select a model, help,
and closing Harness. While a plan awaits review, `<leader>p` opens it directly, including
after a paused restart. Submit `/artifacts` in the composer to browse all session
artifacts even while a plan awaits review.

A question popup closed on any of its pages, by its close key or the
interrupt key, leaves the question pending with its answers, and `<leader>e` reopens it; earlier
questions that were already answered or withdrawn do not stand in its way. The artifact list
omits cancelled plans. Their transcript rows still open submitted revisions, and
`/plan` offers **Reopen draft** when the cancelled plan has saved work. To abort
the active plan from its PlanReview buffer, press `<leader>r`. These hotkeys
also work with Read permissions.
In Insert mode, `Ctrl-J` inserts a newline at the cursor and preserves the draft.
`Ctrl-C` pressed in Insert mode keeps the composer in Insert mode at the same cursor,
including when Neovim is busy and delivers the key as an interrupt rather than through
the mapping.
Closing a picker returns focus to the window and mode it was opened from. A chain of
pickers, such as `/provider` followed by **Resume session…**, returns to the mode the
first picker was opened from, and a provider switch keeps the composer in that mode.
Press `Up` on the first draft line to recall submitted prompts. Repeated `Up` and
`Down` browse history, and `Down` past the newest entry restores your unfinished
draft and attachments. Inside a multiline draft, the arrows move between lines.
`Alt-Up` and `Alt-Down` also browse history. Prompt navigation and `Tab` focus the
timeline before navigating or toggling activity. Timeline row activation
and gutter selection remain in the upper pane.

In Forge diffs, characterwise and linewise Visual selections skip hunk headings
and context controls. Line numbers and change markers stay
unselected. Yanking preserves empty source lines and code indentation.
Normal mode can still land on a hunk heading to fold it. In the timeline,
expanded files and hunks start immediately after the guide, aligned with
the Edits label.

Press `W` to select whole lines including gutters, hunk headings and context
controls. Extend the selection, then yank it or press `<Space>l` to
copy the displayed lines to the clipboard. In the timeline this includes
the guides and markers.

To ask about part of the timeline, select it in Visual mode and press `A`.
Harness appends the selection to your draft as a Markdown blockquote and enters
Insert mode a blank line below it, ready for your question. A selection started
with `W` includes the displayed gutters.

Unknown or unfinished slash commands keep the draft and show a warning. A leading
path with a filename extension, such as `/workspace/screenshot.png`, submits and
queues as ordinary text. Extension detection also accepts spaces in a path on the
first line and attachments on later lines. Supported commands still take priority,
so `/plan inspect screenshot.png` starts planning rather than sending an ordinary prompt.

`M-s` edits the newest queued prompt in place and leaves the composer in Normal mode.
Repeating it moves backward through
the queue, and `M-t` moves forward while editing. Navigation preserves message order
and saved drafts. Leaving a message unchanged releases it, so only messages you
changed and the one open in the composer stay held. Earlier messages may execute,
but the first held message and all later messages wait. `Ctrl-S` saves the edit in its
reserved position, and the queue row shows the saved text from that moment while Harness
confirms the edit. If Harness rejects the edit, the row returns to the text Harness still
holds, a notice gives the reason, and the next `M-s` reopens your edit. Submitting an
empty edit deletes that message. Finishing restores
any unqueued draft that was in the composer before editing began.
While editing, `Ctrl-Q` instead removes the selected message from the queue and keeps
its edited text and attachments in the normal prompt. It does not submit automatically,
so you can steer that text into the active response or submit it later. Because the
prompt now holds that message, a nonempty unqueued draft from before editing, with its
attachments, becomes the newest prompt-history entry, and a notice says so: press `Up`
to recall it, and `Down` to return to the unqueued message. The upper bar
shows the configured unqueue and queue-navigation shortcuts during editing.
Messages still being submitted cannot be edited until the host acknowledges them.
The same applies while a previous edit is removing the message from the queue.
If delivery wins the race with an edit reservation, editing ends as soon as Harness
reports the delivery. Unchanged text was already sent, so the composer returns to the
draft it held before editing. Text you already changed stays as a normal draft, with a
notice; submit it to send it as a new message. Recovery never sends it automatically.

Paste an absolute file path into a Forge prompt to attach the file. Terminal
drag-and-drop works when the terminal pastes the dropped paths. Quoted paths,
paths containing spaces, file URIs, and multiple dropped files are supported.
Normal-mode `p` and `P` also select pasted file paths. Ordinary text pastes keep
their existing behavior. Clipboard image pixels stay outside this workflow.

Forge checks each pasted path asynchronously, then inserts an inline label such as
`[Image #1]` at the paste position. Delete the label to remove its attachment.
Forge keeps the labels in the submitted text and timeline. It numbers images
and files separately in prompt order, so you can refer to `[Image #1]` and
`[File #1]` in the same message.
The Harness composer also offers `/detach`. Prompt history and queued-message
editing keep the selected paths in order. Each send reads the source as it exists
at that time. A missing or unreadable source fails the send with its path so you
can correct it and retry.

Forge prompts share completion for `$skill`, `@path`, and applicable slash commands.
After a command name and space, fixed command suggestions match the text typed
so far. For example, `/goal res` suggests `/goal resume`, and `/goal impl @`
offers workspace paths for the goal text.
Model, thinking, and speed controls use the destination shown by the prompt.
Opening a picker keeps the draft available when you return.

Codex and image-capable ACP agents receive image inputs directly. Copilot receives
native file attachments. PDFs and other files sent to Codex or ACP are source
references the agent can inspect with tools. Finish pending source checks before
submitting. If the composer changes while a submit key waits for a preceding
paste, Forge keeps the newer draft and shows a notice.

`/config` controls **LSP**, **Subagents**, and **Session history** under
**Tools** for the selected scope. All three default to on. Subagent availability
depends on provider support. When a provider reads delegation at startup, the
running value stays in effect until the next provider start. The LSP toggle enables the
[LSP tools](lsp-tools.md) for code exploration and permission-checked symbol,
file, and directory renames. It also adds LSP guidance after the
Harness system prompt. Enabling the setting does not start language servers or
change interactive plan navigation.

`/config` and `:ForgeConfig` always open the configuration picker on **Global**.
The editable scopes are listed from lowest to highest priority.

- **Global** uses `$XDG_CONFIG_HOME/forge/config.toml`. Without an explicit
  `XDG_CONFIG_HOME`, Forge places `forge/` beside Neovim’s config directory.
- **User** uses `~/.forge/config.toml`.
- **Workspace** uses `.forge/config.toml` in the workspace root.

Two workspace values go at the top of `.forge/config.toml`, before any table
heading. Status reads and updates linked issue numbers in `issues = [12, 34]`.
Set `declaration_line_width = 100` to format captured declarations in new
plan drafts at 100 columns. The default is 80. Forge ignores `.forge.json`.

Put scoped preferences under `[settings]` in each file. For example, add
`show_context_growth = true` to show context growth for the scope. Forge starts
with built-in defaults and applies each configured value in priority order.
Existing conversations retain their session overrides. Workspace settings that
grant access or enable restricted tools require local approval. A workspace
setting can disable those grants without approval. Scoped logging preferences
take effect when the trace writer next opens.

The picker waits for the selected providers' model lists before showing
**Models**. Forge reuses the lists in memory across compatible sessions.
The first lookup can take longer. If a provider fails to respond, Forge
reports the error and leaves the other settings available. Reopen the
picker to retry discovery.

Use Up and Down to change categories, then press Enter to focus the settings
list. Up and Down now move
between settings. Left and Right cycle through values. Space toggles a switch.
On rows with multiple fields, Tab moves to the next field and Shift-Tab moves
to the previous one.
Esc returns to categories. Press Esc again to close the picker.

Use `[` and `]` to switch scopes. Tab and Shift-Tab also switch scopes from
the category list or a single-field row.

The right pane shows the selected setting’s description, default value and
inheritance chain. Values inherited from another scope name that scope.
`(overridden)` means a higher-priority scope
supplies the effective value, even if both scopes specify the same value.
Editing a field saves an explicit value in the current scope. Press `J` to
remove it and restore inheritance. Some fields, such as access policy and
compaction, inherit as a group. Press `?` for the picker’s key bindings.

Inspect the current session in the **Capabilities** category or with
`/capabilities`. Both views are read-only. The standalone `/capabilities`
heading identifies the provider and shows its version and connection type
when available. **Provider
defaults** describes support before a connection opens. **Current session**
shows what the provider reports for this conversation. Use Up and Down to
select an operation. The right pane explains what it does, how Forge or the
provider implements it, and any workarounds or limits. Narrow windows show
the explanation below the list or under the selected row. Page Up and Page
Down scroll long explanations without changing the selection.

**Immediate** changes can apply during a turn. **When idle** changes keep
the current native session. **Requires restart** means the provider must
replace or reopen its native session, which can also replace its CLI process.
For example, Codex reloads the thread on the existing app server. Claude
starts a new CLI process when its skills, MCP servers, or delegation change.
A write-scope change alone goes through Forge's permission callbacks.

**✓ Supported** means the operation is available. **◐ Limited** means it has
restrictions. **◐ Workaround** identifies another way Forge supplies a feature,
such as scanning files. An italic paragraph explains the workaround or suggests
an alternative when the operation is unavailable.

**─ Disabled** means Forge has turned the feature off. **─ Unsupported** means
the provider integration cannot perform the operation. Reopen the report to
refresh the current session’s capabilities.

**Providers** shows settings for Codex CLI, Copilot CLI, Claude Code and
Antigravity. Select a row marked `(managed)` to see why Forge controls it. Space and
Enter leave that value unchanged. **Background compaction** lets Codex summarize
older context while it continues working. This experimental switch is independent
of the automatic compaction controls under **Workflow**. When a saved choice
differs from the running provider configuration, a red reminder appears below the
tabs. Restart the Forge host to apply the change, or restore the running value
to undo it.

To set the Codex context limit, find **Context window** in the **Codex** section
of **Providers**. Press Enter and enter a positive whole number of tokens or **Auto**
to let Codex resolve the window from its own configuration. The field follows
the Global, User and Workspace scopes. Press `J` to remove the value in the
current scope and restore inheritance. Forge passes a numeric value as
`-c model_context_window=N` when it launches Codex. Compaction settings are
independent of this override. Codex controls whether subagents inherit it.

**Models** contains Ask, Utility and Background model settings. These inherit
through the three configuration scopes. Use `/model` to change the main model,
reasoning, speed or context window. Use `/provider` to switch the main provider.
Forge remembers those choices in `history.toml`.

From an empty chat, selecting a different provider opens a new chat immediately. If the current chat has exchanges,
choose **Fork to *provider*** (a fresh conversation on that provider seeded with a handoff
of this chat, whose timeline shows this chat's exchanges above its own), **New chat**, or **Resume session…** after selecting the provider. Only
Fork to *provider* requires the current tab to be idle: finish or cancel running or queued
work and submit or clear any unsent draft before forking. New chat and Resume session…
leave running work in the current tab going in the background. Other tabs
can keep working. The current tab shows the destination once its provider opens, and
Forge saves that provider as the default for later editor starts. If another
editor still owns a session you choose to resume, Forge opens its saved
transcript and saves the new default if Retry later gets live control. For
other opening failures, Forge reports the reason and keeps your current chat
and saved default. Forge also reports a failure to save the default if the chat
opens successfully.

Background’s **Provider** cycles among providers that support Background
sessions. Its **Compact** setting and threshold apply to Background sessions.
The main conversation’s compaction controls are under **Workflow**. Use the
**Context** field in `/model` to choose a context window tier when the provider
offers several. The context window and automatic compaction threshold are
independent settings.
Inline discussion composers opened with `A` show **Read-only** on the left
when writes are off and the selected model and thinking level on the right.
The thread header identifies the source. Use `/model`, `/effort`, or `/skills`
in the composer. You can also type a choice, such as `/effort high`.
`M-,` and `M-.` follow the provider jumplist, including its speed and context
settings. `/fast` and `/ultrafast` toggle supported speeds for the discussion.
The first send copies the originating
conversation through its latest usable committed checkpoint, or starts fresh on
the same provider if there is no usable checkpoint. Without an originating
chat, the composer starts with the workspace settings for `/new`. Use
`/provider` before the first send to choose another provider. In a new
standalone prompt, `/config` opens the same scope picker. Replies and
forks keep the provider that owns their conversation.
Sent discussions appear in `/sessions` under names based on where they started,
whether or not Forge copied a conversation. Status uses `diff@parquet.ts:2-3`.
Plan Review uses names such as `plan@overview:4-6`, `plan@flow:12-15`, and
`plan-diff@parquet.ts:2-3`. Plan prose uses saved source lines, not screen rows.
File headings omit the range. PR Review includes the PR number, as in
`pr#412@parquet.ts:2-3`, `pr#412@parquet.ts:base:8-12` for removed lines,
or `pr#412@parquet.ts:step-3` for a walkthrough step. Existing sessions keep
their names.

In `/config`, **Permissions** holds the extra readable and writable directories,
approval and execution timeouts, sandbox default, and Windows sandbox mode.
Forge currently exposes native OS sandbox control for Codex. The sandbox and
Windows mode defaults remain editable for other providers and appear gray when
the provider cannot use them. Windows mode also appears gray while the sandbox
is off. Row descriptions explain Elevated setup, Unelevated restrictions,
and MXC compatibility with Elevated fallback. See the
[official Windows sandbox documentation](https://learn.chatgpt.com/docs/windows/windows-sandbox)
for platform requirements.

Extra-directory settings open a text buffer with one directory per line. Save with
`:write` or Ctrl-S and press `q` to return; `R` reloads the saved list. Blank lines
are ignored, duplicate paths collapse to one grant, and every nonblank line must
name an existing directory. Failed saves retain the draft. Read and write lists
are independent, and neither changes sandbox settings.
After saving a question, its answer block shows the speed icon, model name, and
thinking level in the winbar's format. When the provider sends a reasoning summary,
the row appends its first six words and an ellipsis if more follow. Leaving and returning to the
block preserves the pending status and the eventual answer. Plan Review formats
Markdown and highlights fenced code in compact comments and answers. Closing PlanReview
while an answer, save, or review edit is running keeps the review open with the notice
"Plan review stays open until its running answers and edits finish."
If the buffer is forcibly closed, completed answers remain available after reopening.
Planning retains the session's current tool-approval mode. Set it under
**Approval** in `/permissions`.
Automatic plan acceptance belongs to the active task and is controlled only by
`/plan accept on/off`; it has no global configuration setting.
New sessions start in Ask. Plan → Execute retains the current session and its
tool-approval mode unless plan acceptance explicitly selects a different mode.
When plan acceptance asks for a tool-approval mode, press Enter on the mode to
continue as soon as Forge saves the choice.
Questions have no timeout. By default, the agent receives question IDs immediately
and can keep working while you answer. For an important decision that blocks
progress, the agent can request `wait: true`; the question appears as **Required**
and its tool call waits for the answers. Every question asked while a plan is drafted
or revised is Required: planning waits for your answer, and the status reads
`Waiting for your answer`. Quitting the editor or interrupting the turn ends the question
with it: the transcript reads `Question lost: <header>`, the plan is paused, and you
continue by typing the answer as a prompt and running `/task resume`. Cancelling the plan
with `/plan cancel` ends its questions with it and adds no such row. Open questions with
`<leader>e` or `/questions`; Tab and Shift-Tab switch questions, including answered drafts.
The picker title shows the current question and whether it is required or
optional. The right edge shows its position, such as `2/3`.
Each answer has a gray description aligned directly below it. A recommended answer appears
first, with **Recommended.** before its name. You still choose whether to accept it.
Use Up and Down to select an answer. Enter records a draft and advances to the
next unanswered question. Confirming the last pending question submits all
answers together. Ignoring an optional question counts toward completing that
set. Earlier answers remain editable until submission.
Press `C` on an answer to add instructions, then `Ctrl-S` to confirm that answer
with your text. Press `A` instead to ask about the highlighted option. The option
and input prompt turn green, and `Ctrl-S` sends the question without choosing an
answer. On **Other…**, Enter or `C` opens a freeform answer and `A` opens a
freeform question. Neither adds a suggested prompt to your text. From Normal
mode in the prompt, `Esc` returns to the options. If the prompt is blank, it
closes and the picker returns to answer selection without sending anything.
Otherwise your text and mode follow the highlighted option. Press `C` or `A`
to switch modes without losing text. `Esc` on the options closes the picker.
Closing the picker or
switching sessions retains each session's pending answers and text drafts. Pending questions branch beneath the
status text, with previews capped at two display lines and the answer hotkey beside
interrupt. The picker retains the full text. Optional questions remain answerable
after work finishes or chat execution is cancelled. Late answers do not restart
cancelled work. If you answer a paused task's question, Forge holds the reply
for that task's resume. You can chat without sending the reply. Clearing or
replacing the task removes the queued reply and keeps the answer in history.
The agent can retract a pending question with `question_withdraw`
and a reason. `H` in the picker includes answered history and allows explicit corrections.
Submitted answers appear as a blue, collapsed **Answered N questions** transcript row.
When an answer starts a new exchange, that row opens the exchange before its Thought
fold. Answers delivered during existing work stay in that exchange. Queued or failed
question replies retain their category in a separate status section.
Adjacent answered entries share one row, including answers submitted separately.
Answers retain this presentation while being delivered to an active turn; they do
not appear briefly as steering messages.
Expand it to read the questions and answers. Pending questions retain their status display
and picker behavior.
**Tools** contains toggles for LSP and Session history. The Subagents toggle
appears when the provider supports native delegation.
Both timeout settings show one value, such as `10m`. Enter opens an
inline editor: Up/Down adjust the duration, Enter saves, and Esc cancels. Values
step through `15s`, `30s`, `45s`, `60s`, then whole minutes from `2m` to `60m`.
The endpoints do not wrap.
**System** contains Thoughts, Token usage, Context growth, Transcript guides, Exchange timestamps, Sticky prompt, Auto-scroll at timeline end, Tree-sitter diff, Hide rename references, Highlight diff delimiters and Detect extractions under Display and Logging under Debug.
Logging opens the same picker as `/log`: None, Error, Warn, Info, and Trace.
Info is the default. It records rate-limited slow UI and queue-edit diagnostics
locally in `stdpath("cache")/forge/harness-perf.log`. Trace enables detailed
editor performance logging. The Rust host records connection and provider
lifecycle changes at Info. Trace adds message metadata at the editor and
provider boundaries.
`/log none|error|warn|info|trace` sets a level directly; `/log open` opens
the current session's JSONL log in Normal mode, with `N records lost` in its header when the host
failed to write records, and `/log clear` clears it. Saved choices persist
across restarts and override the Lua `log_level` default.
Use `/checks edit on/off` to control check-authoring permission.
Unsupported controls explain their restriction, and Windows sandbox options appear
only where applicable. Forge has no sign-in flow: sign in through each provider's own
CLI, such as running `claude` and logging in. A signed-out provider reports that its CLI
is not signed in.

The model picker, configuration page, and winbar name each model by the
provider's display name, such as `Opus 5.5`, when the provider publishes one.
Claude Code advertises aliases such as `opus` whose display name carries the
concrete version, and `/model` still accepts and completes the alias. Models
without a display name keep their identifier. The winbar shows the identifier
until the provider session reports its model catalog. Before a Claude Code or
Antigravity session's first message, `/model` starts a short-lived adapter to
read the catalog, so the first listing takes a few seconds.

Antigravity lists one row per model family. Use the **Reasoning** column to
choose a thinking level, or pass the level after the family name in `/model`.

Press `p` in the model picker to pin or unpin the highlighted model without
selecting it. Pins are shared per provider. Both `/model` and **Model** in
`/config` utility model pickers show pinned models first and mark them with a pin icon in the unlabeled
column before **Model**.

The model picker's **Context** value uses the provider's explicit context limit.
For the active model and tier, it uses the live session limit shown in the winbar.
Copilot tiers without an explicit numeric limit display their identifier, such as
`long_context`, until the provider reports their active capacity. Billing thresholds
and output allowances do not increase the displayed context size.

**Execution timeout** defaults to **10 minutes**. Forge keeps the deadline for
each check even after `check_run` returns. Output, progress and later setting
changes do not extend it. If the deadline expires, Forge stops the check and
reports a failure after collecting the process. A separate inactivity limit
can stop a check sooner if it produces no output or progress for five minutes.

Native tools use this setting as a default only where the provider supports it.
Other tools follow provider limits and may run until you use Stop. Some changes
require reopening the session. Forge does not interrupt a turn just because a
provider omitted a tool completion event.

Approval timeouts run independently of the picker. An expired approval rejects
that one request, not your instruction: the agent receives the rejection and
continues the requested work in a follow-up turn without asking you to confirm.
The agent does not repeat the expired request on its own, but when you ask for the
operation again it requests it again for your approval.
An idle session has no periodic timeout check. Changing a timeout affects future approvals without
extending an existing deadline. Ordinary submitted messages update the display
immediately, then Harness starts, steers, or queues them according to the actual
execution state. Queue editing remains local while an asynchronous reservation
protects the message from delivery. Failed operations retain drafts and show their
diagnostic separately from task status and review actions.

Question-picker answers and clarifications use the same durable delivery path.
Saving them does not wait for provider execution. Clarification leaves the question
pending and runs a read-only discussion; required work resumes only after every
required question resolves and its answer has been delivered.

Queued messages and operation receipts persist in the session's input journal.
Restart recovery suspends unfinished delivery and reconciles provider evidence;
it does not automatically duplicate an uncertain send.

`/checks` opens project checks. `Space` toggles whether agents can use the
selected check and saves the worktree preference in Forge’s private preferences. `●` means available and
`○` means ignored. `Tab` expands or collapses details, and `J` asks before
deleting the selected check. These keys appear in the quick-help footer.
Press `Enter` on a check to open its definition in `.forge/checks.toml`.
`/checks edit on`, `/checks edit off`, and **Check editing** in `/permissions`
change the current session's permission to edit check definitions.
If the agent is working, Harness resumes the same request with the updated
tools. Checks already running continue. An idle session stays idle.
The `forge-checks`
skill supplies setup guidance. Bare `/checks edit` is not a command.
The Harness winbar appends `ce` to the permissions code while editing is enabled.
See [Project checks](checks.md) for publication approval, command templates, and explicit selectors.

The winbar also shows the selected workflow and phase: `plan · draft`,
`plan · review`, `exec · implement`, `exec · check`, `exec · resolve`,
`exec · verify`, or `goal · work`. Pausing preserves that label, such as
`exec · check · paused`. A planning turn may resubmit its plan before it ends,
so the label changes to `plan · review` only once the submitting turn settles. A
`/compact` while a plan waits in review runs no planning turn, so the label stays
`plan · review` while it compacts. A
revision whose acceptance is already decided, such as the one a saved comment
produces under automatic acceptance, goes straight from `plan · draft` to
`exec · implement`. Resuming Check runs Harness checks locally rather than
starting a model response. Plan acceptance keeps the same task identity as it
starts Implement. The implementer runs relevant checks, writes `implementation.md`
and calls `plan_complete` once. Forge records differences from the accepted
plan automatically. These differences do not block completion.

Expand **Execution report** in the timeline to see **Implementation** and
**Verification**. When files differ from the plan, expand **Plan deviations**
and then a file to see what changed.

Open the report in PlanReview to compare the saved declarations. Use `S` and `U`
to move files between Viewed and Unviewed, `A` to ask a question and `C` to
leave feedback. The report tracks viewed files separately from the plan.

Automatic continuation stops after five consecutive exchanges without
observable progress or the configured total allowance, which defaults to 20 exchanges.
Forge counts an exchange once when it closes, after its checks and follow-up turns settle.
Reads and phase changes do not replenish the allowance. Explicit task resume
starts a new allowance while retaining the phase, accepted artifact, and findings.
A goal or execution that stops this way, or because the model reported that it cannot
continue, shows `· blocked` in the winbar and adds a transcript row that names the
cause, such as `Execution blocked: 5 consecutive exchanges changed no files`, followed by
`/task resume` and `/task clear`. The status split names the same cause while the task
stays blocked: `Blocked · 5 consecutive exchanges changed no files · /task resume · /task clear`.
After a host restart, unfinished tasks require explicit resume before work starts.
A review decision is an explicit resume: accepting a paused plan with `oY` or requesting
changes with `oN` resumes the task, so an execution question appears at once.
A revision that ends without resubmitting, after five exchanges without progress or at the
total allowance, returns the plan to review at its last submitted revision with a
`Plan revision stopped` row; the plan never fails, and the comments sent with the request
stay in the review.
A first draft that stops this way reads `Planning stopped · no progress limit reached`.
A prompt you type then reaches the model as conversation, and `/task resume` plans
again with it in the conversation.

PlanReview shows declaration changes with nearby context lines and enclosing
declaration boundaries, using the regular diff grouping rules. Nearby method
changes share their enclosing `impl` context. Distant changes appear in separate
groups without repeating that `impl` header. Explicit reference navigation can
reveal nearby context around a declaration outside the displayed changes.
Regular diffs and PlanReview render enclosing declarations as syntax-highlighted
source lines. Use the gutter arrows to reveal captured context within a declaration.
New functions and methods contain an `Algorithm` block in academic pseudocode.
Algorithm and Change blocks highlight control keywords, operators, literals, and identifiers.
PlanReview displays Change additions and removals in the standard diff gutter.
Calls such as `delta(time)` read as plain identifiers, and constructors retain type highlighting.
`#` comments and `...` elisions use comment coloring.
Write operations as calls such as `spawn_square(...)`. Prose statements, prose expressions,
and adjacent operands without an operator are rejected at submission. Use comma-separated
tuples and lists, and keep each complete statement on one line.
Wrapped rows preserve source indentation after the diff gutter.
Press `.` on a parameter name in either behavior block to jump to it in the function signature.
Press it on a qualified name, a capitalized type or constructor, or a member of a typed
parameter to jump to its declaration. Ambiguous matches report the candidate names without
moving the cursor. Jump-back returns to the original token.
Unqualified lowercase calls represent abstract operations and have no declaration
navigation target, even when a function of that name exists. They do not require
implementation functions, and a name that resolves to nothing is not an error.
Reference search (`or`) lists usages in declarations and source.
Every declaration a plan introduces, including enum variants and struct fields, needs a
documentation comment (`///` in Rust, `/** */` in TypeScript) directly above it.
Assign with `←` or `<-`, compare with `=`, `≠`, `is`, or `is not` (as in `target is none`),
compute remainders with `%` or `mod`, and loop with
`for each item in items` or `for item in items`.
PlanReview starts with each file folded in Changes and Tests. Press `Tab` on a file heading to
load its complete changes or tests on first unfold. Changes shows a file when it has changed rows
visible under the current filters.
Press `Enter` on a modified or deleted file heading to open its workspace file in a new tab.
Reopening the same plan in the same Neovim process restores each file's fold state,
including across revisions. Changes and Tests remember their file folds independently.
Under Changes, each file starts in **Unviewed Changes**. As in batched PR review,
press `S` on a file heading to mark the file viewed, or on a changed line to mark its hunk.
On a hunk heading, `S` moves all the raw changes shown together there. `U` moves changes back.
In Visual mode the commands move the selected changed lines. A partially viewed file appears
in both sections. Neither review command stages changes in Git.
As in Forge Status, the cursor and scroll position stay in place when the file moves.
If the next file takes its row, you can press `S` again to mark that file viewed.
Comments and questions stay on their original lines. Reopening the same revision restores its viewed
files, including after restarting Neovim or opening that revision from history. A new
revision starts unviewed. If you last marked files with a version of Forge that tracked
only whole files, those marks do not carry over. Your revision and comments are unchanged.
PlanReview shows up to three nearby lines on each side of a change and the enclosing
function and class headers. Use the gap controls to reveal more context. Even in All,
distant edits stay separate. An unchanged signature appears once with both line
numbers and no change marker.
A file heading such as `Modified src/app.rs +1 ~2 -5` counts added, modified, and
removed declarations across the whole file. A signature change and a planned behavior
change on the same declaration count once. Imports and comments contribute zero.
Both Public and All show only nonzero counts. A file with zero or unavailable
declaration counts shows just its status and path. Hunk headings count lines.
Algorithm and Change bodies open in full when you expand a file. Press `Tab` on the
function signature or inside its body to fold all pseudocode. Press `Tab` on the folded
signature to reopen the entire body.
Write constructions explicitly as `Projectile(damage = 1)`, `Velocity(direction)` for a tuple
struct or variant, or `CombatEntity()` for a marker. Keep construction separate from the
operation that queues or inserts it. Name the fields and types a function uses inside its
Algorithm or Change; plans have no Calls, Constructs, or Accesses sections to fill in.
New plans start with an empty `docs/overview.md`. Submission requires only non-whitespace text in the overview. The global `forge-planning` skill provides a suggested template.
Submission checks statement syntax and indentation, including branch and loop structure, and
reports every violation in one response, each with the callable, the behavior block line, and the
rejected text. Drafts can remain incomplete while edited. If a captured repository file changed, the planning agent receives the refreshed baseline diff and can revise or resubmit the same draft. Forge reports body-only edits even when the declarations are identical. The next successful submission creates the review revision.

If project checks or their helpers change during submission, Forge keeps the draft editable and asks the planning agent to resubmit it with the current checks.
For a matched function with a new `Change` block, Forge compares the old pseudocode
(`-` and shared lines) with the new pseudocode (`+` and shared lines). It highlights
changed words and shows shared lines once. A literal `...` marks an authored omission
and cannot expand like a gap between declarations. A leading `...`
marks earlier omitted statements. A hunk at the start of the function begins directly
with its first row.
Separate old and new signatures have separate folds. When a comparison shares one
signature, its fold controls both versions of the pseudocode.

The agent writes flows in `plan:flows.md`, with one heading per
independent flow, a short description, and a fenced
Mermaid diagram. A `sequenceDiagram` shows a flow that crosses ownership
boundaries, a `flowchart` shows branching inside one owner, and a
`stateDiagram-v2` shows a lifecycle. PlanReview displays diagrams inline with
a black background in terminals that support Kitty graphics. When inline
display is unavailable or rendering fails, the expanded flow shows its
Mermaid source.
Flows start collapsed. Press `Tab` on a flow title to unfold or fold its
description and diagram. Moving up or down stops once at the inline image and
passes over the hidden Mermaid lines.
Press `b` on a flow title or inside the flow to open the diagram in your
default browser. The page fits the diagram to the window and has an
**Actual size** toggle.
Use `:ForgePlanDiagramSource` to switch between diagrams and source in the
current review.

Fenced code in the plan narrative uses syntax highlights for supported
languages and retains them when the window width changes.

Inline-code names in plan prose use declaration-kind colors when the proposed
plan resolves them. Go to definition opens that proposed declaration, including
private declarations hidden by the Public filter. Ambiguous names open a picker.
Definition jumps reveal omitted declarations and open their enclosing folds in
PlanReview. Definitions outside the plan open in normal source buffers.
The `open` action uses the same definition navigation, or opens the source file from a file heading.
Declaration navigation never opens a popup.
While a planning response is running, follow-up instructions can revise and resubmit the plan
in that same response. A later edit requires a new submission before review. Submission never
authorizes implementation.
Press `A` to ask a question or `C` to add a comment on a plan line or selection.
Inside a comment card, the cursor moves through the question, comment, and answer text.
Markdown renders inside the card, including syntax highlighting for fenced examples
when the language parser is installed. Visual selections and yanks skip the card headings,
dividers, padding, and borders.
Existing threads start folded when you open the plan. Each summary shows its question
and comment counts. Press `Tab` on the summary to expand it, or anywhere in the thread
to fold it again. On blank lines inside a card, the cursor stops at the text column.
On a declaration diff, the popup starts empty. Its title and the saved card show the file
and old/new line ranges from the diff gutter. Forge sends those lines and their selected
text with your question or change request, separately from what you type. A reply in a
diff thread keeps the original excerpt. Selecting part of a reply adds that text to the
context. Other plan selections still open as quotes in the popup.
The card stays boxed as you move through it. Plan Review scrolls to the bottom of its
thread and opens a multiline input aligned with the card's borders.
In Insert mode, `Enter` adds a line. `Ctrl-S` or `:write` saves feedback and closes
its composer once the save succeeds. A failed save keeps the text and attachments
in the composer. In Normal mode, `Enter` keeps the draft in the review for a later
save. `Ctrl-C` cancels the input.
Press `oY` to accept a plan. If captured files changed or proposed destinations are now
occupied, Forge lists the paths before opening the approval comment. Press `y` to ask
the planner to refresh and resubmit the plan with your saved feedback, or `n` to return
to the review. Press `oN` to request changes. Forge includes stale paths with your feedback
in the planner's prompt.

Accepting an implementation amendment resumes the same task in a new exchange, even
if implementation was paused. The exchange that submitted the amendment keeps its
review decision and checkpoint.

Approval and change requests use the working review at submission time. Changes
to the open review also leave rename and test deletion confirmations active.
The approval and change request popups both accept an optional comment. Press
`Enter` or `Ctrl-S` in normal or insert mode to submit. Approval accepts an empty
comment. A change request needs an overall comment, a saved or unsaved inline comment, or
a review edit; an empty request is refused with that reason and the review stays open.
`Esc` or `Ctrl-C` cancels the decision. Approval comments remain with the accepted
revision and are included in execution context. A plan changed while its popup is
open must be reviewed again before the decision can be submitted.
Accepting with inline comments asks the agent to revise the plan first. The revised
submission returns for review unless automatic acceptance is enabled for the task.
Each comment includes its source context and any question-and-answer thread it
belongs to. Question-only threads are not sent as change requests. Each change request
opens a new exchange with `Plan revision requested`, even when you request changes
immediately after submission. The submitted plan and its answer stay in their original
exchange. Expand `Plan revision requested` to see one fold per `C` comment.
Its heading identifies the reviewed location. Inside, the discussion runs through
the selected message and ends with the change request. A single-line prompt or
request uses `●` and an answer uses `○`. Longer messages show their first line
with a fold arrow in place of the dot. Expand each independently to read the rest.
Press `Enter` on the revision to open it, on a comment heading to find the comment,
or on a discussion message to jump to it in PlanReview.

When no comment needs a change, the agent resubmits the unchanged plan.
Review edits and saved comments travel with every message you send the planner while
they are pending, including a question about the plan, so the review always shows what
acceptance runs. Once a later revision replaces the document, edits and comments that
reached the planner retire; any that did not stay pending, comments keep their lines when
the new revision still has them, and a notice names the rest. Renaming a declaration
highlights every place it changes, including signatures, code blocks, test descriptions,
and planned exports, and asks for confirmation before applying; a name that already
exists in the scope is refused. Turning a check off and back on, or a planner that writes
Windows line endings, does not count as a change to the plan.
Every new Plan task starts with automatic acceptance off.
Forge gives automated plan resolution one minute. If it expires, the agent receives a Harness bug diagnostic asking it to stop and report the error. Your draft stays available. Time spent reviewing a submitted revision is outside this limit.
Use `/plan accept on` or `/plan accept off` at any time during a Plan or Implement task
to change automatic acceptance without interrupting the agent. The winbar appends `pa`
while it is on. Turning it on leaves any revision already awaiting review unchanged.
Use the review's explicit acceptance action for that revision. A later eligible submission
records approval for its own revision. At normal exchange close, implementation uses
the session's current tool approval mode. Automatic acceptance skips the tool approval
mode picker. Turning it off restores manual review for future submissions.
Successful full submissions check this task setting; drafts and
failed submissions never authorize implementation. The setting survives submissions,
pauses, and restarts until changed or the task ends. Requesting changes leaves it
unchanged, as does accepting inline feedback. Turn it off before resubmission when
another review is required.
Save pending annotations before a definition jump that changes the projection.
Test names use function highlighting and omit the leading `tests::` in the file
list. Navigation and test selection retain the full qualified name.
Names absent from the plan fall back to exact workspace symbol lookup through
running project language servers. Removed declarations do not fall back to old
source definitions. A delayed jump can still open its destination after you move
the cursor. Press `Ctrl-O` to return to where you were when the jump completed.

PlanReview has three independent filters. `<leader>v` switches between All and Public declarations.
`ot` shows or hides the Tests section and Rust test declarations. `oi` shows or hides imports.
Configure the keys through `keymaps.diff.toggle_visibility`, `keymaps.plan_review.toggle_tests`,
and `keymaps.plan_review.toggle_imports`.

The PlanReview winbar shows the number of requested changes when
there is at least one `C` comment. Draft and saved comments both count, including
follow-ups. `A` questions, answers, and walkthrough cards do not count.

Inside PlanReview, `ol` shows the captured definition of the entity under the
cursor, and `os` shows the canonical plan document as JSON. Both open read-only
popups. Configure them through `keymaps.plan_review.entity_info` and
`keymaps.plan_review.schema`.

Inside PlanReview, `oc` opens plan-specific check selection. Space toggles a
check, with `●` for enabled and `○` for disabled. Visual `j` deletes selected
planned tests or disables selected checks after confirmation.
Under Changes, Rust tests follow normal declaration visibility. Use `<leader>v` to see private
test functions and private `#[cfg(test)]` modules in All. Planned cases also appear in Tests.
The Tests section groups cases under New, Modified, Deleted, or Unchanged file headings.
Expand a file to see its test names and descriptions. These rows
use shared diff gutters and full-line backgrounds, including orange `~` rows for modified cases.
Select either a test name or its description to delete that planned case. Deleting the last
case removes its empty file group without deleting project source files.

## Build and diagnostics

| Command | Arguments | Behavior |
| --- | --- | --- |
| `:ForgeBuild` | None | Build the debug executable with optimized external dependencies |
| `:ForgeBuildRelease` | None | Explicitly build the release executable |
| `:ForgeStartupLog [harness]` | Optional `harness` | Open host diagnostics, or the current editor's detailed Harness startup timings |
| `:ForgeCache` | None | Show resident Tree-sitter, diff, Git, and plan cache counts across the current host. Press `r` to refresh or `q` to close. |
| `:ForgeGitConfigCacheReset` | None | Clear the cached Git configuration location |
| `:ForgeDebugBackgroundTimeline [session_id]` | Optional saved Background session ID | Inspect generation history, provider status, failures, and compaction |
| `:ForgeDebugCommitPromptPreview [comparison]` | Optional `status` (default), `head`, `staged`, or `latest_commit` | Inspect the exact system instructions and compact commit context without calling a model |

`ForgeDebugCommitPromptPreview` defaults to `head`, including staged, unstaged,
and untracked changes. It uses the current Forge Status workspace when invoked
there, otherwise the current working directory. The read-only scratch buffer shows
the UTF-8 input size, system instructions, and user prompt. Press `q` to close it.
Long lines wrap at word boundaries without changing the prompt text.
Each invocation collects current repository state. Empty comparisons appear in
the buffer, and failed requests produce an error notification.
Renamed files appear once in the compact file list with their original path and
have no detailed content excerpt, including when the rename also contains edits.

Forge launches the debug executable by default. `:ForgeBuildRelease` does not
switch the runtime profile. Set `vim.g.forge_build_profile = "release"` before
loading Forge to select the release executable explicitly. `:ForgeBuild` always
builds debug, including when the current runtime selects release.

A successful build does not replace an executable already loaded by a running
host. Restart Neovim to use the rebuilt host. Compilation errors appear as build
failure notifications. See [Building and testing](../contributing/building-and-testing.md)
for the contributor workflow.

GitHub PR and review views are opened by their integration, rather than by an
additional standalone Forge PR command.

When ForgeStatus `opr` or `:GithubPRCreate` creates a draft, Forge uses the first
line of the earliest commit on the branch as the title. The body starts empty unless
the checkout contains `.forge/templates/pr.md`, in which case Forge uses that file's
Markdown. Merge conflicts stop draft creation before Forge pushes the branch.
