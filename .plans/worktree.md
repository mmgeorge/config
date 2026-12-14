# Open Git worktrees from ForgeStatus

Add two normal-mode actions to ForgeStatus for the repository shown in the buffer. Both leave the original Neovim session, working directory and unsaved buffers intact. Forge must work without Nushell installed.

| Default key | Action | Result |
| --- | --- | --- |
| `wn` | New worktree | Pick a base branch, name a new branch, create its linked checkout, run optional setup and open Neovim in a new WezTerm workspace. |
| `wo` | Open worktree | Pick an existing checkout and focus its Neovim pane, starting Neovim if needed. Never run setup. |

Leave cloning, removal, pruning and branch deletion out of scope. Keep the existing terminal and shell commands available independently.

## Create a worktree

Lua captures the Status repository and source checkout before opening the shared picker. Check for a local WezTerm pane before creating anything. Cancelling either prompt leaves Git and WezTerm unchanged.

1. Offer local and remote base branches with unambiguous ref names. Preserve the selected ref and commit. Prefill the editable branch name with the configured prefix, falling back to the same repository prefix as `bc`.
2. Show the proposed destination as the name changes. For a bare layout such as `webgis/.bare`, place `team/topic` at `webgis/team/topic`. For an ordinary repository, use the parent of existing linked checkouts when unambiguous, otherwise the parent of the primary checkout.
3. Have the Rust Git backend revalidate the source repository, base commit, branch name and destination at execution. Reject collisions, paths outside the chosen parent and stale selections. Use Git worktree creation with a new branch without switching the source checkout. Never force, overwrite or prune a registration.
4. After Git succeeds, run the configured setup command once, then hand the verified checkout to WezTerm. Show progress during creation and setup. Keep the editor responsive.

If setup fails, show the checkout path and command diagnostic. Offer an explicit retry for that checkout without repeating Git creation. If opening fails, keep the checkout and point the user to `wo`. Never roll back by deleting files or a branch.

## Configure setup by repository path

Keep executable commands in trusted user Lua configuration. A checkout cannot opt itself into running a command through its project settings. The proposed Forge setup options look like this.

```lua
worktree = {
  repositories = {
    ["~/Developer/webgis"] = {
      branch_prefix = "mmgeorge/",
      setup = { "python", "~/Developer/tools/setup-webgis.py" },
    },
  },
}
```

Expand home directories and normalize configured roots and Git paths consistently, including Windows case handling. Use the common Git directory to identify the repository across linked checkouts. For a primary `.git` directory or a `.bare` store, match its parent. Match other bare stores by their canonical directory. Use exact matches. Unconfigured repositories skip setup.

Launch the argument list directly with the new checkout as the working directory. Expand leading `~/` in configured paths without shell interpolation. Inherit the normal process environment and supply these values.

| Variable | Value |
| --- | --- |
| `FORGE_REPOSITORY_ROOT` | Canonical root used for configuration lookup |
| `FORGE_SOURCE_WORKTREE` | Checkout where the user invoked `wn` |
| `FORGE_WORKTREE_PATH` | Absolute path of the new checkout |
| `FORGE_WORKTREE_BRANCH` | Full local branch name without `refs/heads/` |

This allows per-repository scripts to seed Ferrous build artifacts or create WebGIS symlinks. Keep those policies outside Forge. The interpreter in the example is optional.

## Open a worktree

For `wo`, ask Rust for existing checkouts in the captured repository. Exclude bare storage, prunable entries and missing directories. Display branch and path, label detached checkouts explicitly and identify selections by canonical path. Revalidate the selection before opening.

Reuse the pane-bound request in [editor_workspace.lua](../wezterm/editor_workspace.lua) and the [WezTerm event handler](../wezterm/wezterm.lua#L123). Have Neovim write the request and emit the nonce directly to its terminal UI. Preserve the local request file check and timeout cleanup. Keep editor paths and configuration consistent with the invoking Neovim.

Use the existing `repo:branch` workspace convention and a path-based identity for detached checkouts. Verify checkout identity before focusing a same-named workspace from another repository. Focus an existing Neovim pane, spawn an editor tab if the workspace lacks one, or create the workspace at the checkout root. Preserve repository layouts without launching a second editor or repeating setup. Distinguish request receipt from successful editor launch and surface WezTerm errors.

Use [worktree-open.nu](../nushell/worktree-open.nu), [worktree.lua](../wezterm/worktree.lua) and [create-worktree.nu](../scripts/create-worktree.nu) as behavioral references. Do not invoke the shell commands, the Nushell creation runner or a layout startup command that requires Nushell.

## Integration and verification

Register both actions in the [shared command specs](../nvim/lua/forge/shared/command_specs.lua), [keymap defaults](../nvim/lua/forge/infra/config.lua) and [Status context](../nvim/lua/forge/views/status/status_context.lua). Derive hints and help from the specs. Document the commands, setup contract and ownership in the Forge user and architecture guides.

- Cover ordinary and bare layouts, linked source checkouts, nested branch names, moved refs, path conflicts and detached selections in Rust tests.
- Mock host responses, process execution and terminal delivery in Lua tests. Cover cancellation, configuration matching, setup order, retry, missing WezTerm and opening without setup.
- Exercise workspace creation, pane reuse, missing editors, name collisions and duplicate launch prevention with WezTerm mocks.
- Run targeted configured checks, then the final Forge build before host-backed verification. Verify both commands with Nushell absent and no setup configured. Confirm the original editor remains open.
