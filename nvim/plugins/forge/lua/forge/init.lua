---Public Forge API. `lua/plugins/forge.lua` calls `setup` once and maps user commands to these
---functions. Views and services require each other directly instead of going through this module.
---@class ForgeModule
local M = {}

local config = require("forge.infra.config")
local highlights = require("forge.infra.highlights")
local commands = require("forge.views.commands")

highlights.setup()

---@class ForgeStatusCommandSpec
---@field prompt_slash? string Slash command registered on agent-facing prompts.
---@field id string
---@field label string
---@field desc string
---@field modes string|string[]
---@field keymap? "status"|"review"|"diff"|"harness"
---@field visual? boolean
---@field hints? table<string, fun(context: table): string?>
---@field views? table<"status"|"pr"|"diff"|"review", boolean>

---Merge user options into the defaults and connect the shared editor services.
---@param opts? ForgeConfig
function M.setup(opts)
  require("forge.views.harness")
  require("forge.infra.pane_editor").receive_worktree_with(require("forge.views.harness.worktree").receive)
  require("forge.shared.prompt").setup_controls(require("forge.views.harness.commands").prompt_controls)
  require("github.issue_actions").start_worktree_with(function(...)
    require("forge.views.status.worktree").for_issue(...)
  end)
  require("forge.lsp.bridge").install()
  require("forge.lsp.server_status").setup()
  require("forge.infra.perf").configure_from_forge_options(config.setup(opts))
  highlights.setup()
  require("forge.views.harness.selection_menu").setup()
  require("forge.text").setup()
end

M.open = commands.open
M.open_branch_diff = commands.open_branch_diff
M.open_file_revision = commands.open_file_revision
function M.open_harness() require("forge.views.harness").open() end

---@class ForgeNewSessionSelection
---@field provider? string
---@field model string
---@field reasoning_effort? string

---@param initial_prompt? string
---@param selection? ForgeNewSessionSelection
function M.new_harness_session(initial_prompt, selection)
  require("forge.views.harness").new_session(nil, {
    open_mode = "tab", initial_prompt = initial_prompt, selection = selection,
  })
end

return M
