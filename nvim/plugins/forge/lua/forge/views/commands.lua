--- Open repository Status, branch comparisons, and historical source.
local M = {}

local config = require("forge.infra.config")
local notifications = require("forge.infra.notifications")
local git_provider = require("forge.git.git_provider")
local paths = require("forge.infra.paths")

local file_revision = require("forge.views.file_revision")
local native_main_status

local repo_relative = paths.repo_relative

--- Opens a read-only buffer with `file` as it exists at git revision `rev`.
---@param file string Repository file path string.
---@param rev string Git revision or commit hash string.
function M.open_file_revision(file, rev)
  file = vim.trim(tostring(file or ""))
  rev = vim.trim(tostring(rev or ""))
  if file == "" or rev == "" then
    notifications.error("ForgeFileRevision requires a file and a revision", "Forge")
    return
  end
  git_provider.git_root_async(function(root, root_err)
    if not root then
      notifications.error(root_err or "Not a git repository", "Forge")
      return
    end
    local relpath, rel_err = repo_relative(file, root)
    if not relpath then
      notifications.error(rel_err or ("Path is outside the git root: " .. file), "Forge")
      return
    end
    file_revision.open({
      rev = rev,
      path = relpath,
      cwd = root,
      on_error = function(message)
        notifications.error(message ~= "" and message or ("Git show failed for %s:%s"):format(rev, relpath), "Forge")
      end,
    })
  end)
end

---@class ForgeBranchDiffOptions
---@field cwd? string
---@field file? string limit the diff to one repo-relative file

--- Compare saved tracked files with the merge base of the revision and HEAD.
---@param branch string Comparison branch name or revision string.
---@param opts? ForgeBranchDiffOptions Options table with optional cwd or file filter.
function M.open_branch_diff(branch, opts)
  opts = opts or {}
  branch = vim.trim(branch or "")
  local file = opts.file and vim.trim(opts.file) or nil
  if file == "" then file = nil end
  if branch == "" then
    notifications.error("ForgeBranchDiff requires a branch or revision", "ForgeBranchDiff")
    return
  end

  local function open_for_root(root, root_err)
    if not root then
      notifications.error(root_err or "Not a git repository", "ForgeBranchDiff")
      return
    end

    local path = file
    if path and (path:match("^[/\\]") or path:match("^%a:[/\\]")) then
      local failure
      path, failure = repo_relative(path, root)
      if not path then notifications.error(failure or "Path is outside the repository", "ForgeBranchDiff") return end
    end
    require("forge.views.status").open_comparison({ workspace = root, reference = branch, worktree = true,
      path = path, name = path and "BranchDiffFile" or "BranchDiff", filetype = "ForgeStatus" })
  end

  if opts.cwd then
    open_for_root(opts.cwd, nil)
    return
  end
  git_provider.git_root_async(open_for_root)
end

--- Opens or focuses the primary Git status review buffer and triggers rendering.
---@param started_at? integer Command-entry monotonic time before lazy plugin loading, in nanoseconds.
function M.open(started_at)
  local command_started = started_at or vim.uv.hrtime()
  local origin = vim.api.nvim_get_current_win()
  local origin_buffer = vim.api.nvim_win_get_buf(origin)
  local filename = vim.api.nvim_buf_get_name(origin_buffer)
  local source
  if filename ~= "" and vim.bo[origin_buffer].buftype == "" and not vim.bo[origin_buffer].modified then
    local cursor = vim.api.nvim_win_get_cursor(origin)
    source = { filename = vim.fs.normalize(filename, { expand_env = false }), line = cursor[1] - 1,
      screen_row = vim.fn.screenpos(origin, cursor[1], cursor[2] + 1).row }
  end
  require("forge.startup_log").write("status.command.enter")
  require("forge.client").host_start()
  local native = require("forge.views.status")
  local workspace = vim.fn.getcwd()
  if native_main_status and native_main_status.workspace == workspace and native_main_status.state.active
    and vim.api.nvim_buf_is_valid(native_main_status.state.replica.buffer)
  then
    if not native_main_status.state.ready then return native_main_status.state end
    local window
    for _, candidate in ipairs(vim.fn.win_findbuf(native_main_status.state.replica.buffer)) do
      if vim.api.nvim_win_get_config(candidate).relative == "" then window = candidate break end
    end
    local created_tab
    if window then
      vim.api.nvim_set_current_win(window)
    else
      vim.cmd("tabnew")
      created_tab = vim.api.nvim_get_current_tabpage()
      window = vim.api.nvim_get_current_win()
    end
    local mounted, failure = native.show(native_main_status.state, window, created_tab ~= nil)
    if not mounted and created_tab and vim.api.nvim_tabpage_is_valid(created_tab) then
      vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(created_tab))
    end
    if not mounted then notifications.error(failure or "Status window could not be opened", "Forge") return end
    require("forge.startup_log").write("status.buffer.reused", {
      elapsed_ms = math.floor((vim.uv.hrtime() - command_started) / 1e6),
    })
    local state = native_main_status.state
    if source then native.reveal_line(state, window, source) end
    return native_main_status.state
  end
  if native_main_status and native_main_status.state.active then native.close(native_main_status.state) end
  vim.cmd("tabnew")
  local opening_tab = vim.api.nvim_get_current_tabpage()
  local window = vim.api.nvim_get_current_win()
  local opening_buffer = vim.api.nvim_win_get_buf(window)
  local state = native.open({ workspace = workspace, window = window, started_at = command_started,
    name = config.options.status_buffer_name or "Status", filetype = "ForgeStatus", initial_position = true,
    on_ready = source and function(opened) native.reveal_line(opened, window, source) end or nil,
    on_error = function()
      if vim.api.nvim_tabpage_is_valid(opening_tab) and vim.api.nvim_win_is_valid(window)
        and #vim.api.nvim_tabpage_list_wins(opening_tab) == 1
        and vim.api.nvim_win_get_buf(window) == opening_buffer and not vim.bo[opening_buffer].modified then
        vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(opening_tab))
      end
    end })
  native_main_status = { workspace = workspace, state = state }
  return state
end

return M
