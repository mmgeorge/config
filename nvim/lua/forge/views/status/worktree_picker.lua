local datetime = require("forge.integrations.datetime")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local rpc = require("forge.rpc")
local status_context = require("forge.views.status.status_context")
local status_render = require("forge.status_render")
local terminal = require("forge.views.status.worktree_terminal")

local M = {}

---@class ForgeWorktreeEntry
---@field checkout ForgeCheckout
---@field revision ForgeWorktreeRevision
---@field marker string
---@field pinned boolean
---@field archived boolean
---@field active? boolean
---@field workspace_error? boolean
---@field pr? {state:string,text:string}
---@field removing? boolean
---@field removed? boolean

-- Each checkout has independent markers so two editors changing different rows
-- never overwrite one another's selections.
local function marker(entry, flag, enabled)
  local path = entry.marker .. "." .. flag
  local ok, failure = pcall(function()
    if enabled then
      vim.fn.mkdir(vim.fs.dirname(path), "p")
      assert(vim.fn.writefile({}, path) == 0, "Could not write " .. path)
    else
      local removed, reason, code = vim.uv.fs_unlink(path)
      if not removed and code ~= "ENOENT" then error(reason) end
    end
  end)
  if not ok then notifications.error("Cannot update worktree " .. flag .. ": " .. tostring(failure), "ForgeStatus") end
  return ok
end

---@param repository ForgeWorktreeList
---@return ForgeWorktreeEntry[]
local function entries(repository)
  local directory = vim.fs.joinpath(vim.fn.stdpath("state"), "forge", "worktrees")
  local result = {}
  for _, checkout in ipairs(repository.checkouts) do
    local path = vim.fs.normalize(checkout.path, { expand_env = false })
    if vim.fn.has("win32") == 1 then path = vim.fn.tolower(path) end
    local key = vim.fs.joinpath(directory, vim.fn.sha256(path))
    result[#result + 1] = {
      checkout = checkout, revision = repository.revisions[checkout.path], marker = key,
      pinned = vim.fn.filereadable(key .. ".pinned") == 1,
      archived = vim.fn.filereadable(key .. ".archived") == 1,
    }
  end
  return result
end

local function before(left, right)
  if left.active ~= right.active then return left.active == true end
  if left.pinned ~= right.pinned then return left.pinned end
  if left.revision.committed_at ~= right.revision.committed_at then
    return left.revision.committed_at > right.revision.committed_at
  end
  return left.checkout.path < right.checkout.path
end

---@param entry ForgeWorktreeEntry
local function option(entry, repository)
  local checkout, revision = entry.checkout, entry.revision
  local path = vim.fn.strtrans(checkout.path)
  local name = checkout.branch or ("[detached] " .. vim.fn.strtrans(checkout.path:sub(#repository.root + 2)))
  if checkout.path == repository.source then name = name .. " (current)" end
  local upstream = revision.upstream
  local head = checkout.commit:sub(1, 7)
  local remote = upstream and upstream.commit:sub(1, 7) or ""
  local reference = upstream and upstream.reference:gsub("^refs/remotes/", "") or ""
  local pr = status_render.pr_chunks(entry.pr or { state = "fetching", text = "" })
  local activity = datetime.relative(revision.committed_at)
  local subject = vim.fn.strtrans(revision.subject)
  local section = entry.workspace_error and "Workspace status unavailable" or nil
  if entry.active ~= nil then section = entry.active and "Active" or "Inactive" end
  return {
    id = checkout.path, value = checkout, pinned = entry.pinned, section = section,
    label = (checkout.branch or "[detached]") .. "  " .. path,
    search_text = table.concat({ name, path, head, remote, reference, subject }, " "),
    columns = { activity, name, head .. " " .. subject, pr[1][1] },
    column_segments = {
      [1] = { { activity, "ForgeStatusDate" } },
      [2] = { { name, "ForgeStatusBranch" } },
      [3] = { { head, "ForgeStatusObjectId" } },
      [4] = pr,
    },
  }
end

local function remove(repository, entry, alive, finish, confirmation)
  rpc.repository_status_context({
    operation = "worktree_remove", root = repository.root, source = repository.source,
    checkout = entry.checkout, confirmation = confirmation,
  }, function(result, failure)
    if not result then
      finish()
      notifications.error(failure or "Missing worktree removal result", "ForgeStatus")
      return
    end
    ---@cast result ForgeWorktreeRemoval
    if result.state == "removed" then
      entry.removed = true
      marker(entry, "pinned", false)
      marker(entry, "archived", false)
      finish()
      return
    end
    if not alive() then return end
    local lines = { "Delete checkout and discard changes? [y/n] The branch will be kept.",
      vim.fn.strtrans(entry.checkout.path), "" }
    for _, change in ipairs(result.changes) do lines[#lines + 1] = vim.fn.strtrans(change) end
    require("forge.infra.confirm").open(lines, function()
      if alive() then remove(repository, entry, alive, finish, result.confirmation) end
    end, finish, { title = "Delete worktree" })
  end)
end

---Give a quick WezTerm reply a chance to group rows before the first frame.
---@param repository ForgeWorktreeList
---@param window integer
---@param parent_alive fun():boolean
---@param select_checkout fun(checkout:ForgeCheckout)
function M.open(repository, window, parent_alive, select_checkout)
  local list = entries(repository)
  local by_path = {}
  for _, entry in ipairs(list) do by_path[entry.checkout.path] = entry end
  local archived, closed = false, false
  local function alive() return not closed and parent_alive() end
  local preview = require("forge.views.status.worktree_preview").new(window, alive)
  local refresh, next_pr, cancel_pr
  local looking_up = false
  local removing = false
  local rows = {}
  local function toggle(context, flag)
    local entry = context.option and by_path[context.option.id]
    if not entry or entry.removing or not marker(entry, flag, not entry[flag]) then return end
    local options = context.page.option_list
    if #options > 1 then picker.move_selection(options[#options].id == context.option.id and -1 or 1) end
    entry[flag] = not entry[flag]
    refresh()
  end
  local function delete(context)
    local entry = context.option and by_path[context.option.id]
    if not entry or removing then return end
    if entry.checkout.path == repository.source then
      notifications.warn("Cannot remove the current worktree.", "ForgeStatus")
      return
    end
    removing, entry.removing = true, true
    remove(repository, entry, alive, function()
      removing, entry.removing = false, false
      refresh()
    end)
  end

  local function spec()
    -- Size the modal against the tab while keeping the invoking window as its control.
    local tab = vim.api.nvim_win_get_tabpage(window)
    local windows = vim.tbl_filter(function(candidate)
      local config = vim.api.nvim_win_get_config(candidate)
      return config.relative == "" and not config.external
    end, vim.api.nvim_tabpage_list_wins(tab))
    local options = {}
    rows = {}
    table.sort(list, before)
    for _, entry in ipairs(list) do
      if not entry.removed and entry.archived == archived then
        local row = option(entry, repository)
        options[#options + 1] = row
        rows[row.id] = row
      end
    end
    return {
      owner = "worktrees", title = archived and "Open worktree · Archived" or "Open worktree",
      host = { control_win = window, window_list = windows }, width_ratio = 1, height_ratio = 0.6,
      placement = "bottom",
      page_list = { {
        id = "checkout", option_list = options, column_headers = { "Activity", "Name", "HEAD", "PR" },
        section_dividers = list[1] and list[1].active ~= nil,
        search = { start_in_normal = true, preserve_sections = true, show_hint = true },
        wrap_selection = false, empty_text = "No matching worktrees", confirm_description = "Open selected worktree",
        action_list = {
          { command = "toggle_pin", desc = "Pin or unpin selected worktree",
            show_hint = "after_help", callback = function(context) toggle(context, "pinned") end },
          { command = "archive_entry", label = archived and "unarchive" or "archive",
            desc = "Archive or restore selected worktree", show_hint = "after_help",
            callback = function(context) toggle(context, "archived") end },
          { command = "show_archived", label = archived and "unarchived" or "archived",
            desc = "Toggle archived worktrees", show_hint = "after_help",
            callback = function()
              archived = not archived
              refresh()
              vim.schedule(next_pr)
            end },
          { command = "delete_entry", desc = "Delete checkout and keep branch",
            show_hint = "after_help", callback = delete },
        },
      } },
      on_change = function(context)
        preview.select(context.option and by_path[context.option.id], windows, context.preview_height)
      end,
      on_dispose = function()
        closed = true
        preview.close()
        if cancel_pr then cancel_pr() end
      end,
      on_confirm = function(result)
        local entry = by_path[result.option.id]
        if entry.removing or entry.removed then return false end
        select_checkout(entry.checkout)
      end,
    }
  end
  refresh = function()
    if alive() then picker.update(spec()) end
  end

  -- Keep the shared Status lookup off the picker open path and stop scheduling
  -- requests as soon as the picker closes.
  next_pr = function()
    if not alive() or looking_up then return end
    for _, entry in ipairs(list) do
      if not entry.removed and entry.archived == archived and not entry.pr then
        looking_up = true
        local checkout = entry.checkout
        cancel_pr = status_context.lookup_pr(checkout.path, { branch = checkout.branch, head = checkout.commit }, alive,
          function(_, presentation, result)
            entry.pr = presentation
            if result then
              cancel_pr = nil
              looking_up = false
              vim.schedule(next_pr)
            elseif presentation.state == "fetching" then
              return
            end
            local row = rows[checkout.path]
            if row then
              preview.update_pr(entry)
              local chunks = status_render.pr_chunks(presentation)
              row.columns[4], row.column_segments[4] = chunks[1][1], chunks
              picker.redraw("worktrees")
            end
          end)
        return
      end
    end
  end
  local origin_buffer = vim.api.nvim_win_get_buf(window)
  local opened = false
  local function show()
    if opened or not alive() then return end
    if vim.api.nvim_get_current_win() ~= window or vim.api.nvim_win_get_buf(window) ~= origin_buffer then
      closed = true
      return
    end
    opened = true
    picker.open(spec())
    vim.schedule(next_pr)
  end

  local deadline = vim.defer_fn(show, 100)
  terminal.workspaces(function(active, failure)
    if not deadline:is_closing() then deadline:stop() deadline:close() end
    if not alive() then return end
    if not active then notifications.error(failure, "ForgeStatus") end
    for _, entry in ipairs(list) do
      if active then entry.active = active(repository.root, entry.checkout)
      else entry.workspace_error = true end
    end
    if not opened then
      show()
    elseif not removing then
      -- Updating a picker with a search field would take focus from the confirmation.
      refresh()
    end
  end)
end

return M
