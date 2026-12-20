local datetime = require("forge.integrations.datetime")
local markers = require("forge.views.picker.markers")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local rpc = require("forge.rpc")
local pulls = require("forge.views.status.worktree_pr")
local sync = require("forge.views.status.worktree_sync")
local terminal = require("forge.views.status.worktree_terminal")

local M = {}

---@param name string
---@param commit string
---@param revision ForgeWorktreeRevision
---@param checked_out? boolean
function M.columns(name, commit, revision, checked_out)
  local activity = datetime.relative(revision.committed_at)
  local head, head_segments = require("forge.views.picker.git_columns").head(commit, revision.subject)
  local columns = { activity, name, " ", head }
  local segments = {
    { { activity, "ForgeStatusDate" } },
    { { name, checked_out and "ForgePickerSelected" or "ForgeStatusBranch" } },
    {},
    head_segments,
  }
  return columns, segments
end

---@class ForgeWorktreeEntry
---@field checkout ForgeCheckout
---@field revision ForgeWorktreeRevision
---@field marker string
---@field pinned boolean
---@field archived boolean
---@field active? boolean
---@field workspace_error? boolean
---@field pr? {state:string,text:string,draft?:boolean,repo?:string,number?:integer}
---@field removing? boolean
---@field removed? boolean

---@param repository ForgeWorktreeList
---@return ForgeWorktreeEntry[]
local function entries(repository)
  local result = {}
  for _, checkout in ipairs(repository.checkouts) do
    local path = vim.fs.normalize(checkout.path, { expand_env = false })
    if vim.fn.has("win32") == 1 then path = vim.fn.tolower(path) end
    local key = markers.path("worktrees", path)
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
  local name = checkout.branch or vim.fn.strtrans(checkout.path:sub(#repository.root + 2))
  if checkout.path == repository.source then name = "*" .. name end
  local upstream = revision.upstream
  local head = checkout.commit:sub(1, 7)
  local remote = upstream and upstream.commit:sub(1, 7) or ""
  local reference = upstream and upstream.reference:gsub("^refs/remotes/", "") or ""
  local columns, segments = M.columns(name, checkout.commit, revision)
  columns[3], segments[3] = sync.column(repository.root, checkout.branch, checkout.commit)
  columns[5], segments[5] = pulls.column(entry.pr)
  local subject = vim.fn.strtrans(revision.subject)
  local section = entry.workspace_error and "Workspace status unavailable" or nil
  if entry.active ~= nil then section = entry.active and "Active" or "Inactive" end
  return {
    id = checkout.path, value = checkout, pinned = entry.pinned, section = section,
    label = checkout.branch and (checkout.branch .. "  " .. path) or path,
    search_text = table.concat({ name, path, head, remote, reference, subject }, " "),
    columns = columns, column_segments = segments,
  }
end

---@param root string
---@param reference string
---@return string
function M.branch_marker(root, reference)
  local path = vim.fs.normalize(vim.uv.fs_realpath(root) or root, { expand_env = false })
  if vim.fn.has("win32") == 1 then path = vim.fn.tolower(path) end
  return markers.path("branches", path .. "\n" .. reference)
end

local function preview_branch(repository, base, finish, ready)
  rpc.repository_status_context({
    operation = "branch_delete", root = repository.root, source = repository.source, base = base,
  }, function(result, failure)
    if not result or result.state ~= "confirm" or result.confirmation ~= base.commit then
      finish()
      notifications.error(failure or "Branch changed. Reopen the picker.", "ForgeStatus")
      return
    end
    ready({ base = base, confirmation = result.confirmation }, result.changes)
  end)
end

local function delete_branch(repository, branch, finish)
  local reference = branch.base.reference
  rpc.repository_status_context({
    operation = "branch_delete", root = repository.root, source = repository.source,
    base = branch.base, confirmation = branch.confirmation,
  }, function(result, failure)
    if result and result.state == "removed" then
      markers.set(M.branch_marker(repository.root, reference), "pinned", false)
      repository.bases = vim.tbl_filter(function(item) return item.reference ~= reference end, repository.bases)
    else
      notifications.error(failure or "Branch changed. Review it again before deleting.", "ForgeStatus")
    end
    finish()
  end)
end

local function confirm_delete(name, checkout, alternative, changes, deleting_branch, accept, cancel)
  local lines, highlights = {}, {}
  if name then lines[#lines + 1] = "  Branch     " .. vim.fn.strtrans(name) end
  local label, extra = "delete branch", nil
  if checkout then
    lines[#lines + 1] = "  Worktree   " .. vim.fn.strtrans(checkout.path)
    if alternative then lines[#lines + 1] = "  Switch to  " .. vim.fn.strtrans(alternative.path) end
    lines[#lines + 1] = ""
    if deleting_branch then
      label = "worktree and branch"
      lines[#lines + 1] = alternative and "  This will also delete your current worktree."
        or "  This will also delete the checked-out worktree."
      highlights[#lines] = "DiagnosticError"
    else
      label = name and "worktree only" or "delete worktree"
      if name then
        extra = { key = require("forge.shared.command_specs").confirm.both, label = "and branch",
          callback = function() accept(true) end }
      end
      if alternative then
        lines[#lines + 1] = "  This will delete your current worktree."
        highlights[#lines] = "DiagnosticError"
      end
    end
    lines[#lines + 1] = "  Forge will close the worktree's WezTerm workspace first."
    if alternative then lines[#lines + 1] = "  Your editor pane moves to the other workspace." end
    lines[#lines + 1] = "  Other panes will stop. Save unsaved edits before continuing."
    lines[#lines + 1] = "  Local changes and ignored files will be discarded."
  end
  if #changes > 0 then
    lines[#lines + 1] = ""
    for _, change in ipairs(changes) do lines[#lines + 1] = "  " .. vim.fn.strtrans(change) end
  end
  require("forge.infra.confirm").open(lines, function() accept(deleting_branch) end, cancel, {
    title = deleting_branch and "Delete branch?" or "Delete worktree?",
    yes_label = label, extra = extra, highlights = highlights,
  })
end

local function remove(repository, entry, alive, begin, finish, confirmation, branch, alternative, destination)
  local checkout = entry.checkout
  if checkout.path == repository.source and not alternative then
    terminal.alternative(repository, checkout, function(other, pane, failure)
      if not alive() then return end
      if not other then
        finish()
        notifications.warn(failure, "ForgeStatus")
        return
      end
      remove(repository, entry, alive, begin, finish, nil, branch, other, pane)
    end)
    return
  end
  if alternative then
    for _, buffer in ipairs(vim.api.nvim_list_bufs()) do
      if vim.bo[buffer].modified and vim.startswith(vim.api.nvim_buf_get_name(buffer), entry.checkout.path .. "/") then
        finish()
        notifications.warn("Save modified buffers before removing this worktree.", "ForgeStatus")
        return
      end
    end
  end
  local function receive(result, failure)
    if not result then
      finish()
      notifications.error(failure or "Missing worktree removal result", "ForgeStatus")
      return
    end
    ---@cast result ForgeWorktreeRemoval
    if result.state == "removed" then
      entry.removed = true
      repository.checkouts = vim.tbl_filter(function(item) return item.path ~= checkout.path end, repository.checkouts)
      markers.set(entry.marker, "pinned", false)
      markers.set(entry.marker, "archived", false)
      if alternative then
        repository.source = alternative.path
        if alive() then picker.close(false) end
        local cwd = vim.fn.getcwd()
        if cwd == entry.checkout.path or vim.startswith(cwd, entry.checkout.path .. "/") or cwd == "" then
          vim.api.nvim_set_current_dir(alternative.path)
        end
      end
      if branch then delete_branch(repository, branch, finish) else finish() end
      return
    end
    if not alive() then return end
    if confirmation or entry.checkout ~= checkout then
      finish()
      notifications.error("Checkout changed. Review it again before deleting.", "ForgeStatus")
      return
    end
    local function proceed(selected)
      if alive() then
        if entry.checkout ~= checkout then
          finish()
          notifications.error("Checkout changed. Review it again before deleting.", "ForgeStatus")
          return
        end
        remove(repository, entry, alive, begin, finish, result.confirmation, selected, alternative, destination)
      end
    end
    confirm_delete(checkout.branch, checkout, alternative, result.changes, branch ~= nil, function(both)
      if not alive() then return end
      if both and not branch then
        local base = { reference = "refs/heads/" .. checkout.branch, commit = checkout.commit }
        preview_branch(repository, base, finish, proceed)
      else
        proceed(branch)
      end
    end, finish)
  end
  local function submit(failure)
    if failure then
      finish()
      notifications.error("Worktree not removed: " .. failure, "ForgeStatus")
      return
    end
    rpc.repository_status_context({
      operation = "worktree_remove", root = repository.root, source = alternative and alternative.path or repository.source,
      checkout = checkout, confirmation = confirmation,
    }, receive)
  end
  if not confirmation then submit() return end
  begin()
  terminal.close_workspace(repository.root, checkout, destination, submit)
end

---@param repository ForgeWorktreeList
---@param base ForgeWorktreeBase
---@param alive fun():boolean
---@param begin fun()
---@param finish fun(removed?:ForgeCheckout)
function M.remove_branch(repository, base, alive, begin, finish)
  preview_branch(repository, base, finish, function(branch, changes)
    if not alive() then return end
    local name = base.reference:sub(#"refs/heads/" + 1)
    for _, entry in ipairs(entries(repository)) do
      local checkout = entry.checkout
      if checkout.branch == name then
        if checkout.commit ~= base.commit then
          finish()
          notifications.error("Branch changed. Reopen the picker.", "ForgeStatus")
          return
        end
        remove(repository, entry, alive, begin, function()
          finish(entry.removed and checkout or nil)
        end, nil, branch)
        return
      end
    end
    confirm_delete(name, nil, nil, changes, true, function()
      if not alive() then return end
      begin()
      delete_branch(repository, branch, finish)
    end, finish)
  end)
end

---Give a quick WezTerm reply a chance to group rows before the first frame.
---@param repository ForgeWorktreeList
---@param window integer
---@param parent_alive fun():boolean
---@param select_checkout fun(checkout:ForgeCheckout)
---@param workspaces fun(consume:fun(active?:ForgeWorktreeActive, failure?:string))
---@param started integer
function M.open(repository, window, parent_alive, select_checkout, workspaces, started)
  local list = entries(repository)
  local by_path = {}
  for _, entry in ipairs(list) do by_path[entry.checkout.path] = entry end
  local archived, closed = false, false
  local function alive() return not closed and parent_alive() end
  local preview = require("forge.views.status.worktree_preview").new(window, alive)
  local pull_preview, preview_entry, subject
  local function close_pull()
    if pull_preview then pull_preview.close() end
    pull_preview, preview_entry, subject = nil, nil, nil
  end
  local function show_preview(context, windows)
    local entry = context.option and by_path[context.option.id]
    if pull_preview and preview_entry == entry and entry.pr and entry.pr.number == subject.number then
      pull_preview.select(subject, context.preview_height)
      return
    end
    close_pull()
    if entry and entry.checkout.path == repository.source then entry = nil end
    preview.select(entry, windows, context.preview_height)
  end
  local refresh, cancel_pr, cancel_sync
  local filters = require("forge.views.status.branch_filters").load(repository.root, function()
    refresh()
  end)
  if not filters then return end
  local hidden
  local function visible(entry)
    local name = entry.checkout.branch or entry.checkout.path:sub(#repository.root + 2)
    return entry ~= hidden and not entry.removed and entry.archived == archived and filters.matches(name, entry.pinned)
  end
  local removing = false
  local rows = {}
  local function toggle(context, flag)
    local entry = context.option and by_path[context.option.id]
    if not entry or entry.removing or not markers.set(entry.marker, flag, not entry[flag]) then return end
    local options = context.page.option_list
    if #options > 1 then picker.move_selection(options[#options].id == context.option.id and -1 or 1) end
    entry[flag] = not entry[flag]
    refresh()
  end
  local function delete(context)
    local entry = context.option and by_path[context.option.id]
    if not entry or removing then return end
    removing, entry.removing = true, true
    remove(repository, entry, alive, function()
      hidden = entry
      preview.close()
      refresh()
    end, function()
      hidden = nil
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
      if visible(entry) then
        local row = option(entry, repository)
        options[#options + 1] = row
        rows[row.id] = row
      end
    end
    local right, highlight = filters.header()
    return {
      owner = "worktrees", title = archived and "Open worktree · Archived" or "Open worktree",
      action_list = filters.actions, header_right = right, header_right_hl = highlight,
      host = { control_win = window, window_list = windows }, width_ratio = 1, height_ratio = 0.6,
      placement = "bottom",
      page_list = { {
        id = "checkout", option_list = options, column_headers = { "Activity", "Name", " ", "HEAD", "PR" },
        fixed_column = pulls.fixed_column,
        section_dividers = list[1] and list[1].active ~= nil,
        search = { start_in_normal = true, preserve_sections = true, show_hint = true },
        wrap_selection = false, empty_text = "No matching worktrees", confirm_description = "Open selected worktree",
        action_list = {
          { command = "preview_pr", show_hint = true, callback = function(context)
            local entry = context.option and by_path[context.option.id]
            if not entry then return end
            if pull_preview then
              close_pull()
            else
              local pr = entry.pr
              if not pr or not pr.number or not pr.repo then
                notifications.warn(pr and "No matching PR" or "PR lookup is not ready", "ForgeStatus")
                return
              end
              preview.close()
              preview_entry = entry
              subject = { kind = "pr", number = pr.number, repo = pr.repo, title = pr.text, updated_at = "",
                url = ("https://%s/%s/pull/%d"):format(require("github.repo_cache").hostname(), pr.repo, pr.number) }
              pull_preview = require("github.picker_preview").new(window, windows, entry.checkout.path)
            end
            show_preview(context, windows)
          end },
          { command = "pull_branch", show_hint = "after_search", callback = function(context)
            local entry = context.option and by_path[context.option.id]
            if not entry or removing then return end
            local target = entry.checkout
            if not target.branch then sync.failure("No branch to pull") return end
            sync.pull(repository, target.branch, target.commit, "worktree_list", function(updated)
              if not alive() or entry.removed then return end
              for _, checkout in ipairs(updated.checkouts) do
                if checkout.path == target.path then
                  entry.checkout, entry.revision = checkout, updated.revisions[checkout.path]
                  entry.pr = pulls.lookup(repository.root, checkout.branch, checkout.commit)
                  preview.close()
                  refresh()
                  return
                end
              end
              notifications.error("Checkout disappeared after pull", "ForgeStatus")
            end)
          end },
          { command = "toggle_pin", desc = "Pin or unpin selected worktree",
            show_hint = "after_search", callback = function(context) toggle(context, "pinned") end },
          { command = "archive_entry", label = archived and "unarchive" or "archive",
            desc = "Archive or restore selected worktree", show_hint = "after_search",
            callback = function(context) toggle(context, "archived") end },
          { command = "show_archived", label = archived and "unarchived" or "archived",
            desc = "Toggle archived worktrees", show_hint = "after_search",
            callback = function()
              archived = not archived
              refresh()
            end },
          { command = "delete_entry", desc = "Delete checkout with or without its local branch",
            show_hint = "after_search", callback = delete },
        },
      } },
      on_change = function(context)
        show_preview(context, windows)
      end,
      on_dispose = function()
        closed = true
        close_pull()
        preview.close()
        if cancel_pr then cancel_pr() end
        if cancel_sync then cancel_sync() end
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

  local function update_pulls()
    if not alive() then return end
    for _, entry in ipairs(list) do
      local checkout = entry.checkout
      entry.pr = pulls.lookup(repository.root, checkout.branch, checkout.commit)
      local row = rows[checkout.path]
      if row then
        preview.update_pr(entry)
        row.columns[5], row.column_segments[5] = pulls.column(entry.pr)
      end
    end
    if next(rows) then picker.redraw("worktrees") end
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
    cancel_pr = pulls.subscribe(repository, update_pulls)
    cancel_sync = sync.subscribe(repository, function()
      if not alive() then return end
      for _, row in pairs(rows) do
        row.columns[3], row.column_segments[3] = sync.column(repository.root, row.value.branch, row.value.commit)
      end
      picker.redraw("worktrees")
    end)
    update_pulls()
    picker.open(spec())
    require("forge.startup_log").write("worktree.picker", { elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000) })
  end

  local deadline = vim.defer_fn(show, 100)
  workspaces(function(active, failure)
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
