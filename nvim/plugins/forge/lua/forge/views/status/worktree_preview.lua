local client = require("forge.client")
local input = require("forge.input")
local keymaps = require("forge.shared.keymaps")
local layout = require("forge.views.picker.layout")
local notifications = require("forge.infra.notifications")
local render = require("forge.status_render")
local rpc = require("forge.rpc")

local M = {}

---@class ForgeWorktreePreview
---@field select fun(entry:ForgeWorktreeEntry?, windows:integer[], height:integer)
---@field update_pr fun(entry:ForgeWorktreeEntry)
---@field close fun()

local function notice(message)
  notifications.error(message, "Worktree preview")
end

---Keep a single read-only Status snapshot above the selected checkout.
---@param origin integer
---@param alive fun():boolean
---@return ForgeWorktreePreview
function M.new(origin, alive)
  ---@type ForgeWorktreePreview
  local preview = {}
  ---@type ForgeWorktreeEntry?
  local selected
  ---@type ForgeStatusReplica?
  local replica
  local geometry, window, view
  local reading = false

  -- Keep the displayed snapshot mounted until its replacement is ready.
  local function discard_pending()
    if replica and (not view or view.session ~= replica) then render.close(replica) end
    replica = nil
  end

  local function resize_status()
    vim.wo[window].winbar = keymaps.render_view_winbar(geometry.width, "Status")
    render.resize(view.session, window)
  end

  local function replace_buffer(buffer)
    local previous = view
    if previous then input.close(previous) end
    view = nil
    if window and vim.api.nvim_win_is_valid(window) then
      vim.api.nvim_win_set_buf(window, buffer)
    else
      window = vim.api.nvim_win_call(origin, function()
        return vim.api.nvim_open_win(buffer, false, geometry)
      end)
      vim.wo[window].winfixbuf = false
    end
    vim.wo[window].winhighlight = "NormalFloat:Normal"
    if previous then render.close(previous.session) end
  end

  local function show_message(message)
    local buffer = vim.api.nvim_create_buf(false, true)
    vim.bo[buffer].bufhidden = "wipe"
    vim.bo[buffer].filetype = "ForgeWorktreePreview"
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { message })
    vim.bo[buffer].modifiable = false
    replace_buffer(buffer)
    vim.wo[window].winbar = ""
    return buffer
  end

  function preview.close()
    selected = nil
    discard_pending()
    if view then input.close(view) end
    if window and vim.api.nvim_win_is_valid(window) then vim.api.nvim_win_close(window, true) end
    if view then render.close(view.session) end
    view, window = nil, nil
  end

  function preview.update_pr(entry)
    if entry == selected and replica and replica.status == "Applied" and entry.pr
      and entry.pr ~= replica.presentation.pr then
      render.present_context(replica, { pr = entry.pr, about = replica.presentation.about })
    end
  end

  ---@param entry ForgeWorktreeEntry
  ---@param snapshot table
  local function display(entry, snapshot)
    local current = render.open(snapshot.document, { filetype = "ForgeWorktreePreview", notice = notice })
    replica = current
    current.workspace = entry.checkout.path
    current.display_cwd = entry.checkout.path
    current.width = geometry.width
    if entry.pr then current.presentation.pr = entry.pr end
    render.apply_snapshot(current, snapshot, function(result)
      if replica ~= current or not alive() or not vim.api.nvim_win_is_valid(origin) then return end
      if result.kind ~= "Applied" then
        discard_pending()
        show_message("Worktree status unavailable")
        return
      end
      preview.update_pr(entry)
      replace_buffer(current.buffer)
      view = input.open(current, window, { margin = 0 })
      resize_status()
    end)
  end

  -- Coalesce navigation while the host reads Git. The snapshot is self-contained,
  -- so release its document and worktree watcher even if selection has moved on.
  local function read_selected()
    if reading or not selected or replica or not alive() then return end
    local entry = selected
    local generation = client.host_get_generation()
    local document = "worktree-preview:" .. vim.uv.hrtime()
    reading = true
    rpc.repository_status_document({
      operation = "open", document = document, workspace = entry.checkout.path,
    }, function(snapshot, failure)
      reading = false
      if client.host_is_accepting() and generation == client.host_get_generation() then
        rpc.repository_status_document({ operation = "close", document = document }, function(_, close_error)
          if close_error then notice(close_error) end
        end)
      end
      if not alive() then return end
      if selected ~= entry then
        vim.schedule(read_selected)
      elseif failure or not snapshot then
        show_message("Worktree status unavailable")
        notice(failure or "Missing worktree status")
      else
        display(entry, snapshot)
      end
    end)
  end

  function preview.select(entry, windows, height)
    if not entry or height <= 1 then preview.close() return end
    local bounds = layout.host_bounds(windows)
    local next_geometry = { relative = "editor", row = bounds.top, col = bounds.left, width = bounds.width,
      height = height, style = "minimal", border = "none", focusable = false, mouse = false, zindex = 60 }
    if not window or not vim.api.nvim_win_is_valid(window) then
      geometry = next_geometry
      -- Cover the origin immediately. Replacing the preview wipes this buffer.
      local placeholder = show_message("")
      vim.defer_fn(function()
        if not alive() or not vim.api.nvim_buf_is_valid(placeholder) then return end
        vim.bo[placeholder].modifiable = true
        vim.api.nvim_buf_set_lines(placeholder, 0, -1, false, { "Loading worktree status…" })
        vim.bo[placeholder].modifiable = false
      end, 100)
    elseif not vim.deep_equal(geometry, next_geometry) then
      geometry = next_geometry
      vim.api.nvim_win_set_config(window, geometry)
      if view then resize_status() end
    end
    if selected == entry then return end
    discard_pending()
    selected = entry
    vim.schedule(read_selected)
  end

  return preview
end

return M
