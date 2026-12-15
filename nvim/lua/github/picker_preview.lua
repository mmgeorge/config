local buffer = require("forge.buffer")
local input = require("forge.input")
local markdown = require("forge.description_markdown")
local layout = require("forge.views.picker.layout")
local sidebar = require("github.sidebar")

local M = {}

---@alias GithubPickerPublish fun(snapshot:ForgeGithubBufferSnapshot?, failure?:string, ready?:fun())

---@class GithubPickerPreview
---@field select fun(item:GithubSubject?, height:integer)
---@field close fun()

local function message_buffer(text)
  local buffer = vim.api.nvim_create_buf(false, true)
  vim.bo[buffer].bufhidden = "wipe"
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, vim.split(text, "\n", { plain = true }))
  vim.bo[buffer].modifiable = false
  return buffer
end

---Keep the previous document visible until its replacement can be mounted.
---@param origin integer
---@param windows integer[]
---@param cwd string
---@return GithubPickerPreview
function M.new(origin, windows, cwd)
  local preview = {}
  local window, geometry, selected, displayed, metadata

  local function close_metadata()
    if metadata and vim.api.nvim_win_is_valid(metadata) then vim.api.nvim_win_close(metadata, true) end
    metadata = nil
  end

  local function release(request)
    if not request then return end
    if request.close then request.close() end
    if request.view then input.close(request.view) end
    markdown.detach(request.markdown)
    if request.replica then buffer.close(request.replica) end
  end

  function preview.close()
    close_metadata()
    local pending = selected
    selected = nil
    if window and vim.api.nvim_win_is_valid(window) then vim.api.nvim_win_close(window, true) end
    if pending ~= displayed then release(pending) end
    release(displayed)
    displayed, window = nil, nil
  end

  function preview.select(item, height)
    if not item or height <= 1 then preview.close() return end
    local bounds = layout.host_bounds(windows)
    local columns = sidebar.width(bounds.width)
    local next_geometry = {
      relative = "editor", row = bounds.top, col = bounds.left, width = bounds.width - columns,
      height = height, style = "minimal", border = "none", focusable = false, mouse = false, zindex = 60,
    }
    local resized = not geometry or geometry.width ~= next_geometry.width
    if columns == 0 then
      close_metadata()
    else
      local config = vim.tbl_extend("force", next_geometry, { width = columns, col = bounds.left + bounds.width - columns })
      if metadata and vim.api.nvim_win_is_valid(metadata) then
        vim.api.nvim_win_set_config(metadata, config)
      else
        metadata = vim.api.nvim_win_call(origin, function()
          return vim.api.nvim_open_win(message_buffer(""), false, config)
        end)
        vim.bo[vim.api.nvim_win_get_buf(metadata)].filetype = "ForgeGithubSidebarPreview"
        vim.wo[metadata].winhighlight = "NormalFloat:Normal"
        vim.wo[metadata].wrap, vim.wo[metadata].linebreak = true, true
      end
    end
    if window and vim.api.nvim_win_is_valid(window) then
      if not vim.deep_equal(geometry, next_geometry) then
        geometry = next_geometry
        vim.api.nvim_win_set_config(window, geometry)
      end
      if selected and selected.item == item and not resized then return end
    else
      geometry = next_geometry
      window = vim.api.nvim_win_call(origin, function()
        return vim.api.nvim_open_win(message_buffer(""), false, geometry)
      end)
      vim.wo[window].winfixbuf = false
      vim.wo[window].winhighlight = "NormalFloat:Normal"
    end

    local previous = selected
    local request = { item = item }
    selected = request
    if previous ~= displayed then
      release(previous)
    elseif previous and previous.close then
      previous.close()
    end
    local function current()
      return selected == request and vim.api.nvim_win_is_valid(window)
    end
    local function fail(message)
      if not current() then return end
      if request.close then request.close() end
      if displayed == request then
        vim.notify(message, vim.log.levels.ERROR, { title = "GitHub preview" })
        return
      end
      vim.api.nvim_win_set_buf(window, message_buffer(message))
      if metadata then vim.api.nvim_win_set_buf(metadata, message_buffer("")) end
      release(displayed)
      displayed = request
    end

    local function mount(replica)
      if metadata then sidebar.preview(metadata, replica) end
      vim.bo[replica.buffer].modifiable = false
      vim.bo[replica.buffer].readonly = true
      if request.view then
        markdown.refresh(request.markdown)
        return
      end
      request.markdown = markdown.attach_snapshot(replica)
      vim.api.nvim_win_set_buf(window, replica.buffer)
      release(displayed)
      displayed = request
      request.view = input.open(replica, window, { margin = 0, conceal = { level = 2, cursor = "nvic" } })
      if item.kind == "issue" then
        vim.wo[window].breakindent = true
        require("github.issue_gutter").refresh(replica)
      end
    end

    ---@type GithubPickerPublish
    local function publish(snapshot, failure, ready)
      if not current() then return end
      if not snapshot then fail(failure or "GitHub preview unavailable") return end
      if not request.replica then
        request.replica = buffer.open(snapshot.document, {
          filetype = item.kind == "issue" and "ForgeGithubIssuePreview" or "forge",
        })
      end
      buffer.apply_async(request.replica, snapshot, current, function(result)
        if not current() then return end
        if result.kind ~= "Applied" then fail(result.diagnostic or result.reason or result.kind) return end
        mount(request.replica)
        if ready and current() then ready() end
      end)
    end

    local function load()
      if not current() then return end
      local width = require("forge.width").capture(window)
      if item.kind == "pr" then
        request.close = require("forge.review_document").picker_preview(item, cwd, width, current, publish)
      else
        require("github.issue_document").picker_preview(item, width, publish)
      end
    end
    -- Coalesce repeated movements before opening another remote document.
    if not previous then vim.schedule(load) end
    vim.defer_fn(function()
      if not current() or displayed == request then return end
      if not displayed then vim.api.nvim_win_set_buf(window, message_buffer("Loading preview…")) end
      if previous then load() end
    end, 100)
  end

  return preview
end

---Keep list updates and document previews in the picker’s original tab.
---@param cwd string
---@return {host: {control_win:integer, window_list:integer[]}, select:fun(item:GithubSubject?,height:integer), update:fun(spec:fun():ForgePickerSpec), close:fun()}
function M.attach(cwd)
  local picker = require("forge.views.picker")
  local origin = vim.api.nvim_get_current_win()
  local tab = vim.api.nvim_get_current_tabpage()
  local windows = vim.tbl_filter(function(window)
    local config = vim.api.nvim_win_get_config(window)
    return config.relative == "" and not config.external
  end, vim.api.nvim_tabpage_list_wins(0))
  local preview = M.new(origin, windows, cwd)
  local closed, deferred
  local function refresh(spec)
    if closed or not vim.api.nvim_win_is_valid(origin) then return end
    if vim.api.nvim_get_current_tabpage() == tab then
      picker.update(spec())
    elseif not deferred then
      -- A search field can take focus when the picker updates in another tab.
      deferred = vim.api.nvim_create_autocmd("TabEnter", { callback = function()
        if vim.api.nvim_get_current_tabpage() ~= tab then return end
        deferred = nil
        vim.schedule(function() refresh(spec) end)
        return true
      end })
    end
  end
  return {
    host = { control_win = origin, window_list = windows },
    select = preview.select,
    update = refresh,
    close = function()
      closed = true
      if deferred then vim.api.nvim_del_autocmd(deferred) end
      preview.close()
    end,
  }
end

return M
