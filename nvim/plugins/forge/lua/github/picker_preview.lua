local buffer = require("forge.buffer")
local input = require("forge.input")
local field_editor = require("github.field_editor")
local layout = require("forge.views.picker.layout")
local sidebar = require("github.sidebar")

local M = {}

---@alias GithubPickerPublish fun(response:ForgeGithubReviewMaterialization|{snapshot:ForgeGithubBufferSnapshot}?, failure?:string, ready?:fun())

---@class GithubPickerTarget
---@field item GithubSubject
---@field repository ForgeGithubRepositoryId
---@field directory string
---@field number integer

---@class GithubPickerPreview
---@field select fun(item:GithubSubject?, height:integer)
---@field confirm fun(item:GithubSubject, close:fun()):boolean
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
  local issue_columns = require("github.issue_document").columns(origin)
  local window, geometry, selected, displayed, metadata

  local function close_metadata()
    if metadata and vim.api.nvim_win_is_valid(metadata) then vim.api.nvim_win_close(metadata, true) end
    metadata = nil
  end

  local function release(request)
    if not request then return end
    request.active = false
    if request.close then request.close() end
    if request.view then input.close(request.view) end
    require("forge.description_markdown").detach(request.markdown)
    if request.thread then require("github.issue_thread").detach(request) end
    if request.local_comment_view then require("forge.review_comments").detach(request) end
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

  function preview.confirm(item, close)
    local target = selected
    if item.kind == "issue" then
      if not target or target.item ~= item then return false end
      if target.opening then return true end
      target.opening = true
      require("github.issue_document").open({
        repository = require("github.subject").repository(item), number = item.number, cwd = cwd, window = origin,
        is_current = function() return target == selected and target.active end,
        before_mount = close,
        on_error = function(message)
          target.opening = false
          if target == selected then target.notice(message) end
        end,
      })
      return true
    end
    if not target or target.item ~= item or target.failed then return false end
    local function promote()
      if target ~= selected or target ~= displayed or not target.active then return end
      if target.generation ~= require("forge.client").host_get_generation() then
        close()
        require("github.subject").open(item, cwd, false)
        return
      end
      require("forge.views.review.document").open({
        directory = cwd, repository = target.repository, number = item.number, overview = true, window = origin,
        take_preview = function(cached)
          if not cached then
            selected, displayed = nil, nil
            input.close(target.view)
            target.view, target.preview_sidebar, target.close, target.confirm = nil, nil, nil, nil
          end
          close()
          if not cached then return target end
        end,
      })
    end
    if target == displayed and target.view and not target.replica.update_pending then
      promote()
    else
      target.confirm = promote
    end
    return true
  end

  function preview.select(item, height)
    if not item or height <= 1 then preview.close() return end
    local bounds = layout.host_bounds(windows)
    local columns = sidebar.width(bounds.width)
    local next_geometry = {
      relative = "editor", row = bounds.top, col = bounds.left, width = bounds.width - columns,
      height = height, style = "minimal", border = "none", focusable = false, mouse = false, zindex = 60,
    }
    if columns == 0 then
      close_metadata()
    else
      local config = vim.tbl_extend("force", next_geometry, { width = columns, col = bounds.left + bounds.width - columns })
      -- Match the single blank separator between the document and its split.
      next_geometry.width = next_geometry.width - 1
      next_geometry.border = { "", "", "", { " ", "Normal" }, "", "", "", "" }
      if metadata and vim.api.nvim_win_is_valid(metadata) then
        vim.api.nvim_win_set_config(metadata, config)
      else
        metadata = vim.api.nvim_win_call(origin, function()
          return vim.api.nvim_open_win(message_buffer(""), false, config)
        end)
        vim.wo[metadata].winhighlight = "NormalFloat:Normal"
      end
    end
    local resized = not geometry or geometry.width ~= next_geometry.width
      or not vim.deep_equal(geometry.border, next_geometry.border)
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
    if previous then previous.active = false end
    local request = { item = item, active = true, directory = cwd, window = window, number = item.number,
      mode = item.kind == "pr" and "overview" or nil }
    selected = request
    if previous ~= displayed then
      release(previous)
    elseif previous and previous.close then
      previous.close()
    end
    local function current()
      return selected == request and vim.api.nvim_win_is_valid(window)
    end
    function request.notice(message)
      if current() then vim.notify(message, vim.log.levels.ERROR, { title = "GitHub preview" }) end
    end
    local function fail(message)
      if not current() then return end
      request.failed, request.confirm = true, nil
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

    local function mount(review_reply)
      local replica = request.replica
      if not request.view then
        vim.api.nvim_win_set_buf(window, replica.buffer)
        release(displayed)
        displayed = request
        if metadata then sidebar.preview(request, metadata) end
        if item.kind == "pr" then
          request.view = require("forge.views.review.document").open_view(request)
        else
          request.columns = issue_columns
          request.view = require("github.issue_document").present(request, window)
        end
      end
      if item.kind == "pr" then
        request.fields = review_reply.field
        require("forge.views.review.document").present(request, review_reply)
      end
      if item.kind == "pr" and not request.projects then field_editor.load_projects(request) end
      sidebar.refresh(request)
      vim.bo[replica.buffer].modifiable = false
      vim.bo[replica.buffer].readonly = true
    end

    local function apply(review_reply, done)
      if request.local_comment_view then
        done(require("forge.review_comments").apply_snapshot(request, review_reply))
      else
        request.replica.source_layout = review_reply.comment ~= nil
        buffer.apply_async(request.replica, review_reply.snapshot, current, done)
      end
    end

    ---@type GithubPickerPublish
    local function publish(review_reply, failure, ready)
      if not current() then return end
      if not review_reply then fail(failure or "GitHub preview unavailable") return end
      if not request.replica then
        request.document = review_reply.snapshot.document
        request.replica = buffer.open(request.document, {
          filetype = item.kind == "issue" and "ForgeGithubIssuePreview" or "forge",
          preserve_screen_row = item.kind == "pr",
          notice = request.notice,
          editable = item.kind == "pr" and { notice = request.notice } or nil,
        })
      end
      apply(review_reply, function(result)
        if not current() then return end
        if result.kind ~= "Applied" then fail(result.diagnostic or result.reason or result.kind) return end
        mount(review_reply)
        if ready and current() then ready() end
        if request.confirm and current() then request.confirm() end
      end)
    end

    local function load()
      if not current() then return end
      request.repository = require("github.subject").repository(item)
      if not request.repository then fail("GitHub repository must use owner/repo") return end
      request.hostname = request.repository.hostname
      local width = require("forge.width").capture(window)
      if item.kind == "pr" then
        request.close = require("forge.views.review.document").picker_preview(request, width, current, publish)
      else
        require("github.issue_document").picker_preview(request, width, publish)
      end
    end
    if item.kind == "issue" then
      vim.schedule(load)
      return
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
---@return {host: {control_win:integer, window_list:integer[]}, select:fun(item:GithubSubject?,height:integer), confirm:fun(item:GithubSubject,close:fun()):boolean, update:fun(spec:fun():ForgePickerSpec), close:fun()}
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
    confirm = preview.confirm,
    update = refresh,
    close = function()
      closed = true
      if deferred then vim.api.nvim_del_autocmd(deferred) end
      preview.close()
    end,
  }
end

return M
