---@class HarnessStatusOptions
---@field transcript table
---@field transcript_window integer
---@field composer_window? integer
---@field alive fun(): boolean
---@field notice fun(message: string)
---@field recover? fun(document: table)
---@field refresh? fun()
---@field status_context? fun(): HarnessStatusContext, ForgeViewCommandSet
---@field on_resize? fun()

---@class HarnessStatusView
---@field buffer integer
---@field window? integer
---@field native? table
---@field snapshot? table
---@field context HarnessStatusContext
---@field commands ForgeViewCommandSet
---@field options HarnessStatusOptions
---@field content? table
---@field content_width? integer
---@field leading_rows integer Blank rows before the composed status in the split.
---@field namespace integer
---@field animation_namespace integer
---@field group integer
---@field stop_animation? fun()
---@field animation_interval? integer
---@field phase_frame? string
---@field check_frame? string
---@field label_timer? uv.uv_timer_t Requests the synchronization that brings the next elapsed label.
---@field release_geometry? fun()
---@field closed boolean
---@field suspended boolean
---@field resizing? boolean
---@field previous_window? integer
---@field separator? table
---@field details? {window: integer, origin: integer, buffer: integer}
local StatusView = {}
StatusView.__index = StatusView
local replica = require("forge.buffer")
local position = require("forge.buffer_view")
local spinner = require("forge.render.spinner")
local hint = require("forge.views.harness.status_hint")
local command_line_redraw = require("forge.infra.command_line_redraw")
local minimum_height = 2
local maximum_height = 12

---@param options HarnessStatusOptions
---@return HarnessStatusView
function StatusView.new(options)
  local self = setmetatable({ options = options, context = {}, commands = { action_by_id = {}, order = {} },
    buffer = vim.api.nvim_create_buf(false, true), namespace = vim.api.nvim_create_namespace(""),
    animation_namespace = vim.api.nvim_create_namespace(""),
    closed = false, suspended = false, leading_rows = 0 }, StatusView)
  vim.bo[self.buffer].buftype = "nofile"
  vim.bo[self.buffer].bufhidden = "hide"
  vim.bo[self.buffer].swapfile = false
  vim.bo[self.buffer].modifiable = false
  vim.bo[self.buffer].filetype = "ForgeHarnessStatus"
  self.group = vim.api.nvim_create_augroup("ForgeHarnessStatus" .. self.buffer, { clear = true })
  if options.composer_window then
    self.release_geometry = require("forge.views.harness.layout").observe_composer(options.composer_window, function() self:resize() end)
  end
  vim.api.nvim_create_autocmd({ "WinResized", "VimResized" }, {
    group = self.group, callback = options.on_resize or function() self:resize() end,
  })
  vim.api.nvim_create_autocmd({ "TabEnter", "BufWinEnter" }, {
    group = self.group, callback = function() self:resize() end,
  })
  vim.api.nvim_create_autocmd("WinScrolled", {
    group = self.group, callback = function() self:pin_view() end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", { group = self.group, buffer = self.buffer, once = true,
    callback = function() self:close(true) end })
  vim.api.nvim_create_autocmd("WinLeave", { group = self.group, callback = function()
    local window = vim.api.nvim_get_current_win()
    if window ~= self.window then self.previous_window = window end
  end })
  vim.api.nvim_create_autocmd("WinEnter", { group = self.group, buffer = self.buffer, callback = function()
    if vim.api.nvim_get_current_win() ~= self.window then return end
    -- Neovim 0.12 cycles into non-focusable splits. Redirect only this owned window.
    local target = self.previous_window == options.composer_window and options.transcript_window or options.composer_window
    if target and vim.api.nvim_win_is_valid(target) then vim.api.nvim_set_current_win(target) end
  end })
  return self
end

---Keep the phase visible in the owned status split without changing focus or other views.
function StatusView:pin_view()
  local window = self.window
  if self.closed or not window or not vim.api.nvim_win_is_valid(window)
    or vim.api.nvim_win_get_buf(window) ~= self.buffer then return end
  local height = vim.api.nvim_win_get_height(window)
  local content = self.content or {}
  local indicator_row = self.leading_rows + (content.animated or content.waiting or content.phase_row or 0)
  -- Keep as many preceding input rows as fit alongside the first screen row of the indicator.
  local first_row = math.max(0, indicator_row + 1 - height)
  while first_row < indicator_row and vim.api.nvim_win_text_height(window, {
    start_row = first_row, end_row = indicator_row, end_vcol = 1,
  }).all > height do
    first_row = first_row + 1
  end
  local row = first_row + 1
  vim.api.nvim_win_call(window, function()
    local view = vim.fn.winsaveview()
    if view.lnum == row and view.col == 0 and view.coladd == 0 and view.topline == row
      and view.topfill == 0 and view.leftcol == 0 and view.skipcol == 0 then return end
    vim.fn.winrestview({ lnum = row, col = 0, coladd = 0, curswant = 0,
      topline = row, topfill = 0, leftcol = 0, skipcol = 0 })
  end)
end

---Validate the hidden native document without changing the split or its resize callbacks.
---@param snapshot table
---@param done fun(ok: boolean)
function StatusView:prepare(snapshot, done)
  if self.closed then done(false) return end
  if type(snapshot) ~= "table" or snapshot.document ~= self.options.transcript.document .. ":status" then
    self.options.notice("Harness status response has an invalid document identity")
    done(false)
    return
  end
  if self.snapshot and snapshot.revision < self.snapshot.revision then done(false) return end
  if self.native and self.native.status == "Applied" and snapshot.revision == self.native.revision then done(true) return end
  if not self.native then
    self.native = replica.open(snapshot.document, { filetype = "ForgeHarnessStatus", notice = self.options.notice,
      recover = function() if self.options.recover then self.options.recover(self.native) end end })
  end
  replica.apply_async(self.native, snapshot, function() return not self.closed and self.options.alive() end, function(result)
    done(result.kind == "Applied")
  end)
end

---@param snapshot table
function StatusView:publish(snapshot)
  self.snapshot = snapshot
  self:render()
end

---@param snapshot table
---@param done fun(ok: boolean)
function StatusView:apply(snapshot, done)
  self:prepare(snapshot, function(ok)
    if ok then self:publish(snapshot) end
    done(ok)
  end)
end

---Report whether the host marks the current status as the hand-off to a queued turn.
---@return boolean
function StatusView:handoff()
  for _, block in ipairs(self.snapshot and self.snapshot.block or {}) do
    local status = block.metadata and block.metadata.status
    if type(status) == "table" and status.handoff == true then return true end
  end
  return false
end

---@param context? HarnessStatusContext
---@param commands? ForgeViewCommandSet
function StatusView:render(context, commands)
  if self.closed then return end
  if not context and self.options.status_context then context, commands = self.options.status_context() end
  if context then
    context.background_terminals = self.context.background_terminals
    self.context = context
  end
  if commands then self.commands = commands end
  local window = self.window or self.options.transcript_window
  local valid_window = vim.api.nvim_win_is_valid(window)
  local width = valid_window and vim.api.nvim_win_get_width(window) or vim.o.columns
  self.content_width = width
  ---Measure wrapped previews with the owning window's display options.
  local function compose()
    local content = hint.compose(self.snapshot or { block = {} }, self.context, self.commands, width)
    local single_spinner = #content.lines == 1 and content.animated == 0
      and vim.fn.strdisplaywidth(content.lines[1]) <= width
    return { content = content, leading_rows = single_spinner and 1 or 0 }
  end
  local display = valid_window and vim.api.nvim_win_call(window, compose) or compose()
  local content, leading_rows = display.content, display.leading_rows
  if leading_rows == self.leading_rows and vim.deep_equal(content, self.content) then self:resize() return end
  self.content, self.leading_rows = content, leading_rows
  local lines = content.lines
  if leading_rows == 1 then
    lines = { "", lines[1] }
  elseif #lines == 0 then
    lines = { "", "" }
  end
  vim.bo[self.buffer].modifiable = true
  vim.api.nvim_buf_set_lines(self.buffer, 0, -1, false, lines)
  vim.bo[self.buffer].modifiable = false
  vim.api.nvim_buf_clear_namespace(self.buffer, self.namespace, 0, -1)
  for _, highlight in ipairs(content.highlights) do
    local row = highlight.row + leading_rows
    vim.api.nvim_buf_set_extmark(self.buffer, self.namespace, row, highlight.column or 0,
      { end_row = highlight.end_column and row or row + 1,
        end_col = highlight.end_column, hl_group = highlight.capture, hl_eol = highlight.end_column == nil,
        priority = highlight.priority or (highlight.column and 110 or 100) })
  end
  self:update_animation()
  self:resize()
  command_line_redraw.request()
end

---Only a new layout can move a mark. Clock ticks update changed glyphs in place.
---@param now integer
function StatusView:draw_animation(now)
  if self.closed or self.suspended or not self.options.alive()
    or not self.window or not vim.api.nvim_win_is_valid(self.window) then
    if self.stop_animation then self.stop_animation() end
    self.stop_animation, self.animation_interval = nil, nil
    return
  end
  local content = self.content
  if not content then return end
  local changed = false
  local phase = content.animated and spinner.frame_at(now)
  if phase and phase ~= self.phase_frame then
    vim.api.nvim_buf_set_extmark(self.buffer, self.animation_namespace, content.animated + self.leading_rows, 0,
      { id = 1, virt_text = { { phase, "ForgeTimelineStatusSpinner" } }, virt_text_win_col = 0 })
    self.phase_frame, changed = phase, true
  end
  local circle = spinner.circle_frame_at(now)
  if content.spinners and circle ~= self.check_frame then
    for index, marker in ipairs(content.spinners) do
      vim.api.nvim_buf_set_extmark(self.buffer, self.animation_namespace, marker.row + self.leading_rows, marker.column,
        { id = index + 1, virt_text = { { circle, "ForgeStatusHint" } }, virt_text_pos = "overlay" })
      changed = true
    end
    self.check_frame = circle
  end
  if changed then command_line_redraw.request() end
end

function StatusView:update_animation()
  local content = self.content
  local valid = vim.api.nvim_buf_is_valid(self.buffer)
  local visible = valid and self.options.alive() and not self.suspended and self.window and vim.api.nvim_win_is_valid(self.window)
  local interval
  if visible and content then
    if content.animated then interval = spinner.frame_interval_ms
    elseif content.spinners and #content.spinners > 0 then interval = spinner.circle_frame_interval_ms end
  end
  if self.stop_animation and self.animation_interval ~= interval then
    self.stop_animation()
    self.stop_animation, self.animation_interval = nil, nil
  end
  if not valid then return end
  vim.api.nvim_buf_clear_namespace(self.buffer, self.animation_namespace, 0, -1)
  self.phase_frame, self.check_frame = nil, nil
  if content and content.waiting and visible then
    vim.api.nvim_buf_set_extmark(self.buffer, self.animation_namespace, content.waiting + self.leading_rows, 0,
      { id = 1, virt_text = { { "◷", "ForgeStatusHint" } }, virt_text_win_col = 0 })
  end
  if not interval then return end
  self:draw_animation(vim.uv.now())
  if self.stop_animation then return end
  self.animation_interval = interval
  self.stop_animation = require("forge.infra.render_loop").every(interval, function(now) self:draw_animation(now) end)
end

---Request one synchronization after `delay_ms`, when the host reports that a running elapsed
---label shows its next value. Rust renders the labels and a silent tool produces no host events,
---so this request is what advances them; `nil` cancels a pending request because no clock runs.
---@param delay_ms? integer
function StatusView:schedule_refresh(delay_ms)
  if self.label_timer then
    self.label_timer:stop()
    self.label_timer:close()
    self.label_timer = nil
  end
  local refresh = self.options.refresh
  if self.closed or not refresh or type(delay_ms) ~= "number" then return end
  local timer, failure = vim.uv.new_timer()
  if not timer then self.options.notice("Could not start the status label timer: " .. tostring(failure)) return end
  self.label_timer = timer
  timer:start(math.max(0, math.ceil(delay_ms)), 0, vim.schedule_wrap(function()
    if self.label_timer ~= timer then return end
    self.label_timer = nil
    timer:close()
    if not self.closed and self.options.alive() then refresh() end
  end))
end

function StatusView:resize()
  if self.closed or self.resizing then return end
  local options = self.options
  if not vim.api.nvim_win_is_valid(options.transcript_window) then
    if self.window and vim.api.nvim_win_is_valid(self.window) then vim.api.nvim_win_close(self.window, true) end
    self.window = nil
    self:update_animation()
    return
  end
  local measurement_window = self.window and vim.api.nvim_win_is_valid(self.window)
    and self.window or options.transcript_window
  if not self.suspended and self.content_width ~= vim.api.nvim_win_get_width(measurement_window) then
    self:render()
    return
  end
  local composer = options.composer_window
  -- A notice about the view's own host, such as a provider switch that replaced it, stays on screen
  -- after that host is gone, because it is how the view says what happened and how to come back.
  local host_notice = self.context and self.context.status_notice and self.context.status_notice.outlives_host
  local visible = not self.suspended and (options.alive() or host_notice) and self.content
    and composer and vim.api.nvim_win_is_valid(composer)
    and vim.api.nvim_win_get_tabpage(options.transcript_window) == vim.api.nvim_get_current_tabpage()
    and vim.api.nvim_win_get_buf(options.transcript_window) == options.transcript.buffer
  self.resizing = true
  local previous_window = self.window
  local retained = position.capture(options.transcript, function() return true end)
  local ok, failure = xpcall(function()
    if not visible then
      if self.window and vim.api.nvim_win_is_valid(self.window) then vim.api.nvim_win_close(self.window, true) end
      self.window = nil
      if self.separator then
        vim.wo[options.transcript_window].fillchars = self.separator.fillchars
        vim.wo[options.transcript_window].winhighlight = self.separator.winhighlight
        self.separator = nil
      end
      return
    end
    if not self.window or not vim.api.nvim_win_is_valid(self.window) then
      self.window = vim.api.nvim_open_win(self.buffer, false, {
        split = "above", win = composer, height = 1, focusable = false, mouse = false,
      })
      require("forge.views.harness.layout").configure_gutterless_window(self.window)
      local window = self.window
      vim.wo[window].wrap = true
      vim.wo[window].linebreak = true
      vim.wo[window].breakindent = true
      vim.wo[window].breakindentopt = "shift:0"
      vim.wo[window].winbar = ""
      vim.wo[window].winfixbuf = true
      vim.wo[window].winfixheight = true
      vim.wo[window].scrolloff = 0
      vim.wo[window].sidescrolloff = 0
      vim.wo[window].scrollbind = false
      vim.wo[window].cursorbind = false
      vim.wo[window].foldenable = false
      self.separator = { fillchars = vim.wo[options.transcript_window].fillchars,
        winhighlight = vim.wo[options.transcript_window].winhighlight }
      vim.api.nvim_win_call(options.transcript_window, function()
        local fill = vim.opt_local.fillchars:get()
        fill.horiz, fill.horizup, fill.horizdown = " ", " ", " "
        vim.opt_local.fillchars = fill
      end)
      local highlights = self.separator.winhighlight
      vim.wo[options.transcript_window].winhighlight = highlights .. (highlights ~= "" and "," or "") .. "WinSeparator:Normal"
    end
    local wanted = vim.api.nvim_win_text_height(self.window, { start_row = 0 }).all
    local available = vim.api.nvim_win_get_height(options.transcript_window) + vim.api.nvim_win_get_height(self.window) - 1
    local height = math.max(1, math.min(math.max(minimum_height, wanted), available, maximum_height))
    if vim.api.nvim_win_get_height(self.window) ~= height then vim.api.nvim_win_set_height(self.window, height) end
    self:pin_view()
  end, debug.traceback)
  position.restore(options.transcript, retained)
  self.resizing = false
  if previous_window ~= self.window then self:update_animation() end
  if not ok then options.notice("Harness status layout failed: " .. failure) end
end

---@param suspended boolean
function StatusView:suspend(suspended)
  self.suspended = suspended
  self:update_animation()
  self:resize()
end

function StatusView:open_details()
  if self.closed or not self.content or #self.content.lines == 0 then return end
  if self.details and vim.api.nvim_win_is_valid(self.details.window) then vim.api.nvim_set_current_win(self.details.window) return end
  local origin = vim.api.nvim_get_current_win()
  vim.cmd("tabnew")
  local window = vim.api.nvim_get_current_win()
  local buffer = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_win_set_buf(window, buffer)
  vim.bo[buffer].buftype = "nofile"
  vim.bo[buffer].bufhidden = "wipe"
  vim.bo[buffer].swapfile = false
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, self.content.lines)
  vim.bo[buffer].modifiable = false
  vim.bo[buffer].readonly = true
  vim.wo[window].wrap = true
  vim.wo[window].winbar = "Harness status"
  self.details = { window = window, origin = origin, buffer = buffer }
  vim.keymap.set("n", "q", function()
    if vim.api.nvim_win_is_valid(window) then vim.api.nvim_win_close(window, true) end
    self.details = nil
    if vim.api.nvim_win_is_valid(origin) then vim.api.nvim_set_current_win(origin) end
  end, { buffer = buffer, silent = true, desc = "Close Harness status" })
end

---@param wiping? boolean Whether Neovim already owns display-buffer deletion.
function StatusView:close(wiping)
  if self.closed then return end
  self:suspend(true)
  self.closed = true
  if self.release_geometry then self.release_geometry() end
  self:schedule_refresh(nil)
  vim.api.nvim_del_augroup_by_id(self.group)
  if self.details and vim.api.nvim_win_is_valid(self.details.window) then vim.api.nvim_win_close(self.details.window, true) end
  if self.native then replica.close(self.native) end
  if not wiping and vim.api.nvim_buf_is_valid(self.buffer) then vim.api.nvim_buf_delete(self.buffer, { force = true }) end
end

return StatusView
