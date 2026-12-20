local M = {}
local client = require("forge.client")
local command_set = require("forge.shared.view_command_set")
local input = require("forge.input")
local keymaps = require("forge.shared.keymaps")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local replica = require("forge.buffer")
local session_fork = require("forge.views.harness.session_fork")
local session_open = require("forge.views.harness.session_open")

---@class ForgeSavedTranscriptSession
---@field id string
---@field name string
---@field provider string
---@field provider_label? string
---@field workspace string

---@class ForgeSavedTranscript
---@field session ForgeSavedTranscriptSession
---@field block table[]
---@field target ForgeSavedTranscriptTarget[]
---@field show_transcript_guides boolean
---@field show_exchange_timestamps boolean
---@field show_sticky_prompt boolean
---@field focus_block? string

---@class ForgeSavedTranscriptView
---@field session ForgeSavedTranscriptSession
---@field transcript table
---@field details ForgeSavedTranscriptDetails
---@field destination? ForgeHarnessOpenDestination
---@field on_execution_settled? fun(ready: boolean, failure?: string) Runs when a retry's provider initialization settles.
---@field input? ForgeInputView
---@field commands? ForgeViewCommandSet
---@field group? integer
---@field sticky_prompt? ForgeStickyPrompt
---@field show_sticky_prompt boolean
---@field previous_winbar? string
---@field winbar? string
---@field quit? fun()
---@field revision integer
---@field render_pending? boolean
---@field render_queue function[]
---@field refreshing? table
---@field closed? boolean
---@field retired? boolean
---@field provider_usage_panel? ForgeProviderUsagePanel
---@field selection? {start: fun(), close: fun()}

---@type table<integer, ForgeSavedTranscriptView>
local view_by_tab = {}

---@param tab integer
---@return ForgeSavedTranscriptView?
function M.in_tab(tab)
  local view = view_by_tab[tab]
  if view and M.is_displayed(view) then return view end
end

---@param view ForgeSavedTranscriptView
---@return boolean
function M.is_displayed(view)
  return not view.closed and not view.retired and view.destination ~= nil and session_open.is_displayed(view.destination)
end

---@param view ForgeSavedTranscriptView
---@param block table[]
---@param current fun(): boolean
---@param done fun(failure?: string)
function M.render(view, block, current, done)
  if view.render_pending then
    view.render_queue[#view.render_queue + 1] = function() M.render(view, block, current, done) end
    return
  end
  local function complete(failure)
    view.render_pending = nil
    if view.sticky_prompt then view.sticky_prompt.refresh() end
    done(failure)
    if not view.render_pending then
      local next_render = table.remove(view.render_queue, 1)
      if next_render then next_render() end
    end
  end
  if not current() then complete("Saved transcript render was superseded") return end
  view.render_pending = true
  view.revision = view.revision + 1
  replica.apply_async(view.transcript, {
    document = view.transcript.document, revision = view.revision, block = block,
  }, current, function(result)
    if result.kind == "Applied" then complete()
    else complete(view.transcript.diagnostic or ("Could not render saved transcript: " .. result.kind)) end
  end)
end

---@param result ForgeSavedTranscript
---@param current fun(): boolean
---@param done fun(view?: ForgeSavedTranscriptView, failure?: string)
function M.prepare(result, current, done)
  local document = "harness:saved:" .. result.session.id .. ":" .. tostring(vim.uv.hrtime())
  local transcript = replica.open(document, {
    show_exchange_timestamps = result.show_exchange_timestamps,
    filetype = "ForgeHarness", source_projected = true, preserve_view = true, preserve_topline = true,
  })
  layout.configure_transcript_buffer(transcript.buffer)
  vim.b[transcript.buffer].forge_transcript_guides = result.show_transcript_guides
  local view = { session = result.session, transcript = transcript, revision = 0, render_queue = {},
    show_sticky_prompt = result.show_sticky_prompt ~= false }
  ---@cast view ForgeSavedTranscriptView
  view.details = require("forge.views.harness.saved_transcript_details").new(view, result, M.render)
  M.render(view, result.block, current, function(failure)
    local alive = current()
    if not alive or failure then M.release(view) end
    if alive then done(not failure and view or nil, failure) end
  end)
end

---@param view ForgeSavedTranscriptView
---@param result ForgeSavedTranscript
---@param current fun(): boolean
---@param done fun(failure?: string)
function M.replace(view, result, current, done)
  local refresh = {}
  view.refreshing = refresh
  view.details.invalidate()
  M.render(view, result.block, current, function(failure)
    if view.refreshing == refresh then view.refreshing = nil end
    if not current() then return end
    if not failure then
      view.session = result.session
      view.show_sticky_prompt = result.show_sticky_prompt ~= false
      if view.sticky_prompt then view.sticky_prompt.set_visible(view.show_sticky_prompt) end
      view.details = require("forge.views.harness.saved_transcript_details").new(view, result, M.render)
      vim.b[view.transcript.buffer].forge_transcript_guides = result.show_transcript_guides
      require("forge.timestamps").set_visible(view.transcript, result.show_exchange_timestamps ~= false)
      require("forge.views.harness.tabline").refresh()
    end
    done(failure)
  end)
end

---@param view ForgeSavedTranscriptView
---@return table
local function picker_host(view)
  local window = assert(view.destination).window
  return { window_list = { window }, control_win = window, transcript_win = window }
end

---@param view ForgeSavedTranscriptView
---@param boundary? ForgeSessionForkBoundary
local function request_fork(view, boundary)
  session_fork.open(view.session.id, {
    source_window = assert(view.destination).window,
    exchange_id = boundary and boundary.id, turn_id = boundary and boundary.turn_id,
    workspace = view.session.workspace,
    current = function() return M.is_displayed(view) end,
  })
end

---@param view ForgeSavedTranscriptView
---@param previous boolean
local function navigate_prompt(view, previous)
  local window = assert(view.destination).window
  local row = vim.api.nvim_win_get_cursor(window)[1]
  local sequence = view.transcript.sequence
  local first, last, step = 0, sequence:count() - 1, 1
  if previous then first, last, step = last, first, -1 end
  for index = first, last, step do
    local block = sequence:at(index)
    local _, start = sequence:position(block.id)
    local metadata = block.entry.metadata
    local marker = metadata.layout and metadata.layout ~= vim.NIL and metadata.layout.marker
    local prompt = metadata.prompt_input_id and metadata.prompt_input_id ~= vim.NIL
      or marker and marker ~= vim.NIL and marker.capture == "ForgeHarnessPrompt"
    if prompt and block.entry.row_count > 0
      and ((previous and start + 1 < row) or (not previous and start + 1 > row)) then
      vim.api.nvim_win_set_cursor(window, { start + 1, 0 })
      return
    end
  end
end

---@param view ForgeSavedTranscriptView
---@param retry fun()
---@return ForgeViewCommandSet
local function commands(view, retry)
  local set = command_set.new()
  command_set.register(set, "retry_saved", retry)
  command_set.register(set, "open_timeline", function()
    if require("forge.shared.diff_jump").open_diff_line(view.transcript, view.session.workspace) then return end
    if not view.refreshing and M.is_displayed(view) then
      local cursor = vim.api.nvim_win_get_cursor(assert(view.destination).window)
      local location = replica.locate(view.transcript, cursor[1] - 1, cursor[2])
      local source = location and location.target and location.target:match("^fork%-source:(.+)$")
      if source then
        require("forge.views.harness.session_navigation").open_parent(source)
        return
      end
    end
    view.details.activate()
  end)
  command_set.register(set, "toggle_activity", function() view.details.activate() end)
  command_set.register(set, "collapse_saved", function() view.details.collapse() end)
  command_set.register(set, "visual_line_with_gutter", assert(view.selection).start)
  command_set.register(set, "previous_prompt", function() navigate_prompt(view, true) end)
  command_set.register(set, "next_prompt", function() navigate_prompt(view, false) end)
  command_set.register(set, "timeline_back", function()
    local jump = require("forge.infra.jump")
    if not jump.back(vim.api.nvim_get_current_win()) then jump.native_back() end
  end)
  local provider = client.provider_map()[view.session.provider]
  if provider and provider.capability and provider.capability.native_fork == true then
    command_set.register(set, "fork_saved", function() request_fork(view) end)
    command_set.register(set, "fork_saved_at", function()
      session_fork.pick_exchange({
        owner = view.transcript.document, id = view.session.id, host = function() return picker_host(view) end,
        current = function() return M.is_displayed(view)
          and vim.api.nvim_get_current_tabpage() == assert(view.destination).tab end,
        choose = function(boundary) request_fork(view, boundary) end,
      })
    end)
  end
  command_set.register(set, "usage_saved", function()
    require("forge.views.harness.provider_usage").open_saved(view, picker_host(view), function()
      return M.is_displayed(view) and vim.api.nvim_get_current_tabpage() == assert(view.destination).tab
    end)
  end)
  command_set.register(set, "close", function() if view.quit then view.quit() end end)
  command_set.register(set, "help", function() keymaps.show_view_help("harness", set, "ForgeHarness") end)
  return set
end

---@param view ForgeSavedTranscriptView
---@param window integer
---@param retry fun()
function M.attach(view, window, retry)
  local buffer, tab = view.transcript.buffer, vim.api.nvim_win_get_tabpage(window)
  view.destination = { tab = tab, window = window, buffer = buffer }
  view_by_tab[tab] = view
  view.previous_winbar = vim.wo[window].winbar
  vim.api.nvim_win_set_buf(window, buffer)
  layout.configure_transcript_window(window)
  view.input = layout.open_transcript_view(view.transcript, window)
  view.selection = require("forge.document_commands").attach_selection(view.transcript, { normalize = false })
  view.commands = commands(view, retry)
  keymaps.setup_view_keymaps(buffer, "harness", view.commands)
  local hint = keymaps.view_hint_entries("harness", view.commands, view, "saved_status")[1]
  local status = "Read-only · Saved transcript"
  if hint then
    local key = hint.key:gsub("^<([Cc])%-(.)>$", function(modifier, letter)
      return modifier:lower() .. "-" .. letter:lower()
    end)
    status = status .. " (" .. key .. " " .. hint.label .. ")"
  end
  keymaps.apply_view_winbar(window, "", "harness", view.commands,
    { { text = status, group = "ForgeTimelineStatus" } })
  view.winbar = vim.wo[window].winbar
  view.quit = function()
    if not M.is_displayed(view) then return end
    if #vim.api.nvim_list_tabpages() > 1 then
      vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(tab))
    else
      vim.api.nvim_win_set_buf(window, vim.api.nvim_create_buf(true, false))
    end
  end
  view.group = vim.api.nvim_create_augroup("ForgeSavedTranscript" .. buffer, { clear = true })
  view.sticky_prompt = require("forge.views.harness.sticky_prompt").attach(view.transcript, view.group, view.show_sticky_prompt)
  vim.api.nvim_create_autocmd({ "BufEnter", "WinEnter" }, {
    group = view.group, buffer = buffer,
    callback = function() vim.cmd.stopinsert() end,
  })
  if vim.api.nvim_get_current_win() == window then vim.cmd.stopinsert() end
  vim.api.nvim_create_autocmd({ "BufWinLeave", "BufWipeout" }, {
    group = view.group, buffer = buffer,
    callback = function()
      view.retired = true
      session_open.invalidate(assert(view.destination))
      vim.schedule(function() M.release(view) end)
    end,
  })
  vim.api.nvim_create_autocmd("WinClosed", {
    group = view.group, pattern = tostring(window),
    callback = function() vim.schedule(function() M.release(view) end) end,
  })
  vim.api.nvim_create_autocmd("TabLeave", {
    group = view.group,
    callback = function()
      if vim.api.nvim_get_current_tabpage() ~= tab then return end
      if view.provider_usage_panel then view.provider_usage_panel.close() end
      local picker = require("forge.views.picker")
      if picker.is_open(view.transcript.document) then picker.close(false) end
    end,
  })
  require("forge.views.harness.tabline").refresh()
end

---@param view ForgeSavedTranscriptView
---@param preserve_buffer? boolean
function M.release(view, preserve_buffer)
  if view.closed then return end
  view.closed = true
  if view.group then vim.api.nvim_del_augroup_by_id(view.group) end
  if view.sticky_prompt then view.sticky_prompt.close() end
  if view.provider_usage_panel then view.provider_usage_panel.close() end
  local picker = require("forge.views.picker")
  if picker.is_open(view.transcript.document) then picker.close(false) end
  if view.destination then
    session_open.invalidate(view.destination)
    if view_by_tab[view.destination.tab] == view then view_by_tab[view.destination.tab] = nil end
    if vim.api.nvim_win_is_valid(view.destination.window)
      and vim.wo[view.destination.window].winbar == view.winbar then
      vim.wo[view.destination.window].winbar = view.previous_winbar or ""
    end
  end
  if view.selection then view.selection.close() end
  if view.input then input.close(view.input) end
  view.details.invalidate()
  replica.close(view.transcript, { preserve_buffer = preserve_buffer })
  require("forge.views.harness.tabline").refresh()
end

return M
