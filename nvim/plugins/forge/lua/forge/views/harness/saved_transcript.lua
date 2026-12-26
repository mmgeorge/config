local M = {}
local client = require("forge.client")
local command_set = require("forge.shared.view_command_set")
local keymap_setup = require("forge.shared.keymap_setup")
local winbar = require("forge.shared.winbar")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local buffer_document = require("forge.buffer")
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
---@field attachment {request: ForgeHarnessAttachmentRequest, document: table} The document opened for the reading view.
---@field show_transcript_guides boolean
---@field show_exchange_timestamps boolean
---@field show_sticky_prompt boolean

---@class ForgeSavedTranscriptActions
---@field retry fun(view: ForgeSavedTranscriptView)
---@field open_parent fun(id: string)
---@field fork fun(view: ForgeSavedTranscriptView, boundary?: ForgeSessionForkBoundary)

---@class ForgeSavedTranscriptView
---@field session ForgeSavedTranscriptSession
---@field transcript table
---@field transcript_view HarnessTranscriptView
---@field destination ForgeHarnessOpenDestination
---@field actions ForgeSavedTranscriptActions
---@field composer integer Hidden buffer standing in for the composer a read-only view lacks.
---@field on_provider_opened? fun(ready: boolean, failure?: string) Report the result of opening the provider after a retry.
---@field commands ForgeViewCommandSet
---@field group integer
---@field previous_winbar string
---@field winbar string
---@field closed? boolean
---@field retired? boolean
---@field provider_usage_panel? ForgeProviderUsagePanel

---@type table<integer, ForgeSavedTranscriptView>
local view_by_tab = require("forge.session").saved_harness_by_tab

---@param tab integer
---@return ForgeSavedTranscriptView?
function M.in_tab(tab)
  local view = view_by_tab[tab]
  if view and M.is_displayed(view) then return view end
end

---@param view ForgeSavedTranscriptView
---@return boolean
function M.is_displayed(view)
  return not view.closed and not view.retired and session_open.is_displayed(view.destination)
end

---@param view ForgeSavedTranscriptView
---@return boolean
local function is_focused(view)
  return M.is_displayed(view) and vim.api.nvim_get_current_tabpage() == view.destination.tab
end

---@param view ForgeSavedTranscriptView
---@return table
local function picker_host(view)
  local window = view.destination.window
  return { window_list = { window }, control_win = window, transcript_win = window }
end

---@param view ForgeSavedTranscriptView
---@param action table
---@param captured table
local function follow_link(view, action, captured)
  local transcript_view, workspace = view.transcript_view, view.session.workspace
  if transcript_view.open_output(action, captured, workspace) then return end
  if action.kind == "session" then
    view.actions.open_parent(action.session_id)
  elseif action.kind == "agent_exchange" then
    transcript_view.select_agent(action.session_id, nil, "follow", action.exchange_id)
  elseif action.kind == "historical_questions" then
    require("forge.views.harness.questions").open_saved(picker_host(view), action.questions)
  elseif action.kind == "url" then
    require("forge.views.harness.source_actions").open_link(workspace, action.url, action.column)
  elseif action.kind == "file" then
    require("forge.views.harness.source_actions").open_file(workspace, action)
  else
    transcript_view.toggle_heading(view.destination.window)
  end
end

---@param view ForgeSavedTranscriptView
---@param context table
local function open_entry(view, context)
  local transcript_view = view.transcript_view
  if context.primary and transcript_view.expand_gap("open") then return end
  if require("forge.shared.diff_jump").open_diff_line(view.transcript, view.session.workspace) then return end
  local cursor = vim.api.nvim_win_get_cursor(view.destination.window)
  local location = buffer_document.locate(view.transcript, cursor[1] - 1, cursor[2])
  if location and location.target then
    transcript_view.activate(function(action, captured) follow_link(view, action, captured) end)
  else
    transcript_view.toggle_heading(view.destination.window)
  end
end

---Collapse the section under the cursor, or its parent when that section is already collapsed.
---@param view ForgeSavedTranscriptView
local function collapse(view)
  local cursor = vim.api.nvim_win_get_cursor(view.destination.window)
  local location = buffer_document.locate(view.transcript, cursor[1] - 1, cursor[2])
  local metadata = location and view.transcript.block[location.block].metadata or {}
  local node = metadata.node
  local section = metadata.content_node
  if node then section = node.display == "heading" and node.parent or node.id end
  if section then view.transcript_view.set_section(section, false) end
end

---@param view ForgeSavedTranscriptView
local function navigate_back(view)
  local jump = require("forge.infra.jump")
  if jump.back(vim.api.nvim_get_current_win()) then return end
  local target = view.transcript_view.timeline_back_target()
  if target then view.transcript_view.select_agent(target, nil, "back") else jump.native_back() end
end

---@param view ForgeSavedTranscriptView
---@param set ForgeViewCommandSet
local function register_fork(view, set)
  local provider = client.provider_map()[view.session.provider]
  if not (provider and provider.capability and provider.capability.native_fork == true) then return end
  local function fork(boundary) view.actions.fork(view, boundary) end
  command_set.register(set, "fork_saved", function() fork() end)
  command_set.register(set, "fork_saved_at", function()
    session_fork.pick_exchange({
      owner = view.transcript.document, id = view.session.id, host = function() return picker_host(view) end,
      current = function() return is_focused(view) end, choose = fork,
    })
  end)
end

---@param view ForgeSavedTranscriptView
local function quit(view)
  if not M.is_displayed(view) then return end
  if #vim.api.nvim_list_tabpages() > 1 then
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(view.destination.tab))
  else
    vim.api.nvim_win_set_buf(view.destination.window, vim.api.nvim_create_buf(true, false))
  end
end

---@param view ForgeSavedTranscriptView
---@return ForgeViewCommandSet
local function commands(view)
  local transcript_view = view.transcript_view
  local set = command_set.new()
  command_set.register(set, "retry_saved", function() view.actions.retry(view) end)
  command_set.register(set, "open_timeline", function(context) open_entry(view, context) end)
  command_set.register(set, "toggle_activity", function()
    if not transcript_view.expand_gap("toggle") then transcript_view.toggle_heading(view.destination.window) end
  end)
  command_set.register(set, "collapse_saved", function() collapse(view) end)
  command_set.register(set, "visual_line_with_gutter", transcript_view.selection.start)
  command_set.register(set, "previous_prompt", function() transcript_view.navigate_prompt(true) end)
  command_set.register(set, "next_prompt", function() transcript_view.navigate_prompt(false) end)
  command_set.register(set, "timeline_back", function() navigate_back(view) end)
  for _, action in ipairs({ "toggle_visibility", "toggle_presentation", "toggle_context" }) do
    command_set.register(set, action, function() transcript_view.toggle_diff(action) end)
  end
  register_fork(view, set)
  command_set.register(set, "usage_saved", function()
    require("forge.views.harness.provider_usage").open_saved(view, picker_host(view), function() return is_focused(view) end)
  end)
  command_set.register(set, "close", function() quit(view) end)
  return set
end

---@param view ForgeSavedTranscriptView
local function show_status(view)
  local hint = keymap_setup.view_hint_entries("harness", view.commands, view, "saved_status")[1]
  local status = "Read-only · Saved transcript"
  if hint then
    local key = hint.key:gsub("^<([Cc])%-(.)>$", function(modifier, letter)
      return modifier:lower() .. "-" .. letter:lower()
    end)
    status = status .. " (" .. key .. " " .. hint.label .. ")"
  end
  local window = view.destination.window
  view.previous_winbar = vim.wo[window].winbar
  winbar.apply(window, "", { { text = status, group = "ForgeTimelineStatus" } })
  view.winbar = vim.wo[window].winbar
end

---@param view ForgeSavedTranscriptView
local function close_popups(view)
  if view.provider_usage_panel then view.provider_usage_panel.close() end
  local picker = require("forge.views.picker")
  if picker.is_open(view.transcript.document) then picker.close(false) end
end

---@param view ForgeSavedTranscriptView
local function watch_window(view)
  local destination = view.destination
  view.group = vim.api.nvim_create_augroup("ForgeSavedTranscript" .. destination.buffer, { clear = true })
  local function release() vim.schedule(function() M.release(view) end) end
  vim.api.nvim_create_autocmd({ "BufWinLeave", "BufWipeout" }, {
    group = view.group, buffer = destination.buffer,
    callback = function()
      view.retired = true
      session_open.invalidate(destination)
      release()
    end,
  })
  vim.api.nvim_create_autocmd("WinClosed", {
    group = view.group, pattern = tostring(destination.window), callback = release,
  })
  vim.api.nvim_create_autocmd("TabLeave", {
    group = view.group,
    callback = function()
      if vim.api.nvim_get_current_tabpage() == destination.tab then close_popups(view) end
    end,
  })
end

---Open the document the host prepared for a session it cannot take over.
---@param result ForgeSavedTranscript
---@param window integer
---@param actions ForgeSavedTranscriptActions
---@return ForgeSavedTranscriptView
function M.open(result, window, actions)
  -- The buffer name omits the session ID, because a lookup of the live transcript's buffer
  -- also matches any name that contains it.
  local buffer = layout.create_transcript_buffer(result.attachment.request.document_id)
  vim.b[buffer].forge_transcript_guides = result.show_transcript_guides
  ---@type ForgeSavedTranscriptView
  local view = { session = result.session, actions = actions, composer = vim.api.nvim_create_buf(false, true),
    destination = { tab = vim.api.nvim_win_get_tabpage(window), window = window, buffer = buffer } }
  local function notice(message) notifications.error(message, "Saved transcript") end
  vim.api.nvim_win_set_buf(window, buffer)
  layout.configure_transcript_window(window)
  view.transcript_view = require("forge.views.harness.transcript_view").open({
    read_only = true, session_id = result.session.id, attachment = result.attachment,
    transcript_buffer = buffer, transcript_window = window, composer_buffer = view.composer,
    show_exchange_timestamps = result.show_exchange_timestamps, show_sticky_prompt = result.show_sticky_prompt,
    is_alive = function() return not view.closed and vim.api.nvim_buf_is_valid(buffer) end,
    notice = notice,
  }, function(_, failure) if failure then notice(failure) end end)
  view.transcript = view.transcript_view.transcript
  view_by_tab[view.destination.tab] = view
  view.commands = commands(view)
  keymap_setup.setup_view_keymaps(buffer, "harness", view.commands)
  show_status(view)
  watch_window(view)
  if vim.api.nvim_get_current_win() == window then vim.cmd.stopinsert() end
  require("forge.views.harness.tabline").refresh()
  return view
end

---Get the document a retry can refresh in place, unless its host no longer holds it.
---@param view ForgeSavedTranscriptView
---@return {document_id: string, view_id: string}?
function M.open_document(view)
  local transcript_view = view.transcript_view
  if transcript_view.closed or transcript_view.failure or not transcript_view.ready
    or transcript_view.host_generation ~= client.host_get_generation() then return end
  return { document_id = transcript_view.document, view_id = transcript_view.view.id }
end

---Show the history a retry read, keeping the open sections and position when the host still
---holds the document.
---@param view ForgeSavedTranscriptView
---@param result ForgeSavedTranscript
---@param shown fun(view: ForgeSavedTranscriptView)
function M.refresh(view, result, shown)
  if result.attachment.request.document_id ~= view.transcript_view.document then
    local destination = view.destination
    M.release(view, true)
    local replacement = M.open(result, destination.window, view.actions)
    replacement.on_provider_opened = view.on_provider_opened
    vim.api.nvim_buf_delete(destination.buffer, { force = true })
    M.when_shown(replacement, shown)
    return
  end
  view.session = result.session
  vim.b[view.transcript.buffer].forge_transcript_guides = result.show_transcript_guides
  view.transcript_view.sticky_prompt.set_visible(result.show_sticky_prompt)
  require("forge.timestamps").set_visible(view.transcript, result.show_exchange_timestamps)
  require("forge.views.harness.tabline").refresh()
  view.transcript_view.sync(function() shown(view) end)
end

---@param view ForgeSavedTranscriptView
---@param shown fun(view: ForgeSavedTranscriptView)
function M.when_shown(view, shown)
  view.transcript_view.when_rendered(function(rendered) if rendered then shown(view) end end)
end

---@param view ForgeSavedTranscriptView
---@param preserve_buffer? boolean
function M.release(view, preserve_buffer)
  if view.closed then return end
  view.closed = true
  vim.api.nvim_del_augroup_by_id(view.group)
  close_popups(view)
  local destination = view.destination
  session_open.invalidate(destination)
  if view_by_tab[destination.tab] == view then view_by_tab[destination.tab] = nil end
  if vim.api.nvim_win_is_valid(destination.window) and vim.wo[destination.window].winbar == view.winbar then
    vim.wo[destination.window].winbar = view.previous_winbar
  end
  view.transcript_view.close({ preserve_buffer = true })
  for _, buffer in ipairs({ view.composer, not preserve_buffer and destination.buffer or nil }) do
    if vim.api.nvim_buf_is_valid(buffer) then vim.api.nvim_buf_delete(buffer, { force = true }) end
  end
  require("forge.views.harness.tabline").refresh()
end

return M
