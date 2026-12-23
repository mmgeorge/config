local M = {}

local client = require("forge.client")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local session_open = require("forge.views.harness.session_open")
local session_visits = require("forge.views.harness.session_visits")
local perf = require("forge.infra.perf")
local rpc = require("forge.rpc")
local saved_transcript = require("forge.views.harness.saved_transcript")

local group = vim.api.nvim_create_augroup("ForgeHarnessSessionNavigation", { clear = false })
local pending_sequence = 0

---@type table<integer, ForgeHarnessPresentationState>
local state_by_buffer = {}

local session_sync = require("forge.views.harness.session_sync")
local winbar = require("forge.views.harness.winbar")

local bind_live_commands
local bind_pending_commands

---Compose window bindings at the Harness entry point.
---@param live fun(state: ForgeHarnessPresentationState)
---@param pending fun(state: ForgeHarnessPresentationState)
function M.setup_bindings(live, pending)
  bind_live_commands = live
  bind_pending_commands = pending
end

local function attach_live_view(state, result, options)
  session_sync.activate_snapshot(result, options, state)
  session_sync.attach(state, assert(bind_live_commands))
  winbar.refresh(state)
end

---@param view ForgeSavedTranscriptView
---@param window integer
local function attach_saved(view, window)
  saved_transcript.attach(view, window, {
    retry = function() M.retry_saved(view) end,
    open_parent = M.open_parent,
    fork = function(boundary)
      M.fork(view.session.id, {
        source_window = assert(view.destination).window, workspace = view.session.workspace,
        exchange_id = boundary and boundary.id, turn_id = boundary and boundary.turn_id,
        current = function() return saved_transcript.is_displayed(view) end,
      })
    end,
  })
end

---@param view ForgeSavedTranscriptView
---@param from_tab integer
function M.open_saved_tab(view, from_tab)
  local focus = vim.api.nvim_get_current_tabpage() == from_tab
  local origin = vim.api.nvim_get_current_win()
  vim.cmd("tabnew")
  local placeholder = vim.api.nvim_get_current_buf()
  attach_saved(view, vim.api.nvim_get_current_win())
  if #vim.fn.win_findbuf(placeholder) == 0 and vim.api.nvim_buf_is_valid(placeholder)
    and vim.api.nvim_buf_get_name(placeholder) == "" and not vim.bo[placeholder].modified then
    vim.api.nvim_buf_delete(placeholder, { force = true })
  end
  if not focus and vim.api.nvim_win_is_valid(origin) then vim.api.nvim_set_current_win(origin) end
end

---Find the displayed saved transcript for a session.
---@param session_id string
---@return ForgeSavedTranscriptView?
local function find_saved(session_id)
  for _, tab in ipairs(vim.api.nvim_list_tabpages()) do
    local view = saved_transcript.in_tab(tab)
    if view and view.session.id == session_id and saved_transcript.is_displayed(view) then return view end
  end
end

---@param view ForgeSavedTranscriptView
---@param result table
---@param on_open? fun(state: ForgeHarnessPresentationState)
---@param on_execution_settled? fun(ready: boolean, failure?: string)
local function activate_live(view, result, on_open, on_execution_settled)
  local destination = assert(view.destination)
  local window = destination.window
  local focus = vim.api.nvim_get_current_tabpage() == destination.tab
  local retained = session.harness_by_id[result.session.id]
  local retained_elsewhere = retained and retained.transcript_win and vim.api.nvim_win_is_valid(retained.transcript_win)
  local state = retained and not retained_elsewhere and retained or session.new_harness_state()
  local key = retained_elsewhere and view.transcript.document or result.session.id
  local transcript = state.transcript_buf and vim.api.nvim_buf_is_valid(state.transcript_buf)
    and state.transcript_buf or layout.create_transcript_buffer(key)
  local composer, composer_window = layout.open_composer(window, key)
  saved_transcript.release(view, true)
  vim.api.nvim_win_set_buf(window, transcript)
  if vim.api.nvim_buf_is_valid(destination.buffer) then
    vim.api.nvim_buf_delete(destination.buffer, { force = true })
  end
  layout.configure_transcript_window(window)
  layout.attach_auto_height(composer, composer_window)
  layout.attach_scroll_boundary(transcript, window)
  state.transcript_buf, state.transcript_win, state.timeline_tab = transcript, window, destination.tab
  state.composer_buf, state.composer_win = composer, composer_window
  M.activate(result, {
    state = state, source_state = state, open_mode = "current", focus = focus, on_open = on_open,
    on_execution_settled = on_execution_settled,
  })
  if retained_elsewhere and retained.transcript_win == window then
    layout.detach(transcript, composer)
    if vim.api.nvim_buf_is_valid(transcript) then vim.api.nvim_buf_delete(transcript, { force = true }) end
    if vim.api.nvim_buf_is_valid(composer) then vim.api.nvim_buf_delete(composer, { force = true }) end
  end
end

---@param view ForgeSavedTranscriptView
---@param options? ForgeHarnessSessionResume
function M.retry_saved(view, options)
  if not saved_transcript.is_displayed(view) then return end
  local function failed(failure)
    if options and options.on_failed then options.on_failed(failure)
    else notifications.error(failure, "Saved transcript") end
  end
  session_open.open({
    destination = assert(view.destination),
    expected_id = view.session.id,
    live = function(result)
      activate_live(view, result, options and options.on_open, view.on_execution_settled)
    end,
    saved = function(result, current, settle)
      saved_transcript.replace(view, result, current, function(failure)
        settle()
        if failure then failed(failure) return end
        if options and options.on_saved then options.on_saved(view) end
      end)
    end,
    failed = failed,
  }, false)
end


---@param id string
---@param options {name?: string, aside?: boolean, exchange_id?: string, turn_id?: string, attachment: ForgeHarnessAttachmentRequest}
---@param callback fun(result?: table, failure?: string)
local function dispatch(id, options, callback)
  local params = vim.tbl_extend("force", options, { session_id = id })
  local started = perf.now()
  rpc.session.fork(id, params, function(result, failure)
    if failure then
      perf.event("harness", "harness.fork.failed", {
        ms = perf.elapsed_ms(started), source_session_id = id, error = tostring(failure),
      })
    else
      local performance = result and result.fork_performance or {}
      perf.event("harness", "harness.fork.complete", {
        ms = perf.elapsed_ms(started), broker_ms = performance.total_ms,
        source_session_id = id, child_session_id = result and result.session and result.session.id,
      })
      for _, timing in ipairs(performance.timing or {}) do
        perf.event("harness", "harness.fork.phase", {
          phase = timing.phase, ms = timing.duration_ms, source_session_id = id,
        })
      end
    end
    callback(result, failure)
  end)
end

---@class ForgeSessionForkOpening
---@field name? string
---@field aside? boolean
---@field exchange_id? string
---@field turn_id? string
---@field workspace? string
---@field source_state? ForgeHarnessPresentationState
---@field source_window? integer Transcript window to return to through the jump list.
---@field current fun(): boolean
---@field refused? fun()
---@field opened? fun(state: ForgeHarnessPresentationState, result: table)

---Reserve and attach a child from any live or saved source.
---@param id string
---@param options ForgeSessionForkOpening
function M.fork(id, options)
  local generation = client.host_get_generation()
  local window = options.source_window
  if window and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_tabpage(window) == vim.api.nvim_get_current_tabpage() then
    vim.api.nvim_win_call(window, function() vim.cmd("normal! m'") end)
  end
  local pending = M.begin_new(options.name, "tab", false, "fork")
  local startup = require("forge.harness_startup_log").begin({ workspace = options.workspace, operation = "fork" })
  pending.state.startup_trace = startup
  startup.mark("layout.ready")
  local requested = session_open.attachment(pending.state.transcript_win)
  startup.mark("session.fork.dispatch")
  dispatch(id, { name = options.name ~= "" and options.name or nil, aside = options.aside,
    exchange_id = options.exchange_id, turn_id = options.turn_id, attachment = requested }, function(result, failure)
    startup.mark("session.fork.received", { error = failure, session_id = result and result.session and result.session.id })
    local current_host = generation == client.host_get_generation()
    if not current_host or not options.current() then failure = failure or "The source session changed before the fork completed"
    elseif not failure and (not result or not session_open.bind_attachment(result, requested)) then
      failure = "Harness returned a document for a different fork"
    end
    if failure then
      if current_host then session_open.release_attachment(result, requested) end
      startup.finish("failed", { error = failure })
      if options.refused then options.refused() end
      M.fail_pending(pending, failure, "Harness fork")
      return
    end
    local state = M.open_fork(result, pending, options.source_state)
    if not state then
      session_open.release_attachment(result, requested)
      startup.finish("closed_before_ready")
    else
      if vim.trim(options.name or "") == "" then
        state.pending_fork_rename = result.session.name
      end
      if options.opened then options.opened(state, result) end
    end
  end)
end


---@param left? string
---@param right? string
function M.same_workspace(left, right)
  if left == right then return true end
  local resolved = left and vim.uv.fs_realpath(left)
  return resolved ~= nil and right ~= nil and resolved == vim.uv.fs_realpath(right)
end

---@param state ForgeHarnessPresentationState
local function valid_view(state)
  -- A hidden transcript window belongs to a session switch still being prepared, not to a tab.
  if state and not state.timeline_tab and state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)
    and not vim.api.nvim_win_get_config(state.transcript_win).hide then
    state.timeline_tab = vim.api.nvim_win_get_tabpage(state.transcript_win)
  end
  return state
    and state.timeline_tab
    and vim.api.nvim_tabpage_is_valid(state.timeline_tab)
    and state.transcript_buf
    and vim.api.nvim_buf_is_valid(state.transcript_buf)
end

---@param state ForgeHarnessPresentationState
local function activate_state(state)
  session.select_harness(state)
  if state.session and state.timeline_tab == vim.api.nvim_get_current_tabpage() then
    session_visits.record(state.session)
  end
end

---@param window integer
---@param state ForgeHarnessPresentationState
local function restore_focus(window, state)
  if vim.api.nvim_win_is_valid(window) then vim.api.nvim_set_current_win(window) end
  if session.selected_harness() ~= state then session.select_harness(state) end
end

---@param state ForgeHarnessPresentationState
---@param insert? boolean Explicitly restore Insert mode in the focused composer.
local function focus_state(state, insert)
  if not valid_view(state) then return false end
  local target = state.composer_win
  local function enter()
    vim.api.nvim_set_current_tabpage(state.timeline_tab)
    if target and vim.api.nvim_win_is_valid(target) then vim.api.nvim_set_current_win(target) end
  end
  if insert and target and vim.api.nvim_win_is_valid(target) then
    -- Keep Insert mode through composer entry, or restart it if it already ended.
    layout.enter_composer_in_insert(enter)
    if vim.api.nvim_get_mode().mode:sub(1, 1) ~= "i" then vim.cmd("startinsert!") end
  else
    -- The composer's entry guard leaves Insert mode only when focus moves into it. A composer that
    -- already has focus keeps its mode: the host's reply can arrive seconds after the user has
    -- started typing there, and leaving Insert mode then turns the next keys into Normal-mode
    -- commands. A command that replaces the focused composer's session, as `/clear` does, leaves
    -- Insert mode when it is submitted instead.
    enter()
  end
  activate_state(state)
  return true
end

-- True while a view's buffers move into windows of a tab the user is not in. Placing a buffer in
-- any window runs its `BufEnter` autocommands, even when focus never reaches that window, and the
-- activation autocommand would then select a session the user is not looking at.
local background_placement = false

---Place buffers into another tab's windows without selecting the session they belong to.
---@param place fun()
local function place_in_background(place)
  background_placement = true
  local placed, failure = pcall(place)
  background_placement = false
  if not placed then error(failure, 0) end
end

---@param state ForgeHarnessPresentationState
local function attach_activation(state)
  for _, buf in ipairs({ state.transcript_buf, state.composer_buf }) do
    state_by_buffer[buf] = state
    vim.api.nvim_clear_autocmds({ group = group, buffer = buf })
    vim.api.nvim_create_autocmd({ "BufEnter", "WinEnter" }, {
      group = group,
      buffer = buf,
      callback = function() if not background_placement then activate_state(state) end end,
      desc = "Activate the Harness state owned by this timeline tab",
    })
  end
end

---@param timeline_key string
---@param open_mode? "current"|"tab"
---@param focus? boolean
---@return ForgeHarnessPresentationState
local function create_view(timeline_key, open_mode, focus)
  local state = session.new_harness_state()
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    layout.open(timeline_key, open_mode)
  layout.attach_auto_height(state.composer_buf, state.composer_win)
  layout.attach_scroll_boundary(state.transcript_buf, state.transcript_win)
  attach_activation(state)
  if focus ~= false then activate_state(state) end
  return state
end

---@param state ForgeHarnessPresentationState
---@param session_id string
local function register(state, session_id)
  local previous_session_id = state.session and state.session.id
  if previous_session_id and session.harness_by_id[previous_session_id] == state then
    session.harness_by_id[previous_session_id] = nil
  end
  session.register_harness(session_id, state)
  layout.rename_session_buffers(state.transcript_buf, state.composer_buf, session_id)
end

---Close a presentation's window-bound resources while retaining its buffers, reporting a failure.
---@param owner HarnessPresentation
---@param session_stopped? boolean
---@return boolean
local function close_presentation(owner, session_stopped)
  local ok, closed = pcall(owner.close, { preserve_buffer = true, session_stopped = session_stopped })
  if not ok or not closed then
    notifications.error("Cannot transfer Harness panes: " .. (ok and "presentation cleanup did not complete" or tostring(closed)), "ForgeHarness")
    return false
  end
  return true
end

---Release window-bound presentation resources while retaining the session's buffers.
---@param state ForgeHarnessPresentationState
---@param session_stopped? boolean
---@return boolean
local function release_presentation(state, session_stopped)
  local owner = state.presentation
  if not owner then return true end
  if not close_presentation(owner, session_stopped) then return false end
  if state.presentation == owner then state.presentation = nil end
  return true
end

---Stop a view's event subscription and document synchronization, whose session no longer exists.
---Without this, the presentation retries its document reads against the missing session forever.
---@param state ForgeHarnessPresentationState
local function detach_session(state)
  if state.unsubscribe then state.unsubscribe() state.unsubscribe = nil end
  release_presentation(state)
end

---Keep an existing live session's drafts while removing its panes from the tab.
---@param state ForgeHarnessPresentationState
---@param view ForgeSavedTranscriptView
---@return boolean installed
---@return string? failure
function M.install_saved(state, view)
  local transcript, composer = state.transcript_buf, state.composer_buf
  local window, composer_window = state.transcript_win, state.composer_win
  if not (transcript and composer and window and composer_window and valid_view(state)
    and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_is_valid(composer_window)
    and vim.api.nvim_win_get_buf(window) == transcript and vim.api.nvim_win_get_buf(composer_window) == composer) then
    return false, "Harness panes changed while reading saved history"
  end
  if not release_presentation(state) then return false end
  require("forge.views.harness.workspace").release(state)
  if state.unsubscribe then state.unsubscribe() state.unsubscribe = nil end
  if state.provider_usage_panel then state.provider_usage_panel.close() end
  require("forge.views.harness.recap").clear(state)
  layout.detach(transcript, composer)
  for _, buffer in ipairs({ transcript, composer }) do
    state_by_buffer[buffer] = nil
    vim.api.nvim_clear_autocmds({ group = group, buffer = buffer })
  end
  state.transcript_win, state.composer_win, state.timeline_tab = nil, nil, nil
  vim.api.nvim_set_option_value("winbar", "", { win = window, scope = "local" })
  attach_saved(view, window)
  vim.api.nvim_win_close(composer_window, true)
  if not state.session then
    for _, buffer in ipairs({ transcript, composer }) do
      vim.api.nvim_buf_delete(buffer, { force = true })
    end
    state.transcript_buf, state.composer_buf = nil, nil
  end
  return true
end

---Close a view whose session no longer exists, or never came to exist, together with its tab,
---its buffers and their mappings and autocommands, and forget the view.
---@param state ForgeHarnessPresentationState
---@param original_buffer? integer Empty editor buffer displaced by the pending view.
local function discard_view(state, original_buffer)
  detach_session(state)
  require("forge.views.harness.workspace").release(state)
  local tab = valid_view(state) and state.timeline_tab
  if tab and original_buffer then
    if vim.api.nvim_buf_is_valid(original_buffer) then
      vim.api.nvim_win_set_buf(state.transcript_win, original_buffer)
    end
  elseif tab and #vim.api.nvim_list_tabpages() > 1 then
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(tab))
  end
  if state.transcript_buf and state.composer_buf then layout.detach(state.transcript_buf, state.composer_buf) end
  for _, buffer in ipairs({ state.transcript_buf, state.composer_buf }) do
    if buffer then
      state_by_buffer[buffer] = nil
      if vim.api.nvim_buf_is_valid(buffer) then vim.api.nvim_buf_delete(buffer, { force = true }) end
    end
  end
  state.session, state.input = nil, nil
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    nil, nil, nil, nil, nil
  if session.harness == state then session.select_harness(session.new_harness_state()) end
end

---Close every view of a deleted session and forget its identity, whether the view is displayed
---in another tab or retained without one.
---@param session_id string
function M.session_deleted(session_id)
  session.deactivate_session(session_id)
  local deleted_state_set = {}
  if session.harness_by_id[session_id] then deleted_state_set[session.harness_by_id[session_id]] = true end
  for _, state in pairs(state_by_buffer) do
    if state.session and state.session.id == session_id then deleted_state_set[state] = true end
  end
  session.harness_by_id[session_id] = nil
  for state in pairs(deleted_state_set) do discard_view(state) end
  session_visits.forget(session_id)
  require("forge.views.harness.tabline").refresh()
end

---Forget deleted session identities while retaining unsent composer text.
function M.history_clear()
  session.deactivate_session()
  for _, state in pairs(session.harness_by_id) do
    detach_session(state)
    state.session, state.input = nil, nil
    state.timeline, state.queue = {}, {}
    require("forge.views.harness.prompt_history").clear(state)
    state.host_error = "History cleared. Open ForgeHarness to start a new session."
    local buffer = state.transcript_buf
    if buffer and vim.api.nvim_buf_is_valid(buffer) then
      vim.bo[buffer].modifiable = true
      vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { state.host_error })
      vim.bo[buffer].modifiable = false
    end
  end
  session.harness_by_id = {}
  session_visits.forget()
  require("forge.views.harness.tabline").refresh()
  session.select_harness(session.new_harness_state())
end

---@class ForgeHarnessSessionActivation
---@field startup? ForgeHarnessStartupTrace
---@field state? ForgeHarnessPresentationState
---@field open_mode? "current"|"tab"
---@field interaction_mode? "reconcile"
---@field focus? boolean Preserve the selected session when completing a background request.
---@field source_state? ForgeHarnessPresentationState The view that issued the request, captured when it
---  was issued; defaults to `state`, then to the selected view at completion.
---@field insert? boolean Explicitly restore Insert mode in the focused composer.
---@field on_settled? fun() Runs once the chosen session is on screen or the activation has ended
---  without it, so the picker that chose it stays over the source until the target replaces it.
---@field on_open? fun(state: ForgeHarnessPresentationState) Receives the destination after its panes are bound.
---@field on_execution_settled? fun(ready: boolean, failure?: string)

---Abandon a session switch still being prepared: its hidden window closes and the target keeps its
---buffers without a view, as a session that was switched away from does.
---@param switch table
---@param session_stopped? boolean
local function abandon_switch(switch, session_stopped)
  if switch.source.pending_switch == switch then switch.source.pending_switch = nil end
  if switch.on_settled then switch.on_settled() switch.on_settled = nil end
  local target = switch.target
  if target.transcript_win == switch.window then
    release_presentation(target, session_stopped)
    require("forge.views.harness.workspace").release(target)
    target.transcript_win, target.composer_win, target.timeline_tab = nil, nil, nil
  end
  if vim.api.nvim_win_is_valid(switch.window) then vim.api.nvim_win_close(switch.window, true) end
end

---Put a prepared session switch on screen. Everything happens in this one callback, so the next
---redraw shows the target rendered and positioned, and no frame shows the panes in between.
---@param switch table
local function complete_switch(switch)
  local source, target, window = switch.source, switch.target, switch.window
  if source.pending_switch ~= switch then return end
  source.pending_switch = nil
  local transcript_win, composer_win, tab = source.transcript_win, source.composer_win, source.timeline_tab
  if not (valid_view(source) and composer_win and vim.api.nvim_win_is_valid(composer_win)
    and vim.api.nvim_win_is_valid(window) and target.transcript_win == window) then
    abandon_switch(switch)
    return
  end
  -- The switch usually completes inside a host reply, which `forge.client` delivers with the
  -- replying session's view active; only the recorded selection says where the user is.
  local selected = session.selected_harness() == source and vim.api.nvim_get_current_tabpage() == tab
  if not release_presentation(source) then abandon_switch(switch) return end
  local workspace = require("forge.views.harness.workspace")
  workspace.release(source)
  workspace.release(target)
  local function place()
    vim.api.nvim_win_set_buf(composer_win, target.composer_buf)
    layout.place_transcript(window, transcript_win)
  end
  if not selected then
    place_in_background(place)
  elseif switch.insert then
    layout.enter_composer_in_insert(place)
  else
    place()
  end
  -- The picker that chose the session closes in this same callback, before focus settles.
  if switch.on_settled then switch.on_settled() switch.on_settled = nil end
  source.transcript_win, source.composer_win, source.timeline_tab = nil, nil, nil
  target.transcript_win, target.composer_win, target.timeline_tab = window, composer_win, tab
  layout.attach_auto_height(target.composer_buf, composer_win)
  -- A composer buffer created for the hidden build has never had a window, so the input gutter
  -- that draws its prompt marker does not know it yet; the buffer swap released the source's.
  require("forge.shared.input_gutter").apply(composer_win)
  if target.presentation then target.presentation.bind_composer(composer_win) end
  workspace.attach(target)
  winbar.refresh(target)
  if selected then
    focus_state(target, switch.insert)
    session_sync.present_held_prompts(target)
  end
  if switch.previous_tab and switch.previous_tab ~= tab and vim.api.nvim_tabpage_is_valid(switch.previous_tab) then
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(switch.previous_tab))
  end
  require("forge.views.harness.tabline").refresh()
end

---Switch the panes of `source` to another session, as `/sessions` does in the current tab.
---Swapping buffers into the visible panes drew every intermediate state: the session being left
---without its decorations, then the target's raw Markdown from its first row, then from its last,
---before its rendered view. The target is instead opened in a hidden window over the transcript
---while the panes keep showing the source, and replaces them once its transcript has rendered.
---@param result table
---@param source ForgeHarnessPresentationState
---@param existing? ForgeHarnessPresentationState The target's retained or displayed view, if any.
---@param options ForgeHarnessSessionActivation
local function switch_in_place(result, source, existing, options)
  local session_id = result.session.id
  if source.pending_switch then abandon_switch(source.pending_switch) end
  local target = existing or session.new_harness_state()
  local switch = { source = source, target = target, insert = options.insert, on_settled = options.on_settled }
  if valid_view(target) then
    -- The target is displayed in another tab, which closes once its panes move into this one.
    if not release_presentation(target) then
      if switch.on_settled then switch.on_settled() end
      return
    end
    require("forge.views.harness.workspace").release(target)
    switch.previous_tab = target.timeline_tab
  end
  if not (target.transcript_buf and vim.api.nvim_buf_is_valid(target.transcript_buf)
    and target.composer_buf and vim.api.nvim_buf_is_valid(target.composer_buf)) then
    target.transcript_buf = layout.create_transcript_buffer(session_id)
    target.composer_buf = layout.create_composer_buffer(session_id)
  end
  -- The source's status split hides the separator above it; the target restores its own when its
  -- status split opens, so it starts from the separator the transcript had before.
  local separator = source.presentation and source.presentation.status_view
    and source.presentation.status_view.separator
  switch.window = layout.open_hidden_transcript(target.transcript_buf, source.transcript_win,
    separator and { fillchars = separator.fillchars, winhighlight = separator.winhighlight } or nil)
  -- The target has no tab until it is shown, so the tab keeps the source's label meanwhile.
  target.transcript_win, target.composer_win, target.timeline_tab = switch.window, nil, nil
  layout.attach_scroll_boundary(target.transcript_buf, switch.window)
  source.pending_switch = switch
  attach_activation(target)
  register(target, session_id)
  if options.startup then target.startup_trace = options.startup end
  attach_live_view(target, result, { present_questions = false, on_execution_settled = options.on_execution_settled })
  if not target.presentation then complete_switch(switch) return end
  -- A target whose transcript fails to open is still shown, with the failure its presentation
  -- reports, because the user chose it; a superseded or deleted target is abandoned instead.
  target.presentation.when_rendered(function() complete_switch(switch) end)
end

---@class ForgeHarnessPresentationRebuild
---@field presentation? HarnessPresentation The presentation the rebuild waits for.
---@field retired HarnessPresentation The previous host's presentation, still on screen.
---@field transcript_buf integer The retired presentation's transcript buffer.
---@field transcript_win integer The visible transcript window, which the rebuilt one replaces.
---@field window integer The hidden window the rebuilt transcript renders in.

---Whether `state` still draws a presentation that an earlier host session owner opened for the
---session `result` activates. A view the host stopped serving keeps such a presentation on
---screen, with its decorations, until its session comes back on a new host. A session whose
---owner failed comes back in the same host under a replacement owner, which `result` reports as
---a new runtime epoch and which holds none of the failed owner's documents.
---@param state ForgeHarnessPresentationState
---@param result table The host's snapshot of the session being activated.
---@return boolean
local function stale_presentation(state, result)
  local owner = state.presentation
  if owner == nil or owner.closed or owner.ready ~= true or owner.session_id ~= result.session.id then return false end
  return owner.host_generation ~= client.host_get_generation()
    or (owner.runtime_epoch ~= nil and result.runtime_epoch ~= nil and owner.runtime_epoch ~= result.runtime_epoch)
end

---Give a view whose presentation belongs to an earlier host a fresh transcript buffer in a
---hidden window over its transcript, where the new host's presentation renders. Closing the old
---presentation in place cleared every decoration and gutter marker a host round trip before the
---new one drew, and replacing it on the same buffer would let two replicas share one buffer, so
---the old one stays on screen untouched until `complete_rebuild` swaps the panes.
---@param state ForgeHarnessPresentationState
---@return ForgeHarnessPresentationRebuild
local function begin_rebuild(state)
  if state.pending_switch then abandon_switch(state.pending_switch) end
  local retired = assert(state.presentation)
  local rebuild = { retired = retired, transcript_buf = state.transcript_buf, transcript_win = state.transcript_win }
  -- The rebuilt buffer takes the session's buffer name when the activation registers it, so the
  -- retired one gives that name up first. The rebuilt buffer starts under a key no other buffer
  -- name contains, because a buffer lookup by name also matches a name that merely contains it.
  layout.rename_buffer(rebuild.transcript_buf, vim.api.nvim_buf_get_name(rebuild.transcript_buf) .. "?retired")
  local transcript_buf = layout.create_transcript_buffer("rebuild-pending-" .. tostring(vim.uv.hrtime()))
  local separator = retired.status_view and retired.status_view.separator
  rebuild.window = layout.open_hidden_transcript(transcript_buf, rebuild.transcript_win,
    separator and { fillchars = separator.fillchars, winhighlight = separator.winhighlight } or nil)
  layout.attach_scroll_boundary(transcript_buf, rebuild.window)
  -- The retired presentation no longer belongs to the view: renders build the rebuilt one, which
  -- binds the composer only once the retired status split has closed.
  state.presentation, state.pending_rebuild = nil, rebuild
  state.transcript_buf, state.transcript_win = transcript_buf, rebuild.window
  return rebuild
end

---Abandon a rebuild whose view closed meanwhile: the session keeps the rebuilt buffers without a view.
---@param state ForgeHarnessPresentationState
---@param rebuild ForgeHarnessPresentationRebuild
---@param session_stopped? boolean
local function abandon_rebuild(state, rebuild, session_stopped)
  if state.pending_rebuild == rebuild then state.pending_rebuild = nil end
  close_presentation(rebuild.retired, session_stopped)
  if state.transcript_win == rebuild.window then
    release_presentation(state, session_stopped)
    state.transcript_win, state.composer_win, state.timeline_tab = nil, nil, nil
  end
  require("forge.views.harness.workspace").release(state)
  if vim.api.nvim_win_is_valid(rebuild.window) then vim.api.nvim_win_close(rebuild.window, true) end
  state_by_buffer[rebuild.transcript_buf] = nil
  layout.detach_transcript(rebuild.transcript_buf)
  if vim.api.nvim_buf_is_valid(rebuild.transcript_buf) then vim.api.nvim_buf_delete(rebuild.transcript_buf, { force = true }) end
end

local finish_rebuild

---Put a rebuilt transcript on screen in place of the retired one. Everything happens in this one
---callback, so the next redraw shows the rebuilt view and no frame shows the panes in between.
---@param state ForgeHarnessPresentationState
---@param rebuild ForgeHarnessPresentationRebuild
local function complete_rebuild(state, rebuild)
  if state.pending_rebuild ~= rebuild then return end
  local current = state.presentation
  if current and current ~= rebuild.presentation and not current.closed then
    -- A later render replaced the presentation the rebuild waited for; the replacement is awaited.
    rebuild.presentation = current
    current.when_rendered(function(rendered) finish_rebuild(state, rebuild, rendered) end)
    return
  end
  local composer_win = state.composer_win
  if not (composer_win and vim.api.nvim_win_is_valid(composer_win) and vim.api.nvim_win_is_valid(rebuild.window)
    and vim.api.nvim_win_is_valid(rebuild.transcript_win) and state.transcript_win == rebuild.window) then
    abandon_rebuild(state, rebuild)
    return
  end
  state.pending_rebuild = nil
  local workspace = require("forge.views.harness.workspace")
  workspace.release(state)
  -- The retired status split closes before the rebuilt one binds the composer it sits above.
  close_presentation(rebuild.retired)
  local focused = vim.api.nvim_get_current_win() == rebuild.transcript_win
  local function place()
    layout.place_transcript(rebuild.window, rebuild.transcript_win)
    if focused then vim.api.nvim_set_current_win(rebuild.window) end
  end
  if session.selected_harness() == state then place() else place_in_background(place) end
  state_by_buffer[rebuild.transcript_buf] = nil
  layout.detach_transcript(rebuild.transcript_buf)
  if vim.api.nvim_buf_is_valid(rebuild.transcript_buf) then vim.api.nvim_buf_delete(rebuild.transcript_buf, { force = true }) end
  if state.presentation then state.presentation.bind_composer(composer_win) end
  workspace.attach(state)
  winbar.refresh(state)
  require("forge.views.harness.tabline").refresh()
end

---Complete `rebuild` once its presentation has rendered, or once it can no longer render. A
---presentation that closed may be replaced by the render that closed it, so that case waits for
---the render to return before looking.
---@param state ForgeHarnessPresentationState
---@param rebuild ForgeHarnessPresentationRebuild
---@param rendered boolean
finish_rebuild = function(state, rebuild, rendered)
  if rendered then complete_rebuild(state, rebuild) return end
  vim.schedule(function() complete_rebuild(state, rebuild) end)
end

---Detach the stopped owner's local view and keep its composer for the next resume.
---@param session_id string
---@param runtime_epoch? string
---@param dismiss_picker fun(state: ForgeHarnessPresentationState)
function M.session_stopped(session_id, runtime_epoch, dismiss_picker)
  local state = session.harness_by_id[session_id]
  if not state or (runtime_epoch and state.runtime_epoch and state.runtime_epoch ~= runtime_epoch) then return end
  session.deactivate_session(session_id)
  state.host_error = "Session stopped"
  state.state_sync_pending, state.state_sync_retry, state.state_sync_callback = nil, nil, nil
  if state.unsubscribe then state.unsubscribe() state.unsubscribe = nil end
  dismiss_picker(state)
  if state.pending_switch then abandon_switch(state.pending_switch) end
  local tab, composer_win = valid_view(state) and state.timeline_tab, state.composer_win
  local rebuild = state.pending_rebuild
  local transcript_win = rebuild and rebuild.transcript_win or state.transcript_win
  if rebuild then abandon_rebuild(state, rebuild, true) end
  for _, source in pairs(session.harness_by_id) do
    local switch = source.pending_switch
    if switch and switch.target == state then
      tab = switch.previous_tab
      abandon_switch(switch, true)
      break
    end
  end
  if not release_presentation(state, true) then return end
  require("forge.views.harness.workspace").release(state)
  require("forge.views.harness.recap").clear(state)
  state.transcript_win, state.composer_win, state.timeline_tab = nil, nil, nil
  if tab and vim.api.nvim_tabpage_is_valid(tab) then
    if #vim.api.nvim_list_tabpages() > 1 then
      vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(tab))
    else
      if transcript_win and vim.api.nvim_win_is_valid(transcript_win) then
        if composer_win and vim.api.nvim_win_is_valid(composer_win) then vim.api.nvim_win_close(composer_win, true) end
        vim.api.nvim_win_set_buf(transcript_win, vim.api.nvim_create_buf(true, false))
        vim.api.nvim_set_option_value("winbar", "", { win = transcript_win, scope = "local" })
      elseif composer_win and vim.api.nvim_win_is_valid(composer_win) then
        vim.api.nvim_win_set_buf(composer_win, vim.api.nvim_create_buf(true, false))
      end
    end
  end
  require("forge.views.harness.tabline").refresh()
end

---@param result table
---@param options? ForgeHarnessSessionActivation
function M.activate(result, options)
  options = options or {}
  local next_session = result and result.session
  if not (next_session and next_session.id) then
    notifications.error("Harness session activation returned no session", "ForgeHarness")
    return
  end
  local existing = session.harness_by_id[next_session.id]
  local requesting_state = options.source_state or session.harness
  if options.open_mode == "current" and not options.state and existing ~= requesting_state
    and valid_view(requesting_state) and requesting_state.composer_win
    and vim.api.nvim_win_is_valid(requesting_state.composer_win)
    and not (requesting_state.session and requesting_state.session.id == next_session.id) then
    switch_in_place(result, requesting_state, existing, options)
    return
  end
  if options.on_settled then options.on_settled() end
  -- A reply can arrive after the user selected another tab. The view that issued the request is
  -- the source whose panes and tab the activation may reuse or close; the selected view is only
  -- restored when this activation does not take focus.
  local selected_state = session.harness
  local source_state = options.source_state or options.state or selected_state
  local background_window = options.open_mode == "tab" and options.focus == false and vim.api.nvim_get_current_win()
  local background_selection = background_window and session.selected_harness()
  -- Opening a session in the current tab targets the current view's windows. A retained session
  -- would otherwise reopen through `layout.open` in a new last tab while the source tab closes. A
  -- session already displayed in another tab moves into the current tab, its former tab closes,
  -- and the session the current tab showed stays loaded without a view.
  local state = options.state
    or (options.open_mode == "current" and not (existing and valid_view(existing))
      and valid_view(source_state) and source_state or nil)
  local reusable_buffer = existing and existing.transcript_buf and existing.composer_buf
    and vim.api.nvim_buf_is_valid(existing.transcript_buf) and vim.api.nvim_buf_is_valid(existing.composer_buf)
  if existing and existing ~= state and (valid_view(existing)
    or (reusable_buffer and state and options.open_mode == "current" and valid_view(state))) then
    if state and options.open_mode == "current" and valid_view(state) then
      if not release_presentation(existing) or not release_presentation(state) then return end
      local previous_tab = existing.timeline_tab
      require("forge.views.harness.workspace").release(existing)
      require("forge.views.harness.workspace").release(state)
      local function swap_buffers()
        vim.api.nvim_win_set_buf(state.transcript_win, existing.transcript_buf)
        vim.api.nvim_win_set_buf(state.composer_win, existing.composer_buf)
      end
      if options.focus == false then
        place_in_background(swap_buffers)
      elseif options.insert then
        layout.enter_composer_in_insert(swap_buffers)
      else
        swap_buffers()
      end
      existing.transcript_win, existing.composer_win, existing.timeline_tab =
        state.transcript_win, state.composer_win, state.timeline_tab
      state.transcript_win, state.composer_win, state.timeline_tab = nil, nil, nil
      layout.attach_auto_height(existing.composer_buf, existing.composer_win)
      layout.attach_scroll_boundary(existing.transcript_buf, existing.transcript_win)
      if options.focus ~= false then vim.api.nvim_set_current_tabpage(existing.timeline_tab) end
      if previous_tab and previous_tab ~= existing.timeline_tab and vim.api.nvim_tabpage_is_valid(previous_tab) then
        vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(previous_tab))
      end
    end
    state = existing
  end
  if not state and existing and reusable_buffer then
    if not release_presentation(existing) then return end
    existing.transcript_buf, existing.transcript_win, existing.composer_buf, existing.composer_win, existing.timeline_tab =
      layout.open(next_session.id)
    layout.attach_auto_height(existing.composer_buf, existing.composer_win)
    layout.attach_scroll_boundary(existing.transcript_buf, existing.transcript_win)
    state = existing
  end
  if not state then
    state = options.open_mode == "current" and source_state or create_view(next_session.id, nil, options.focus)
  end
  -- A view returning to its own session on a new host, or under the owner that replaced a failed
  -- one, renders the new owner's presentation behind the one it still shows.
  local rebuild = valid_view(state) and state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)
    and not vim.api.nvim_win_get_config(state.transcript_win).hide
    and state.composer_win and vim.api.nvim_win_is_valid(state.composer_win)
    and stale_presentation(state, result) and begin_rebuild(state) or nil
  attach_activation(state)
  register(state, next_session.id)
  if options.focus ~= false then activate_state(state) end
  if options.startup then state.startup_trace = options.startup end
  attach_live_view(state, result, { present_questions = options.focus ~= false,
    on_execution_settled = options.on_execution_settled })
  if background_window and background_selection and vim.api.nvim_get_current_win() ~= background_window then
    restore_focus(background_window, background_selection)
  elseif options.focus ~= false then
    focus_state(state, options.insert)
  end
  if options.on_open then options.on_open(state) end
  if rebuild then
    rebuild.presentation = state.presentation
    if not state.presentation then complete_rebuild(state, rebuild)
    else state.presentation.when_rendered(function(rendered) finish_rebuild(state, rebuild, rendered) end) end
  end

  if options.open_mode == "current"
    and source_state ~= state
    and source_state.timeline_tab
    and vim.api.nvim_tabpage_is_valid(source_state.timeline_tab)
  then
    if not release_presentation(source_state) then return end
    require("forge.views.harness.workspace").release(source_state)
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(source_state.timeline_tab))
  end
end

---Bind a newly created session for editor input before the user opens its timeline.
---@param result table
---@return ForgeHarnessPresentationState
function M.retain(result)
  local id = result.session.id
  local state = session.new_harness_state()
  state.transcript_buf = layout.create_transcript_buffer(id)
  state.composer_buf = layout.create_composer_buffer(id)
  M.activate(result, { state = state, focus = false })
  -- A background editor prompt has no transcript window. Keep the attached input and
  -- publication boundary, and release the document until a timeline is requested.
  if state.startup_attachment then
    local prepared = state.startup_attachment
    state.startup_attachment = nil
    require("forge.views.harness.session_open").release_attachment(result, prepared.request)
  end
  return state
end

---An editable view reserved for a pending new or forked session.
---@class ForgeHarnessPendingSession
---@field state ForgeHarnessPresentationState
---@field source_state ForgeHarnessPresentationState The view that issued the request.
---@field child_name? string
---@field original_buffer? integer
---@field source_window integer
---@field operation? "fork"

---Open the tab of a fork the host created and return its view. The tab takes focus only while
---the view that issued the fork is still selected; a user who moved elsewhere meanwhile stays
---there, and the fork opens behind them.
---@param result table The host's `session.fork` result.
---@param pending ForgeHarnessPendingSession
---@param source_state? ForgeHarnessPresentationState The live view that issued the fork, if any.
---@return ForgeHarnessPresentationState?
function M.open_fork(result, pending, source_state)
  local child_session = result and result.session
  if not (child_session and child_session.id) then
    notifications.error("Harness fork returned no session", "Harness fork")
    return nil
  end
  local source_session_id = source_state and source_state.session and source_state.session.id
  if source_state and source_session_id and session.harness_by_id[source_session_id] ~= source_state then
    register(source_state, source_session_id)
  end
  if not valid_view(pending.state) then return nil end
  M.complete_pending(pending, result)
  require("forge.views.harness.tabline").refresh()
  return pending.state
end

---@param name? string
---@param open_mode? "current"|"tab"
---@param reuse_empty_tab? boolean
---@param operation? "fork"
---@return ForgeHarnessPendingSession
function M.begin_new(name, open_mode, reuse_empty_tab, operation)
  pending_sequence = pending_sequence + 1
  local source_state = session.harness
  local source_window = vim.api.nvim_get_current_win()
  local original_buffer
  if reuse_empty_tab and #vim.api.nvim_tabpage_list_wins(0) == 1 then
    local buffer = vim.api.nvim_get_current_buf()
    local window = vim.api.nvim_get_current_win()
    if vim.api.nvim_buf_get_name(buffer) == "" and vim.bo[buffer].buftype == ""
      and not vim.wo[window].winfixbuf and vim.api.nvim_buf_line_count(buffer) == 1
      and vim.api.nvim_get_current_line() == "" then
      original_buffer = buffer
      open_mode = "current"
    end
  end
  local state = create_view("new-pending-" .. pending_sequence, open_mode)
  -- The tab and its focused composer are drawn before the host creates the session, which can take
  -- seconds. Keys typed there meanwhile belong to that composer, so it takes the session's
  -- mappings now; a submit before the session exists keeps the draft and says why.
  assert(bind_pending_commands)(state)
  local pending = { state = state, source_state = source_state, source_window = source_window, child_name = name, original_buffer = original_buffer,
    operation = operation }
  vim.defer_fn(function()
    if valid_view(state) and not state.session and not state.start_failure then M.render_pending(pending) end
  end, 100)
  return pending
end

---@param pending ForgeHarnessPendingSession
function M.render_pending(pending)
  local state = pending.state
  local buf = state and state.transcript_buf
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return end
  local line = pending.operation == "fork" and "Forking the session..."
    or pending.child_name and pending.child_name ~= "" and ("Creating " .. pending.child_name .. "...")
    or "Creating a new session..."
  line = line:gsub("[\r\n]+", " ")
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, { "", "  " .. line })
  vim.bo[buf].modifiable = false
  vim.bo[buf].modified = false
end

---@param pending ForgeHarnessPendingSession
---@param result table
function M.complete_pending(pending, result)
  if not valid_view(pending.state) then return end
  M.activate(result, {
    state = pending.state,
    focus = vim.api.nvim_get_current_tabpage() == pending.state.timeline_tab,
  })
end

---Remove the view of a request the host refused, which created no session, and report the
---refusal in the view that issued it. Focus returns there only from the pending view itself; a
---user who moved to another tab meanwhile stays where they are.
---@param pending ForgeHarnessPendingSession
---@param message string
---@param title string
function M.fail_pending(pending, message, title)
  local state, source_state = pending.state, pending.source_state
  local displayed = valid_view(state) and vim.api.nvim_get_current_tabpage() == state.timeline_tab
  if valid_view(state) and state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf) then
    local draft = require("forge.shared.prompt.attachment").capture(state.composer_buf)
    if vim.trim(draft.text) ~= "" or #draft.attachments > 0 then
      state.start_failure = message
      winbar.render(state)
      notifications.error(message, title)
      return
    end
  end
  if displayed and not pending.original_buffer and source_state and source_state ~= state then
    if valid_view(source_state) and vim.api.nvim_win_is_valid(pending.source_window)
      and vim.api.nvim_win_get_tabpage(pending.source_window) == source_state.timeline_tab then focus_state(source_state)
    elseif vim.api.nvim_win_is_valid(pending.source_window) then vim.api.nvim_set_current_win(pending.source_window) end
  end
  discard_view(state, pending.original_buffer)
  require("forge.views.harness.tabline").refresh()
  notifications.error(message, title)
end

---@class ForgeHarnessSessionResume : ForgeHarnessSessionActivation
---@field on_failed? fun(failure: string) Report an opening failure to the initiating view.
---@field on_saved? fun(view: ForgeSavedTranscriptView) Receive the read-only destination after attachment.
---@field on_abandoned? fun() Release the initiating view when the opening is superseded.

---Check whether the editor already displays this session.
---@param session_id string
---@return boolean
function M.is_open(session_id)
  local state = session.harness_by_id[session_id]
  return valid_view(state) and true or find_saved(session_id) ~= nil
end

---@param session_id string
---@param options? ForgeHarnessSessionResume
function M.resume(session_id, options)
  local startup = require("forge.harness_startup_log").begin({ operation = "resume", session_id = session_id })
  local existing = session.harness_by_id[session_id]
  -- An unavailable session's owner failed for good, so choosing it asks the host to reopen the
  -- session from storage instead of focusing the view that can no longer run anything.
  local reopen = existing and (existing.startup_failure ~= nil
    or require("forge.views.harness.activity").unavailable_reason(existing) ~= nil)
  local settled = options and options.on_settled
  if settled then
    local notify_settled, fired = settled, false
    settled = function() if not fired then fired = true notify_settled() end end
    options = vim.tbl_extend("force", {}, options, { on_settled = settled })
  end
  if existing and valid_view(existing) then
    if settled then settled() end
    focus_state(existing, options and options.insert)
    if not reopen then
      startup.finish("resident.focused")
      session_open.when_settled(existing, options and options.on_execution_settled)
      if options and options.on_open then options.on_open(existing) end
      return
    end
    options = vim.tbl_extend("force", {}, options or {}, { open_mode = "current" })
  else
    local saved_view = find_saved(session_id)
    if saved_view then
      startup.finish("saved.retry")
      if settled then settled() end
      vim.api.nvim_set_current_win(assert(saved_view.destination).window)
      saved_view.on_execution_settled = options and options.on_execution_settled
      M.retry_saved(saved_view, options)
      return
    end
  end
  local source_state = session.harness
  local source_window = vim.api.nvim_get_current_win()
  local source_tab = vim.api.nvim_get_current_tabpage()
  local function failed(failure)
    startup.finish("failed")
    if settled then settled() end
    if options and options.on_failed then options.on_failed(failure)
    else notifications.error(failure, "Harness session") end
  end
  local function live(result)
    -- The activation targets the tab where the user chose the session, and takes focus only
    -- when that tab is still the selected one.
    local activation = vim.tbl_extend("force", {}, options or {}, { source_state = source_state, startup = startup })
    -- Reopening the session the tab already shows keeps its view; another session is prepared
    -- out of sight and replaces the tab's panes once rendered.
    if activation.open_mode == "current" and valid_view(source_state) and existing == source_state then
      activation.state = source_state
    end
    if session.selected_harness() ~= source_state
      or activation.open_mode == "tab" and vim.api.nvim_get_current_tabpage() ~= source_tab
      or activation.on_open and vim.api.nvim_get_current_win() ~= source_window then
      activation.focus = false
    end
    M.activate(result, activation)
  end
  local destination_window = source_state.timeline_tab == source_tab and source_state.composer_win or source_window
  if not (destination_window and vim.api.nvim_win_is_valid(destination_window)) then destination_window = source_window end
  local source_id = source_state.session and source_state.session.id
  local source_buffer = source_state.transcript_buf
  session_open.open({
    destination = { tab = source_tab, window = destination_window, buffer = vim.api.nvim_win_get_buf(destination_window) },
    render_window = valid_view(source_state) and source_state.transcript_win or nil,
    expected_id = session_id,
    startup = startup,
    owns_destination = function()
      return (source_state.session and source_state.session.id) == source_id
        and source_state.transcript_buf == source_buffer
    end,
    live = live,
    failed = failed,
    abandoned = function()
      startup.finish("abandoned")
      if options and options.on_abandoned then options.on_abandoned() end
    end,
    saved = (not options or not options.on_open or options.on_saved) and function(result, current, settle)
      startup.finish("saved")
      saved_transcript.prepare(result, current, function(view, failure)
        settle()
        if not view then failed(assert(failure)) return end
        view.on_execution_settled = options and options.on_execution_settled
        if settled then settled() end
        if options and options.open_mode == "current" and source_state.timeline_tab == source_tab then
          local installed, install_failure = M.install_saved(source_state, view)
          if not installed then
            saved_transcript.release(view)
            failed(install_failure or "Could not replace Harness with the saved transcript")
            return
          end
        else
          M.open_saved_tab(view, source_tab)
        end
        if options and options.on_saved then options.on_saved(view) end
      end)
    end or nil,
  }, false)
end

---@param session_id string
function M.open_parent(session_id)
  local source = vim.api.nvim_get_current_win()
  local buffer = vim.api.nvim_win_get_buf(source)
  local function at_source()
    return vim.api.nvim_win_is_valid(source) and vim.api.nvim_win_get_buf(source) == buffer
  end
  M.resume(session_id, {
    open_mode = "tab",
    on_open = function(state)
      local window = state.transcript_win
      if not window or not at_source() or vim.api.nvim_get_current_tabpage() ~= state.timeline_tab then return end
      local jump = require("forge.infra.jump")
      jump.link(window, jump.push(source))
      vim.api.nvim_set_current_win(window)
    end,
    on_failed = function(failure)
      local parent = session.harness_by_id[session_id]
      if parent and parent.timeline_tab == vim.api.nvim_get_current_tabpage() and at_source() then
        vim.api.nvim_set_current_win(source)
      end
      notifications.error(failure, "Harness session")
    end,
  })
end

---@return table<string, ForgeHarnessPresentationState>, table<integer, ForgeHarnessPresentationState>
function M._registry_for_test()
  return session.harness_by_id, state_by_buffer
end

return M
