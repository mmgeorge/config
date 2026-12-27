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

---@type table<integer, ForgeHarnessViewState>
local state_by_buffer = {}

local session_sync = require("forge.views.harness.session_sync")
local winbar = require("forge.views.harness.winbar")

local bind_live_commands
local bind_pending_commands
local stage_presentation, abandon_presentation

---Compose window bindings at the Harness entry point.
---@param live fun(state: ForgeHarnessViewState)
---@param pending fun(state: ForgeHarnessViewState)
function M.setup_bindings(live, pending)
  bind_live_commands = live
  bind_pending_commands = pending
end

local function attach_live_view(state, result, options)
  session_sync.activate_snapshot(result, options, state, assert(bind_live_commands))
end

---@type ForgeSavedTranscriptActions
local saved_actions = {
  retry = function(view) M.retry_saved(view) end,
  open_parent = function(id) M.open_parent(id) end,
  fork = function(view, boundary)
    M.fork(view.session.id, {
      source_window = view.destination.window,
      exchange_id = boundary and boundary.id, turn_id = boundary and boundary.turn_id,
      current = function() return saved_transcript.is_displayed(view) end,
    })
  end,
}

---@param result ForgeSavedTranscript
---@param from_tab integer
---@return ForgeSavedTranscriptView
local function open_saved_tab(result, from_tab)
  local focus = vim.api.nvim_get_current_tabpage() == from_tab
  local origin = vim.api.nvim_get_current_win()
  vim.cmd("tabnew")
  local placeholder = vim.api.nvim_get_current_buf()
  local view = saved_transcript.open(result, vim.api.nvim_get_current_win(), saved_actions)
  if #vim.fn.win_findbuf(placeholder) == 0 and vim.api.nvim_buf_is_valid(placeholder)
    and vim.api.nvim_buf_get_name(placeholder) == "" and not vim.bo[placeholder].modified then
    vim.api.nvim_buf_delete(placeholder, { force = true })
  end
  if not focus and vim.api.nvim_win_is_valid(origin) then vim.api.nvim_set_current_win(origin) end
  return view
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

---Prepare a real live session over the read-only window until its transcript is ready.
---@param view ForgeSavedTranscriptView
---@param result table
---@param on_open? fun(state: ForgeHarnessViewState)
local function activate_live(view, result, on_open)
  local target = session.harness_by_id[result.session.id] or session.new_harness_state()
  stage_presentation(result, nil, view, target, {
    on_open = on_open, on_provider_opened = view.on_provider_opened,
  })
end

---@param view ForgeSavedTranscriptView
---@param options? ForgeHarnessSessionResume
function M.retry_saved(view, options)
  if not saved_transcript.is_displayed(view) then return end
  if view.pending_presentation then abandon_presentation(view.pending_presentation) end
  options = options or {}
  session_open.open({
    destination = view.destination,
    expected_id = view.session.id,
    open_document = function() return saved_transcript.open_document(view) end,
    live = function(result) activate_live(view, result, options.on_open) end,
    saved = function(result) saved_transcript.refresh(view, result, options.on_saved or function() end) end,
    failed = options.on_failed or function(failure) notifications.error(failure, "Saved transcript") end,
  }, false)
end

---@param id string
---@param options {name?: string, aside?: boolean, exchange_id?: string, turn_id?: string, attachment: ForgeHarnessAttachmentRequest}
---@param callback fun(result?: table, failure?: string)
local function request_fork(id, options, callback)
  local params = vim.tbl_extend("force", options, { session_id = id })
  local started = perf.now()
  rpc.session.fork(id, params, function(result, failure)
    if failure then
      perf.event("harness", "harness.fork.failed", {
        ms = perf.elapsed_ms(started), source_session_id = id, error = tostring(failure),
      })
    else
      perf.event("harness", "harness.fork.complete", {
        ms = perf.elapsed_ms(started), source_session_id = id,
        child_session_id = result and result.session and result.session.id,
      })
    end
    callback(result, failure)
  end)
end

---@class ForgeSessionForkOpening
---@field name? string
---@field aside? boolean
---@field exchange_id? string
---@field turn_id? string
---@field source_state? ForgeHarnessViewState
---@field source_window? integer Transcript window to return to through the jump list.
---@field current fun(): boolean
---@field refused? fun()
---@field opened? fun(state: ForgeHarnessViewState, result: table)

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
  local requested = session_open.attachment(pending.state.transcript_win)
  request_fork(id, { name = options.name ~= "" and options.name or nil, aside = options.aside,
    exchange_id = options.exchange_id, turn_id = options.turn_id, attachment = requested }, function(result, failure)
    local current_host = generation == client.host_get_generation()
    if not current_host or not options.current() then failure = failure or "The source session changed before the fork completed"
    elseif not failure and (not result or not session_open.bind_attachment(result, requested)) then
      failure = "Harness returned a document for a different fork"
    end
    if failure then
      if current_host then session_open.release_attachment(result, requested) end
      if options.refused then options.refused() end
      M.fail_pending(pending, failure, "Harness fork")
      return
    end
    local state = M.open_fork(result, pending, options.source_state)
    if not state then
      session_open.release_attachment(result, requested)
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

---@param state ForgeHarnessViewState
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

---@param state ForgeHarnessViewState
local function activate_state(state)
  session.select_harness(state)
  if state.session and state.timeline_tab == vim.api.nvim_get_current_tabpage() then
    session_visits.record(state.session)
  end
end

---@param window integer
---@param state ForgeHarnessViewState
local function restore_focus(window, state)
  if vim.api.nvim_win_is_valid(window) then vim.api.nvim_set_current_win(window) end
  if session.selected_harness() ~= state then session.select_harness(state) end
end

---@param state ForgeHarnessViewState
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

---@param state ForgeHarnessViewState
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
---@return ForgeHarnessViewState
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

---@param state ForgeHarnessViewState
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
---@param owner HarnessTranscriptView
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
---@param state ForgeHarnessViewState
---@param session_stopped? boolean
---@return boolean
local function close_transcript_view(state, session_stopped)
  local owner = state.transcript_view
  if not owner then return true end
  if not close_presentation(owner, session_stopped) then return false end
  if state.transcript_view == owner then state.transcript_view = nil end
  return true
end

---Stop a view's event subscription and document synchronization, whose session no longer exists.
---Without this, the presentation retries its document reads against the missing session forever.
---@param state ForgeHarnessViewState
local function detach_session(state)
  if state.unsubscribe then state.unsubscribe() state.unsubscribe = nil end
  close_transcript_view(state)
end

---Keep an existing live session's drafts while a saved transcript replaces its panes.
---@param state ForgeHarnessViewState
---@param result ForgeSavedTranscript
---@return ForgeSavedTranscriptView? view
---@return string? failure
function M.install_saved(state, result)
  if state.pending_presentation then abandon_presentation(state.pending_presentation) end
  local transcript, composer = state.transcript_buf, state.composer_buf
  local window, composer_window = state.transcript_win, state.composer_win
  if not (transcript and composer and window and composer_window and valid_view(state)
    and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_is_valid(composer_window)
    and vim.api.nvim_win_get_buf(window) == transcript and vim.api.nvim_win_get_buf(composer_window) == composer) then
    session_open.release_saved(result)
    return nil, "Harness panes changed while reading saved history"
  end
  if not close_transcript_view(state) then
    session_open.release_saved(result)
    return nil, "Could not replace Harness with the saved transcript"
  end
  require("forge.views.harness.pane_lock").release(state)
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
  local view = saved_transcript.open(result, window, saved_actions)
  vim.api.nvim_win_close(composer_window, true)
  if not state.session then
    for _, buffer in ipairs({ transcript, composer }) do
      vim.api.nvim_buf_delete(buffer, { force = true })
    end
    state.transcript_buf, state.composer_buf = nil, nil
  end
  return view
end

---Close a view whose session no longer exists, or never came to exist, together with its tab,
---its buffers and their mappings and autocommands, and forget the view.
---@param state ForgeHarnessViewState
---@param original_buffer? integer Empty editor buffer displaced by the pending view.
local function discard_view(state, original_buffer)
  if state.pending_presentation then abandon_presentation(state.pending_presentation) end
  detach_session(state)
  require("forge.views.harness.pane_lock").release(state)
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
    if state.pending_presentation then abandon_presentation(state.pending_presentation) end
    detach_session(state)
    state.session, state.input = nil, nil
    state.queue = {}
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
---@field state? ForgeHarnessViewState
---@field open_mode? "current"|"tab"
---@field focus? boolean Preserve the selected session when completing a background request.
---@field source_state? ForgeHarnessViewState The view that issued the request, captured when it
---  was issued; defaults to `state`, then to the selected view when the result arrives.
---@field insert? boolean Explicitly restore Insert mode in the focused composer.
---@field on_settled? fun() Runs once the chosen session is on screen or the activation has ended
---  without it, so the picker that chose it stays over the source until the target replaces it.
---@field on_open? fun(state: ForgeHarnessViewState) Receives the destination after its panes are bound.
---@field on_provider_opened? fun(ready: boolean, failure?: string)

local prepare_buffers, await_presentation, commit_presentation
local release_visible_presentation, place_presentation, finish_presentation
local clear_pending, discard_transcript

---@class ForgeHarnessPresentationReplacement
---@field source? ForgeHarnessViewState
---@field saved? ForgeSavedTranscriptView
---@field target ForgeHarnessViewState
---@field destination ForgeHarnessOpenDestination
---@field composer_win? integer
---@field window integer
---@field retired? HarnessTranscriptView Previous host's presentation during a rebuild.
---@field previous_tab? integer Former tab of a session moving into this one.
---@field options ForgeHarnessSessionActivation
---@field abandon fun(self: ForgeHarnessPresentationReplacement, session_stopped?: boolean)

---Stage a switch, saved takeover or owner rebuild over the still-visible transcript.
---@param result table
---@param source? ForgeHarnessViewState
---@param saved? ForgeSavedTranscriptView
---@param target ForgeHarnessViewState
---@param options ForgeHarnessSessionActivation
stage_presentation = function(result, source, saved, target, options)
  local origin = saved or assert(source)
  if origin.pending_presentation then abandon_presentation(origin.pending_presentation) end
  if target.pending_presentation then abandon_presentation(target.pending_presentation) end
  local destination = saved and saved.destination or {
    window = source.transcript_win, buffer = source.transcript_buf, tab = source.timeline_tab,
  }
  local replacement = {
    source = source, saved = saved, target = target, destination = destination,
    composer_win = source and source.composer_win, options = options, abandon = abandon_presentation,
  }
  local separator = origin.transcript_view and origin.transcript_view.status_view.separator
  if not prepare_buffers(replacement, result.session.id) then
    if result.attachment then session_open.release_attachment(result, result.attachment.request) end
    if options.on_settled then options.on_settled() end
    return
  end
  replacement.window = layout.open_hidden_transcript(target.transcript_buf, destination.window,
    separator and { fillchars = separator.fillchars, winhighlight = separator.winhighlight } or nil)
  target.transcript_win = replacement.window
  origin.pending_presentation, target.pending_presentation = replacement, replacement
  layout.attach_scroll_boundary(target.transcript_buf, replacement.window)
  attach_activation(target)
  register(target, result.session.id)
  attach_live_view(target, result, { present_questions = false, on_provider_opened = options.on_provider_opened })
  await_presentation(replacement)
end

---A rebuild retains the composer and visible transcript until the new owner has rendered.
---@param replacement ForgeHarnessPresentationReplacement
---@param session_id string
prepare_buffers = function(replacement, session_id)
  local target = replacement.target
  if target == replacement.source then
    replacement.retired, target.transcript_view = assert(target.transcript_view), nil
    layout.rename_buffer(target.transcript_buf, vim.api.nvim_buf_get_name(target.transcript_buf) .. "?retired")
    target.transcript_buf = layout.create_transcript_buffer("rebuild-pending-" .. tostring(vim.uv.hrtime()))
    return true
  end
  if valid_view(target) then
    if not close_transcript_view(target) then return false end
    require("forge.views.harness.pane_lock").release(target)
    replacement.previous_tab = target.timeline_tab
  end
  if not (target.transcript_buf and vim.api.nvim_buf_is_valid(target.transcript_buf)
    and target.composer_buf and vim.api.nvim_buf_is_valid(target.composer_buf)) then
    target.transcript_buf = layout.create_transcript_buffer(session_id)
    target.composer_buf = layout.create_composer_buffer(session_id)
  end
  target.composer_win, target.timeline_tab = nil, nil
  return true
end

---A failed open can still display its diagnostic. A closed presentation may have a successor.
---@param replacement ForgeHarnessPresentationReplacement
await_presentation = function(replacement)
  local target = replacement.target
  if target.pending_presentation ~= replacement then return end
  local owner = target.transcript_view
  if not owner or owner.closed then commit_presentation(replacement) return end
  owner.when_rendered(function(rendered)
    if rendered then commit_presentation(replacement) return end
    vim.schedule(function()
      if target.transcript_view ~= owner then await_presentation(replacement)
      else commit_presentation(replacement) end
    end)
  end)
end

---@param replacement ForgeHarnessPresentationReplacement
commit_presentation = function(replacement)
  local source, saved, target = replacement.source, replacement.saved, replacement.target
  local destination, window = replacement.destination, replacement.window
  if target.pending_presentation ~= replacement then return end
  if not session_open.is_displayed(destination) or not vim.api.nvim_win_is_valid(window)
    or target.transcript_win ~= window or vim.api.nvim_win_get_buf(window) ~= target.transcript_buf
    or (saved and not saved_transcript.is_displayed(saved))
    or (source and (not vim.api.nvim_win_is_valid(replacement.composer_win)
      or vim.api.nvim_win_get_buf(replacement.composer_win) ~= source.composer_buf)) then
    abandon_presentation(replacement)
    return
  end
  local owner = target.transcript_view
  if owner and (owner.host_generation ~= client.host_get_generation()
    or (owner.runtime_epoch and owner.runtime_epoch ~= target.runtime_epoch)) then
    abandon_presentation(replacement)
    return
  end
  local selected = vim.api.nvim_get_current_tabpage() == destination.tab
    and (saved ~= nil or session.selected_harness() == source)
  if not release_visible_presentation(replacement) then abandon_presentation(replacement) return end
  clear_pending(replacement)
  place_presentation(replacement, selected)
  finish_presentation(replacement, selected)
end

---@param replacement ForgeHarnessPresentationReplacement
release_visible_presentation = function(replacement)
  local source, saved = replacement.source, replacement.saved
  if saved then
    saved.pending_presentation = nil
    saved_transcript.release(saved, true)
  elseif replacement.retired then
    if not close_presentation(replacement.retired) then return false end
  elseif not close_transcript_view(source) then
    return false
  end
  local pane_lock = require("forge.views.harness.pane_lock")
  if source then pane_lock.release(source) end
  pane_lock.release(replacement.target)
  return true
end

---@param replacement ForgeHarnessPresentationReplacement
---@param selected boolean
place_presentation = function(replacement, selected)
  local target, source = replacement.target, replacement.source
  local destination, window = replacement.destination, replacement.window
  local composer_win = replacement.composer_win
  local focused = vim.api.nvim_get_current_win() == destination.window
  local function place()
    if replacement.saved then
      composer_win = layout.mount_composer(destination.window, target.composer_buf)
    elseif not replacement.retired then
      vim.api.nvim_win_set_buf(composer_win, target.composer_buf)
    end
    layout.place_transcript(window, destination.window)
    if replacement.retired and focused then vim.api.nvim_set_current_win(window) end
  end
  if not selected then place_in_background(place)
  elseif replacement.options.insert then layout.enter_composer_in_insert(place)
  else place() end
  if source and source ~= target then
    source.transcript_win, source.composer_win, source.timeline_tab = nil, nil, nil
  end
  target.composer_win, target.timeline_tab = composer_win, destination.tab
  if replacement.retired or replacement.saved then discard_transcript(destination.buffer) end
end

---@param replacement ForgeHarnessPresentationReplacement
---@param selected boolean
finish_presentation = function(replacement, selected)
  local target, options = replacement.target, replacement.options
  if options.on_settled then options.on_settled() end
  if not replacement.retired then
    layout.attach_auto_height(target.composer_buf, target.composer_win)
    require("forge.shared.input_gutter").apply(target.composer_win)
  end
  if target.transcript_view then target.transcript_view.bind_composer(target.composer_win) end
  require("forge.views.harness.pane_lock").attach(target)
  winbar.refresh(target)
  if selected then
    if not replacement.retired or options.insert then focus_state(target, options.insert) end
    session_sync.present_held_prompts(target)
  end
  local previous_tab = replacement.previous_tab
  if previous_tab and previous_tab ~= target.timeline_tab and vim.api.nvim_tabpage_is_valid(previous_tab) then
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(previous_tab))
  end
  require("forge.views.harness.tabline").refresh()
  if options.on_open then options.on_open(target) end
end

---@param replacement ForgeHarnessPresentationReplacement
clear_pending = function(replacement)
  local origin = replacement.source or replacement.saved
  origin.pending_presentation, replacement.target.pending_presentation = nil, nil
end

---Release a superseded hidden presentation and retain the target's buffers for its next open.
---@param replacement ForgeHarnessPresentationReplacement
---@param session_stopped? boolean
abandon_presentation = function(replacement, session_stopped)
  local target = replacement.target
  if target.pending_presentation ~= replacement then return end
  clear_pending(replacement)
  if replacement.options.on_settled then replacement.options.on_settled() end
  if target.transcript_win == replacement.window then
    close_transcript_view(target, session_stopped)
    require("forge.views.harness.pane_lock").release(target)
    target.transcript_win, target.composer_win, target.timeline_tab = nil, nil, nil
  end
  if vim.api.nvim_win_is_valid(replacement.window) then vim.api.nvim_win_close(replacement.window, true) end
  if replacement.retired then
    close_presentation(replacement.retired, session_stopped)
    discard_transcript(replacement.destination.buffer)
  end
end

---@param buffer integer
discard_transcript = function(buffer)
  state_by_buffer[buffer] = nil
  layout.detach_transcript(buffer)
  if vim.api.nvim_buf_is_valid(buffer) then vim.api.nvim_buf_delete(buffer, { force = true }) end
end

---Whether `state` still draws a presentation that an earlier host session owner opened for the
---session `result` activates. A view the host stopped serving keeps such a presentation on
---screen, with its decorations, until its session comes back on a new host. A session whose
---owner failed comes back in the same host under a replacement owner, which `result` reports as
---a new runtime epoch and which holds none of the failed owner's documents.
---@param state ForgeHarnessViewState
---@param result table The host's snapshot of the session being activated.
---@return boolean
local function stale_presentation(state, result)
  local owner = state.transcript_view
  if owner == nil or owner.closed or owner.ready ~= true or owner.session_id ~= result.session.id then return false end
  return owner.host_generation ~= client.host_get_generation()
    or (owner.runtime_epoch ~= nil and result.runtime_epoch ~= nil and owner.runtime_epoch ~= result.runtime_epoch)
end


---Detach the stopped owner's local view and keep its composer for the next resume.
---@param session_id string
---@param runtime_epoch? string
---@param dismiss_picker fun(state: ForgeHarnessViewState)
function M.session_stopped(session_id, runtime_epoch, dismiss_picker)
  local state = session.harness_by_id[session_id]
  if not state or (runtime_epoch and state.runtime_epoch and state.runtime_epoch ~= runtime_epoch) then return end
  session.deactivate_session(session_id)
  state.host_error = "Session stopped"
  state.state_sync_pending, state.state_sync_retry, state.state_sync_callback = nil, nil, nil
  if state.unsubscribe then state.unsubscribe() state.unsubscribe = nil end
  dismiss_picker(state)
  local tab, composer_win = valid_view(state) and state.timeline_tab, state.composer_win
  local transcript_win = state.transcript_win
  local replacement = state.pending_presentation
  if replacement then
    if replacement.retired then transcript_win = replacement.destination.window end
    if replacement.target == state and replacement.source ~= state then tab = replacement.previous_tab end
    abandon_presentation(replacement, replacement.target == state)
  end
  if not close_transcript_view(state, true) then return end
  require("forge.views.harness.pane_lock").release(state)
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
    stage_presentation(result, requesting_state, nil, existing or session.new_harness_state(), options)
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
  if existing and valid_view(existing) then state = existing end
  if not state and existing and reusable_buffer then
    if not close_transcript_view(existing) then return end
    existing.transcript_buf, existing.transcript_win, existing.composer_buf, existing.composer_win, existing.timeline_tab =
      layout.open(next_session.id)
    layout.attach_auto_height(existing.composer_buf, existing.composer_win)
    layout.attach_scroll_boundary(existing.transcript_buf, existing.transcript_win)
    state = existing
  end
  if not state then
    state = options.open_mode == "current" and source_state or create_view(next_session.id, nil, options.focus)
  end
  if valid_view(state) and state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)
    and not vim.api.nvim_win_get_config(state.transcript_win).hide
    and state.composer_win and vim.api.nvim_win_is_valid(state.composer_win)
    and stale_presentation(state, result) then
    stage_presentation(result, state, nil, state, { on_open = options.on_open, insert = options.insert,
      on_provider_opened = options.on_provider_opened })
    return
  end
  attach_activation(state)
  register(state, next_session.id)
  if options.focus ~= false then activate_state(state) end
  attach_live_view(state, result, { present_questions = options.focus ~= false,
    on_provider_opened = options.on_provider_opened })
  if background_window and background_selection and vim.api.nvim_get_current_win() ~= background_window then
    restore_focus(background_window, background_selection)
  elseif options.focus ~= false then
    focus_state(state, options.insert)
  end
  if options.on_open then options.on_open(state) end

  if options.open_mode == "current"
    and source_state ~= state
    and source_state.timeline_tab
    and vim.api.nvim_tabpage_is_valid(source_state.timeline_tab)
  then
    if not close_transcript_view(source_state) then return end
    require("forge.views.harness.pane_lock").release(source_state)
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(source_state.timeline_tab))
  end
end

---Bind a newly created session for editor input before the user opens its timeline.
---@param result table
---@return ForgeHarnessViewState
function M.retain(result)
  local id = result.session.id
  local state = session.new_harness_state()
  state.transcript_buf = layout.create_transcript_buffer(id)
  state.composer_buf = layout.create_composer_buffer(id)
  M.activate(result, { state = state, focus = false })
  return state
end

---An editable view reserved for a pending new or forked session.
---@class ForgeHarnessPendingSession
---@field state ForgeHarnessViewState
---@field source_state ForgeHarnessViewState The view that issued the request.
---@field child_name? string
---@field original_buffer? integer
---@field source_window integer
---@field operation? "fork"

---Open the tab of a fork the host created and return its view. The tab takes focus only while
---the view that issued the fork is still selected; a user who moved elsewhere meanwhile stays
---there, and the fork opens behind them.
---@param result table The host's `session.fork` result.
---@param pending ForgeHarnessPendingSession
---@param source_state? ForgeHarnessViewState The live view that issued the fork, if any.
---@return ForgeHarnessViewState?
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
  local existing = session.harness_by_id[session_id]
  -- An unavailable session's owner failed for good, so choosing it asks the host to reopen the
  -- session from storage instead of focusing the view that can no longer run anything.
  local reopen = existing and (existing.provider_open_failure ~= nil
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
      session_open.when_provider_opened(existing, options and options.on_provider_opened)
      if options and options.on_open then options.on_open(existing) end
      return
    end
    options = vim.tbl_extend("force", {}, options or {}, { open_mode = "current" })
  else
    local saved_view = find_saved(session_id)
    if saved_view then
      if settled then settled() end
      vim.api.nvim_set_current_win(saved_view.destination.window)
      saved_view.on_provider_opened = options and options.on_provider_opened
      M.retry_saved(saved_view, options)
      return
    end
  end
  local source_state = session.harness
  if source_state.pending_presentation and source_state.pending_presentation.source == source_state
    and not source_state.pending_presentation.retired then
    abandon_presentation(source_state.pending_presentation)
  end
  local source_window = vim.api.nvim_get_current_win()
  local source_tab = vim.api.nvim_get_current_tabpage()
  local function failed(failure)
    if settled then settled() end
    if options and options.on_failed then options.on_failed(failure)
    else notifications.error(failure, "Harness session") end
  end
  local function live(result)
    -- The activation targets the tab where the user chose the session, and takes focus only
    -- when that tab is still the selected one.
    local activation = vim.tbl_extend("force", {}, options or {}, { source_state = source_state })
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
    owns_destination = function()
      return (source_state.session and source_state.session.id) == source_id
        and source_state.transcript_buf == source_buffer
    end,
    live = live,
    failed = failed,
    abandoned = function()
      if options and options.on_abandoned then options.on_abandoned() end
    end,
    saved = (not options or not options.on_open or options.on_saved) and function(result)
      if settled then settled() end
      local view, install_failure
      if options and options.open_mode == "current" and source_state.timeline_tab == source_tab then
        view, install_failure = M.install_saved(source_state, result)
        if not view then failed(install_failure) return end
      else
        view = open_saved_tab(result, source_tab)
      end
      view.on_provider_opened = options and options.on_provider_opened
      if options and options.on_saved then saved_transcript.when_shown(view, options.on_saved) end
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

---@return table<string, ForgeHarnessViewState>, table<integer, ForgeHarnessViewState>
function M._registry_for_test()
  return session.harness_by_id, state_by_buffer
end

return M
