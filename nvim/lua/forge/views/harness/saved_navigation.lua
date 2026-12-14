local rpc = require("forge.rpc")
local M = {}
local replica = require("forge.buffer")
local client = require("forge.client")
local jump = require("forge.infra.jump")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local session_open = require("forge.views.harness.session_open")
local saved_transcript = require("forge.views.harness.saved_transcript")
local message_attempt = {}

---@param view ForgeSavedTranscriptView
---@param window integer
function M.attach(view, window)
  saved_transcript.attach(view, window, function() M.retry(view) end)
end

---@param view ForgeSavedTranscriptView
---@param focus boolean
local function attach_tab(view, focus)
  local origin = vim.api.nvim_get_current_win()
  vim.cmd("tabnew")
  local placeholder = vim.api.nvim_get_current_buf()
  M.attach(view, vim.api.nvim_get_current_win())
  if #vim.fn.win_findbuf(placeholder) == 0 and vim.api.nvim_buf_is_valid(placeholder)
    and vim.api.nvim_buf_get_name(placeholder) == "" and not vim.bo[placeholder].modified then
    vim.api.nvim_buf_delete(placeholder, { force = true })
  end
  if not focus and vim.api.nvim_win_is_valid(origin) then vim.api.nvim_set_current_win(origin) end
end

---@param view ForgeSavedTranscriptView
---@param from_tab integer
function M.open_tab(view, from_tab)
  attach_tab(view, vim.api.nvim_get_current_tabpage() == from_tab)
end

---Find the displayed saved transcript for a session.
---@param session_id string
---@return ForgeSavedTranscriptView?
function M.find(session_id)
  for _, tab in ipairs(vim.api.nvim_list_tabpages()) do
    local view = saved_transcript.in_tab(tab)
    if view and view.session.id == session_id and saved_transcript.is_displayed(view) then return view end
  end
end

---@param transcript table
---@param block_id string
---@return integer?
local function message_row(transcript, block_id)
  local node = transcript.sequence.node[block_id]
  if not node or node.entry.row_count == 0 then return end
  local _, row = transcript.sequence:position(block_id)
  return replica.physical_row(transcript, row) + 1
end

---@param view ForgeSavedTranscriptView
---@param result table
---@param on_open? fun(state: ForgeHarnessPresentationState)
local function activate_live(view, result, on_open)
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
  require("forge.views.harness.session_navigation").activate(result, {
    state = state, source_state = state, open_mode = "current", focus = focus, on_open = on_open,
  })
  if retained_elsewhere and retained.transcript_win == window then
    layout.detach(transcript, composer)
    if vim.api.nvim_buf_is_valid(transcript) then vim.api.nvim_buf_delete(transcript, { force = true }) end
    if vim.api.nvim_buf_is_valid(composer) then vim.api.nvim_buf_delete(composer, { force = true }) end
  end
end

---@param state? ForgeHarnessPresentationState
---@return ForgeHarnessOpenDestination?
local function live_destination(state)
  if not (state and state.timeline_tab and state.transcript_win and state.transcript_buf) then return end
  local destination = { tab = state.timeline_tab, window = state.transcript_win, buffer = state.transcript_buf }
  if session_open.is_displayed(destination) and not vim.api.nvim_win_get_config(destination.window).hide then
    return destination
  end
end

---Resume a discussion and jump to the addressed message.
---@param address ForgeInlineMessageAddress
---@param source_window integer
function M.open_message(address, source_window)
  local source = { window = source_window, tab = vim.api.nvim_win_get_tabpage(source_window),
    buffer = vim.api.nvim_win_get_buf(source_window) }
  local generation = client.host_is_accepting() and client.host_get_generation() or nil
  local attempt = {}
  message_attempt[source_window] = attempt
  local function current()
    if message_attempt[source_window] ~= attempt then return false end
    if (not generation or generation == client.host_get_generation()) and session_open.is_displayed(source)
      and vim.api.nvim_get_current_win() == source_window then return true end
    message_attempt[source_window] = nil
    return false
  end
  local function failed(failure)
    if message_attempt[source_window] == attempt then message_attempt[source_window] = nil end
    notifications.error(failure, "Forge discussion timeline")
  end
  local function leave_source()
    message_attempt[source_window] = nil
    return jump.push(source_window)
  end
  local function focus_row(window, row)
    vim.api.nvim_set_current_win(window)
    vim.api.nvim_win_set_cursor(window, { row, 0 })
    vim.cmd("normal! zvzz")
  end
  local exchange_block = address.target and address.exchange_id .. ":" .. address.target
  local function target_row(transcript, block_id)
    -- A queued exchange may have an opening but no activity heading yet.
    return exchange_block and message_row(transcript, exchange_block) or message_row(transcript, block_id)
  end
  local missing = "The discussion message is missing from the timeline"
  local function show_live(state, block_id)
    local presentation = state.presentation
    if not presentation then return end
    local focused_window = vim.api.nvim_get_current_win()
    local function get_destination()
      local opened = live_destination(state)
      if opened and vim.api.nvim_get_current_win() == focused_window
        and opened.tab == vim.api.nvim_get_current_tabpage() and state.presentation == presentation then return opened end
    end
    local function show()
      local opened = get_destination()
      if not opened or presentation.timeline_key ~= "main" or state.selected_agent_run_id then return end
      local row = target_row(presentation.transcript, block_id)
      if row then focus_row(opened.window, row) else failed(missing) end
    end
    local function reveal()
      if not get_destination() then return end
      if presentation.timeline_key ~= "main" or state.selected_agent_run_id then
        -- Return both the composer and the transcript to Main before locating the exchange.
        local controller = require("forge.views.harness.controller")
        controller.with_state(state, function() controller.select_agent("main") end)
      elseif message_row(presentation.transcript, exchange_block or block_id) then
        show()
        return
      end
      presentation.sync(show)
    end
    if presentation.ready then reveal() return end
    presentation.when_rendered(function(rendered)
      if rendered then vim.schedule(reveal) end
    end)
  end
  local function show_saved(result)
    local block_id = result.focus_block
    if type(block_id) ~= "string" then failed(missing) return end
    local function show(view, failure)
      if failure or not view then failed(failure or "Could not open the saved transcript") return end
      local row = target_row(view.transcript, block_id)
      if not row then
        if not view.destination then saved_transcript.release(view) end
        failed(missing)
        return
      end
      local origin = leave_source()
      if not view.destination then attach_tab(view, true) end
      local window = assert(view.destination).window
      jump.link(window, origin)
      focus_row(window, row)
    end
    local view = M.find(address.session_id)
    if not view then
      saved_transcript.prepare(result, current, show)
    elseif view.transcript.sequence.node[block_id] then
      show(view)
    else
      saved_transcript.replace(view, result, function()
        return current() and saved_transcript.is_displayed(view)
      end, function(failure) show(view, failure) end)
    end
  end
  local focus = { exchange_id = address.exchange_id, stream_id = address.stream_id }
  local live = session.harness_by_id[address.session_id]
  local destination = live_destination(live)
  local function resolve_message(done)
    -- Live openings and activity headings have stable exchange identities even
    -- before the saved transcript has a response stream.
    if exchange_block then
      done(address.exchange_id .. ":prompt")
      return
    end
    rpc.session.transcript_get(address.session_id, {
      width = require("forge.width").capture(source_window), focus = focus,
    }, function(result, failure)
      if not current() then return end
      generation = client.host_get_generation()
      if failure or not result or not result.session or result.session.id ~= address.session_id
        or type(result.focus_block) ~= "string" then
        failed(failure or missing)
        return
      end
      done(result.focus_block)
    end)
  end
  if destination and live and live.presentation and not live.host_error
    and not require("forge.views.harness.activity").unavailable_reason(live) then
    resolve_message(function(block_id)
      if not session_open.is_displayed(destination) then return end
      jump.link(destination.window, leave_source())
      vim.api.nvim_set_current_win(destination.window)
      show_live(live, block_id)
    end)
    return
  end
  local existing = M.find(address.session_id)
  session_open.open({
    destination = source,
    expected_id = address.session_id,
    owns_destination = current,
    render_window = existing and assert(existing.destination).window or nil,
    saved_focus = focus,
    saved = function(result, _, settle)
      generation = client.host_get_generation()
      settle()
      show_saved(result)
    end,
    live = function(result)
      generation = client.host_get_generation()
      resolve_message(function(block_id)
        local origin = leave_source()
        local function on_open(state)
          local opened = live_destination(state)
          if opened then jump.link(opened.window, origin) end
          show_live(state, block_id)
        end
        local view = M.find(address.session_id)
        if view then
          vim.api.nvim_set_current_win(assert(view.destination).window)
          activate_live(view, result, on_open)
        else
          require("forge.views.harness.session_navigation").activate(result, { open_mode = "tab", on_open = on_open })
        end
      end)
    end,
    failed = failed,
  }, false)
end

---@param view ForgeSavedTranscriptView
---@param on_open? fun(state: ForgeHarnessPresentationState)
---@param on_failed? fun(failure: string)
function M.retry(view, on_open, on_failed)
  if not saved_transcript.is_displayed(view) then return end
  local function failed(failure)
    if on_failed then on_failed(failure)
    else notifications.error(failure, "Saved transcript") end
  end
  session_open.open({
    destination = assert(view.destination),
    expected_id = view.session.id,
    live = function(result)
      if view.on_acquired then view.on_acquired() end
      activate_live(view, result, on_open)
    end,
    saved = function(result, current, settle)
      saved_transcript.replace(view, result, current, function(failure)
        settle()
        if failure then failed(failure) end
      end)
    end,
    failed = failed,
  }, false)
end

---@param result table
---@param view ForgeSavedTranscriptView
function M.open_fork(result, view)
  if not (result and result.session and result.session.id) then
    notifications.error("Harness fork returned no session", "Harness fork")
    return
  end
  local destination = assert(view.destination)
  local focus = vim.api.nvim_get_current_tabpage() == destination.tab
  if focus then vim.api.nvim_win_call(destination.window, function() vim.cmd("normal! m'") end) end
  require("forge.views.harness.session_navigation").activate(result, { open_mode = "tab", focus = focus })
end

return M
