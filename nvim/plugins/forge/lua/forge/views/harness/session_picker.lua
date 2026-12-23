local control_keys = require("forge.shared.keymaps").controls
local rpc = require("forge.rpc")
local SessionPicker = {}

local activity = require("forge.views.harness.activity")
local client = require("forge.client")
local datetime = require("forge.integrations.datetime")
local notifications = require("forge.infra.notifications")
local popup_window = require("forge.infra.popup_window")
local picker = require("forge.views.picker")
local render_loop = require("forge.infra.render_loop")
local session = require("forge.session")
local session_preview = require("forge.views.harness.session_preview")
local perf = require("forge.infra.perf")
local session_navigation = require("forge.views.harness.session_navigation")
local session_visits = require("forge.views.harness.session_visits")

local active = nil
---@type table<string, boolean>
local stopping = {}

---@class ForgeHarnessSessionPickerOptions
---@field manage_sessions? boolean Whether the calling view allows stopping host sessions.
---@field include? fun(entry: table): boolean
---@field on_select? fun(entry: table, selection: ForgeHarnessSessionSelection)
---@field on_cancel? fun()

---@class ForgeHarnessSessionSelection
---@field action "resume"|"fork"
---@field open_mode "current"|"tab"
---@field close fun() Dismiss the picker when the selection is accepted.

---@param entry table
---@return number
local function last_activity_at_ms(entry)
  return entry.last_activity_at_ms or entry.created_at_ms or 0
end

---A loaded owner can be idle or applying a command. Only count the exchange's working clock.
---@param state? ForgeHarnessPresentationState
---@return integer?
local function working_seconds(state)
  if not state or not activity.turn_running(state) or state.status.kind ~= "working" then return nil end
  local status = state.status
  local elapsed = status.duration_ms or 0
  if type(status.started_at_ms) == "number" then
    local seconds, microseconds = vim.uv.gettimeofday()
    elapsed = elapsed + math.max(0, seconds * 1000 + math.floor(microseconds / 1000) - status.started_at_ms)
  end
  return math.floor(elapsed / 1000)
end

-- Match WorkflowActivity::active_label for working turns.
local phase_label = { planning = "planning", revising = "revising plan", implementing = "implementing" }
local progress_icon = "◉"

---@param row table
---@param state? ForgeHarnessPresentationState
---@return boolean changed
local function set_activity(row, state)
  local seconds = working_seconds(state)
  local phase = seconds and state and (phase_label[state.status.activity] or "working")
  if row.label and seconds == row.working_seconds and phase == row.working_phase then return false end
  row.working_seconds = seconds
  row.working_phase = phase
  if seconds then row.awaiting_close = true end
  local text = seconds and ("%ds %s"):format(seconds, phase) or datetime.relative_ms(last_activity_at_ms(row.value))
  row.columns[1] = text
  row.columns[2] = seconds and progress_icon or ""
  row.label = ("%-24s  %s"):format(text, row.columns[3])
  row.column_spans = seconds and {
    [2] = { { first = 0, last = #progress_icon, group = "ForgeHarnessProgress" } },
  } or nil
  return true
end

---@param entry table
---@param scope ForgeSessionListScope
---@param owner_session_id? string
---@return table
local function option(entry, scope, owner_session_id)
  local name = type(entry.name) == "string" and vim.trim(entry.name) or ""
  if name == "" then name = "[unnamed]" end
  local label = owner_session_id == entry.id and (name .. " (current)") or name
  -- An open tab keeps its transcript after host loss, even when storage lists its session as inactive.
  local shown_state = session.harness_by_id[entry.id]
  if not entry.active and shown_state and shown_state.host_error and shown_state.transcript_win
    and vim.api.nvim_win_is_valid(shown_state.transcript_win) then
    label = label .. " (open, disconnected)"
  end
  local artifact_count = entry.artifact_count or 0
  local columns = { "", "", label, entry.provider or "",
    artifact_count > 0 and tostring(artifact_count) or "" }
  if scope ~= "worktree" then columns[#columns + 1] = entry.workspace or "" end
  local row = {
    id = entry.id,
    section = entry.active and "Active" or "Inactive",
    pinned = entry.pinned,
    columns = columns,
    search_text = name,
    value = entry,
  }
  set_activity(row, entry.active and shown_state or nil)
  return row
end

---Preview `entry`, or invalidate the preview in flight when there is none.
---The calling session's own transcript is already on screen beneath the picker, so its entry
---removes the preview instead of drawing a copy of that transcript over it.
---@param instance table
---@param entry? table
---@param visible_height? integer Host rows above the picker, including the transcript winbar.
local function request_preview(instance, entry, visible_height)
  local window = instance.host.transcript_win
  local valid_window = window and vim.api.nvim_win_is_valid(window)
  local winbar_height = valid_window and vim.wo[window].winbar ~= "" and 1 or 0
  instance.preview_height = visible_height and visible_height - winbar_height
  instance.preview_generation = instance.preview_generation + 1
  local generation = instance.preview_generation
  if not valid_window or not entry or entry.id == instance.owner_session_id then
    session_preview.hide()
    return
  end
  local function is_current() return active == instance and generation == instance.preview_generation end
  local started = perf.enabled("harness") and perf.now() or nil
  local width = require("forge.width").capture(window)
  local request_id
  local viewport_rows = instance.preview_height and math.max(1, instance.preview_height - 1)
    or vim.api.nvim_win_get_height(window)
  request_id = rpc.session.preview({ session_id = entry.id, width = width, viewport_rows = viewport_rows }, function(result, request_error)
    local current = is_current()
    local timing
    if started then
      local received = perf.now()
      timing = { started = started, received = received, request_id = request_id, session_id = entry.id }
      perf.event("harness", "session.preview.response", { request_id = request_id, session_id = entry.id,
        elapsed_ms = perf.elapsed_ms(started, received),
        status = not current and "superseded" or request_error and "failed" or "received" })
    end
    if not current then return end
    if request_error then
      notifications.error(request_error, "Session preview")
      return
    end
    if result then session_preview.render(result, instance.preview_height, is_current, timing) end
  end)
end

---@param instance table
---@param preserve_focus? boolean
---@param origin_mode? string
local function dismiss(instance, preserve_focus, origin_mode)
  if active ~= instance then return end
  local host_window = instance.host.transcript_win
  local background = preserve_focus and host_window and vim.api.nvim_win_is_valid(host_window)
    and vim.api.nvim_win_get_tabpage(host_window) ~= vim.api.nvim_get_current_tabpage()
  local origin = background and popup_window.capture_origin() or nil
  active = nil
  picker.close(false, nil, origin_mode)
  session_preview.close()
  if origin then popup_window.restore_origin(origin) end
end

---@param workspace string
---@param entry table
---@param open_mode "current"|"tab"
---@param close? fun()
local function resume_session(workspace, entry, open_mode, close)
  local current_session = session.harness.session or {}
  local already_open = session_navigation.is_open(entry.id)
  if entry.active and not session_navigation.same_workspace(entry.workspace, workspace) then
    notifications.warn("Stop the session in its current workspace before resuming it here.", "ForgeSessions")
    return
  end
  if not already_open and entry.provider ~= current_session.provider then
    -- Keep the picker open until the destination session has loaded.
    local started = require("forge.views.harness.open_view").switch_provider(entry.provider, {
      kind = "resume", session_id = entry.id, persist_default = false, open_mode = open_mode,
      on_settled = open_mode == "current" and close or nil,
    })
    if started and open_mode == "tab" and close then close() end
    return
  end
  -- Keep the preview on screen until the new session replaces the panes beneath it.
  if open_mode == "tab" and close then close() end
  session_navigation.resume(entry.id, { open_mode = open_mode, on_settled = open_mode == "current" and close or nil })
end

---Focus an open session immediately. Resolve a saved ID through the same catalog as /sessions.
function SessionPicker.open_last()
  local state = session.harness
  local record = state.session
  if not record or not record.workspace then return end
  local id = session_visits.previous(record)
  if not id then
    vim.api.nvim_echo({ { "No previous Harness session in this workspace." } }, false, {})
    return
  end
  if session_navigation.is_open(id) then
    local jump = require("forge.infra.jump")
    local origin = jump.push(vim.api.nvim_get_current_win())
    session_navigation.resume(id, { open_mode = "current" })
    local target = session.harness_by_id[id]
    local window = target and target.timeline_tab == vim.api.nvim_get_current_tabpage()
      and target.transcript_win or vim.api.nvim_get_current_win()
    jump.link(window, origin)
    return
  end
  local selection, generation = session.harness_selection(), client.host_get_generation()
  rpc.session.list({ scope = "worktree", workspace = record.workspace }, function(entries, failure)
    if selection ~= session.harness_selection() or generation ~= client.host_get_generation()
      or state.timeline_tab ~= vim.api.nvim_get_current_tabpage()
      or not state.session or state.session.id ~= record.id then return end
    if failure then notifications.error(failure, "ForgeSessions") return end
    for _, entry in ipairs(entries or {}) do
      if entry.id == id then
        resume_session(record.workspace, entry, "current")
        return
      end
    end
    session_visits.forget(id)
    vim.api.nvim_echo({ { "The previous Harness session is no longer available." } }, false, {})
  end)
end

local build_spec
local load_session_list

---@param instance table
---@param running boolean
local function watch_activity(instance, running)
  if running and not instance.stop_activity then
    instance.stop_activity = render_loop.every(100, SessionPicker.refresh_activity)
  elseif not running and instance.stop_activity then
    instance.stop_activity()
    instance.stop_activity = nil
  end
end

---Refresh active status rows and start or stop their clock as needed.
function SessionPicker.refresh_activity()
  local instance = active
  if not instance or not picker.is_open("sessions") then return end
  local running, changed, settled = false, false, false
  for _, row in ipairs(instance.active_rows) do
    local state = session.harness_by_id[row.id]
    if set_activity(row, state) then changed = true end
    if row.working_seconds then running = true end
    if row.awaiting_close and state and not state.host_error and state.status.kind == "idle" then
      row.awaiting_close = nil
      settled = true
    end
  end
  watch_activity(instance, running)
  if changed then picker.redraw("sessions") end
  -- Only the catalog knows the latest exchange closure, including after finalization.
  if settled then load_session_list(instance, true) end
end

---@param instance table
---@param entry? table
local function stop_session(instance, entry)
  if active ~= instance or not entry or entry.active ~= true or stopping[entry.id] then return end
  local session_id = entry.id
  local host_generation = client.host_get_generation()
  stopping[session_id] = true
  rpc.active.stop(session_id, {}, function(result, failure)
    stopping[session_id] = nil
    if host_generation ~= client.host_get_generation() then return end
    if failure or not result or result.stopped ~= session_id then
      notifications.error(failure or "Invalid session stop response", "ForgeSessions")
      return
    end
    session_navigation.session_stopped(session_id, result.runtime_epoch, function(state)
      local current = active
      if current and current.owner_state == state then dismiss(current, true) end
    end)
    if active and active.manage_sessions and picker.is_open("sessions") then load_session_list(active, true) end
  end)
end

---@param instance table
---@param context ForgePickerSelectionContext
local function toggle_pin(instance, context)
  local entry = context.option and context.option.value
  if not entry or instance.pinning[entry.id] then return end
  instance.pinning[entry.id] = true
  -- Select the neighbor in the current order before the host returns the reordered list.
  local options = context.page.option_list
  if #options > 1 then picker.move_selection(options[#options].id == entry.id and -1 or 1) end
  rpc.session.pin_set({ session_id = entry.id, pinned = not entry.pinned },
    function(_, failure)
      instance.pinning[entry.id] = nil
      if failure then notifications.error(failure, "ForgeSessions") return end
      if active == instance and picker.is_open("sessions") then load_session_list(instance) end
    end)
end

---@param instance table
---@param entry? table
local function toggle_archive(instance, entry)
  if not entry or instance.archiving[entry.id] then return end
  instance.archiving[entry.id] = true
  rpc.session.archive_set({ session_id = entry.id, archived = not entry.archived },
    function(result, failure)
      instance.archiving[entry.id] = nil
      if failure then notifications.error(failure, "ForgeSessions") return end
      if result then require("forge.shared.thread_view").archive_changed(entry.id, result.archived) end
      if active == instance and picker.is_open("sessions") then load_session_list(instance) end
    end)
end

local function fork_session(instance, entry, selection)
  if instance.fork_pending then return end
  if not session_navigation.same_workspace(entry.workspace, instance.workspace) then
    notifications.warn("Open Harness in the session's worktree to fork it.", "ForgeSessions")
    return
  end
  if entry.provider ~= (session.harness.session or {}).provider then
    notifications.warn("Switch to the session's provider before forking it.", "ForgeSessions")
    return
  end
  instance.fork_pending = true
  local source = session.harness
  local source_id = source.session and source.session.id
  local source_epoch = source.runtime_epoch
  selection.close()
  session_navigation.fork(entry.id, {
    workspace = entry.workspace, source_state = source, source_window = source.transcript_win,
    current = function() return source.session ~= nil and source.session.id == source_id and source.runtime_epoch == source_epoch end,
    refused = function() instance.fork_pending = false end,
    opened = function() instance.fork_pending = false end,
  })
end

local function fork_supported(entry)
  local descriptor = client.provider_map()[entry.provider]
  return not (descriptor and descriptor.capability and descriptor.capability.native_fork == false)
end

local function dispatch_selection(instance, entry, action, open_mode)
  if action == "fork" and not fork_supported(entry) then
    notifications.warn("This provider does not support session fork.", "ForgeSessions")
    return
  end
  instance.on_select(entry, {
    action = action, open_mode = open_mode, close = function() dismiss(instance, false, "n") end,
  })
end

---@param instance table
---@param entry table
---@param open_mode "current"|"tab"
local function select_session(instance, entry, open_mode)
  if not entry or stopping[entry.id] then return end
  dispatch_selection(instance, entry, "resume", open_mode)
end

---@param instance table
---@param entry table
local function delete_session(instance, entry)
  if not entry then return end
  if not instance.owner_session_id then
    notifications.warn("Wait for the calling session to initialize before deleting saved sessions.", "ForgeSessions")
    return
  end
  if instance.owner_session_id == entry.id then
    notifications.warn("The active session cannot be deleted.", "ForgeSessions")
    return
  end
  if instance.deleting[entry.id] then return end
  -- The row leaves the list in the same update that moves the selection to the row after it, so
  -- a repeated delete key can only act on a row the picker has already shown selected.
  instance.deleting[entry.id] = true
  for scope, entry_list in pairs(instance.entry_list_by_scope) do
    instance.entry_list_by_scope[scope] = vim.tbl_filter(function(listed) return listed.id ~= entry.id end, entry_list)
  end
  if picker.is_open("sessions") then picker.update(build_spec(instance)) end
  rpc.session.delete(instance.owner_session_id, { session_id = entry.id }, function(_, request_error)
    instance.deleting[entry.id] = nil
    if request_error then
      if active ~= instance then return end
      notifications.error(request_error, "ForgeSessions")
      -- The session still exists, so the host's list restores its row.
      load_session_list(instance)
      return
    end
    -- Views of the deleted session close even when the picker closed before the host replied.
    session_navigation.session_deleted(entry.id)
    if active ~= instance then return end
    load_session_list(instance)
  end)
end

---@param instance table
---@return table
build_spec = function(instance)
  local page_list = {}
  local active_rows, running = {}, false
  local row_action_list = {
    { id = "fork", key = control_keys.fork, desc = "Fork selected session",
      callback = function(context)
        local entry = context.option and context.option.value
        if entry and not stopping[entry.id] then dispatch_selection(instance, entry, "fork", "tab") end
      end },
    { command = "toggle_pin", desc = "Pin or unpin selected session", show_hint = "after_search",
      callback = function(context) toggle_pin(instance, context) end },
    { command = "select", show_hint = "after_search" },
    { command = "select_tab", show_hint = "after_search",
      callback = function(context) select_session(instance, context.option and context.option.value, "tab") end },
    { command = "archive_entry", label = instance.show_archived and "unarchive" or "archive", show_hint = "after_search",
      desc = instance.show_archived and "Unarchive selected session" or "Archive selected session",
      callback = function(context) toggle_archive(instance, context.option and context.option.value) end },
    { command = "delete_entry", show_hint = "after_search",
      desc = "Delete selected Harness session",
      callback = function(context) delete_session(instance, context.option and context.option.value) end },
    { command = "show_archived", label = instance.show_archived and "unarchived" or "archived",
      show_hint = "after_search", desc = "Toggle viewing archived sessions",
      callback = function()
        instance.show_archived = not instance.show_archived
        picker.update(build_spec(instance))
      end },
  }
  if instance.manage_sessions then
    row_action_list[#row_action_list + 1] = {
      id = "stop", key = control_keys.stop, label = "stop", show_hint = "after_search",
      desc = "Stop selected active session",
      callback = function(context) stop_session(instance, context.option and context.option.value) end,
    }
  end
  for _, scope in ipairs(instance.scope_list) do
    local option_list = {}
    local entry_list = instance.entry_list_by_scope[scope] or {}
    for _, is_active in ipairs({ true, false }) do
      for _, is_pinned in ipairs({ true, false }) do
        for _, entry in ipairs(entry_list) do
          if (entry.active == true) == is_active and (entry.pinned == true) == is_pinned
            and (entry.archived == true) == instance.show_archived then
            local row = option(entry, scope, instance.owner_session_id)
            option_list[#option_list + 1] = row
            if is_active and scope == instance.scope then
              active_rows[#active_rows + 1] = row
              if row.working_seconds then running = true end
            end
          end
        end
      end
    end
    -- The picker opens on the calling session's own row, whose transcript is already on screen, so
    -- no other session's preview covers it before the user moves.
    local current_index = nil
    for index, candidate in ipairs(option_list) do
      if candidate.id == instance.owner_session_id then current_index = index break end
    end
    local column_headers = { "Activity", " ", "Session", "Harness", "Artifacts" }
    if scope ~= "worktree" then column_headers[#column_headers + 1] = "Workspace" end
    page_list[#page_list + 1] = {
      id = scope,
      title = ({ worktree = "Worktree", repo = "Repo", all = "All" })[scope],
      column_headers = column_headers,
      section_dividers = true,
      fixed_column = { index = 3, width_ratio = 0.4 },
      option_list = option_list,
      action_list = row_action_list,
      selected_index = current_index,
      wrap_selection = false,
      empty_text = instance.entry_list_by_scope[scope] and "No matching Harness sessions." or "Loading sessions...",
      search = { start_in_normal = true, preserve_sections = true, show_hint = true },
      confirm_description = "Open selected session",
    }
  end
  instance.active_rows = active_rows
  watch_activity(instance, running)
  local function switch_scope()
    local spec = build_spec(instance)
    for index, scope in ipairs(instance.scope_list) do
      if scope == instance.scope then
        spec.initial_page = index % #instance.scope_list + 1
        break
      end
    end
    picker.update(spec)
  end
  return {
    owner = "sessions",
    host = instance.host,
    title = instance.show_archived and "Select Session · Archived" or "Select Session",
    size_ratio = 0.35,
    width_ratio = 1,
    placement = "bottom",
    page_navigation = "tabs",
    wrap_pages = true,
    page_list = page_list,
    action_list = {
      { command = "switch_scope", desc = "Cycle session filters", callback = switch_scope },
    },
    on_change = function(context)
      if instance.scope ~= context.page.id then
        instance.scope = context.page.id
        instance.active_rows = {}
        watch_activity(instance, false)
        request_preview(instance, nil, context.preview_height)
        load_session_list(instance)
        return
      end
      request_preview(instance, context.option and context.option.value, context.preview_height)
    end,
    on_confirm = function(result)
      select_session(instance, result.option.value, "current")
      return false
    end,
    on_dispose = function()
      watch_activity(instance, false)
      if instance.unsubscribe then instance.unsubscribe() end
      instance.unsubscribe = nil
      if instance.deferred_list_update then
        vim.api.nvim_del_autocmd(instance.deferred_list_update)
        instance.deferred_list_update = nil
      end
    end,
    on_close = function()
      local cancelled = active == instance
      if cancelled then active = nil end
      session_preview.close()
      if cancelled and instance.on_cancel then vim.schedule(instance.on_cancel) end
    end,
  }
end

---@param instance table
---@param refresh_only? boolean Keep the current picker open and leave background focus alone.
load_session_list = function(instance, refresh_only)
  instance.list_generation = instance.list_generation + 1
  local generation = instance.list_generation
  rpc.session.list({ scope = instance.scope, workspace = instance.workspace }, function(result, request_error)
    if active ~= instance or generation ~= instance.list_generation
      or (refresh_only and not picker.is_open("sessions")) then return end
    if request_error then
      notifications.error(request_error, "ForgeSessions")
      if instance.on_cancel and not picker.is_open("sessions") then
        active = nil
        vim.schedule(instance.on_cancel)
      end
      return
    end
    local entry_list = vim.tbl_filter(function(entry)
      local manageable = entry.active and entry.id ~= instance.owner_session_id
      return not instance.deleting[entry.id] and (manageable or entry.has_conversation ~= false) and instance.include(entry)
    end, result or {})
    local index_by_entry = {}
    for index, entry in ipairs(entry_list) do index_by_entry[entry] = index end
    table.sort(entry_list, function(left, right)
      local left_activity, right_activity = last_activity_at_ms(left), last_activity_at_ms(right)
      if left_activity == right_activity then return index_by_entry[left] < index_by_entry[right] end
      return left_activity > right_activity
    end)
    instance.entry_list_by_scope[instance.scope] = entry_list
    local window = instance.host.transcript_win
    local tab = window and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_tabpage(window)
    if refresh_only and tab and tab ~= vim.api.nvim_get_current_tabpage() then
      -- Updating a picker gives it focus. Publish the refreshed rows on return to its tab.
      if instance.deferred_list_update then vim.api.nvim_del_autocmd(instance.deferred_list_update) end
      instance.deferred_list_update = vim.api.nvim_create_autocmd("TabEnter", {
        callback = function()
          if vim.api.nvim_get_current_tabpage() ~= tab then return end
          instance.deferred_list_update = nil
          vim.schedule(function()
            if active == instance and generation == instance.list_generation and picker.is_open("sessions")
              and vim.api.nvim_get_current_tabpage() == tab then picker.update(build_spec(instance)) end
          end)
          return true
        end,
      })
      return
    end
    if picker.is_open("sessions") then
      picker.update(build_spec(instance))
    else
      session_preview.open(instance.host.transcript_win, instance.host.status_view)
      picker.open(build_spec(instance))
    end
  end)
end

---@param host table
---@param options? ForgeHarnessSessionPickerOptions
function SessionPicker.open(host, options)
  options = options or {}
  if active then
    picker.close(true)
    session_preview.close()
  end
  local workspace = (session.harness.session and session.harness.session.workspace) or vim.fn.getcwd()
  ---@type ForgeSessionListScope[]
  local scope_list = vim.fs.root(workspace, ".git") and { "worktree", "repo", "all" } or { "worktree", "all" }
  local instance = {
    host = host,
    owner_state = session.harness,
    owner_session_id = session.harness.session and session.harness.session.id,
    scope = "worktree",
    scope_list = scope_list,
    show_archived = false,
    entry_list_by_scope = {},
    active_rows = {},
    -- Sessions whose deletion the host has not answered yet; their rows are already removed.
    deleting = {},
    pinning = {},
    archiving = {},
    list_generation = 0,
    preview_generation = 0,
    manage_sessions = options.manage_sessions,
    workspace = workspace,
    include = options.include or function() return true end,
    on_cancel = options.on_cancel,
  }
  instance.on_select = options.on_select or function(entry, selection)
    if selection.action == "fork" then fork_session(instance, entry, selection)
    else resume_session(instance.workspace, entry, selection.open_mode, selection.close) end
  end
  active = instance
  instance.unsubscribe = client.session_events_subscribe(function()
    if active ~= instance or instance.refresh_pending then return end
    instance.refresh_pending = true
    vim.schedule(function()
      instance.refresh_pending = nil
      if active == instance then SessionPicker.refresh_activity() end
    end)
  end)
  load_session_list(instance)
end

function SessionPicker.close()
  if active and active.unsubscribe then active.unsubscribe() end
  if active then active.unsubscribe = nil end
  picker.close(true)
  session_preview.close()
  active = nil
end

function SessionPicker._state_for_test()
  return active
end

return SessionPicker
