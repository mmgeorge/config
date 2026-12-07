local SessionPicker = {}

local client = require("forge.client")
local datetime = require("forge.integrations.datetime")
local notifications = require("forge.infra.notifications")
local popup_window = require("forge.infra.popup_window")
local picker = require("forge.views.picker")
local session = require("forge.session")
local session_preview = require("forge.views.harness.session_preview")
local perf = require("forge.infra.perf")
local session_navigation = require("forge.views.harness.session_navigation")

local active = nil
---@type table<string, boolean>
local stopping = {}

---@class ForgeHarnessSessionPickerOptions
---@field leased_id? string Session known to be controlled by another editor.
---@field native_fork? boolean Whether startup reported native fork support.
---@field manage_sessions? boolean Whether the calling view allows stopping host sessions.
---@field include? fun(entry: table): boolean
---@field disabled_reason? fun(entry: table): string?
---@field on_select? fun(entry: table, selection: ForgeHarnessSessionSelection)
---@field on_cancel? fun()

---@class ForgeHarnessSessionSelection
---@field action "resume"|"fork"
---@field open_mode "current"|"tab"
---@field insert boolean
---@field close fun() Dismiss the picker when the selection is accepted.

---@param entry table
---@return number
local function last_activity_at_ms(entry)
  return entry.last_activity_at_ms or entry.created_at_ms or 0
end

---@param entry table
---@param scope "repo"|"all"
---@param preview_only_reason? string
---@return table
local function option(entry, scope, preview_only_reason)
  local name = type(entry.name) == "string" and vim.trim(entry.name) or ""
  if name == "" then name = "[unnamed]" end
  local current_session = session.harness.session or {}
  local label = current_session.id == entry.id and (name .. " (current)") or name
  -- An open tab keeps its transcript after host loss, even when storage lists its session as inactive.
  local shown_state = not entry.active and session.harness_by_id[entry.id]
  if shown_state and shown_state.host_error and shown_state.transcript_win
    and vim.api.nvim_win_is_valid(shown_state.transcript_win) then
    label = label .. " (open, disconnected)"
  end
  if preview_only_reason then label = label .. " (preview only)" end
  local artifact_count = entry.artifact_count or 0
  local last_activity = datetime.relative_ms(last_activity_at_ms(entry))
  local columns = { entry.pinned and "" or "", last_activity, label, entry.provider or "",
    artifact_count > 0 and tostring(artifact_count) or "" }
  if scope == "all" then columns[#columns + 1] = entry.workspace or "" end
  return {
    id = entry.id,
    section = entry.active and "Active" or "Inactive",
    pinned = entry.pinned,
    disabled_reason = preview_only_reason,
    label = ("%-24s  %s"):format(last_activity, label),
    columns = columns,
    search_text = name,
    value = entry,
  }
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
  if not entry or entry.id == instance.owner_session_id then
    session_preview.hide()
    return
  end
  local function is_current() return active == instance and generation == instance.preview_generation end
  local started = perf.enabled("harness") and perf.now() or nil
  local width = valid_window and require("forge.width").capture(window) or nil
  local request_id
  request_id = client.request({ method = "session.preview", params = { session_id = entry.id, width = width } }, function(result, request_error)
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
local function dismiss(instance, preserve_focus)
  if active ~= instance then return end
  local host_window = instance.host.transcript_win
  local background = preserve_focus and host_window and vim.api.nvim_win_is_valid(host_window)
    and vim.api.nvim_win_get_tabpage(host_window) ~= vim.api.nvim_get_current_tabpage()
  local origin = background and popup_window.capture_origin() or nil
  active = nil
  picker.close(false)
  session_preview.close()
  if origin then popup_window.restore_origin(origin) end
end

---@param instance table
---@param entry table
---@param selection ForgeHarnessSessionSelection
local function resume_session(instance, entry, selection)
  local open_mode = selection.open_mode
  local current_session = session.harness.session or {}
  if not session_navigation.same_workspace(entry.workspace, instance.workspace) then
    notifications.warn("Cross-worktree sessions are history-only. Open Harness from that worktree to resume.", "ForgeSessions")
    return
  end
  if entry.provider ~= current_session.provider then
    -- Wait for the destination provider before replacing the source view. Keep the picker
    -- open on a refusal so the user can make another selection.
    local started = require("forge.views.harness").switch_provider(entry.provider, {
      kind = "resume", session_id = entry.id, persist_default = false, open_mode = open_mode,
      insert = selection.insert, on_settled = open_mode == "current" and selection.close or nil,
    })
    if started and open_mode == "tab" then selection.close() end
    return
  end
  local activation = { open_mode = open_mode, insert = selection.insert }
  if open_mode == "tab" then
    selection.close()
  else
    -- Keep the preview on screen until the new session replaces the panes beneath it.
    activation.on_settled = selection.close
  end
  session_navigation.resume(entry.id, activation)
end

local build_spec
local load_session_list

---@param instance table
---@param entry? table
local function stop_session(instance, entry)
  if active ~= instance or not entry or entry.active ~= true or stopping[entry.id] then return end
  local session_id = entry.id
  local host_generation = client.host_get_generation()
  stopping[session_id] = true
  client.request({ method = "session.stop", session_id = session_id }, function(result, failure)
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
  client.request({ method = "session.pin.set", params = { session_id = entry.id, pinned = not entry.pinned } },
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
  client.request({ method = "session.archive.set", params = { session_id = entry.id, archived = not entry.archived } },
    function(_, failure)
      instance.archiving[entry.id] = nil
      if failure then notifications.error(failure, "ForgeSessions") return end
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
  client.request({ session_id = entry.id, method = "session.fork", params = { session_id = entry.id } }, function(result, failure)
    instance.fork_pending = false
    if failure then notifications.error(failure, "Harness fork") return end
    selection.close()
    session_navigation.open_fork(result, source)
  end)
end

local function entry_selectable(instance, entry)
  if not entry or stopping[entry.id] then return false end
  local reason = instance.disabled_reason(entry)
  if reason then notifications.warn(reason, "ForgeSessions") end
  return reason == nil
end

local function dispatch_selection(instance, entry, action, open_mode)
  if action == "fork" and instance.native_fork == false then
    notifications.warn("This provider does not support session fork.", "ForgeSessions")
    return
  end
  instance.on_select(entry, {
    action = action, open_mode = open_mode, insert = instance.composer_insert, close = function() dismiss(instance) end,
  })
end

---@param instance table
---@param entry table
---@param open_mode "current"|"tab"
local function select_session(instance, entry, open_mode)
  if not entry_selectable(instance, entry) then return end
  if not entry.active and entry.id ~= instance.leased_id then
    return dispatch_selection(instance, entry, "resume", open_mode)
  end
  picker.close(false)
  local choices = {}
  if instance.native_fork ~= false then choices[1] = { value = "fork", label = "Fork session" } end
  choices[#choices + 1] = { value = "retry", label = "Retry session" }
  picker.open({ owner = "active-session", host = instance.host,
    page_list = { { id = "active", title = "Session in Use", subtitle = entry.name, option_list = choices } },
    on_confirm = function(result)
      dispatch_selection(instance, entry, result.option.value == "fork" and "fork" or "resume", open_mode)
      return false
    end,
    on_close = function()
      if active == instance then vim.schedule(function() if active == instance then load_session_list(instance) end end) end
    end,
  })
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
  client.request({ session_id = instance.owner_session_id, method = "session.delete", params = { session_id = entry.id } }, function(_, request_error)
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
  local row_action_list = {
    { id = "fork", key = "f", desc = "Fork selected session",
      callback = function(context)
        local entry = context.option and context.option.value
        if entry_selectable(instance, entry) then dispatch_selection(instance, entry, "fork", "tab") end
      end },
    { id = "toggle-pin", key = "p", label = "pin", desc = "Pin or unpin selected session", show_hint = "after_help",
      callback = function(context) toggle_pin(instance, context) end },
    { command = "select", show_hint = "after_help" },
    { command = "select_tab", show_hint = "after_help",
      callback = function(context) select_session(instance, context.option and context.option.value, "tab") end },
    { id = "archive", key = "A", label = instance.show_archived and "unarchive" or "archive", show_hint = "after_help",
      desc = instance.show_archived and "Unarchive selected session" or "Archive selected session",
      callback = function(context) toggle_archive(instance, context.option and context.option.value) end },
    { id = "delete", key = "J", label = "delete", show_hint = "after_help",
      desc = "Delete selected Harness session",
      callback = function(context) delete_session(instance, context.option and context.option.value) end },
    { id = "show-archive", key = "<C-a>", label = instance.show_archived and "unarchived" or "archived",
      modes = { "n", "i" }, show_hint = "after_help", desc = "Toggle viewing archived sessions",
      callback = function()
        instance.show_archived = not instance.show_archived
        picker.update(build_spec(instance))
      end },
  }
  if instance.manage_sessions then
    row_action_list[#row_action_list + 1] = {
      id = "stop", key = "S", label = "stop", show_hint = "after_help",
      desc = "Stop selected active session",
      callback = function(context) stop_session(instance, context.option and context.option.value) end,
    }
  end
  for _, scope in ipairs({ "repo", "all" }) do
    local option_list = {}
    local entry_list = instance.entry_list_by_scope[scope] or {}
    for _, is_active in ipairs({ true, false }) do
      for _, is_pinned in ipairs({ true, false }) do
        for _, entry in ipairs(entry_list) do
          if (entry.active == true) == is_active and (entry.pinned == true) == is_pinned
            and (entry.archived == true) == instance.show_archived then
            option_list[#option_list + 1] = option(entry, scope, instance.disabled_reason(entry))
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
    local column_headers = { " ", "Activity", "Session", "Harness", "Artifacts" }
    if scope == "all" then column_headers[#column_headers + 1] = "Workspace" end
    page_list[#page_list + 1] = {
      id = scope,
      title = scope == "repo" and "Workspace" or "All",
      header_title = instance.show_archived and "Select Session · Archived" or nil,
      column_headers = column_headers,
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
  local function switch_scope()
    local spec = build_spec(instance)
    spec.initial_page = instance.scope == "repo" and 2 or 1
    picker.update(spec)
  end
  return {
    owner = "sessions",
    host = instance.host,
    title = "Select Session",
    size_ratio = 0.35,
    width_ratio = 1,
    placement = "bottom",
    page_navigation = "tabs",
    wrap_pages = true,
    page_list = page_list,
    action_list = {
      { id = "scope", key = "<Tab>", label = "scope", modes = { "n", "i" },
        desc = "Switch Workspace and All sessions", callback = switch_scope },
      { id = "scope-alternate", key = "<C-o>", modes = { "n", "i" },
        desc = "Switch Workspace and All sessions", callback = switch_scope },
    },
    on_change = function(context)
      if instance.scope ~= context.page.id then
        instance.scope = context.page.id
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
  local workspace = refresh_only and instance.workspace or vim.fn.getcwd()
  client.request({ method = "session.list", params = { scope = instance.scope, workspace = workspace } }, function(result, request_error)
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
      if entry.id == instance.leased_id then entry.active = true end
      return not instance.deleting[entry.id] and entry.has_conversation ~= false and instance.include(entry)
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
  local instance = {
    host = host,
    owner_state = session.harness,
    owner_session_id = session.harness.session and session.harness.session.id,
    scope = "repo",
    show_archived = false,
    entry_list_by_scope = {},
    -- Sessions whose deletion the host has not answered yet; their rows are already removed.
    deleting = {},
    pinning = {},
    archiving = {},
    list_generation = 0,
    preview_generation = 0,
    native_fork = options.native_fork,
    manage_sessions = options.manage_sessions,
    leased_id = options.leased_id,
    workspace = (session.harness.session and session.harness.session.workspace) or vim.fn.getcwd(),
    include = options.include or function() return true end,
    disabled_reason = options.disabled_reason or function() return nil end,
    on_cancel = options.on_cancel,
    -- The picker returns focus to the composer in this mode, and a chosen session's composer
    -- takes it over.
    composer_insert = vim.fn.mode(1):sub(1, 1) == "i",
  }
  instance.on_select = options.on_select or function(entry, selection)
    if selection.action == "fork" then fork_session(instance, entry, selection)
    else resume_session(instance, entry, selection) end
  end
  active = instance
  load_session_list(instance)
end

function SessionPicker.close()
  picker.close(true)
  session_preview.close()
  active = nil
end

function SessionPicker._state_for_test()
  return active
end

return SessionPicker
