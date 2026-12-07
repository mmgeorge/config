local SessionPicker = {}

local client = require("forge.client")
local datetime = require("forge.integrations.datetime")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local session = require("forge.session")
local session_preview = require("forge.views.harness.session_preview")
local session_navigation = require("forge.views.harness.session_navigation")

local active = nil

---@class ForgeHarnessSessionPickerOptions
---@field provider? string
---@field workspace? string Workspace for session selection before a session is attached.
---@field leased_id? string Session known to be controlled by another editor.
---@field native_fork? boolean Whether startup reported native fork support.
---@field on_select? fun(entry: table, action?: string)
---@field on_cancel? fun()

---@param entry table
---@param scope "repo"|"all"
---@param preview_only_reason? string
---@return table
local function option(entry, scope, preview_only_reason)
  local name = type(entry.name) == "string" and vim.trim(entry.name) or ""
  if name == "" then name = "[unnamed]" end
  local current_session = session.harness.session or {}
  local label = current_session.id == entry.id and (name .. " (current)") or name
  -- A tab whose host stopped or now serves another provider still shows its session, which the
  -- host has not loaded; the row says why that open session is listed as Inactive.
  local shown_state = not entry.active and session.harness_by_id[entry.id]
  if shown_state and shown_state.host_error and shown_state.transcript_win
    and vim.api.nvim_win_is_valid(shown_state.transcript_win) then
    label = label .. " (open, disconnected)"
  end
  if preview_only_reason then label = label .. " (preview only)" end
  local mode = entry.approval_mode or "ask"
  local artifact_count = entry.artifact_count or 0
  local columns = { entry.pinned and "" or "", datetime.relative_ms(entry.created_at_ms), label, entry.provider or "", mode,
    artifact_count > 0 and tostring(artifact_count) or "" }
  if scope == "all" then columns[#columns + 1] = entry.workspace or "" end
  return {
    id = entry.id,
    section = entry.active and "Active" or "Inactive",
    pinned = entry.pinned,
    disabled_reason = preview_only_reason,
    label = ("%-24s  %s"):format(datetime.relative_ms(entry.created_at_ms), label),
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
---@param visible_height? integer Rows of the transcript window that the picker leaves uncovered.
local function request_preview(instance, entry, visible_height)
  instance.preview_height = visible_height
  instance.preview_generation = instance.preview_generation + 1
  local generation = instance.preview_generation
  if not entry then return end
  if entry.id == instance.owner_session_id then
    session_preview.hide()
    return
  end
  client.request({ method = "session.preview", params = { session_id = entry.id } }, function(result, request_error)
    if active ~= instance or generation ~= instance.preview_generation then return end
    if request_error then
      notifications.error(request_error, "Session preview")
      return
    end
    session_preview.render(result or {}, instance.preview_height)
  end)
end

---@param left? string
---@param right? string
local function same_workspace(left, right)
  if left == right then return true end
  local resolved = left and vim.uv.fs_realpath(left)
  return resolved ~= nil and right ~= nil and resolved == vim.uv.fs_realpath(right)
end

---@param instance table
---@param entry table
---@return string?
local function recovery_preview_reason(instance, entry)
  if not instance.leased_id then return nil end
  if not same_workspace(entry.workspace, instance.workspace) then
    return "Open Harness in the session's worktree to resume or fork it."
  end
  if entry.provider ~= instance.provider then
    return "Startup recovery can only resume or fork sessions on " .. instance.provider .. "."
  end
end

---@param instance table
local function dismiss(instance)
  picker.close(false)
  session_preview.close()
  if active == instance then active = nil end
end

---@param instance table
---@param entry table
local function resume_session(instance, entry)
  local current_session = session.harness.session or {}
  if not same_workspace(entry.workspace, instance.workspace) then
    notifications.warn("Cross-worktree sessions are history-only. Open Harness from that worktree to resume.", "ForgeSessions")
    return
  end
  if entry.provider ~= (instance.provider or current_session.provider) then
    -- The host serves one provider, so it cannot resume this session beside the current one. The
    -- provider switch replaces the host and resumes the session there. Choosing a session is not
    -- choosing a default provider, so the switch leaves the saved default alone. A switch that
    -- cannot start reports its own reason, and the picker stays open on the selection.
    local started = require("forge.views.harness").switch_provider(entry.provider,
      { kind = "resume", session_id = entry.id, persist_default = false })
    if started then dismiss(instance) end
    return
  end
  if instance.on_select then
    dismiss(instance)
    instance.on_select(entry)
    return
  end
  -- The picker and its preview of the chosen session stay on screen until that session replaces
  -- the panes beneath them, so the tab never shows the session being left in between.
  session_navigation.resume(entry.id, { open_mode = "current", insert = instance.composer_insert,
    on_settled = function() if active == instance then dismiss(instance) end end })
end

local build_spec
local load_session_list

---@param instance table
---@param entry? table
local function toggle_pin(instance, entry)
  if not entry or instance.pinning[entry.id] then return end
  instance.pinning[entry.id] = true
  client.request({ method = "session.pin.set", params = { session_id = entry.id, pinned = not entry.pinned } },
    function(_, failure)
      instance.pinning[entry.id] = nil
      if failure then notifications.error(failure, "ForgeSessions") return end
      if active == instance and picker.is_open("sessions") then load_session_list(instance) end
    end)
end

local function fork_session(instance, entry)
  if not entry or instance.fork_pending then return end
  local preview_only_reason = recovery_preview_reason(instance, entry)
  if preview_only_reason then
    notifications.warn(preview_only_reason, "ForgeSessions")
    return
  end
  if not same_workspace(entry.workspace, instance.workspace) then
    notifications.warn("Open Harness in the session's worktree to fork it.", "ForgeSessions")
    return
  end
  if entry.provider ~= (instance.provider or (session.harness.session or {}).provider) then
    notifications.warn("Switch to the session's provider before forking it.", "ForgeSessions")
    return
  end
  if instance.native_fork == false then
    notifications.warn("This provider does not support session fork.", "ForgeSessions")
    return
  end
  if instance.leased_id and instance.on_select then
    dismiss(instance)
    instance.on_select(entry, "fork")
    return
  end
  instance.fork_pending = true
  local source = session.harness
  client.request({ session_id = entry.id, method = "session.fork", params = { session_id = entry.id } }, function(result, failure)
    instance.fork_pending = false
    if failure then notifications.error(failure, "Harness fork") return end
    if active == instance then dismiss(instance) end
    session_navigation.open_fork(result, source)
  end)
end

local function select_session(instance, entry)
  if not entry.active and entry.id ~= instance.leased_id then return resume_session(instance, entry) end
  picker.close(false)
  local choices = {}
  if instance.native_fork ~= false then choices[1] = { value = "fork", label = "Fork session" } end
  choices[#choices + 1] = { value = "retry", label = "Retry session" }
  picker.open({ owner = "active-session", host = instance.host,
    page_list = { { id = "active", title = "Session in Use", subtitle = entry.name, option_list = choices } },
    on_confirm = function(result)
      if result.option.value == "fork" then fork_session(instance, entry) else resume_session(instance, entry) end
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
  local show_scopes = not instance.provider or instance.leased_id ~= nil
  for _, scope in ipairs(show_scopes and { "repo", "all" } or { "repo" }) do
    local option_list = {}
    local entry_list = instance.entry_list_by_scope[scope] or {}
    for _, is_active in ipairs({ true, false }) do
      for _, is_pinned in ipairs({ true, false }) do
        for _, entry in ipairs(entry_list) do
          if (entry.active == true) == is_active and (entry.pinned == true) == is_pinned then
            option_list[#option_list + 1] = option(entry, scope, recovery_preview_reason(instance, entry))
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
    local column_headers = { " ", "Created", "Session", "Harness", "Mode", "Artifacts" }
    if scope == "all" then column_headers[#column_headers + 1] = "Workspace" end
    page_list[#page_list + 1] = {
      id = scope,
      title = show_scopes and (scope == "repo" and "Workspace" or "All") or "Resume Session",
      column_headers = column_headers,
      fixed_column = { index = 3, width_ratio = 0.4 },
      header_right = instance.provider,
      option_list = option_list,
      action_list = {
        { id = "fork", key = "f", desc = "Fork selected session",
          callback = function(context) fork_session(instance, context.option and context.option.value) end },
        { id = "toggle-pin", key = "p", label = "pin", desc = "Pin or unpin selected session", show_hint = "after_help",
          callback = function(context) toggle_pin(instance, context.option and context.option.value) end },
      },
      selected_index = current_index,
      wrap_selection = false,
      empty_text = instance.entry_list_by_scope[scope] and "No matching Harness sessions." or "Loading sessions...",
      search = { start_in_normal = true, preserve_sections = true, show_hint = true },
      confirm_description = instance.provider and "Resume selected session" or "Open selected session",
    }
  end
  local function switch_scope()
    local spec = build_spec(instance)
    spec.initial_page = instance.scope == "repo" and 2 or 1
    picker.update(spec)
  end
  local action_list = {}
  if show_scopes then
    action_list = {
      { id = "scope", key = "<Tab>", label = "scope", modes = { "n", "i" },
        desc = "Switch Workspace and All sessions", callback = switch_scope },
      { id = "scope-alternate", key = "<C-o>", modes = { "n", "i" },
        desc = "Switch Workspace and All sessions", callback = switch_scope },
    }
  end
  if not instance.provider then
    table.insert(action_list, 2, {
      id = "delete", key = "<C-j>", label = "delete", modes = { "n", "i" },
      desc = "Delete selected Harness session",
      callback = function(context) delete_session(instance, context.option and context.option.value) end,
    })
  end
  return {
    owner = "sessions",
    host = instance.host,
    title = instance.provider and "Resume Session" or "Select Session",
    size_ratio = 0.35,
    width_ratio = 1,
    placement = "bottom",
    page_navigation = show_scopes and "tabs" or nil,
    wrap_pages = true,
    page_list = page_list,
    action_list = action_list,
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
      select_session(instance, result.option.value)
      return false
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
load_session_list = function(instance)
  instance.list_generation = instance.list_generation + 1
  local generation = instance.list_generation
  client.request({ method = "session.list", params = { scope = instance.scope, workspace = vim.fn.getcwd() } }, function(result, request_error)
    if active ~= instance or generation ~= instance.list_generation then return end
    if request_error then
      notifications.error(request_error, "ForgeSessions")
      if instance.provider and not picker.is_open("sessions") then
        active = nil
        if instance.on_cancel then vim.schedule(instance.on_cancel) end
      end
      return
    end
    instance.entry_list_by_scope[instance.scope] = vim.tbl_filter(function(entry)
      if entry.id == instance.leased_id then entry.active = true end
      if instance.deleting[entry.id] then return false end
      return not instance.provider or instance.leased_id ~= nil
        or (entry.provider == instance.provider and same_workspace(entry.workspace, instance.workspace))
    end, result or {})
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
    owner_session_id = session.harness.session and session.harness.session.id,
    scope = "repo",
    entry_list_by_scope = {},
    -- Sessions whose deletion the host has not answered yet; their rows are already removed.
    deleting = {},
    pinning = {},
    list_generation = 0,
    preview_generation = 0,
    provider = options.provider,
    native_fork = options.native_fork,
    leased_id = options.leased_id,
    workspace = options.workspace or (session.harness.session and session.harness.session.workspace) or vim.fn.getcwd(),
    on_select = options.on_select,
    on_cancel = options.on_cancel,
    -- The picker returns focus to the composer in this mode, and a chosen session's composer
    -- takes it over.
    composer_insert = vim.fn.mode(1):sub(1, 1) == "i",
  }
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
