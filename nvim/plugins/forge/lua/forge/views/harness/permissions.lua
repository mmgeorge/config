local access = require("forge.views.harness.access")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local M = {}

local approval_modes = { "ask", "deny", "allow" }
local write_scopes = { "off", "workspace", "full" }
local labels = { ask = "Ask", deny = "Deny", allow = "Allow", off = "Off", workspace = "Workspace", full = "Full" }
local owner = "harness-permissions"
local opening

---@class ForgeSessionPermissionsView
---@field state ForgeHarnessPresentationState
---@field host table
---@field current fun(): boolean?
---@field refresh fun(completed: fun(result?: table, failure?: string))
---@field permission fun(change: ForgeActivePermissionChange, completed: fun(applied: boolean))
---@field check_editing fun(enabled: boolean, completed: fun(applied: boolean))
---@field tui_test fun(completed: fun(applied: boolean))
---@field sandbox_override fun(value: boolean?, completed: fun(applied: boolean))
---@field config fun()

local rows, apply

--- Open the current conversation's permission controls and refresh after each change.
---@param view ForgeSessionPermissionsView
function M.open(view)
  local token, pending = {}, false
  opening = token
  local function current()
    return opening == token and view.current() and picker.is_open(owner)
  end
  local spec
  local function submit(change)
    if pending or not current() then return end
    pending = true
    change(function()
      if not current() then return end
      view.refresh(function(_, failure)
        pending = false
        if not current() then return end
        if failure then notifications.error(failure, "Harness permissions") return end
        picker.update(spec())
      end)
    end)
  end
  spec = function()
    return {
      title = "Session Permissions", owner = owner, host = view.host,
      placement = "bottom", size_ratio = 0.8, max_height = 26, width_ratio = 1,
      on_dispose = function() if opening == token then opening = nil end end,
      page_list = { {
        id = "session", title = "Current session", option_list = rows(view.state),
        field_navigation = true, field_description_height = 2,
        field_details_pane = true, toggle_on_confirm = true, wrap_selection = false,
      } },
      on_field_action = function(context, _, direction)
        local field = context.field
        if not field or field.disabled_reason or pending or not current() then return end
        if field.id == "config" then
          picker.close()
          view.config()
          return
        end
        submit(function(completed) apply(view, field, direction, completed) end)
      end,
      action_list = { { command = "unset_setting", callback = function(context)
        local field = context.field
        if not field or field.id ~= "sandbox" or field.disabled_reason or view.state.sandbox_override == nil then return end
        submit(function(completed) view.sandbox_override(nil, completed) end)
      end } },
    }
  end
  picker.open(spec())
end

--- Explain the active session separately from the selected configuration layer.
---@param status ForgePermissionState
function M.details(status)
  local values = ("Saved %s · Running %s"):format(status.saved and "on" or "off", status.running and "on" or "off")
  if status.pending_restart then values = values .. "\n" .. status.pending_restart end
  if status.disabled_reason then values = values .. "\n" .. status.disabled_reason end
  return values
end

---@param section string
---@param id string
---@param label string
---@param kind 'choice'|'toggle'|'action'
---@param value string|boolean
---@param description string
---@param disabled? string
local function row(section, id, label, kind, value, description, disabled)
  return { section = section, id = id, label = label, fields = {
    { id = id, kind = kind, value = value, description = description, disabled_reason = disabled },
  } }
end

local function sandbox_row(state, policy)
  local supported = access.supports_sandbox(state.session, state.capability)
  local description = access.sandbox_description(policy, supported)
  local disabled = not supported and "The current provider does not support OS sandbox control." or nil
  local status = state.permission_state and state.permission_state.sandbox
  local running = policy.sandbox
  if status then
    running = status.running
    description = M.details(status) .. "\n" .. description
    disabled = status.disabled_reason or disabled
  end
  local source = state.sandbox_override == nil and "Inherited default." or "Session override."
  return row("Sandbox", "sandbox", "Enabled", "toggle", running, source .. " " .. description, disabled)
end

--- List the current conversation's execution permissions.
rows = function(state)
  local session = state.session
  local policy = access.policy(session)
  return {
    row("Access", "read", "Read", "choice", labels[policy.read_access], "Choose workspace or full reads."),
    row("Access", "write", "Write", "choice", labels[policy.write_access], "Choose Off, Workspace, or Full writes."),
    row("Approval", "approval", "Mode", "choice", labels[session.approval_mode or "ask"],
      "Choose how to handle requests that need approval."),
    row("Approval", "check_editing", "Check editing", "toggle", state.check_editing == true, "Allow editing project checks."),
    row("Approval", "tui_test", "TUI test", "toggle", state.tui_test == true,
      "Automatically approve TUI test commands, subject to saved denies."),
    sandbox_row(state, policy),
    row("Configuration", "config", "Access defaults", "action", "Open",
      "Edit sandbox defaults and extra directories in /config."),
  }
end

local function cycle(values, value, direction)
  local position = vim.fn.index(values, value)
  return values[(position + direction) % #values + 1]
end

--- Send the chosen edit through the same owner as the corresponding shortcut.
apply = function(view, field, direction, completed)
  local id = field.id
  if id == "read" then
    view.permission({ kind = "toggle_read_scope" }, completed)
  elseif id == "write" then
    local policy = access.policy(view.state.session)
    local desired = cycle(write_scopes, policy.write_access, direction)
    local toggle_enabled = desired == "off" or policy.write_access == "off" and desired == "workspace"
    view.permission({ kind = toggle_enabled and "toggle_write_enabled" or "toggle_write_scope" }, completed)
  elseif id == "approval" then
    view.permission({ kind = "set_approval", mode = cycle(approval_modes, view.state.session.approval_mode or "ask", direction) },
      completed)
  elseif id == "check_editing" then
    view.check_editing(not field.value, completed)
  elseif id == "tui_test" then
    view.tui_test(completed)
  elseif id == "sandbox" then
    view.sandbox_override(not field.value, completed)
  end
end

return M
