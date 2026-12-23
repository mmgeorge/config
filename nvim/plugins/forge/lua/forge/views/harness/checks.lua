local control_keys = require("forge.shared.keymaps").controls
local Checks = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local session_sync = require("forge.views.harness.session_sync")
local source_actions = require("forge.views.harness.source_actions")
local winbar = require("forge.views.harness.winbar")
local owner = "forge-harness-checks"
local builtin_category = {
  ["rust-build"] = "build",
  ["rust-check"] = "typecheck",
  ["rust-clippy"] = "lint",
  ["rust-nextest"] = "test",
  vitest = "test",
}

---@class ForgeSavedCheckDefinition
---@field name string
---@field ignore? boolean
---@field builtin? string
---@field directory? string
---@field command? table

---@class ForgeCheckCatalog
---@field configured boolean
---@field revision string
---@field definitions? ForgeSavedCheckDefinition[]
---@field error? string|userdata
---@field history table[]
---@field active_run? string|userdata

---Get the source location of a saved check.
---@param workspace string
---@param name string
---@return {path: string, line: integer, column: integer}?
local function definition_location(workspace, name)
  local path = ".forge/checks.toml"
  local filename = vim.fs.joinpath(workspace, path)
  local buffer = vim.fn.bufnr(filename)
  local ok, lines
  if buffer ~= -1 and vim.api.nvim_buf_is_loaded(buffer) then
    ok, lines = true, vim.api.nvim_buf_get_lines(buffer, 0, -1, false)
  else
    ok, lines = pcall(vim.fn.readfile, filename)
  end
  if not ok then
    notifications.error(lines, "Harness checks")
    return nil
  end

  for row, line in ipairs(lines) do
    local column, value = line:match([=[^%s*name%s*=%s*()["']([^"']+)["']]=])
    if value == name then return { path = path, line = row, column = column } end
  end
  notifications.warn(("Check %q was not found in %s."):format(name, path), "Harness checks")
  return nil
end

---@param state ForgeHarnessPresentationState
---@param host table
function Checks.open(state, host)
  if not state.session then return end
  local session_id = state.session.id
  ---@type ForgeCheckCatalog
  local catalog = { configured = false, revision = "", history = {} }
  local expanded = {}
  local busy = false
  local closed = false
  local load_error
  local unsubscribe
  local refresh_pending = false
  local build_spec
  local refresh

  local function request(method, params, callback, on_failure)
    if closed then return end
    if busy then refresh_pending = true return end
    busy = true
    method(session_id, params, function(result, failure)
      busy = false
      if closed or not state.session or state.session.id ~= session_id then return end
      if failure then
        notifications.error(failure, "Harness checks")
        if on_failure then on_failure(failure) end
      elseif callback then callback(result) else refresh() end
      if refresh_pending and not closed then
        refresh_pending = false
        refresh()
      end
    end)
  end

  ---@param result ForgeCheckCatalog
  local function adopt(result)
    local failure
    if type(result) ~= "table" then
      failure = "Invalid checks response: expected a catalog"
    elseif result.configured and type(result.error) ~= "string" and type(result.definitions) ~= "table" then
      failure = "Invalid checks response: missing definitions"
    end
    if failure then
      if load_error ~= failure then notifications.error(failure, "Harness checks") end
      load_error = failure
      return
    end
    load_error, catalog = nil, result
  end

  local function details(definition)
    ---@type ForgePickerDetailField[]
    local result = {}
    if definition.builtin then result[1] = { label = "builtin", value = definition.builtin } end
    local command = definition.command or {}
    for _, operation in ipairs({ "run", "check", "fix" }) do
      for _, mapping in ipairs(command[operation] and command[operation].select or {}) do
        local arguments = vim.tbl_map(function(argument)
          if argument == "" or argument:find('[%s"\\]') then return vim.json.encode(argument) end
          return argument
        end, mapping.argv)
        result[#result + 1] = { label = operation .. "." .. mapping.type, value = table.concat(arguments, " ") }
      end
    end
    return result
  end

  local ignore_action = {
    id = "ignore", command = "toggle_field", label = "toggle", show_hint = true, desc = "Toggle whether the agent can use the selected check",
    callback = function(context)
      local check = context.option and context.option.value
      if busy or load_error or not check then return end
      request(rpc.active.check_ignore_set, {
        check_id = check.name, expected_revision = catalog.revision, ignore = check.ignore ~= true,
      }, refresh, refresh)
    end,
  }

  local delete_action = { id = "delete", key = control_keys.delete_entry, label = "delete", show_hint = true, desc = "Delete selected check", callback = function(context)
    local check = context.option and context.option.value
    if busy or load_error or not check then return end
    local params = { check_id = check.name, expected_revision = catalog.revision }
    require("forge.infra.confirm").open({ ("Delete %s from project checks?"):format(check.name) }, function()
      if closed or not state.session or state.session.id ~= session_id then return end
      if busy then
        notifications.warn("Checks are refreshing. Try deleting again.", "Harness checks")
        return
      end
      request(rpc.active.check_delete, params, refresh, refresh)
    end, nil, { title = "Delete project check" })
  end }

  build_spec = function()
    local rows = {}
    local status = "Unconfigured"
    if catalog.configured then status = type(catalog.error) == "string" and "Configuration error" or "Configured" end
    if load_error then status = "Unavailable" end
    if type(catalog.active_run) == "string" then rows[#rows + 1] = { id = "cancel", label = "Cancel current work (including checks)", wrap_label = true } end
    if load_error or (catalog.configured and type(catalog.error) == "string") then
      rows[#rows + 1] = { id = "error", label = "Fix checks: " .. (load_error or catalog.error), wrap_label = true }
    end
    for _, check in ipairs(catalog.definitions or {}) do
      local category = check.command and check.command.type or builtin_category[check.builtin]
      rows[#rows + 1] = { id = check.name, label = check.name, value = check,
        columns = { (check.ignore == true and "○ " or "● ") .. check.name, category or "custom", check.directory or "." },
        child_field_list = expanded[check.name] and details(check) or nil }
    end
    local history = {}
    for index = #(catalog.history or {}), 1, -1 do
      local record = catalog.history[index]
      local lines = {}
      for _, event in ipairs(record.lifecycle or {}) do
        if event.kind ~= "started" then lines[#lines + 1] = event.text end
      end
      for _, command in ipairs(record.commands or {}) do lines[#lines + 1] = command.command .. " · " .. command.state end
      history[#history + 1] = { id = record.id, label = "Checks",
        detail = record.state, child_line_list = expanded[record.id] and lines or nil, value = record }
    end
    return { owner = owner, host = host,
      page_list = {
        { id = "checks", title = "Project checks · " .. status,
          confirm_description = "Open selected check definition",
          column_headers = { "Check", "Category", "Directory" },
          option_list = rows,
          empty_text = "No checks configured. Enable /checks edit on, then request configuration in chat.",
          action_list = { ignore_action, delete_action } },
        { id = "history", title = "Check history", option_list = history, empty_text = "No check runs yet." },
      },
      on_dispose = function() closed = true if unsubscribe then unsubscribe() end end,
      on_confirm = function(result)
        local option = result.option
        if option.id == "cancel" then request(rpc.active.turn_cancel, {}) return false end
        local check = option.value
        if result.page.id == "checks" and check then
          local workspace = state.session.workspace
          local location = definition_location(workspace, check.name)
          if not location then return false end
          vim.schedule(function() source_actions.open_file(workspace, location) end)
          return true
        end
        return false
      end,
      action_list = {
        { id = "details", key = control_keys.details, label = "details", show_hint = true, desc = "Expand or collapse selected details",
          callback = function(context) if context.option then expanded[context.option.id] = not expanded[context.option.id] picker.update(build_spec()) end end },
        { id = "refresh", key = control_keys.refresh, desc = "Refresh project checks", callback = function() refresh() end },
      },
    }
  end

  refresh = function()
    request(rpc.active.check_list, {}, function(result)
      adopt(result)
      if picker.is_open(owner) then picker.update(build_spec()) else picker.open(build_spec()) end
    end, function(failure)
      load_error = failure
      if picker.is_open(owner) then picker.update(build_spec()) else picker.open(build_spec()) end
    end)
  end
  unsubscribe = client.session_events_subscribe(function(event, payload, event_session_id)
    if closed or event_session_id ~= session_id then return end
    if event == "checks_changed" or event == "state_invalidated" or event == "session_configured"
      or event == "provider_event" and payload.kind == "checks_configuration_error" then
      refresh()
    end
  end)
  refresh()
end

--- Set the session's check editing permission through its command owner.
---@param state ForgeHarnessPresentationState
---@param enabled boolean
---@param completed? fun(applied: boolean)
function Checks.set_editing(state, enabled, completed)
  local session_id, generation, epoch = state.session.id, client.host_get_generation(), state.runtime_epoch
  rpc.active.check_editing_set(session_id, { enabled = enabled }, function(result, failure)
    if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
      or client.host_get_generation() ~= generation then
      if completed then completed(false) end
      return
    end
    if failure then
      notifications.error(failure, "Harness checks")
    else
      state.check_editing = result.check_editing == true
      if session.harness == state then winbar.refresh(state) end
    end
    if completed then completed(not failure)
    else session_sync.synchronize_state(nil, state) end
  end)
end

return Checks
