local rpc = require("forge.rpc")
local client = require("forge.client")
local picker = require("forge.views.picker")
local picker_field = require("forge.views.picker.field")
local model_picker = require("forge.views.harness.model_picker")
local model_options = require("forge.views.harness.model_options")
local notifications = require("forge.infra.notifications")
local M = {}

---@class ForgeModelJump
---@field model string
---@field effort? string
---@field service_tier string
---@field context_window? string

---@class ForgeModelJumplistOptions
---@field host table
---@field provider string
---@field model_list ForgeHarnessModel[]
---@field current_model? string
---@field current_speed? string
---@field current_context? string
---@field capability? table
---@field is_current fun(): boolean
---@field on_close fun()
---@field on_select fun(entry: ForgeModelJump)

--- Share an outstanding read so rapid effort keypresses resolve in input order.
---@type table<string, (fun(entries: ForgeModelJump[]?, failure: string?))[]>
local pending = {}
local lifetime = 0

---@param provider string
---@param callback fun(entries: ForgeModelJump[]?, failure: string?)
function M.load(provider, callback)
  local key = tostring(client.host_get_generation()) .. "/" .. provider
  if pending[key] then table.insert(pending[key], callback) return end
  local callbacks = { callback }
  pending[key] = callbacks
  rpc.provider_model_jumplist_get(nil, { provider = provider }, function(entries, failure)
    pending[key] = nil
    for _, deliver in ipairs(callbacks) do deliver(entries, failure) end
  end)
end

---Keep the stored row intact for compare-and-swap while resolving old default entries.
---@param models ForgeHarnessModel[]
---@param entry ForgeModelJump
---@return ForgeModelJump
local function resolved_entry(models, entry)
  if entry.model ~= "default" and entry.effort ~= "default" then return entry end
  local model = model_options.find(models, entry.model)
  if not model then return entry end
  return { model = model.id, effort = model_options.thinking(model, entry.effort),
    service_tier = entry.service_tier, context_window = entry.context_window }
end

--- Follow an exact row, falling back to an older row without a saved context.
---@param entries ForgeModelJump[]
---@param selection ForgeModelJump
---@param direction integer
---@return ForgeModelJump?
function M.adjacent(entries, selection, direction)
  local inherited_index
  for index, entry in ipairs(entries) do
    if entry.model == selection.model and entry.effort == selection.effort and entry.service_tier == selection.service_tier then
      if entry.context_window == selection.context_window then return entries[index + direction] or entry end
      if not entry.context_window then inherited_index = index end
    end
  end
  if inherited_index then return entries[inherited_index + direction] or entries[inherited_index] end
end

---Resolve one effort key against the provider list, including speed and context.
---@return ForgeModelJump? destination
---@return ForgeModelJump? source
function M.step(model_list, entries, selected, direction, capability)
  local model = model_options.find(model_list, selected.model)
  if not model then return end
  local current = model_options.thinking(model, selected.effort)
  local context = model_options.context_id(model, selected.context_window)
  local resolved = vim.tbl_map(function(entry) return resolved_entry(model_list, entry) end, entries)
  local target = M.adjacent(resolved, {
    model = model.id, effort = current, service_tier = selected.service_tier, context_window = context,
  }, direction)
  local destination = model
  local effort
  if target then
    local target_model = model_options.find(model_list, target.model)
    if not target_model or (target.effort and not vim.tbl_contains(target_model.reasoning or {}, target.effort)) then
      notifications.error(("Unavailable jumplist entry: %s %s"):format(target.model, target.effort or ""), "Harness effort")
      return
    end
    destination = target_model
    effort = target.effort
  else
    effort = model_options.step_thinking(model, current, direction)
  end
  local tier = target and target.service_tier or selected.service_tier
  local target_context = target and target.context_window
  if target_context and not vim.tbl_contains(model_options.context_ids(destination), target_context) then
    notifications.error(("Model %s no longer supports context %s"):format(destination.id, target_context), "Harness context")
    return
  end
  local destination_context = target_context or model_options.context_id(destination, selected.context_window)
  if not target and not effort or destination.id == model.id and effort == current and tier == selected.service_tier
    and destination_context == context then return end
  if target and not vim.tbl_contains(model_options.speeds(destination, capability), tier) then
    notifications.error(("Model %s no longer supports %s speed"):format(destination.id, tier), "Harness speed")
    return
  end
  return { model = destination.id, effort = effort, service_tier = tier, context_window = destination_context },
    { model = model.id, effort = current, service_tier = selected.service_tier, context_window = context }
end

---Build only the settings changed since the first keypress.
---@param base ForgeModelJump
---@param destination ForgeModelJump
function M.change(base, destination)
  local change = { effort = destination.effort }
  if destination.model ~= base.model or destination.service_tier ~= base.service_tier then
    change.service_tier = destination.service_tier
  end
  if destination.model ~= base.model then change.model = destination.model end
  if change.model or destination.context_window ~= base.context_window then
    change.context_window = destination.context_window or vim.NIL
  end
  return change
end

--- Edit the provider preference through the session's model catalog.
---@param options ForgeModelJumplistOptions
function M.open(options)
  lifetime = lifetime + 1
  local owner = "harness-model-jumplist-" .. lifetime
  local function current()
    return options.is_current() and picker.is_open(owner)
  end
  local entries, selected = {}, 1
  local field_focus = {}
  local list_spec
  local show, reload
  local function open_page(page)
    list_spec = nil
    picker.close(false)
    picker.open({ owner = owner, host = options.host, on_close = options.on_close,
      keymaps = { feedback = false }, page_list = { page } })
  end
  local function wait_page(message)
    open_page({ id = "wait", title = "Model Jumplist", option_list = {}, empty_text = message })
  end
  local function save(updated, index, preserve_focus)
    if not preserve_focus then field_focus = {} end
    wait_page("Saving jumplist…")
    for position, entry in ipairs(updated) do
      local resolved = resolved_entry(options.model_list, entry)
      -- Stored rows require a level even when the model has no thinking control.
      if resolved.effort then updated[position] = resolved end
    end
    rpc.provider_model_jumplist_set(nil, { provider = options.provider, expected = entries, entries = updated }, function(saved, failure)
      if failure then notifications.error(failure, "Model jumplist") end
      if not current() then return end
      if failure then reload() return end
      entries, selected = saved, math.max(1, math.min(index, #saved))
      show()
    end)
  end
  local function row_fields(entry)
    local model = model_options.find(options.model_list, entry.model)
    local context = entry.context_window or model_options.context_id(model, options.current_context)
    return {
      { id = "effort", value = model_options.thinking(model, entry.effort), choices = model_options.reasoning_choices(model) },
      { id = "service_tier", value = entry.service_tier, choices = model_options.speeds(model, options.capability or {}) },
      { id = "context_window", value = context, choices = model_options.context_ids(model),
        label = model and model_options.context_label(model, context) or context },
    }
  end
  local function focused_field(index, fields)
    local selectable = vim.tbl_filter(function(field) return #field.choices > 1 end, fields)
    local field = selectable[field_focus[index] or 1]
    return field, #selectable
  end
  local function change(index, direction)
    local field = focused_field(index, row_fields(entries[index]))
    if not field then return end
    local updated = vim.deepcopy(entries)
    updated[index][field.id] = model_options.cycle(field.choices, field.value, direction)
    save(updated, index, true)
  end
  local function add(index)
    if not current() then return end
    picker.close(false)
    model_picker.open({ host = options.host, provider = options.provider, model_list = options.model_list,
      capability = options.capability or {}, current_speed = entries[selected] and entries[selected].service_tier or options.current_speed,
      current_model = entries[selected] and entries[selected].model or options.current_model,
      is_current = options.is_current, on_close = function()
        if options.is_current() and not picker.is_open() then show() end
      end,
      on_confirm = function(value)
        local updated = vim.deepcopy(entries)
        table.insert(updated, index, { model = value.model, effort = value.effort or "default", service_tier = value.service_tier,
          context_window = type(value.context_window) == "string" and value.context_window or nil })
        save(updated, index)
      end })
  end
  show = function()
    local rows, actions = {}, {}
    for index, entry in ipairs(entries) do
      local label = model_options.label(options.model_list, entry.model)
      local fields = row_fields(entry)
      local active = index == selected and focused_field(index, fields)
      local columns = { label }
      for _, field in ipairs(fields) do
        columns[#columns + 1] = picker_field.render(field.label or field.value, field == active)
      end
      rows[index] = { id = tostring(index), label = label, columns = columns, value = index }
    end
    if #rows == 0 then rows[1] = { id = "add", label = "+ Add first entry" }
    else
      local function action(command, callback, show_hint)
        local spec = require("forge.shared.command_specs").view_spec_by_id.picker[command]
        actions[#actions + 1] = { command = command, label = spec.label, desc = spec.desc, show_hint = show_hint, callback = function(context)
          if not current() or not context.option then return end
          selected = context.option.value
          callback(selected)
        end }
      end
      action("add_before", add, true)
      action("add_after", function(index) add(index + 1) end, true)
      action("delete_entry", function(index)
        local updated = vim.deepcopy(entries)
        table.remove(updated, index)
        save(updated, index)
      end, true)
      local function move_focus(index, direction)
        local _, count = focused_field(index, row_fields(entries[index]))
        if count < 2 then return end
        field_focus[index] = ((field_focus[index] or 1) - 1 + direction) % count + 1
        show()
      end
      action("next_field", function(index) move_focus(index, 1) end)
      action("previous_field", function(index) move_focus(index, -1) end)
      action("previous_value", function(index) change(index, -1) end)
      action("next_value", function(index) change(index, 1) end)
    end
    local previous_spec = list_spec
    local spec
    spec = {
      owner = owner, host = options.host, on_close = options.on_close,
      keymaps = { feedback = false, page_previous = false, page_next = false }, action_list = actions,
      page_list = { { id = "jumplist", title = "Model Jumplist", option_list = rows, selected_index = selected,
        column_headers = #entries > 0 and { "Model", "Thinking", "Speed", "Context" } or nil } },
      on_change = function(context)
        local index = context.option and context.option.value
        if not index or index == selected then return end
        selected = index
        vim.schedule(function()
          if current() and list_spec == spec then show() end
        end)
      end,
      on_confirm = function(result)
        if #entries == 0 then
          add(1)
        elseif current() and result.option then
          picker.close(false)
          options.on_select(resolved_entry(options.model_list, entries[result.option.value]))
        end
        return false
      end,
    }
    list_spec = spec
    if previous_spec and current() then picker.update(spec)
    else
      picker.close(false)
      picker.open(spec)
    end
  end
  reload = function()
    wait_page("Loading jumplist…")
    M.load(options.provider, function(saved, failure)
      if not current() then return end
      if failure then notifications.error(failure, "Model jumplist") picker.close() return end
      entries, selected = saved, math.max(1, math.min(selected, #saved))
      show()
    end)
  end
  reload()
end

return M
