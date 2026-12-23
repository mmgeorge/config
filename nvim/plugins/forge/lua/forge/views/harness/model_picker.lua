local control_keys = require("forge.shared.keymaps").controls
local ModelPicker = {}

local picker = require("forge.views.picker")
local picker_field = require("forge.views.picker.field")
local model_options = require("forge.shared.prompt.model_options")
local model_order = require("forge.views.harness.model_order")
local model_pins = require("forge.views.harness.model_pins")
local notifications = require("forge.infra.notifications")
local lifetime = 0

local function selected_value(value_list, selected, default_value)
  for _, value in ipairs(value_list) do
    if value == selected then return selected end
  end
  for _, value in ipairs(value_list) do
    if value == default_value then return default_value end
  end
  return value_list[1]
end

local function selectable_field_list(model)
  local field_list = {}
  if #model_options.reasoning_choices(model) > 1 then field_list[#field_list + 1] = "reasoning" end
  if #(model.context_window or {}) > 1 then field_list[#field_list + 1] = "context_window" end
  if #(model.picker_speeds or {}) > 1 then field_list[#field_list + 1] = "speed" end
  return field_list
end

local function initialize_model(model, options)
  model.picker_reasoning = model_options.thinking(model, model.selected_reasoning)
  model.picker_context_window = model_options.context_id(model, model.selected_context_window)
  if options.capability then
    model.picker_speeds = model_options.speeds(model, options.capability)
    model.picker_speed = selected_value(model.picker_speeds, options.current_speed, "default")
  end
end

local function find_model(model_list, model_id)
  for _, model in ipairs(model_list) do
    if model.id == model_id then return model end
  end
end

local function field_value(model, field)
  if field == "reasoning" then return model.picker_reasoning end
  if field == "speed" then return model.picker_speed end
  return model.picker_context_window
end

local function field_option_list(model, field)
  if field == "reasoning" then return model_options.reasoning_choices(model) end
  if field == "speed" then return model.picker_speeds end
  return model_options.context_ids(model)
end

local function cycle_field(model, field, delta)
  local value_list = field_option_list(model, field)
  if #value_list < 2 then return end
  local current = field_value(model, field)
  local next_value = model_options.cycle(value_list, current, delta)
  if field == "reasoning" then model.picker_reasoning = next_value
  elseif field == "speed" then model.picker_speed = next_value
  else model.picker_context_window = next_value end
end

local function context_label(model)
  return model_options.context_label(model, model.picker_context_window)
end

local function column_layout(model_list)
  local layout = {
    reasoning = { width = 0, selectable = false },
    context_window = { width = 0, selectable = false },
    speed = { width = 0, selectable = false },
    vision = { width = 0, selectable = false },
  }
  for _, model in ipairs(model_list) do
    local reasoning_choices = model_options.reasoning_choices(model)
    if #(model.picker_speeds or {}) > 1 then
      layout.speed.selectable = true
      for _, speed in ipairs(model.picker_speeds) do
        layout.speed.width = math.max(layout.speed.width, vim.fn.strdisplaywidth(speed))
      end
    end
    layout.reasoning.selectable = layout.reasoning.selectable or #reasoning_choices > 1
    layout.context_window.selectable = layout.context_window.selectable or #(model.context_window or {}) > 1
    for _, reasoning in ipairs(reasoning_choices) do
      layout.reasoning.width = math.max(layout.reasoning.width, vim.fn.strdisplaywidth(reasoning))
    end
    for _, context in ipairs(model.context_window or {}) do
      layout.context_window.width = math.max(
        layout.context_window.width,
        vim.fn.strdisplaywidth(model_options.context_label(model, context.id) or "")
      )
    end
    layout.context_window.width = math.max(layout.context_window.width,
      vim.fn.strdisplaywidth(model_options.context_label(model) or ""))
    if model.vision then layout.vision.width = vim.fn.strdisplaywidth("Vision") end
  end
  for _, column in pairs(layout) do
    if column.selectable then column.width = column.width + 4 end
  end
  return layout
end

local function model_detail(model, active_field, layout)
  local segment_list = {}
  local function append(value)
    if value and value ~= "" then segment_list[#segment_list + 1] = value end
  end
  append(picker_field.render(model.picker_reasoning, active_field == "reasoning", layout.reasoning))
  append(picker_field.render(context_label(model), active_field == "context_window", layout.context_window))
  append(picker_field.render(model.picker_speed, active_field == "speed", layout.speed))
  append(picker_field.render(model.vision and "Vision" or nil, false, layout.vision))
  append(model.description)
  return table.concat(segment_list, "  ")
end

---@class ForgeHarnessModelPickerOptions
---@field host table
---@field model_list ForgeHarnessModel[]
---@field provider string
---@field current_model? string
---@field current_speed? string
---@field selection? ForgePromptModelSelection
---@field capability? table Provider capabilities used to filter advertised service tiers.
---@field hide_context? boolean
---@field is_current? fun(): boolean
---@field on_close? fun(resume?: ForgePickerResumeState, reason?: string)
---@field edit_jumplist? boolean Offer the provider's saved model shortcuts.
---@field on_dispose? fun()
---@field on_confirm fun(config: {model: string, effort: string?, context_window: string|userdata, service_tier: string?}): boolean?

---@param options ForgeHarnessModelPickerOptions
---@param owner string
---@param pinned_id_set table<string, boolean>
local function show(options, owner, pinned_id_set)
  local source_model_list = vim.deepcopy(model_options.choices(options.model_list))
  local selected = options.selection
  if selected then
    local model = model_options.find(source_model_list, selected.model)
    if model then
      model.selected_reasoning = model_options.thinking(model, selected.effort or model.selected_reasoning)
      model.selected_context_window = selected.context_window
    end
  end
  if options.hide_context then
    for _, model in ipairs(source_model_list) do
      model.context_window, model.observed_context_token_limit = nil, nil
    end
  end
  local provider = options.provider
  local model_list = model_order.order(source_model_list, pinned_id_set)
  local function is_current()
    return picker.is_open(owner) and (not options.is_current or options.is_current())
  end
  for _, model in ipairs(model_list) do initialize_model(model, options) end
  local initial = model_options.preselect(source_model_list, options.current_model or selected and selected.model)
  local selected_model_id = initial and initial.id
  local layout = column_layout(model_list)
  local active_field_by_model = {}
  local api

  local function active_field(model)
    local field_list = selectable_field_list(model)
    local current = active_field_by_model[model.id]
    if vim.tbl_contains(field_list, current) then return current end
    active_field_by_model[model.id] = field_list[1]
    return field_list[1]
  end

  local function build_spec()
    local selected_index = 1
    local option_list = {}
    local column_headers = { "Model" }
    if layout.reasoning.width > 0 then column_headers[#column_headers + 1] = "Reasoning" end
    if layout.context_window.width > 0 then column_headers[#column_headers + 1] = "Context" end
    if layout.speed.width > 0 then column_headers[#column_headers + 1] = "Speed" end
    if layout.vision.width > 0 then column_headers[#column_headers + 1] = "Vision" end
    column_headers[#column_headers + 1] = "Description"
    for index, model in ipairs(model_list) do
      if model.id == selected_model_id then selected_index = index end
      local active = model.id == selected_model_id and active_field(model) or nil
      local model_label = model.label or model.id
      local columns = { model_label }
      if layout.reasoning.width > 0 then
        columns[#columns + 1] = picker_field.render(model.picker_reasoning, active == "reasoning", layout.reasoning)
      end
      if layout.context_window.width > 0 then
        columns[#columns + 1] = picker_field.render(context_label(model), active == "context_window", layout.context_window)
      end
      if layout.speed.width > 0 then
        columns[#columns + 1] = picker_field.render(model.picker_speed, active == "speed", layout.speed)
      end
      if layout.vision.width > 0 then columns[#columns + 1] = model.vision and "Vision" or "" end
      columns[#columns + 1] = model.description or ""
      option_list[#option_list + 1] = {
        id = model.id,
        pinned = pinned_id_set[model.id] == true,
        label = model_label,
        detail = model_detail(model, active, layout),
        columns = columns,
        value = model,
      }
    end
    local spec = {
      owner = owner,
      host = options.host,
      on_dispose = options.on_dispose,
      on_close = options.on_close,
      page_list = {
        {
          id = "model",
          title = "Select Model",
          column_headers = column_headers,
          option_list = option_list,
          empty_text = "The provider advertised no concrete models.",
          selected_index = selected_index,
        },
      },
      on_change = function(context)
        local model = context.option and context.option.value
        if model and selected_model_id ~= model.id then
          selected_model_id = model.id
          active_field(model)
          vim.schedule(function() if api and is_current() then api.update(build_spec()) end end)
        end
      end,
      on_confirm = function(result)
        if not is_current() or not result.option then return false end
        local model = result.option.value
        return options.on_confirm({
          model = model.id,
          effort = model.picker_reasoning,
          service_tier = model.picker_speed,
          context_window = model.picker_context_window or vim.NIL,
        })
      end,
    }
    spec.action_list = {
      {
        key = control_keys.pin,
        id = "toggle-pin",
        desc = "Pin or unpin selected model",
        callback = function()
          if not is_current() then return end
          local model = find_model(model_list, selected_model_id)
          if not model then return end
          model_pins.set(provider, model.id, not pinned_id_set[model.id], function(next_pin_set, failure)
            if failure then notifications.error("Failed to pin Harness model: " .. failure, "Harness model") return end
            if not is_current() then return end
            pinned_id_set = next_pin_set or {}
            model_list = model_order.order(source_model_list, pinned_id_set)
            api.update(build_spec())
          end)
        end,
      },
      {
        key = control_keys.next_field,
        id = "next-field",
        callback = function()
          local model = find_model(model_list, selected_model_id)
          if not model then return end
          local field_list = selectable_field_list(model)
          if #field_list == 0 then return end
          local current = active_field(model)
          local index = vim.fn.index(field_list, current) + 1
          active_field_by_model[model.id] = field_list[(index % #field_list) + 1]
          api.update(build_spec())
        end,
      },
      {
        command = "previous_value",
        id = "previous-value",
        callback = function()
          local model = find_model(model_list, selected_model_id)
          if model and active_field(model) then
            cycle_field(model, active_field(model), -1)
            api.update(build_spec())
          end
        end,
      },
      {
        command = "next_value",
        id = "next-value",
        callback = function()
          local model = find_model(model_list, selected_model_id)
          if model and active_field(model) then
            cycle_field(model, active_field(model), 1)
            api.update(build_spec())
          end
        end,
      },
    }
    if options.edit_jumplist then
      spec.action_list[#spec.action_list + 1] = {
        command = "edit_jumplist", show_hint = true,
        callback = function()
          if not is_current() then return end
          api.close(false)
          require("forge.views.harness.model_jumplist").open({
            host = options.host, provider = provider, model_list = source_model_list,
            capability = options.capability, current_speed = options.current_speed,
            current_context = options.selection and options.selection.context_window,
            current_model = selected_model_id, is_current = options.is_current or function() return true end,
            on_close = function()
              if not options.is_current or options.is_current() then ModelPicker.open(options) end
            end,
            on_select = function(entry)
              options.on_confirm({ model = entry.model, effort = entry.effort,
                service_tier = entry.service_tier, context_window = entry.context_window or vim.NIL })
            end,
          }, ModelPicker.open)
        end,
      }
    end
    return spec
  end

  api = picker
  picker.update(build_spec())
end

--- Open a cancellable loading view and show the models once the provider's saved pins arrive.
---@param options ForgeHarnessModelPickerOptions
function ModelPicker.open(options)
  local provider = assert(options.provider, "model picker requires provider identity")
  lifetime = lifetime + 1
  local owner = "harness-model-" .. lifetime
  picker.open({ owner = owner, host = options.host, on_close = options.on_close, on_dispose = options.on_dispose, page_list = { {
    id = "model-pins-loading", title = "Select Model", option_list = {}, empty_text = "Loading model pins...",
  } }, on_confirm = function() return false end })
  model_pins.refresh(provider, function(pinned_id_set, failure)
    if not picker.is_open(owner) then return end
    if options.is_current and not options.is_current() then picker.close(false) return end
    if failure then
      notifications.error("Failed to load Harness model pins: " .. failure, "Harness model")
      picker.close()
      return
    end
    show(options, owner, assert(pinned_id_set))
  end)
end

ModelPicker._column_layout = column_layout

return ModelPicker
