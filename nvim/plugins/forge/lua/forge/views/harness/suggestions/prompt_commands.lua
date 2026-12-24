local rpc = require("forge.rpc")
---@module 'blink.cmp'
---@class ForgePromptCommands
local PromptCommands = {}
PromptCommands.__index = PromptCommands
local notifications = require("forge.infra.notifications")
local model_order = require("forge.views.harness.model_order")
local model_options = require("forge.shared.prompt.model_options")
local model_pins = require("forge.views.harness.model_pins")
local provider_catalog = require("forge.views.harness.provider_catalog")
local session = require("forge.session")

local command_list = require("forge.shared.prompt.slash_command").suggestions

---@return ForgePromptCommands
function PromptCommands.new()
  return setmetatable({}, PromptCommands)
end

function PromptCommands:get_trigger_characters()
  return { "/", "$", " " }
end

local skill_name_pattern = "[%w_.:%-]*"

---@param prefix string
---@return integer? start_column
local function skill_name_start(prefix)
  return prefix:match("%$()" .. skill_name_pattern .. "$")
end

function PromptCommands:enabled()
  if not require("forge.shared.prompt").get(vim.api.nvim_get_current_buf()) then return false end
  local line = vim.api.nvim_get_current_line()
  local cursor_column = vim.api.nvim_win_get_cursor(0)[2]
  local prefix = line:sub(1, cursor_column)
  return prefix:match("^%s*/") ~= nil or skill_name_start(prefix) ~= nil
end

---@param label string
---@param detail string
---@param row integer
---@param start_character integer
---@param end_character integer
---@return table
local function value_suggestion(label, detail, row, start_character, end_character)
  return {
    label = label,
    filterText = label,
    detail = detail,
    kind = vim.lsp.protocol.CompletionItemKind.Value,
    textEdit = {
      newText = label,
      range = {
        start = { line = row, character = start_character },
        ["end"] = { line = row, character = end_character },
      },
    },
  }
end

---@param row integer
---@param start_character integer
---@param end_character integer
---@param allowed_effort_list? string[]
---@return table[]
local function effort_suggestions(row, start_character, end_character, allowed_effort_list)
  local result = {}
  for _, effort in ipairs(allowed_effort_list or {}) do
    result[#result + 1] = value_suggestion(
      effort,
      "Use " .. effort .. " reasoning effort",
      row,
      start_character,
      end_character
    )
  end
  return result
end

---@param callback fun(model_list: ForgeHarnessModel[], catalog?: ForgeHarnessModel[])
---@param editor? ForgePrompt
local function request_models(callback, editor)
  if editor then
    local prompt = require("forge.shared.prompt")
    local current = prompt.capture_owner(editor)
    prompt.models(editor, function(models, failure)
      if not current() or failure then callback({}) return end
      local selected = editor.target.session and editor.target.session.session
      local provider = editor.target.provider or (selected and selected.provider)
      if not provider then callback(models or {}) return end
      local function ordered(pins)
        if current() then callback(model_order.order(models or {}, pins), models) else callback({}) end
      end
      local pins = model_pins.get(provider)
      if pins then ordered(pins) else model_pins.refresh(provider, ordered) end
    end)
    return
  end
  local state = session.harness
  local provider = state.session and state.session.provider or "active"
  local session_id = state.session and state.session.id
  provider_catalog.models(false, function(models, failure)
    if failure then
      notifications.error("Failed to complete Harness model: " .. failure, "ForgeHarness")
      callback({})
      return
    end
    local function ordered(pins, pin_failure)
      if pin_failure then
        notifications.error("Failed to complete Harness model pins: " .. pin_failure, "ForgeHarness")
        callback({})
        return
      end
      if session.harness ~= state or not state.session or state.session.id ~= session_id
        or state.session.provider ~= provider then callback({}) return end
      callback(model_order.order(models or {}, pins), models)
    end
    local pins = model_pins.get(provider)
    if pins then ordered(pins) else model_pins.refresh(provider, ordered) end
  end)
end

local function skill_suggestions(skills, row, start_column, end_column, separator)
  local items = {}
  for _, skill in ipairs(skills or {}) do
    if skill.enabled and skill.user_invocable ~= false then
      items[#items + 1] = {
        label = "$" .. skill.name,
        filterText = skill.name,
        detail = skill.description,
        kind = vim.lsp.protocol.CompletionItemKind.Reference,
        textEdit = {
          newText = skill.name .. separator,
          range = {
            start = { line = row, character = start_column },
            ["end"] = { line = row, character = end_column },
          },
        },
      }
    end
  end
  return items
end

local function profile_suggestions(sources, row, start_column, end_column)
  -- Named lookup requires one unambiguous token. Other roles stay in the picker.
  local counts = {}
  for _, source in ipairs(sources) do
    counts[source.name] = (counts[source.name] or 0) + 1
  end
  local items = {}
  for _, source in ipairs(sources) do
    if counts[source.name] == 1 and source.name:match("^%S+$") then
      local detail = type(source.description) == "string" and source.description or ""
      items[#items + 1] = value_suggestion(source.name, detail, row, start_column, end_column)
    end
  end
  table.sort(items, function(left, right) return left.label < right.label end)
  return items
end

---@param context { cursor?: integer[], line?: string, bufnr?: integer }
---@param callback fun(response: blink.cmp.CompletionResponse)
function PromptCommands:get_completions(context, callback)
  local prompt = require("forge.shared.prompt")
  local buffer = context.bufnr or vim.api.nvim_get_current_buf()
  local editor = prompt.get(buffer)
  local state = editor and editor.target.session or session.harness
  local capability = editor and prompt.capability(editor) or state.capability or {}
  local current = editor and prompt.capture_owner(editor)
  local function complete(items, incomplete)
    if current and not current() then items = {} end
    callback({
      items = items,
      is_incomplete_backward = incomplete == true,
      is_incomplete_forward = incomplete == true,
    })
  end
  local cursor = context.cursor or vim.api.nvim_win_get_cursor(0)
  local row = cursor[1] - 1
  local cursor_column = cursor[2]
  local line = context.line or vim.api.nvim_get_current_line()
  local prefix = line:sub(1, cursor_column)
  local command_start = prefix:match("^%s*()/")
  local items = {}
  local skill_start = skill_name_start(prefix)
  if skill_start then
    if not editor and not (capability.catalog and capability.catalog.skill) then
      complete(items)
      return
    end
    local suffix = line:sub(cursor_column + 1):match("^" .. skill_name_pattern)
    local skill_end = cursor_column + #suffix
    local separator = skill_end == #line and " " or ""
    local function complete_skills(skill_list, request_error)
      if current and not current() then
        complete({})
        return
      end
      if request_error then
        notifications.error("Failed to complete Harness skill: " .. request_error, "ForgeHarness")
        complete({})
        return
      end
      complete(skill_suggestions(skill_list, row, skill_start - 1, skill_end, separator))
    end
    if editor then prompt.skills(editor, complete_skills)
    else provider_catalog.skills(false, complete_skills, state) end
    return
  end
  if prefix:match("^%s*%$") then
    complete(items)
    return
  end
  local command_label = prefix:match("^%s*(/%S+)%s+")
  if editor and command_label and not prompt.supports_command(editor, command_label) then
    complete(items)
    return
  end
  local profile_start = prefix:match("^%s*/agents%s+edit%s+()[^%s]*$")
  local can_edit = not state.switching_provider and (not state.session or state.session.provider ~= "antigravity")
  if profile_start and can_edit then
    local selected = state.session
    local epoch = state.runtime_epoch
    local session_id, provider = selected and selected.id, selected and selected.provider
    rpc.agent_profile_get(session_id, { reported = true }, function(snapshot, failure)
      if state.switching_provider or state.runtime_epoch ~= epoch
        or (state.session and state.session.id) ~= session_id or (state.session and state.session.provider) ~= provider
        or (not editor and state ~= session.harness) then
        complete({})
        return
      end
      if failure then notifications.error(failure, "Subagents") end
      complete(snapshot and not failure and profile_suggestions(snapshot.sources, row, profile_start - 1, cursor_column)
        or {})
    end)
    return
  end
  if prefix:match("^%s*/agents%s+%S+%s+") then
    complete(items)
    return
  end
  local scope_start = prefix:match("^%s*/read%s+()[^%s]*$") or prefix:match("^%s*/write%s+()[^%s]*$")
  if scope_start then
    complete({ value_suggestion("full", "Toggle full filesystem scope", row, scope_start - 1, cursor_column) })
    return
  end
  local model_name, model_effort_start = prefix:match("^%s*/model%s+(%S+)%s+()[^%s]*$")
  if model_name and model_effort_start then
    request_models(function(model_list, catalog)
      local allowed_effort_list = model_options.reasoning_choices(model_options.find(catalog or model_list, model_name))
      complete(effort_suggestions(row, model_effort_start - 1, cursor_column, allowed_effort_list))
    end, editor)
    return
  end
  local model_start = prefix:match("^%s*/model%s+()[^%s]*$")
  if model_start then
    request_models(function(model_list)
      local model_suggestions = {}
      for index, model in ipairs(model_options.choices(model_list)) do
        local detail = model.label and model.description and (model.label .. " · " .. model.description)
          or model.label or model.description or "Provider model"
        model_suggestions[#model_suggestions + 1] = value_suggestion(
          model.id,
          detail,
          row,
          model_start - 1,
          cursor_column
        )
        model_suggestions[#model_suggestions].sortText = ("%06d"):format(index)
      end
      complete(model_suggestions)
    end, editor)
    return
  end
  if prefix:match("^%s*/model%s+") then
    complete(items)
    return
  end
  local effort_start = prefix:match("^%s*/effort%s+()[^%s]*$")
  if effort_start then
    request_models(function(model_list, catalog)
      local selected = editor and prompt.selection(editor) or state.session
      local model_id = selected and selected.model or "default"
      local choice = model_options.reasoning_choices(model_options.find(catalog or model_list, model_id))
      complete(effort_suggestions(row, effort_start - 1, cursor_column, choice))
    end, editor)
    return
  end
  if prefix:match("^%s*/effort%s+") then
    complete(items)
    return
  end
  local function complete_commands(model_list)
    local selected = (editor and prompt.selection(editor)) or state.session or {}
    local model_id = selected.model or "default"
    local speed_list = model_options.speeds(model_options.find(model_list, model_id), capability)
    if command_start then
      local command_prefix = command_label and prefix:sub(command_start):gsub("%s+", " ")
      for _, command in ipairs(command_list) do
        if command.label == "/agents edit" and not can_edit then goto continue end
        if editor and not prompt.supports_command(editor, command.label) then goto continue end
        if command_prefix and command.label:sub(1, #command_prefix) ~= command_prefix then
          goto continue
        end
        if command.capability
          and command.capability ~= "skill_catalog" and command.capability ~= "mcp_catalog"
          and command.capability ~= "fork"
          and capability[command.capability] ~= true
        then
          goto continue
        end
        if command.capability == "fork" and not require("forge.views.harness.session_fork").supported(capability) then
          goto continue
        end
        if command.label == "/ultrafast" and not vim.tbl_contains(speed_list, "ultrafast") then
          goto continue
        end
        if command.capability == "skill_catalog" and not (capability.catalog and capability.catalog.skill) then
          goto continue
        end
        if command.capability == "mcp_catalog" and not (capability.catalog and capability.catalog.mcp) then
          goto continue
        end
        items[#items + 1] = {
          label = command.label,
          filterText = command.label,
          detail = command.detail,
          kind = vim.lsp.protocol.CompletionItemKind.Keyword,
          textEdit = {
            newText = command.label,
            range = {
              start = { line = row, character = command_start - 1 },
              ["end"] = { line = row, character = cursor_column },
            },
          },
        }
        ::continue::
      end
    end
    -- Adding or deleting argument text changes which full command labels match.
    complete(items, true)
  end
  if command_start and capability.ultrafast_mode then
    request_models(complete_commands, editor)
  else
    complete_commands({})
  end
end

return PromptCommands
