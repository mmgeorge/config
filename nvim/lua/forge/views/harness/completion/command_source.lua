local rpc = require("forge.rpc")
---@module 'blink.cmp'
---@class ForgeHarnessCommandSource
---@field model_provider string?
---@field model_list table[]?
---@field model_callback_list (fun(model_list: table[], failure: string?))[]
local CommandSource = {}
local notifications = require("forge.infra.notifications")
local model_order = require("forge.views.harness.model_order")
local model_options = require("forge.views.harness.model_options")
local model_pins = require("forge.views.harness.model_pins")
local provider_catalog = require("forge.views.harness.provider_catalog")
local session = require("forge.session")

local command_list = require("forge.views.harness.slash_command").completions

---@return ForgeHarnessCommandSource
function CommandSource.new()
  return setmetatable({
    model_provider = nil,
    model_list = nil,
    model_callback_list = {},
  }, { __index = CommandSource })
end

function CommandSource:get_trigger_characters()
  return { "/", "$", " " }
end

local skill_name_pattern = "[%w_.:%-]*"

---@param prefix string
---@return integer? start_column
local function skill_name_start(prefix)
  return prefix:match("%$()" .. skill_name_pattern .. "$")
end

function CommandSource:enabled()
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
local function value_completion(label, detail, row, start_character, end_character)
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
local function effort_completion_list(row, start_character, end_character, allowed_effort_list)
  local result = {}
  for _, effort in ipairs(allowed_effort_list or {}) do
    result[#result + 1] = value_completion(
      effort,
      "Use " .. effort .. " reasoning effort",
      row,
      start_character,
      end_character
    )
  end
  return result
end

---@param callback fun(model_list: table[], catalog?: table[])
---@param editor? ForgePrompt
function CommandSource:request_model_list(callback, editor)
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
  local provider = session.harness.session and session.harness.session.provider or "active"
  local state = session.harness
  local session_id = state.session and state.session.id
  local function deliver(model_list, model_error)
    if model_error then callback({}) return end
    local function ordered(pinned_id_set, failure)
      if failure then
        notifications.error("Failed to complete Harness model pins: " .. failure, "ForgeHarness")
        callback({})
        return
      end
      if session.harness ~= state or not state.session or state.session.id ~= session_id
        or state.session.provider ~= provider then callback({}) return end
      callback(model_order.order(model_list, pinned_id_set), model_list)
    end
    local pinned_id_set = model_pins.get(provider)
    if pinned_id_set then ordered(pinned_id_set) else model_pins.refresh(provider, ordered) end
  end
  if session.harness.model_provider == provider and type(session.harness.model_list) == "table" then
    deliver(session.harness.model_list)
    return
  end
  if self.model_provider ~= provider then
    self.model_provider = provider
    self.model_list = nil
    self.model_callback_list = {}
  end
  if self.model_list then
    deliver(self.model_list)
    return
  end
  self.model_callback_list[#self.model_callback_list + 1] = deliver
  if #self.model_callback_list > 1 then return end
  local request_callback_list = self.model_callback_list
  provider_catalog.models(false, function(model_list, request_error)
    local callback_list = request_callback_list
    if self.model_callback_list == request_callback_list then self.model_callback_list = {} end
    if request_error then
      notifications.error("Failed to complete Harness model: " .. request_error, "ForgeHarness")
      for _, pending_callback in ipairs(callback_list) do pending_callback({}, request_error) end
      return
    end
    if session.harness ~= state or not state.session or state.session.id ~= session_id or state.session.provider ~= provider then
      for _, pending_callback in ipairs(callback_list) do pending_callback({}, "stale model catalog") end
      return
    end
    self.model_list = type(model_list) == "table" and model_list or {}
    session.harness.model_provider = provider
    session.harness.model_list = vim.deepcopy(self.model_list)
    for _, pending_callback in ipairs(callback_list) do pending_callback(self.model_list) end
  end)
end

function CommandSource:get_completions(context, callback)
  local prompt = require("forge.shared.prompt")
  local buffer = context.bufnr or vim.api.nvim_get_current_buf()
  local editor = prompt.get(buffer)
  local state = editor and editor.target.session or session.harness
  local capability = editor and prompt.capability(editor) or state.capability or {}
  local current = editor and prompt.capture_owner(editor)
  local receive = callback
  callback = function(result)
    if current and not current() then result.items = {} end
    receive(result)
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
      callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
      return
    end
    local suffix = line:sub(cursor_column + 1):match("^" .. skill_name_pattern)
    local skill_end = cursor_column + #suffix
    local separator = skill_end == #line and " " or ""
    local function complete_skills(skill_list, request_error)
      if current and not current() then
        callback({ items = {}, is_incomplete_backward = false, is_incomplete_forward = false })
        return
      end
      if request_error then
        notifications.error("Failed to complete Harness skill: " .. request_error, "ForgeHarness")
        callback({ items = {}, is_incomplete_backward = false, is_incomplete_forward = false })
        return
      end
      for _, skill in ipairs(skill_list or {}) do
        if skill.enabled and skill.user_invocable ~= false then
          items[#items + 1] = {
            label = "$" .. skill.name,
            filterText = skill.name,
            detail = skill.description,
            kind = vim.lsp.protocol.CompletionItemKind.Reference,
            textEdit = {
              newText = skill.name .. separator,
              range = {
                start = { line = row, character = skill_start - 1 },
                ["end"] = { line = row, character = skill_end },
              },
            },
          }
        end
      end
      callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    end
    if editor then prompt.skills(editor, complete_skills)
    else provider_catalog.skills(false, complete_skills, state) end
    return
  end
  if prefix:match("^%s*%$") then
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    return
  end
  local command_label = prefix:match("^%s*(/%S+)%s+")
  if editor and command_label and not prompt.supports_command(editor, command_label) then
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    return
  end
  local profile_start = prefix:match("^%s*/agents%s+edit%s+()([^%s]*)$")
  local can_edit = not state.switching_provider and (not state.session or state.session.provider ~= "antigravity")
  if profile_start and can_edit then
    local selected = state.session
    local epoch = state.runtime_epoch
    local session_id, provider = selected and selected.id, selected and selected.provider
    rpc.agent_profile_get(session_id, { reported = true }, function(snapshot, failure)
      if state.switching_provider or state.runtime_epoch ~= epoch
        or (state.session and state.session.id) ~= session_id or (state.session and state.session.provider) ~= provider
        or (not editor and state ~= session.harness) then
        callback({ items = {}, is_incomplete_backward = false, is_incomplete_forward = false })
        return
      end
      if failure then
        notifications.error(failure, "Subagents")
      elseif snapshot then
        -- Named lookup accepts one unambiguous token. Other roles remain accessible in the picker.
        local counts = {}
        for _, source in ipairs(snapshot.sources) do
          counts[source.name] = (counts[source.name] or 0) + 1
        end
        for _, source in ipairs(snapshot.sources) do
          if counts[source.name] == 1 and source.name:match("^%S+$") then
            local detail = type(source.description) == "string" and source.description or ""
            items[#items + 1] = value_completion(source.name, detail, row, profile_start - 1, cursor_column)
          end
        end
      end
      table.sort(items, function(left, right) return left.label < right.label end)
      callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    end)
    return
  end
  if prefix:match("^%s*/agents%s+%S+%s+") then
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    return
  end
  local scope_start = prefix:match("^%s*/read%s+()([^%s]*)$") or prefix:match("^%s*/write%s+()([^%s]*)$")
  if scope_start then
    items[1] = {
      label = "full", filterText = "full", detail = "Toggle full filesystem scope",
      kind = vim.lsp.protocol.CompletionItemKind.Value,
      textEdit = { newText = "full", range = {
        start = { line = row, character = scope_start - 1 },
        ["end"] = { line = row, character = cursor_column },
      } },
    }
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    return
  end
  local model_name, model_effort_start = prefix:match("^%s*/model%s+(%S+)%s+()([^%s]*)$")
  if model_name and model_effort_start then
    self:request_model_list(function(model_list, catalog)
      local allowed_effort_list = model_options.reasoning_choices(model_options.find(catalog or model_list, model_name))
      callback({
        items = effort_completion_list(row, model_effort_start - 1, cursor_column, allowed_effort_list),
        is_incomplete_backward = false,
        is_incomplete_forward = false,
      })
    end, editor)
    return
  end
  local model_start = prefix:match("^%s*/model%s+()([^%s]*)$")
  if model_start then
    self:request_model_list(function(model_list)
      local model_completion_list = {}
      for index, model in ipairs(model_options.choices(model_list)) do
        local detail = model.label and model.description and (model.label .. " · " .. model.description)
          or model.label or model.description or "Provider model"
        model_completion_list[#model_completion_list + 1] = value_completion(
          model.id,
          detail,
          row,
          model_start - 1,
          cursor_column
        )
        model_completion_list[#model_completion_list].sortText = ("%06d"):format(index)
      end
      callback({ items = model_completion_list, is_incomplete_backward = false, is_incomplete_forward = false })
    end, editor)
    return
  end
  if prefix:match("^%s*/model%s+") then
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    return
  end
  local effort_start = prefix:match("^%s*/effort%s+()([^%s]*)$")
  if effort_start then
    self:request_model_list(function(model_list, catalog)
      local selected = editor and prompt.selection(editor) or state.session
      local model_id = selected and selected.model or "default"
      local choice = model_options.reasoning_choices(model_options.find(catalog or model_list, model_id))
      callback({
        items = effort_completion_list(row, effort_start - 1, cursor_column, choice),
        is_incomplete_backward = false,
        is_incomplete_forward = false,
      })
    end, editor)
    return
  end
  if prefix:match("^%s*/effort%s+") then
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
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
        if (command.label == "/agents on" or command.label == "/agents off")
          and (capability.integration or {}).native_delegation == false then goto continue end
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
    callback({ items = items, is_incomplete_backward = true, is_incomplete_forward = true })
  end
  if command_start and capability.ultrafast_mode then
    self:request_model_list(complete_commands, editor)
  else
    complete_commands({})
  end
end

return CommandSource
