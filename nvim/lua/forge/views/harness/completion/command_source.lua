---@module 'blink.cmp'
---@class ForgeHarnessCommandSource
---@field model_provider string?
---@field model_list table[]?
---@field model_callback_list (fun(model_list: table[], failure: string?))[]
local CommandSource = {}
local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local model_order = require("forge.views.harness.model_order")
local model_options = require("forge.views.harness.model_options")
local model_pins = require("forge.views.harness.model_pins")
local provider_catalog = require("forge.views.harness.provider_catalog")
local session = require("forge.session")


local command_list = {
  { label = "/checks", detail = "Manage project checks, scopes, and run history" },
  { label = "/checks edit on", detail = "Enable check editing without sending a prompt" },
  { label = "/checks edit off", detail = "Disable check editing without sending a prompt" },
  { label = "/config", detail = "Configure Harness settings" },
  { label = "/capabilities", detail = "Inspect supported and unsupported provider capabilities" },
  { label = "/usage", detail = "Show this session's usage and provider account limits" },
  { label = "/health", detail = "Compare model timings for this session, day, and week" },
  { label = "/context", detail = "Inspect session context" },
  { label = "/log", detail = "Select the logging severity threshold" },
  { label = "/log open", detail = "Open the current session debug log" },
  { label = "/log none", detail = "Disable logging" },
  { label = "/log error", detail = "Record errors only" },
  { label = "/log warn", detail = "Record warnings and errors" },
  { label = "/log info", detail = "Record major operations, warnings, and errors (default)" },
  { label = "/log trace", detail = "Record verbose diagnostic events" },
  { label = "/log clear", detail = "Clear the current session debug log" },
  { label = "/recap", detail = "Summarize the conversation without changing agent history" },
  { label = "/bg", detail = "List and terminate background terminals" },
  { label = "/agents", detail = "Inspect and manage Main and child-agent timelines" },
  { label = "/agents on", detail = "Enable subagent tools" },
  { label = "/agents off", detail = "Disable subagent tools" },
  { label = "/agents edit", detail = "Edit global subagent profiles" },
  { label = "/agents spawn", detail = "Create a fresh child from a profile" },
  { label = "/artifacts", detail = "Browse artifacts in the current session" },
  { label = "/detach", detail = "Remove a file from the composer" },
  { label = "/plan", detail = "Browse saved plans and choose what to do with them" },
  { label = "/plan resume", detail = "Alias for /task resume" },
  { label = "/plan accept on", detail = "Automatically accept full submissions for the current task" },
  { label = "/plan accept off", detail = "Require review of full submissions for the current task" },
  { label = "/task", detail = "List current and previous tasks" },
  { label = "/task new", detail = "Create a Plan, Implement, or Goal task" },
  { label = "/task resume", detail = "Resume the current or latest unfinished task" },
  { label = "/task pause", detail = "Pause the current task" },
  { label = "/task clear", detail = "Cancel and detach the current task" },
  { label = "/task refresh", detail = "Refresh authoritative task and connection state" },
  { label = "/queue clear", detail = "Remove queued follow-up messages" },
  { label = "/plan cancel", detail = "Cancel the active plan" },
  { label = "/sessions", detail = "Search, preview, resume, stop, or delete a Harness session" },
  { label = "/info", detail = "Show information about the current Harness session" },
  { label = "/activate", detail = "Use this session for editor AI actions" },
  { label = "/deactivate", detail = "Clear the active session for editor AI actions" },
  { label = "/s", detail = "Alias for /sessions" },
  { label = "/undo", detail = "Keep an exchange and roll back what follows" },
  { label = "/provider", detail = "Switch the Harness CLI provider" },
  { label = "/skills", detail = "Browse and configure provider skills", capability = "skill_catalog" },
  { label = "/instructions", detail = "Browse Copilot instructions and save exclusions" },
  { label = "/mcp", detail = "Browse and configure MCP servers", capability = "mcp_catalog" },
  { label = "/questions", detail = "Reopen pending planning questions" },
  { label = "/goal", detail = "Set a persistent goal" },
  { label = "/goal pause", detail = "Pause automatic goal continuation" },
  { label = "/goal resume", detail = "Resume automatic goal continuation" },
  { label = "/goal clear", detail = "Clear the active goal" },
  { label = "/read full", detail = "Toggle workspace/full read scope" },
  { label = "/write", detail = "Toggle filesystem writing" },
  { label = "/write full", detail = "Toggle workspace/full write scope" },
  { label = "/tui", detail = "Toggle tui-test permission for this session" },
  { label = "/ask", detail = "Ask for tool requests requiring approval" },
  { label = "/deny", detail = "Reject tool requests requiring approval" },
  { label = "/allow", detail = "Approve tool requests once, preserving saved denies" },
  { label = "/yolo", detail = "Toggle YOLO and full-access Ask with supported sandboxing" },
  { label = "/clear", detail = "Start a new session" },
  { label = "/new", detail = "Start a new session in another tab" },
  { label = "/compact", detail = "Compact provider-owned context", capability = "native_compact" },
  { label = "/autocompact", detail = "Set the main model's compaction threshold in thousands of tokens", capability = "native_compact" },
  { label = "/autocompact clear", detail = "Disable automatic compaction for the main model", capability = "native_compact" },
  { label = "/fork", detail = "Fork the current session with provider-owned context", capability = "native_fork" },
  { label = "/fork-at", detail = "Choose a provider turn to fork from", capability = "native_fork" },
  { label = "/btw", detail = "Ask about this session in an aside fork that can inspect and message it", capability = "native_fork" },
  { label = "/rename", detail = "Generate a short session name, or set an explicit name" },
  { label = "/r", detail = "Alias for /rename" },
  { label = "/effort", detail = "Select reasoning effort", capability = "effort_selection" },
  { label = "/model", detail = "Select the provider model", capability = "model_selection" },
  { label = "/fast", detail = "Toggle provider fast mode", capability = "fast_mode" },
  { label = "/ultrafast", detail = "Toggle provider ultrafast mode", capability = "ultrafast_mode" },
}

---@param text string
---@return string?
local function command_token(text)
  local token = text:match("^%s*(%S+)")
  if not token or token:sub(1, 1) ~= "/" then return nil end
  for _, command in ipairs(command_list) do
    if command.label:match("^(%S+)") == token then return token end
  end
  local first_line = vim.trim(text:match("^%s*([^\r\n]+)") or "")
  if token:match("%.[%w]+$") or first_line:match("%.[%w]+$") then return nil end
  return token
end

---@param text string
---@return boolean accepted
---@return string? failure
function CommandSource.accepts_prompt(text)
  local trimmed = vim.trim(text)
  if (trimmed == "/queue" or trimmed:match("^/queue%s")) and trimmed ~= "/queue clear" then
    return false, "Use /queue clear to remove queued follow-up messages."
  end
  if trimmed:match("^/artifacts%s") then
    return false, "Use /artifacts to browse session artifacts."
  end
  if trimmed:match("^/usage%s") then
    return false, "Use /usage to show provider usage."
  end
  if trimmed:match("^/health%s") then
    return false, "Use /health to compare model timings."
  end
  if trimmed:match("^/context%s") then
    return false, "Use /context to inspect session context."
  end
  if trimmed == "/plan accept" or trimmed:match("^/plan%s+accept%s+") then
    if trimmed ~= "/plan accept on" and trimmed ~= "/plan accept off" then
      return false, "Use /plan accept on or /plan accept off."
    end
  end
  if trimmed:match("^/checks%s+") then
    local setting = trimmed:match("^/checks%s+edit%s+(%S+)$")
    if setting ~= "on" and setting ~= "off" then
      return false, "Use /checks edit on or /checks edit off, then request check changes in chat."
    end
  end
  local token = command_token(text)
  if not token then return true end
  for _, command in ipairs(command_list) do
    if command.label:match("^(%S+)") == token then return true end
  end
  return false, "Unknown or incomplete Harness command: " .. token .. ". Complete the command or start the prompt with text."
end

---@param text string
---@return boolean
function CommandSource.queues_execution(text)
  local token = command_token(text)
  if token == "/model" then return text:match("^%s*/model%s+%S+") ~= nil end
  return not token or token == "/compact"
end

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

---@param callback fun(model_list: table[])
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
        callback(current() and model_order.order(models or {}, pins) or {})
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
      callback(model_order.order(model_list, pinned_id_set))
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
  local command_start = prefix:find("/")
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
  local edit_start = prefix:match("^%s*/agents%s+edit%s+()([^%s]*)$")
  local spawn_start = prefix:match("^%s*/agents%s+spawn%s+()([^%s]*)$")
  local profile_action, profile_start = edit_start and "edit" or "spawn", edit_start or spawn_start
  if profile_start then
    local selected = state.session
    client.request({ session_id = selected and selected.id, method = "agent.profile.get", params = {} }, function(snapshot, failure)
      if not failure and snapshot and snapshot.document then
        for name, profile in pairs(snapshot.document.profiles) do
          if profile.enabled or profile_action == "edit" then
            items[#items + 1] = value_completion(name, profile.description, row, profile_start - 1, cursor_column)
          end
        end
        table.sort(items, function(left, right) return left.label < right.label end)
      elseif failure then notifications.error(failure, "Subagent profiles") end
      callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = false })
    end)
    return
  end
  if prefix:match("^%s*/agents%s+spawn%s+") or prefix:match("^%s*/agents%s+edit%s+") then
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
    self:request_model_list(function(model_list)
      local allowed_effort_list = {}
      for _, model in ipairs(model_list or {}) do
        if model.id == model_name and #(model.reasoning or {}) > 0 then
          allowed_effort_list = model.reasoning
          break
        end
      end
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
      for index, model in ipairs(model_list or {}) do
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
    self:request_model_list(function(model_list)
      local selected = editor and prompt.selection(editor) or state.session
      local model_id = selected and (selected.resolved_model or selected.model)
      local choice = {}
      for _, model in ipairs(model_list or {}) do
        if model.id == model_id or (model_id == "default" and model.is_default) then choice = model.reasoning or {} break end
      end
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
      local parent_command = prefix:match("^%s*(/%S+)%s+")
      for _, command in ipairs(command_list) do
        if editor and not prompt.supports_command(editor, command.label) then goto continue end
        if parent_command and command.label:sub(1, #parent_command + 1) ~= parent_command .. " " then
          goto continue
        end
        if command.capability
          and command.capability ~= "skill_catalog" and command.capability ~= "mcp_catalog"
          and capability[command.capability] ~= true
        then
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
    -- Command labels contain spaces, so typing arguments must re-query: a cached
    -- top-level list would otherwise be fuzzy-filtered against the argument word.
    callback({ items = items, is_incomplete_backward = false, is_incomplete_forward = true })
  end
  if command_start and capability.ultrafast_mode then
    self:request_model_list(complete_commands, editor)
  else
    complete_commands({})
  end
end

return CommandSource
