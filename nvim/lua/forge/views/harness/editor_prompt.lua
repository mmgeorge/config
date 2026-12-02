local M = {}

local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local activity = require("forge.views.harness.activity")
local input_state = require("forge.views.harness.input_state")
local prompt_submission = require("forge.views.harness.prompt_submission")

local command_options = {
  edit = {
    title = "ForgeInline",
    input = "Edit request: ",
    instruction = "Edit the file at the location below as requested.",
  },
  ask = {
    title = "ForgeAsk",
    input = "Code question: ",
    instruction = "Answer the question about the code below without changing files.",
  },
}

---@class ForgeEditorPrompt
---@field title string
---@field text string

---@type ForgeEditorPrompt[]?
local opening_prompts

---@param buffer integer
---@param command? vim.api.keyset.create_user_command.command_args
---@return string location
---@return string[] lines
local function excerpt(buffer, command)
  local first_line, last_line
  local mode = vim.fn.mode()
  local lines
  if command and command.range > 0 then
    first_line, last_line = command.line1, command.line2
    lines = vim.api.nvim_buf_get_lines(buffer, first_line - 1, last_line, true)
  elseif mode == "v" or mode == "V" or mode == "\22" then
    local anchor, cursor = vim.fn.getpos("v"), vim.fn.getpos(".")
    local options = { type = mode }
    local positions = vim.fn.getregionpos(anchor, cursor, options)
    first_line, last_line = positions[1][1][2], positions[#positions][2][2]
    lines = vim.fn.getregion(anchor, cursor, options)
  else
    local cursor = vim.api.nvim_win_get_cursor(0)
    return ("line %d, byte column %d"):format(cursor[1], cursor[2] + 1), { vim.api.nvim_get_current_line() }
  end
  local location = first_line == last_line and ("line %d"):format(first_line)
    or ("lines %d–%d"):format(first_line, last_line)
  return location, lines
end

---Append the characterwise or linewise selection to the active session without submitting it.
function M.prefill()
  local mode = vim.fn.mode()
  if mode ~= "v" and mode ~= "V" then return end
  local buffer = vim.api.nvim_get_current_buf()
  local filetype = vim.bo[buffer].filetype
  if filetype == "ForgeHarnessInput" then vim.cmd("startinsert!") return end
  if filetype == "ForgeHarness" then return end
  local destination = session.active_session_id()
  if not destination then
    notifications.warn("Activate a Harness session before quoting editor text.", "ForgeHarness")
    return
  end
  local name = vim.api.nvim_buf_get_name(buffer)
  local label = name ~= "" and name or ("[Unnamed buffer %d]"):format(buffer)
  local location, lines = excerpt(buffer)
  local source = {
    (vim.bo[buffer].buftype == "" and name ~= "" and "File: " or "Buffer: ") .. label,
    "Location: " .. location,
  }
  if vim.bo[buffer].modified then source[#source + 1] = "The editor excerpt includes unsaved changes." end
  source[#source + 1] = ""
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  require("forge.views.harness").open_active(function(state)
    local composer, window = state.composer_buf, state.composer_win
    if not (state.session and state.session.id == destination and composer and window
      and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == composer) then
      notifications.warn("The active session's composer is unavailable.", "ForgeHarness")
      return
    end
    require("forge.views.harness.composer_draft").append_quote(composer, window, lines, source)
  end)
end

---@param session_id string
---@param prompt ForgeEditorPrompt
local function submit(session_id, prompt)
  local state = session.harness_by_id[session_id]
  local failure = state and (state.start_failure or state.host_error or activity.unavailable_reason(state))
  if failure then
    notifications.error(failure, prompt.title)
  elseif not (state and input_state.is_current(state)) then
    notifications.warn("Open the destination Harness session before sending another prompt.", prompt.title)
  else
    prompt_submission.start(state, { text = prompt.text }, function() end)
  end
end

---@param prompt ForgeEditorPrompt
local function open_session(prompt)
  if opening_prompts then
    table.insert(opening_prompts, prompt)
    return
  end
  local prompts = { prompt }
  opening_prompts = prompts
  client.session_create(nil, function(result, failure)
    opening_prompts = nil
    if failure or not (result and result.session and result.session.id) then
      notifications.error(failure or "Harness did not return the new session.", prompt.title)
      return
    end
    local state = require("forge.views.harness.session_navigation").retain(result)
    -- An explicit activation during startup takes precedence over the implicit selection.
    if not session.active_session_id() then require("forge.views.harness.controller").activate_for_editor(state) end
    for _, pending in ipairs(prompts) do submit(result.session.id, pending) end
  end)
end

---Capture the source and submit an ordinary prompt to the session selected for editor actions.
---@param kind "edit"|"ask"
---@param command vim.api.keyset.create_user_command.command_args
function M.open(kind, command)
  local options = command_options[kind]
  local buffer = vim.api.nvim_get_current_buf()
  local path = vim.api.nvim_buf_get_name(buffer)
  if path == "" or vim.bo[buffer].buftype ~= "" then
    notifications.warn("Open a named file to send code to Harness.", options.title)
    return
  end
  local session_id = session.active_session_id()
  local location, lines = excerpt(buffer, command)
  local code = vim.tbl_map(function(line) return "    " .. line end, lines)
  local modified = vim.bo[buffer].modified
  local function send(request)
    if not request or vim.trim(request) == "" then return end
    local context = { options.instruction, vim.trim(request), ("File: %s\nLocation: %s"):format(path, location) }
    if modified then
      local note = "The editor excerpt includes unsaved changes."
      if kind == "edit" then
        note = note .. " If the relevant code differs on disk, ask me to save before editing."
      end
      context[#context + 1] = note
    end
    context[#context + 1] = table.concat(code, "\n")
    local prompt = { title = options.title, text = table.concat(context, "\n\n") }
    local destination = session_id or session.active_session_id()
    if destination then submit(destination, prompt) else open_session(prompt) end
  end
  if command.args == "" then vim.ui.input({ prompt = options.input }, send)
  else send(command.args) end
end

return M
