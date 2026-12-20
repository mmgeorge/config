local control_keys = require("forge.shared.command_specs").controls
local M = {}

local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local activity = require("forge.views.harness.activity")
local input_state = require("forge.views.harness.input_state")
local prompt_editor = require("forge.shared.prompt")
local prompt_submission = require("forge.views.harness.prompt_submission")
local session_open = require("forge.views.harness.session_open")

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
---@field draft ForgePromptDraft
---@field target ForgePromptTarget
---@field completed fun(applied: boolean)
---@field restore? fun(): boolean

---@class ForgeEditorCommandArguments
---@field args string
---@field range integer
---@field line1 integer
---@field line2 integer

---@type table<string, ForgeEditorPrompt[]>
local opening_prompts = {}

---@param buffer integer
---@param buffer integer
---@param command? ForgeEditorCommandArguments
---@return string location
---@return string[] lines
---@return integer? first_line One-based first line when the excerpt holds whole lines.
local function excerpt(buffer, command)
  local first_line, last_line
  local mode = vim.fn.mode()
  local lines
  local whole
  if command and command.range > 0 then
    first_line, last_line = command.line1, command.line2
    lines = vim.api.nvim_buf_get_lines(buffer, first_line - 1, last_line, true)
    whole = true
  elseif mode == "v" or mode == "V" or mode == "\22" then
    local anchor, cursor = vim.fn.getpos("v"), vim.fn.getpos(".")
    local options = { type = mode }
    local positions = vim.fn.getregionpos(anchor, cursor, options)
    first_line, last_line = positions[1][1][2], positions[#positions][2][2]
    lines = vim.fn.getregion(anchor, cursor, options)
    whole = mode == "V"
  else
    local cursor = vim.api.nvim_win_get_cursor(0)
    return ("line %d, byte column %d"):format(cursor[1], cursor[2] + 1), { vim.api.nvim_get_current_line() }
  end
  local location = first_line == last_line and ("line %d"):format(first_line)
    or ("lines %d–%d"):format(first_line, last_line)
  return location, lines, whole and first_line or nil
end

---@param state table? Harness presentation state of a session.
---@return string?
local function state_workspace(state)
  return state and state.session and state.session.workspace or nil
end

---@param target ForgePromptTarget
---@return string?
local function target_workspace(target)
  if target.kind == "profile" then return target.workspace end
  return state_workspace(target.session)
end

---Write whole selected lines of a workspace file as a linked fence, or nil when
---the excerpt is characterwise or the file lies outside the workspace.
---@param buffer integer
---@param workspace string?
---@param lines string[]
---@param first_line? integer
---@return string[]?
local function selection_fence(buffer, workspace, lines, first_line)
  local name = vim.api.nvim_buf_get_name(buffer)
  if not first_line or not workspace or name == "" or vim.bo[buffer].buftype ~= "" then return nil end
  return require("forge.shared.suggestion").source_fence({ workspace = workspace, path = name,
    first_line = first_line, lines = lines })
end

---Capture editor text and its source before changing focus or leaving Visual mode.
---@param buffer integer
---@return string[] lines
---@return string[] source
---@return integer? first_line
function M.selection(buffer)
  local name = vim.api.nvim_buf_get_name(buffer)
  local label = name ~= "" and name or ("[Unnamed buffer %d]"):format(buffer)
  local location, lines, first_line = excerpt(buffer)
  local source = {
    (vim.bo[buffer].buftype == "" and name ~= "" and "File: " or "Buffer: ") .. label,
    "Location: " .. location,
  }
  if vim.bo[buffer].modified then source[#source + 1] = "The editor excerpt includes unsaved changes." end
  source[#source + 1] = ""
  return lines, source, first_line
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
  local lines, source, first_line = M.selection(buffer)
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  require("forge.views.harness").open_active(function(state)
    local composer, window = state.composer_buf, state.composer_win
    if not (state.session and state.session.id == destination and composer and window
      and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == composer) then
      notifications.warn("The active session's composer is unavailable.", "ForgeHarness")
      return
    end
    local fence = selection_fence(buffer, state_workspace(state), lines, first_line)
    if fence then
      require("forge.views.harness.composer_draft").append_block(composer, window, fence)
      return
    end
    require("forge.views.harness.composer_draft").append_quote(composer, window, lines, source)
  end)
end

---@param session_id string
---@param prompt ForgeEditorPrompt
local function submit(session_id, prompt)
  local state = session.harness_by_id[session_id]
  local failure = state and (state.start_failure or state.startup_failure or state.host_error or activity.unavailable_reason(state))
  if failure then
    notifications.error(failure, prompt.title)
    prompt.completed(false)
  elseif not (state and input_state.is_current(state)) then
    notifications.warn("Open the destination Harness session before sending another prompt.", prompt.title)
    prompt.completed(false)
  else
    prompt_submission.start(state, { text = prompt.draft.text, attachments = prompt.draft.attachments,
      placement = prompt.draft.placement, restore = prompt.restore },
      function(_, send_failure) prompt.completed(not send_failure) end)
  end
end

---@param prompt ForgeEditorPrompt
local function open_session(prompt)
  local target = prompt.target
  assert(target.kind == "profile")
  local selected = target.selection or {}
  local key = table.concat({ target.workspace, target.provider or "", selected.model or "",
    selected.effort or "", selected.service_tier or "", tostring(selected.context_window or "") }, "\0")
  if opening_prompts[key] then
    table.insert(opening_prompts[key], prompt)
    return
  end
  local prompts = { prompt }
  opening_prompts[key] = prompts
  local window = target.window and vim.api.nvim_win_is_valid(target.window) and target.window or vim.api.nvim_get_current_win()
  local requested = session_open.attachment(window)
  local generation = client.host_is_accepting() and client.host_get_generation() or nil
  client.session_create({ provider = target.provider, workspace = target.workspace, model = selected.model,
    reasoning_effort = selected.effort, attachment = requested }, function(result, failure)
    opening_prompts[key] = nil
    local current_host = generation == nil or generation == client.host_get_generation()
    if not current_host then failure = "Forge host changed before the new session opened"
    elseif result and not session_open.bind_attachment(result, requested) then
      failure = "Harness returned a document for a different opening"
    end
    if failure or not (result and result.session and result.session.id) then
      if current_host then session_open.release_attachment(result, requested) end
      notifications.error(failure or "Harness did not return the new session.", prompt.title)
      for _, pending in ipairs(prompts) do pending.completed(false) end
      return
    end
    local state = require("forge.views.harness.session_navigation").retain(result)
    -- An explicit activation during startup takes precedence over the implicit selection.
    if not session.active_session_id() then require("forge.views.harness.controller").activate_for_editor(state) end
    local function send_all()
      for _, pending in ipairs(prompts) do submit(result.session.id, pending) end
    end
    local remaining = { service_tier = selected.service_tier, context_window = selected.context_window }
    if next(remaining) == nil then send_all() return end
    local controller = require("forge.views.harness.controller")
    local function configure(ready)
      if not ready then
        for _, pending in ipairs(prompts) do pending.completed(false) end
        return
      end
      controller.with_state(state, function()
        controller.configure(remaining, function(applied)
          if applied then send_all()
          else for _, pending in ipairs(prompts) do pending.completed(false) end end
        end)
      end)
    end
    session_open.when_settled(state, configure)
  end)
end

---@param title string
---@param target ForgePromptTarget
---@param send fun(draft: ForgePromptDraft, completed: fun(applied: boolean), restore?: fun(): boolean)
local function open_editor(title, target, send)
  local popup = require("forge.infra.popup_window")
  if vim.fn.mode():match("^[vV\22]") then vim.cmd("normal! " .. vim.keycode("<Esc>")) end
  local buffer, window = popup.open({
    title = title, width = math.min(80, math.max(1, vim.o.columns - 4)), height = 4,
    filetype = "ForgeEditorPrompt", wrap = true, linebreak = true, winfixbuf = true,
  })
  target.window = window
  local editor = prompt_editor.attach(buffer, target)
  local sending = false
  local function submit_draft()
    if sending then return end
    if prompt_editor.dispatch_command(editor) then return end
    prompt_editor.submit(editor, function(draft)
      if vim.trim(draft.text) == "" and #draft.attachments == 0 then return end
      local command = require("forge.views.harness.slash_command").parse(draft.text)
      if command.name then
        notifications.warn(command.failure or ("Run " .. command.name .. " from the Harness composer."), "Forge prompt")
        return
      end
      local tick = vim.api.nvim_buf_get_changedtick(buffer)
      local function unchanged()
        return vim.api.nvim_win_is_valid(window) and prompt_editor.current(editor)
          and vim.api.nvim_buf_get_changedtick(buffer) == tick
      end
      sending = true
      send(draft, function(applied)
        sending = false
        if applied and unchanged() then popup.close(window) end
      end, unchanged)
    end)
  end
  for _, key in ipairs(require("forge.shared.keymaps").view_keys_for("harness", "submit")) do
    vim.keymap.set({ "n", "i" }, key, submit_draft, { buffer = buffer, desc = "Send editor prompt" })
  end
  vim.keymap.set("n", control_keys.confirm, submit_draft, { buffer = buffer, desc = "Send editor prompt" })
  vim.keymap.set("n", control_keys.escape, function() popup.close(window) end, { buffer = buffer, desc = "Cancel editor prompt" })
  vim.cmd("startinsert")
end

---Capture the source and submit an ordinary prompt to the session selected for editor actions.
---@param kind "edit"|"ask"
---@param command ForgeEditorCommandArguments
function M.open(kind, command)
  local options = command_options[kind]
  local buffer = vim.api.nvim_get_current_buf()
  local path = vim.api.nvim_buf_get_name(buffer)
  if path == "" or vim.bo[buffer].buftype ~= "" then
    notifications.warn("Open a named file to send code to Harness.", options.title)
    return
  end
  local session_id = session.active_session_id()
  local destination = session_id and session.harness_by_id[session_id]
  ---@type ForgePromptTarget
  local target = destination and { kind = "main", session = destination } or {
    kind = "profile", workspace = vim.fs.root(path, ".git") or vim.fs.dirname(path) or vim.fn.getcwd(),
    provider = require("forge.infra.config").options.harness.provider,
  }
  local location, lines, first_line = excerpt(buffer, command)
  local code = vim.tbl_map(function(line) return "    " .. line end, lines)
  local fence = selection_fence(buffer, target_workspace(target), lines, first_line)
  local modified = vim.bo[buffer].modified
  local function send(draft, completed, restore)
    local request = vim.trim(draft.text)
    if request == "" and #draft.attachments == 0 then return end
    local context = { options.instruction, request, ("File: %s\nLocation: %s"):format(path, location) }
    local invokes_skill = prompt_editor.has_leading_skill(request)
    if invokes_skill then context[1], context[2] = request, options.instruction end
    if modified then
      local note = "The editor excerpt includes unsaved changes."
      if kind == "edit" then
        note = note .. " If the relevant code differs on disk, ask me to save before editing."
      end
      context[#context + 1] = note
    end
    context[#context + 1] = table.concat(fence or code, "\n")
    local placement = require("forge.views.harness.attachment").placement_for_text(draft, request)
    if placement and not invokes_skill then
      placement = vim.tbl_map(function(point)
        return { offset = point.offset + #context[1] + 2, label = point.label }
      end, placement)
    end
    local prompt = { title = options.title, target = target, completed = completed, restore = restore,
      draft = { text = table.concat(context, "\n\n"), attachments = draft.attachments, placement = placement } }
    if session_id then submit(session_id, prompt) else open_session(prompt) end
  end
  if command.args == "" then open_editor(vim.trim(options.input), target, send)
  else send({ text = command.args, attachments = {} }, function() end) end
end

return M
