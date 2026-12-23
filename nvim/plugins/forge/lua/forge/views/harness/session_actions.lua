local attachment = require("forge.shared.prompt.attachment")
local checks = require("forge.views.harness.checks")
local client = require("forge.client")
local composer_draft = require("forge.views.harness.composer")
local config = require("forge.infra.config")
local control_keys = require("forge.shared.keymaps").controls
local task_commands = require("forge.views.harness.task_commands")
local input_state = require("forge.views.harness.input_state")
local keymap_setup = require("forge.shared.keymap_setup")
local model_settings = require("forge.views.harness.model_settings")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local picker_host = require("forge.views.harness.picker_host")
local prompt_submission = require("forge.views.harness.prompt_submission")
local provider_picker = require("forge.views.harness.provider_picker")
local rpc = require("forge.rpc")
local session = require("forge.session")
local session_fork = require("forge.views.harness.session_fork")
local session_navigation = require("forge.views.harness.session_navigation")
local session_sync = require("forge.views.harness.session_sync")
local winbar = require("forge.views.harness.winbar")

local M = {}

---@param name string
---@param opening_exchange_id? string
function M.rename_session(name, opening_exchange_id, target_state)
  local state = target_state or session.harness
  require("forge.views.harness.session_name").rename(state, name, opening_exchange_id, function()
    winbar.refresh(state)
  end)
end

function M.open_rename_session()
  local state = session.harness
  if not state.session or not state.session.id then
    prompt_submission.report_uninitialized(state, "ForgeHarness")
    return
  end
  local session_id, epoch = state.session.id, state.runtime_epoch
  require("forge.infra.popup_window").incremental_input({
    title = "Rename session", default = "", confirm_keys = keymap_setup.view_keys_for("harness", "submit"),
  }, function(name)
    if name == nil or not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch then return end
    M.rename_session(name, nil, state)
  end)
end

---Send the question that opened an aside as the aside's first input.
---
---The host holds the input until the aside's provider fork is ready, so the question is
---submitted as soon as the aside's view is bound to its session.
---@param aside_state table
---@param aside_session_id string?
---@param prompt ForgePromptDraft
local function submit_aside_prompt(aside_state, aside_session_id, prompt)
  local input = aside_state.input
  if not (aside_session_id and input and input.session_id == aside_session_id) then
    -- The aside's view did not bind to its session, so no view exists to queue the question in.
    notifications.warn("The aside's tab could not be opened, so its question was not sent. "
      .. "Resume the aside from /sessions and ask again: " .. prompt.text, "Harness aside")
    return
  end
  input_state.submit(aside_state, prompt, "auto")
end

---@class ForgeHarnessForkOptions
---@field aside_prompt ForgePromptDraft? Opens the fork as an aside and sends this draft to it.
---@field exchange_id? string Exchange owning the selected historical turn.
---@field turn_id? string Settled turn supplying the fork cutoff.
---@field restore_draft? fun(): boolean Returns the submitted `/fork` or `/btw` command to the
---  composer when the fork is refused, from `composer_draft.take`.

---Clear a session command and retain its draft for a refused opening.
---@param state ForgeHarnessPresentationState
---@return fun(): boolean
function M.take_session_command(state)
  local composer = assert(state.composer_buf)
  local session_id = state.session and state.session.id
  return require("forge.views.harness.composer").take(composer,
    vim.api.nvim_buf_get_lines(composer, 0, -1, false), attachment.capture(composer).attachments,
    function() return state.session ~= nil and state.session.id == session_id and state.composer_buf == composer end)
end

---Reserve an editable destination while the provider forks the current session.
---@param name? string
---@param options? ForgeHarnessForkOptions
function M.fork_session(name, options, target_state)
  local aside_prompt = options and options.aside_prompt
  local restore_draft = options and options.restore_draft or function() return false end
  local state = target_state or session.harness
  local active_session = state.session
  if not (active_session and active_session.id) then
    restore_draft()
    notifications.error("No active Harness session to fork", "ForgeHarness")
    return
  end
  local capability = state.capability or {}
  local supported = capability.native_fork == true
    or (not (options and options.turn_id) and session_fork.supported(capability))
  if not supported then
    restore_draft()
    notifications.warn("The current provider does not support session fork", "ForgeHarness")
    return
  end
  local id, epoch = active_session.id, state.runtime_epoch
  session_navigation.fork(id, {
    name = name,
    aside = aside_prompt and true or nil,
    exchange_id = options and options.exchange_id,
    turn_id = options and options.turn_id,
    workspace = active_session.workspace,
    source_state = state,
    current = function() return state.session ~= nil and state.session.id == id and state.runtime_epoch == epoch end,
    refused = function() restore_draft() end,
    opened = function(fork_state, result)
      if aside_prompt then submit_aside_prompt(fork_state, result.session.id, aside_prompt) end
    end,
  })
end

function M.open_session_picker(target_state)
  require("forge.views.harness.session_picker").open(picker_host.for_session(target_state or session.harness), { manage_sessions = true })
end

function M.open_last_session()
  require("forge.views.harness.session_picker").open_last()
end

function M.open_info_picker(target_state)
  local state = target_state or session.harness
  local session_id = state.session and state.session.id
  if type(session_id) ~= "string" or session_id == "" then
    prompt_submission.report_uninitialized(state, "Harness session info")
    return
  end
  local copied = false
  local function spec()
    return {
      owner = "harness-info",
      host = picker_host.for_session(state),
      page_list = { {
        id = "session-info",
        title = "Session Info",
        column_headers = { "Property", "Value", "" },
        option_list = { {
          id = "session-id",
          label = "Session ID",
          detail = session_id,
          columns = { "Session ID", session_id, copied and "copied!" or "l copy" },
        } },
        read_only = true,
      } },
      action_list = { {
        key = control_keys.copy_id,
        label = copied and "copied!" or "copy",
        desc = "Copy session ID",
        callback = function(_, active_picker)
          vim.fn.setreg('"', session_id, "v")
          vim.fn.setreg("+", session_id, "v")
          copied = true
          active_picker.update(spec())
        end,
      } },
      on_confirm = function() return false end,
    }
  end
  picker.open(spec())
end

function M.open_config(editor)
  local state = editor and editor.target.session or session.harness
  local window = vim.api.nvim_get_current_win()
  local current_buffer = vim.api.nvim_win_get_buf(window)
  if not state.session or (not editor and current_buffer ~= state.transcript_buf and current_buffer ~= state.composer_buf) then
    require("forge.views.harness.global_settings").open({ window_list = { window }, control_win = window })
    return
  end
  local host = editor and { window_list = { window }, control_win = window } or picker_host.for_session(state)
  if not state.session then return end
  require("forge.views.harness.global_settings").open(host, {
    workspace = state.session.workspace or vim.fn.getcwd(), provider = state.session.provider,
    session = state.session, state = state,
  })
end

--- Open the permission controls for the currently addressed conversation.
---@param editor? table
function M.open_permissions(editor)
  local state = editor and editor.target.session or session.harness
  if not state.session then prompt_submission.report_uninitialized(state, "Harness permissions") return end
  local session_id, epoch, generation = state.session.id, state.runtime_epoch, client.host_get_generation()
  local owns_prompt = editor and require("forge.shared.prompt").capture_owner(editor)
  local function current()
    local owns_editor = owns_prompt and owns_prompt() or not editor and session.harness == state
    return owns_editor and state.session and state.session.id == session_id
      and state.runtime_epoch == epoch and client.host_get_generation() == generation
  end
  local window = vim.api.nvim_get_current_win()
  local host = editor and { window_list = { window }, control_win = window } or picker_host.for_session(state)
  require("forge.views.harness.permissions").open({
    state = state, host = host, current = current,
    refresh = function(completed) session_sync.synchronize_state(completed, state) end,
    permission = function(change, completed)
      task_commands.apply({ action = "permission", change = change }, nil, completed, rpc.active.permission_set, state)
    end,
    check_editing = function(enabled, completed) checks.set_editing(state, enabled, completed) end,
    tui_test = function(completed) M.toggle_tui_test(state, completed) end,
    sandbox_override = function(value, completed)
      model_settings.configure({ sandbox_override = value == nil and vim.empty_dict() or { value = value } }, completed, state)
    end,
    config = function() M.open_config(editor) end,
  })
end

---Toggle the session's tui-test permission through its command owner.
---@param state ForgeHarnessPresentationState
---@param completed? fun(applied: boolean)
function M.toggle_tui_test(state, completed)
  if not state.session or state.tui_test_pending then
    if completed then completed(false) end
    return
  end
  local session_id, generation, epoch = state.session.id, client.host_get_generation(), state.runtime_epoch
  state.tui_test_pending = true
  rpc.active.tui_test_toggle(session_id, {}, function(result, failure)
    state.tui_test_pending = nil
    if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
      or client.host_get_generation() ~= generation then
      if completed then completed(false) end
      return
    end
    if failure then
      notifications.error(failure, "tui-test")
    else
      state.tui_test = result.tui_test == true
      if session.harness == state then winbar.refresh() end
    end
    if completed then completed(not failure) end
  end)
end

---List provider-owned background shells and terminate only the selected shell.
function M.open_background_picker()
  local state = session.harness
  if state.capability and state.capability.background_terminals == false then
    notifications.warn("The current provider does not support background terminals", "ForgeHarness")
    return
  end
  if not state.capability or state.capability.background_terminals ~= true then
    notifications.warn("Background terminal capability is not available yet", "ForgeHarness")
    return
  end
  local session_id, generation = state.session.id, client.host_get_generation()
  local function current()
    return state.session and state.session.id == session_id and client.host_get_generation() == generation
  end
  rpc.active.document(session_id, { operation = "background_terminals" }, function(inventory, failure)
    if not current() then return end
    if failure then notifications.error(failure, "Select Background Terminal") return end
    -- The picker lists this live read, so the status count adopts it rather than a stale push.
    if state.presentation and state.presentation.terminals then state.presentation.terminals.adopt(inventory) end
    if not inventory.supported then
      notifications.warn("The current provider does not support background terminals", "ForgeHarness")
      return
    end
    local options = {}
    for _, terminal in ipairs(inventory.terminal or {}) do
      options[#options + 1] = { label = require("forge.render.harness.command").display(terminal.command):gsub("%s+", " "), detail = "Terminal " .. terminal.id, value = terminal.id }
    end
    picker_host.choose(state, "Terminate Background Terminal", nil, options, function(id)
      if not current() then return end
      rpc.active.document(session_id, { operation = "terminate_terminal", id = id }, function(_, terminate_failure)
        if not current() then return end
        if terminate_failure then notifications.error(terminate_failure, "Select Background Terminal") end
        if state.presentation and state.presentation.terminals then state.presentation.terminals.refresh() end
      end)
    end, { empty_text = "No background terminals are running." })
  end)
end

---Use future defaults when the provider declares that it cannot edit an open binding.
local function resource_defaults_only(state, capability)
  local integration = state.capability.integration or {}
  return vim.iter(integration.limitations or {}):any(function(limitation)
    return limitation.id == capability and limitation.support == "unsupported"
  end)
end

function M.open_skill_picker(editor)
  local state = editor and editor.target.session or session.harness
  local session_id = state.session and state.session.id
  if not (state.capability.catalog and state.capability.catalog.skill) then
    notifications.warn("The current provider does not advertise provider skills", "Harness skills")
    return
  end
  local shared_prompt = editor and require("forge.shared.prompt")
  local window = vim.api.nvim_get_current_win()
  provider_picker.open_skills({
    host = editor and { window_list = { window }, control_win = window } or picker_host.for_session(state),
    state = state,
    is_current = editor and shared_prompt.capture_owner(editor)
      or function() return session.harness == state and (state.session and state.session.id) == session_id end,
    future_defaults = resource_defaults_only(state, "skill_mutation"),
    workspace = state.session and state.session.workspace,
    on_insert = function(text)
      if not editor then composer_draft.set_text(state.composer_buf, text) return end
      if shared_prompt.current(editor) then
        local first = vim.api.nvim_buf_get_lines(editor.buffer, 0, 1, false)[1] or ""
        local prefix = first == "" and text or text .. " "
        vim.api.nvim_buf_set_text(editor.buffer, 0, 0, 0, 0, { prefix })
      end
    end,
  })
end

function M.open_mcp_picker(editor)
  local state = editor and editor.target.session or session.harness
  local session_id = state.session and state.session.id
  local function owns_session()
    local current = session.harness
    return current == state and (current.session and current.session.id) == session_id
  end
  if not (state.capability.catalog and state.capability.catalog.mcp) then
    notifications.warn("The current provider does not advertise MCP management", "Harness MCP")
    return
  end
  local window = vim.api.nvim_get_current_win()
  provider_picker.open_mcp({
    host = editor and { window_list = { window }, control_win = window } or picker_host.for_session(state),
    state = state,
    is_current = editor and require("forge.shared.prompt").capture_owner(editor) or owns_session,
    future_defaults = resource_defaults_only(state, "mcp_mutation"),
    workspace = state.session and state.session.workspace,
  })
end

function M.open_instruction_picker()
  local state = session.harness
  local active = state.session
  if not active then
    prompt_submission.report_uninitialized(state, "Harness instructions")
    return
  end
  local provider = active.provider
  if provider ~= "copilot" then
    local descriptor = provider and client.provider_map()[provider]
    local label = descriptor and descriptor.label or provider or "the current provider"
    notifications.error("/instructions is not supported for " .. label .. ".", "Harness instructions")
    return
  end
  local session_id = active.id
  provider_picker.open_instructions({
    host = picker_host.for_session(state),
    session_id = session_id,
    is_current = function()
      return session.harness == state and state.session ~= nil and state.session.id == session_id
        and state.session.provider == provider
    end,
    open_source = function(path)
      require("forge.views.harness.source_actions").open_file(active.workspace, { path = path })
    end,
  })
end

---Use the same provider choices for a live chat and an unsent standalone prompt.
function M.choose_provider(host, current, choose)
  local option_list = {}
  local provider_map = client.provider_map()
  for _, provider in ipairs(require("forge.shared.prompt.model_options").providers()) do
    local provider_config = provider_map[provider]
    option_list[#option_list + 1] = {
      id = provider,
      label = provider_config.label,
      detail = (provider_config.detail or provider_config.label) .. (provider == current and " (current)" or ""),
      value = provider,
    }
  end
  table.sort(option_list, function(left, right) return left.label < right.label end)
  picker_host.choose(nil, "Select Harness", nil, option_list, choose, { host = host })
end

function M.select_provider(target_state)
  local state = target_state or session.harness
  local harness = require("forge.views.harness.open_view")
  -- The picker opens while the session works; only the fork choice later requires an idle source.
  local refusal = harness.provider_open_refusal(state)
  if refusal then
    notifications.warn(refusal, "Harness provider")
    return
  end
  local source_session_id = state.session.id
  local workspace = state.session.workspace
  local composer_insert = vim.api.nvim_get_mode().mode:sub(1, 1) == "i"
  local function current_source()
    return (target_state or session.harness) == state and state.session and state.session.id == source_session_id
  end
  local current = state.session and state.session.provider or config.options.harness.provider
  M.choose_provider(picker_host.for_session(state), current,
    function(provider)
      if provider == current or not current_source() then return end
      local function destination_picker()
        if not current_source() then return end
        local provider_label = client.provider_map()[provider].label
        picker_host.choose(state, "Select Chat", provider_label, {
          { id = "fork", label = "Fork to " .. provider_label, value = "fork" },
          { id = "new", label = "New chat", value = "new" },
          { id = "resume", label = "Resume session…", value = "resume" },
        }, function(destination)
          if not current_source() then return end
          if destination == "fork" then
            harness.switch_provider(provider, { kind = "fork", insert = composer_insert }, state)
          elseif destination == "new" then
            harness.switch_provider(provider, { kind = "new", insert = composer_insert }, state)
          else
            require("forge.views.harness.session_picker").open(picker_host.for_session(state), {
              include = function(entry)
                return entry.provider == provider and session_navigation.same_workspace(entry.workspace, workspace)
              end,
              on_select = function(entry, selection)
                if not current_source() then return end
                if selection.action == "fork" then
                  notifications.warn("Switch to the session's provider before forking it.", "ForgeSessions")
                  return
                end
                local started = harness.switch_provider(provider, {
                  kind = "resume", session_id = entry.id, open_mode = selection.open_mode,
                  on_settled = selection.open_mode == "current" and selection.close or nil,
                }, state)
                if started and selection.open_mode == "tab" then selection.close() end
              end,
              on_cancel = destination_picker,
            })
          end
        end)
      end
      -- Returning focus to the composer selects its session again. Capture the selection after
      -- the picker closes so only later navigation invalidates the exchange lookup.
      picker.close(false, "user")
      if not current_source() then return end
      local source_selection = session.harness_selection()
      rpc.session.exchange_list(source_session_id, {},
        function(exchanges, request_error)
          if session.harness_selection() ~= source_selection or not current_source() then return end
          if not request_error and type(exchanges) == "table" and #exchanges == 0 then
            harness.switch_provider(provider, { kind = "new", insert = composer_insert }, state)
            return
          end
          if request_error then notifications.warn(request_error, "Harness provider") end
          destination_picker()
        end)
    end)
end

return M
